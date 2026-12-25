-- | AUR RPC v5 client and git repository URL helpers.
module Maur.Aur
  ( AurPkg (..)
  , AurRemoteRecipe (..)
  , decodeAurResponse
  , aurSearchUrl
  , aurSearchByProvidesUrl
  , aurInfoUrl
  , aurGitUrl
  , aurPlainBlobUrl
  , aurSearch
  , aurSearchByProvides
  , aurInfo
  , parseAurRemoteRecipe
  , fetchAurRemoteRecipe
  , sortSearchResults
  ) where

import Data.Char (isAlphaNum, ord)
import Data.List (sortBy)
import Data.Maybe (fromMaybe, isJust)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

import Kline.Frontend.Check (CheckedModule (..), checkModule)
import Kline.Frontend.Meta (metaText, metaTextList)
import Kline.Frontend.Parser (parseScript)
import Kline.Frontend.Span (formatDiag)

import Maur.Config (MaurConfig (..))
import Maur.Json
import Maur.SrcInfo
  ( DepSpec
  , SrcInfo (..)
  , effectiveCheckDepends
  , effectiveConflicts
  , effectiveDepends
  , effectiveMakeDepends
  , effectiveProvides
  , fullVersion
  , parseDepSpec
  , parseSrcInfo
  , pkgNames
  )
import Maur.Xdata (XdataResult (..), checkDualRecipeParityMeta, parsePkgbuildXdata)

-- | Metadata for an AUR package returned by AUR RPC v5.
data AurPkg = AurPkg
  { aurName         :: !Text
  , aurPkgBase      :: !Text
  , aurVersion      :: !Text
  , aurDesc         :: !Text
  , aurUrl          :: !(Maybe Text)
  , aurMaintainer   :: !(Maybe Text)
  , aurVotes        :: !Int
  , aurPopularity   :: !Double
  , aurOutOfDate    :: !(Maybe Int)
  , aurDepends      :: ![DepSpec]
  , aurMakeDepends  :: ![DepSpec]
  , aurCheckDepends :: ![DepSpec]
  , aurOptDepends   :: ![Text]
  , aurProvides     :: ![Text]
  }
  deriving (Eq, Show)

-- | RFC 3986 percent-encoding for AUR RPC query parameters.
urlEncode :: Text -> Text
urlEncode = T.concatMap enc
  where
    enc c
      | isAlphaNum c || c == '-' || c == '_' || c == '.' || c == '~' = T.singleton c
      | otherwise =
          let hex = showHex (ord c) ""
              pad = if length hex == 1 then "0" <> hex else hex
          in "%" <> T.toUpper (T.pack pad)

aurSearchUrl :: MaurConfig -> Text -> Text
aurSearchUrl cfg query =
  cfgAurUrl cfg <> "/rpc/v5/search/" <> urlEncode query

aurSearchByProvidesUrl :: MaurConfig -> Text -> Text
aurSearchByProvidesUrl cfg provideName =
  cfgAurUrl cfg <> "/rpc/v5/search/" <> urlEncode provideName <> "?by=provides"

aurInfoUrl :: MaurConfig -> [Text] -> Text
aurInfoUrl cfg names =
  cfgAurUrl cfg
    <> "/rpc/v5/info?"
    <> T.intercalate "&" (map (\n -> "arg[]=" <> urlEncode n) names)

-- | Statically inspected remote AUR recipe fetched from @aurweb@ @cgit@
-- plain blobs (zero cloning, zero shell execution).
data AurRemoteRecipe = AurRemoteRecipe
  { armPkgBase        :: !Text
  , armPkgNames       :: ![Text]
  , armKind           :: !Text
  , armVersion        :: !Text
  , armDesc           :: !Text
  , armUrl            :: !(Maybe Text)
  , armMaintainer     :: !(Maybe Text)
  , armVotes          :: !(Maybe Int)
  , armDepends        :: ![DepSpec]
  , armMakeDepends    :: ![DepSpec]
  , armCheckDepends   :: ![DepSpec]
  , armOptDepends     :: ![Text]
  , armProvides       :: ![Text]
  , armConflicts      :: ![Text]
  , armHasKbuild      :: !Bool
  , armHasSrcInfo     :: !Bool
  , armFeedbackUri    :: !(Maybe Text)
  , armParityWarnings :: ![Text]
  }
  deriving (Eq, Show)

aurGitUrl :: MaurConfig -> Text -> Text
aurGitUrl cfg pkgBase =
  cfgAurUrl cfg <> "/" <> pkgBase <> ".git"

aurPlainBlobUrl :: MaurConfig -> Text -> Text -> Text
aurPlainBlobUrl cfg pkgBase relPath =
  cfgAurUrl cfg <> "/cgit/aur.git/plain/" <> relPath <> "?h=" <> urlEncode pkgBase

-- | Decode an AUR RPC v5 JSON response payload.
decodeAurResponse :: Text -> Either Text [AurPkg]
decodeAurResponse raw = do
  root <- parseJson raw
  case jField "type" root >>= jStr of
    Just "error" ->
      let errMsg = fromMaybe "unknown AUR RPC error" (jField "error" root >>= jStr)
      in Left ("AUR RPC error: " <> errMsg)
    Just _ ->
      case jField "results" root >>= jArr of
        Nothing -> Left "AUR RPC response missing 'results' array"
        Just xs -> traverse decodePkg xs
    Nothing ->
      Left "AUR RPC response missing 'type' field"

decodePkg :: JVal -> Either Text AurPkg
decodePkg v = do
  name <- reqStr "Name"
  let base = fromMaybe name (optStr "PackageBase")
  ver  <- reqStr "Version"
  pure AurPkg
    { aurName         = name
    , aurPkgBase      = base
    , aurVersion      = ver
    , aurDesc         = fromMaybe "" (optStr "Description")
    , aurUrl          = optStr "URL"
    , aurMaintainer   = optStr "Maintainer"
    , aurVotes        = fromMaybe 0 (jField "NumVotes" v >>= jInt)
    , aurPopularity   = optNum "Popularity"
    , aurOutOfDate    = jField "OutOfDate" v >>= jInt
    , aurDepends      = map parseDepSpec (optList "Depends")
    , aurMakeDepends  = map parseDepSpec (optList "MakeDepends")
    , aurCheckDepends = map parseDepSpec (optList "CheckDepends")
    , aurOptDepends   = optList "OptDepends"
    , aurProvides     = optList "Provides"
    }
  where
    reqStr k = case jField k v >>= jStr of
      Just s  -> Right s
      Nothing -> Left ("AUR package JSON missing required string field '" <> k <> "'")
    optStr k = jField k v >>= jStr
    optList k = fromMaybe [] (jField k v >>= jStrList)
    optNum k = case jField k v of
      Just (JNum d) -> d
      Just (JInt n) -> fromIntegral n
      _             -> 0.0

fetchJson :: Text -> IO (Either Text Text)
fetchJson url = do
  (ec, out, err) <- readProcessWithExitCode "curl" ["-fsSL", "--max-time", "30", T.unpack url] ""
  case ec of
    ExitSuccess   -> pure (Right (T.pack out))
    ExitFailure c ->
      pure $ Left
        ("curl failed (exit " <> T.pack (show c) <> ") for " <> url <> ": " <> T.strip (T.pack err))

-- | Search AUR packages via RPC v5.
aurSearch :: MaurConfig -> Text -> IO (Either Text [AurPkg])
aurSearch cfg query = do
  eRaw <- fetchJson (aurSearchUrl cfg query)
  pure (eRaw >>= decodeAurResponse)

-- | Search AUR packages providing a virtual dependency via RPC v5 (@?by=provides@).
aurSearchByProvides :: MaurConfig -> Text -> IO (Either Text [AurPkg])
aurSearchByProvides cfg provideName = do
  eRaw <- fetchJson (aurSearchByProvidesUrl cfg provideName)
  pure (eRaw >>= decodeAurResponse)

-- | Query detailed metadata for one or more AUR package names (batched in chunks of 100).
aurInfo :: MaurConfig -> [Text] -> IO (Either Text [AurPkg])
aurInfo _ [] = pure (Right [])
aurInfo cfg names = go [] (chunksOf 100 names)
  where
    go acc [] = pure (Right (concat (reverse acc)))
    go acc (batch : rest) = do
      eRaw <- fetchJson (aurInfoUrl cfg batch)
      case eRaw >>= decodeAurResponse of
        Left e   -> pure (Left e)
        Right ps -> go (ps : acc) rest

-- | Pure zero-execution parser for remote AUR @cgit@ blobs (@KBUILD.kl@,
-- @.SRCINFO@, and lexically scanned @PKGBUILD@).
parseAurRemoteRecipe
  :: Text           -- ^ Host arch (e.g. @"x86_64"@)
  -> Text           -- ^ AUR pkgbase
  -> Maybe AurPkg   -- ^ Optional RPC v5 enrichment (maintainer, votes)
  -> Maybe Text     -- ^ Optional @KBUILD.kl@ contents
  -> Maybe Text     -- ^ Optional @.SRCINFO@ contents
  -> Maybe Text     -- ^ Optional @PKGBUILD@ contents
  -> Either Text AurRemoteRecipe
parseAurRemoteRecipe arch pkgBase mRpc mKbuildTxt mSrcInfoTxt mPkgbTxt = do
  let mXdata = parsePkgbuildXdata <$> mPkgbTxt
      maint  = mRpc >>= aurMaintainer
      votes  = aurVotes <$> mRpc
  eParsedKb <- case mKbuildTxt of
    Nothing  -> Right Nothing
    Just txt -> case parseScript (T.unpack (pkgBase <> "/KBUILD.kl")) txt of
      Left diag -> Left ("KBUILD.kl parse error: " <> formatDiag diag)
      Right sc  -> case checkModule sc of
        Left diag -> Left ("KBUILD.kl check error: " <> formatDiag diag)
        Right cm  -> Right (Just cm)
  eParsedSi <- case mSrcInfoTxt of
    Nothing  -> Right Nothing
    Just txt -> Just <$> parseSrcInfo txt
  case (eParsedKb, eParsedSi) of
    (Just cm, mSi) ->
      let m   = cmMeta cm
          nm  = fromMaybe pkgBase (metaText "name" m)
          ver = case (metaText "version" m, metaText "release" m) of
            (Just v, Just r)  -> v <> "-" <> r
            (Just v, Nothing) -> v
            _                 -> "0"
          fbUri = case metaText "feedback_uri" m of
            Just u  -> Just u
            Nothing -> mXdata >>= xrFeedbackUri
          warns =
            maybe [] xrWarnings mXdata
              ++ maybe [] (\si -> checkDualRecipeParityMeta arch cm si mXdata) mSi
      in Right AurRemoteRecipe
           { armPkgBase        = nm
           , armPkgNames       = maybe [nm] pkgNames mSi
           , armKind           = if isJust mSi then "KBUILD.kl (+PKGBUILD/.SRCINFO)" else "KBUILD.kl"
           , armVersion        = ver
           , armDesc           = fromMaybe "" (metaText "description" m)
           , armUrl            = metaText "url" m
           , armMaintainer     = maint
           , armVotes          = votes
           , armDepends        = map parseDepSpec (fromMaybe [] (metaTextList "depends" m))
           , armMakeDepends    = map parseDepSpec (fromMaybe [] (metaTextList "makedepends" m))
           , armCheckDepends   = map parseDepSpec (fromMaybe [] (metaTextList "checkdepends" m))
           , armOptDepends     = fromMaybe [] (metaTextList "optdepends" m)
           , armProvides       = fromMaybe [] (metaTextList "provides" m)
           , armConflicts      = fromMaybe [] (metaTextList "conflicts" m)
           , armHasKbuild      = True
           , armHasSrcInfo     = isJust mSi
           , armFeedbackUri    = fbUri
           , armParityWarnings = warns
           }
    (Nothing, Just si) ->
      let pnames = case pkgNames si of
            [] -> [siPkgBase si]
            xs -> xs
      in Right AurRemoteRecipe
           { armPkgBase        = siPkgBase si
           , armPkgNames       = pnames
           , armKind           = "PKGBUILD"
           , armVersion        = fullVersion si
           , armDesc           = siPkgDesc si
           , armUrl            = siUrl si
           , armMaintainer     = maint
           , armVotes          = votes
           , armDepends        = effectiveDepends arch si
           , armMakeDepends    = effectiveMakeDepends arch si
           , armCheckDepends   = effectiveCheckDepends arch si
           , armOptDepends     = siOptDepends si
           , armProvides       = effectiveProvides arch si
           , armConflicts      = effectiveConflicts arch si
           , armHasKbuild      = False
           , armHasSrcInfo     = True
           , armFeedbackUri    = mXdata >>= xrFeedbackUri
           , armParityWarnings = maybe [] xrWarnings mXdata
           }
    (Nothing, Nothing) ->
      Left ("AUR package not found or missing .SRCINFO/KBUILD.kl: aur/" <> pkgBase)

-- | Fetch @.SRCINFO@, @KBUILD.kl@, and @PKGBUILD@ directly from @aurweb@
-- @cgit@ (plus optional RPC v5 info) without cloning or executing shell code.
fetchAurRemoteRecipe :: MaurConfig -> Text -> IO (Either Text AurRemoteRecipe)
fetchAurRemoteRecipe cfg pkgName = do
  eRpc <- aurInfo cfg [pkgName]
  let mRpc    = case eRpc of Right (p : _) -> Just p; _ -> Nothing
      pkgBase = maybe pkgName aurPkgBase mRpc
  mSi <- fetchOptBlob (aurPlainBlobUrl cfg pkgBase ".SRCINFO")
  mKb <- fetchOptBlob (aurPlainBlobUrl cfg pkgBase "KBUILD.kl")
  mPb <- fetchOptBlob (aurPlainBlobUrl cfg pkgBase "PKGBUILD")
  pure (parseAurRemoteRecipe (cfgArch cfg) pkgBase mRpc mKb mSi mPb)
  where
    fetchOptBlob url = do
      (ec, out, _) <- readProcessWithExitCode "curl" ["-fsSL", "--max-time", "20", T.unpack url] ""
      pure $ case ec of
        ExitSuccess -> Just (T.pack out)
        _           -> Nothing

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (h, t) = splitAt n xs in h : chunksOf n t

-- | Sort AUR search results by relevance: exact name match first, then highest
-- popularity, then votes, then alphabetical name.
sortSearchResults :: Text -> [AurPkg] -> [AurPkg]
sortSearchResults query =
  let qLow = T.toLower (T.strip query)
  in sortBy $ comparing $ \p ->
       ( T.toLower (aurName p) /= qLow
       , Down (aurPopularity p)
       , Down (aurVotes p)
       , aurName p
       )
