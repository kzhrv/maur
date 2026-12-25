-- | AUR RPC v5 client and git repository URL helpers.
module Maur.Aur
  ( AurPkg (..)
  , decodeAurResponse
  , aurSearchUrl
  , aurSearchByProvidesUrl
  , aurInfoUrl
  , aurGitUrl
  , aurSearch
  , aurSearchByProvides
  , aurInfo
  , sortSearchResults
  ) where

import Data.Char (isAlphaNum, ord)
import Data.List (sortBy)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

import Maur.Config (MaurConfig (..))
import Maur.Json
import Maur.SrcInfo (DepSpec, parseDepSpec)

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

aurGitUrl :: MaurConfig -> Text -> Text
aurGitUrl cfg pkgBase =
  cfgAurUrl cfg <> "/" <> pkgBase <> ".git"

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
