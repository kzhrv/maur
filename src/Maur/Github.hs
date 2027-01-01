-- | First-class pure-Haskell GitHub consumer for @maur@:
-- zero-execution remote recipe inspection via GitHub REST + pinned-commit
-- raw blobs, immutable numeric @repo_id@/@owner_id@ provenance tracking,
-- and code/repository search (works anonymously for public repos; optionally
-- reads @GH_TOKEN@ / @GITHUB_TOKEN@ / @gh auth token@ via @curl -K -@ stdin
-- so tokens never appear in process @argv@).
module Maur.Github
  ( GithubResolvedRepo (..)
  , GithubRemoteRecipe (..)
  , GithubSearchHit (..)
  , githubApiBase
  , githubRawBlobUrl
  , discoverGithubToken
  , githubFetchToken
  , decodeGithubRepoJson
  , decodeGithubCommitSha
  , decodeGithubCodeSearch
  , decodeGithubRepoSearch
  , parseGithubRemoteRecipe
  , githubResolve
  , fetchGithubRemoteRecipe
  , githubSearch
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, try)
import Data.Char (isAlphaNum, ord)
import Data.Foldable qualified as F
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

import Kline.Frontend.Check (CheckedModule (..), checkModule)
import Kline.Frontend.Meta (metaText, metaTextList)
import Kline.Frontend.Parser (parseScript)
import Kline.Frontend.Span (formatDiag)

import Maur.Config (MaurConfig (..))
import Maur.Json (JVal (..), jArr, jBool, jField, jInt, jStr, parseJson)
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
import Maur.Tangled (TangledPushToken (..))
import Maur.Xdata (XdataResult (..), checkDualRecipeParityMeta, parsePkgbuildXdata)

-- | Resolved GitHub repository metadata pinned to an exact commit OID and
-- permanent numeric @repo_id@ + @owner_id@ (immune to username renames and
-- repository transfers).
data GithubResolvedRepo = GithubResolvedRepo
  { ghrOwner         :: !Text
  , ghrRepo          :: !Text
  , ghrRepoId        :: !Text
  , ghrOwnerId       :: !Text
  , ghrPkgDir        :: !Text
  , ghrDefaultBranch :: !Text
  , ghrResolvedRef   :: !Text
  , ghrCommitOid     :: !Text
  , ghrGitUrl        :: !Text
  , ghrHtmlUrl       :: !Text
  , ghrDescription   :: !(Maybe Text)
  , ghrStars         :: !Int
  , ghrPrivate       :: !Bool
  }
  deriving (Eq, Show)

-- | Statically inspected remote recipe from a GitHub repository (zero execution).
data GithubRemoteRecipe = GithubRemoteRecipe
  { ghmResolved       :: !GithubResolvedRepo
  , ghmKind           :: !Text
  , ghmPkgBase        :: !Text
  , ghmPkgNames       :: ![Text]
  , ghmVersion        :: !Text
  , ghmDesc           :: !Text
  , ghmUrl            :: !(Maybe Text)
  , ghmDepends        :: ![DepSpec]
  , ghmMakeDepends    :: ![DepSpec]
  , ghmCheckDepends   :: ![DepSpec]
  , ghmOptDepends     :: ![Text]
  , ghmProvides       :: ![Text]
  , ghmConflicts      :: ![Text]
  , ghmHasKbuild      :: !Bool
  , ghmHasSrcInfo     :: !Bool
  , ghmFeedbackUri    :: !(Maybe Text)
  , ghmParityWarnings :: ![Text]
  }
  deriving (Eq, Show)

-- | Search hit returned by GitHub code or repository search.
data GithubSearchHit = GithubSearchHit
  { gshOwner       :: !Text
  , gshRepo        :: !Text
  , gshPkgDir      :: !Text
  , gshRecipeFiles :: ![Text]
  , gshStars       :: !Int
  , gshDescription :: !(Maybe Text)
  , gshHtmlUrl     :: !Text
  }
  deriving (Eq, Show)

githubApiBase :: Text
githubApiBase = "https://api.github.com"

githubRawBlobUrl :: Text -> Text -> Text -> Text -> Text
githubRawBlobUrl owner repo commitOid relPath =
  "https://raw.githubusercontent.com/" <> owner <> "/" <> repo <> "/" <> commitOid <> "/" <> relPath

joinRel :: Text -> Text -> Text
joinRel "" f  = f
joinRel dir f = dir <> "/" <> f

urlEncode :: Text -> Text
urlEncode = T.concatMap enc
  where
    enc c
      | isAlphaNum c || c == '-' || c == '_' || c == '.' || c == '~' = T.singleton c
      | otherwise =
          let hex = showHex (ord c) ""
              pad = if length hex == 1 then "0" <> hex else hex
          in "%" <> T.toUpper (T.pack pad)

-- | Optionally discover a GitHub bearer token from @GH_TOKEN@, @GITHUB_TOKEN@,
-- or @gh auth token@. Returns @Nothing@ when unauthenticated (public access).
discoverGithubToken :: IO (Maybe Text)
discoverGithubToken = do
  mGh <- lookupEnv "GH_TOKEN"
  case cleanEnv mGh of
    Just t  -> pure (Just t)
    Nothing -> do
      mTok <- lookupEnv "GITHUB_TOKEN"
      case cleanEnv mTok of
        Just t  -> pure (Just t)
        Nothing -> do
          mBin <- findExecutable "gh"
          case mBin of
            Nothing -> pure Nothing
            Just bin -> do
              (ec, out, _) <- readProcessWithExitCode bin ["auth", "token"] ""
              pure $ case ec of
                ExitSuccess -> cleanEnv (Just out)
                _           -> Nothing
  where
    cleanEnv Nothing  = Nothing
    cleanEnv (Just s) =
      let t = T.strip (T.pack s)
      in if T.null t then Nothing else Just t

-- | Construct a sealed-@memfd@ credential token for private GitHub git fetches.
githubFetchToken :: IO (Maybe TangledPushToken)
githubFetchToken = do
  mTok <- discoverGithubToken
  pure $ fmap (\t -> TangledPushToken "github.com" "x-access-token" t Nothing) mTok

-- | Execute a GitHub HTTPS GET request passing any optional auth header via
-- @curl -K -@ on stdin so bearer tokens never appear in process @argv@.
githubCurlGet :: Maybe Text -> Text -> Text -> IO (Either Text Text)
githubCurlGet mTok acceptHdr url = do
  let cfgLines =
        [ "header = \"User-Agent: maur/0.1\""
        , "header = \"Accept: " <> acceptHdr <> "\""
        , "header = \"X-GitHub-Api-Version: 2022-11-28\""
        ]
        ++ maybe [] (\t -> ["header = \"Authorization: Bearer " <> escapeCurlCfg t <> "\""]) mTok
      stdinCfg = T.unpack (T.unlines cfgLines)
  (ec, out, err) <- readProcessWithExitCode "curl" ["-fsSL", "--max-time", "30", "-K", "-", T.unpack url] stdinCfg
  case ec of
    ExitSuccess   -> pure (Right (T.pack out))
    ExitFailure c ->
      pure (Left ("GitHub request failed (exit " <> T.pack (show c) <> ") for " <> url <> ": " <> T.strip (T.pack err)))
  where
    escapeCurlCfg = T.replace "\"" "\\\"" . T.replace "\\" "\\\\"

-- ---------------------------------------------------------------------------
-- Pure JSON decoders

jIdText :: JVal -> Maybe Text
jIdText (JInt n) = Just (T.pack (show n))
jIdText (JStr s) = Just s
jIdText _        = Nothing

-- | Decode @GET /repos/{owner}/{repo}@ JSON.
decodeGithubRepoJson
  :: Text
  -> Either Text (Text, Text, Text, Text, Text, Maybe Text, Int, Bool, Text, Text)
decodeGithubRepoJson raw = do
  root <- parseJson raw
  case jField "message" root >>= jStr of
    Just msg | not (isJust (jField "id" root)) ->
      Left ("GitHub API error: " <> msg)
    _ -> pure ()
  repoId <- case jField "id" root >>= jIdText of
    Just s  -> Right s
    Nothing -> Left "GitHub repo JSON missing 'id'"
  repoNm <- reqStr root "name"
  ownerObj <- case jField "owner" root of
    Just o  -> Right o
    Nothing -> Left "GitHub repo JSON missing 'owner'"
  ownerLogin <- reqStr ownerObj "login"
  ownerId <- case jField "id" ownerObj >>= jIdText of
    Just s  -> Right s
    Nothing -> Left "GitHub repo JSON missing 'owner.id'"
  let defBr   = fromMaybe "main" (jField "default_branch" root >>= jStr)
      desc    = jField "description" root >>= jStr
      stars   = fromMaybe 0 (jField "stargazers_count" root >>= jInt)
      isPriv  = fromMaybe False (jField "private" root >>= jBool)
      htmlUrl = fromMaybe ("https://github.com/" <> ownerLogin <> "/" <> repoNm) (jField "html_url" root >>= jStr)
      gitUrl  = fromMaybe (htmlUrl <> ".git") (jField "clone_url" root >>= jStr)
  Right (ownerLogin, repoNm, repoId, ownerId, defBr, desc, stars, isPriv, gitUrl, htmlUrl)
  where
    reqStr o k = case jField k o >>= jStr of
      Just s  -> Right s
      Nothing -> Left ("GitHub repo JSON missing '" <> k <> "'")

-- | Decode @GET /repos/{owner}/{repo}/commits/{ref}@ JSON to the 40-char commit SHA.
decodeGithubCommitSha :: Text -> Either Text Text
decodeGithubCommitSha raw = do
  root <- parseJson raw
  case jField "sha" root >>= jStr of
    Just s | not (T.null s) -> Right s
    _ -> case jField "message" root >>= jStr of
      Just msg -> Left ("GitHub commit lookup error: " <> msg)
      Nothing  -> Left "GitHub commit JSON missing 'sha'"

-- | Decode @GET /search/code@ JSON into deduplicated package directory hits.
decodeGithubCodeSearch :: Text -> Either Text [GithubSearchHit]
decodeGithubCodeSearch raw = do
  root <- parseJson raw
  case jField "items" root >>= jArr of
    Nothing ->
      case jField "message" root >>= jStr of
        Just msg -> Left ("GitHub search error: " <> msg)
        Nothing  -> Left "GitHub code search JSON missing 'items'"
    Just items -> do
      let grouped = F.foldl' addItem Map.empty items
      Right (Map.elems grouped)
  where
    addItem acc item =
      case (jField "path" item >>= jStr, jField "repository" item) of
        (Just path, Just repoObj) ->
          case (jField "name" repoObj >>= jStr, jField "owner" repoObj >>= jField "login" >>= jStr) of
            (Just repoNm, Just owner) ->
              let (dir, fname) = splitDirFile path
                  key   = (T.toLower owner, T.toLower repoNm, dir)
                  desc  = jField "description" repoObj >>= jStr
                  stars = fromMaybe 0 (jField "stargazers_count" repoObj >>= jInt)
                  hurl  = fromMaybe ("https://github.com/" <> owner <> "/" <> repoNm) (jField "html_url" repoObj >>= jStr)
                  hit   = GithubSearchHit owner repoNm dir [fname] stars desc hurl
              in Map.insertWith mergeHit key hit acc
            _ -> acc
        _ -> acc

    splitDirFile p =
      case T.breakOnEnd "/" p of
        ("", f) -> ("", f)
        (d, f)  -> (T.dropEnd 1 d, f)

    mergeHit new old =
      old { gshRecipeFiles = nub (gshRecipeFiles old ++ gshRecipeFiles new) }

-- | Decode @GET /search/repositories@ JSON (anonymous search fallback).
decodeGithubRepoSearch :: Text -> Either Text [GithubSearchHit]
decodeGithubRepoSearch raw = do
  root <- parseJson raw
  case jField "items" root >>= jArr of
    Nothing ->
      case jField "message" root >>= jStr of
        Just msg -> Left ("GitHub repo search error: " <> msg)
        Nothing  -> Left "GitHub repo search JSON missing 'items'"
    Just items ->
      Right
        [ GithubSearchHit owner repoNm "" ["repo"] stars desc hurl
        | item <- items
        , Just repoNm <- [jField "name" item >>= jStr]
        , Just owner  <- [jField "owner" item >>= jField "login" >>= jStr]
        , let desc  = jField "description" item >>= jStr
              stars = fromMaybe 0 (jField "stargazers_count" item >>= jInt)
              hurl  = fromMaybe ("https://github.com/" <> owner <> "/" <> repoNm) (jField "html_url" item >>= jStr)
        ]

-- ---------------------------------------------------------------------------
-- Pure zero-execution recipe parser shared by live fetch and unit tests

parseGithubRemoteRecipe
  :: Text               -- ^ Host arch (e.g. @"x86_64"@)
  -> GithubResolvedRepo
  -> Maybe Text         -- ^ Optional @KBUILD.kl@ contents
  -> Maybe Text         -- ^ Optional @.SRCINFO@ contents
  -> Maybe Text         -- ^ Optional @PKGBUILD@ contents (lexically scanned only)
  -> Either Text GithubRemoteRecipe
parseGithubRemoteRecipe arch repo mKbuildTxt mSrcInfoTxt mPkgbTxt = do
  let pkgDir = ghrPkgDir repo
      mXdata = parsePkgbuildXdata <$> mPkgbTxt
  eParsedKb <- case mKbuildTxt of
    Nothing  -> Right Nothing
    Just txt -> case parseScript (T.unpack (joinRel pkgDir "KBUILD.kl")) txt of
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
          nm  = fromMaybe (ghrRepo repo) (metaText "name" m)
          ver = case (metaText "version" m, metaText "release" m) of
            (Just v, Just r)  -> v <> "-" <> r
            (Just v, Nothing) -> v
            _                 -> "0"
          deps  = map parseDepSpec (fromMaybe [] (metaTextList "depends" m))
          mdeps = map parseDepSpec (fromMaybe [] (metaTextList "makedepends" m))
          cdeps = map parseDepSpec (fromMaybe [] (metaTextList "checkdepends" m))
          odeps = fromMaybe [] (metaTextList "optdepends" m)
          provs = fromMaybe [] (metaTextList "provides" m)
          confs = fromMaybe [] (metaTextList "conflicts" m)
          fbUri = case metaText "feedback_uri" m of
            Just u  -> Just u
            Nothing -> mXdata >>= xrFeedbackUri
          warns =
            maybe [] xrWarnings mXdata
              ++ maybe [] (\si -> checkDualRecipeParityMeta arch cm si mXdata) mSi
      in Right GithubRemoteRecipe
           { ghmResolved       = repo
           , ghmKind           = if isJust mSi then "KBUILD.kl (+PKGBUILD/.SRCINFO)" else "KBUILD.kl"
           , ghmPkgBase        = nm
           , ghmPkgNames       = [nm]
           , ghmVersion        = ver
           , ghmDesc           = fromMaybe (fromMaybe "" (ghrDescription repo)) (metaText "description" m)
           , ghmUrl            = case metaText "url" m of Just u -> Just u; Nothing -> Just (ghrHtmlUrl repo)
           , ghmDepends        = deps
           , ghmMakeDepends    = mdeps
           , ghmCheckDepends   = cdeps
           , ghmOptDepends     = odeps
           , ghmProvides       = provs
           , ghmConflicts      = confs
           , ghmHasKbuild      = True
           , ghmHasSrcInfo     = isJust mSi
           , ghmFeedbackUri    = fbUri
           , ghmParityWarnings = warns
           }
    (Nothing, Just si) ->
      let pnames = case pkgNames si of
            [] -> [siPkgBase si]
            xs -> xs
      in Right GithubRemoteRecipe
           { ghmResolved       = repo
           , ghmKind           = "PKGBUILD"
           , ghmPkgBase        = siPkgBase si
           , ghmPkgNames       = pnames
           , ghmVersion        = fullVersion si
           , ghmDesc           = siPkgDesc si
           , ghmUrl            = siUrl si
           , ghmDepends        = effectiveDepends arch si
           , ghmMakeDepends    = effectiveMakeDepends arch si
           , ghmCheckDepends   = effectiveCheckDepends arch si
           , ghmOptDepends     = siOptDepends si
           , ghmProvides       = effectiveProvides arch si
           , ghmConflicts      = effectiveConflicts arch si
           , ghmHasKbuild      = False
           , ghmHasSrcInfo     = True
           , ghmFeedbackUri    = mXdata >>= xrFeedbackUri
           , ghmParityWarnings = maybe [] xrWarnings mXdata
           }
    (Nothing, Nothing) ->
      case mPkgbTxt of
        Just _ ->
          Right GithubRemoteRecipe
            { ghmResolved       = repo
            , ghmKind           = "PKGBUILD (missing .SRCINFO)"
            , ghmPkgBase        = if T.null pkgDir then ghrRepo repo else pkgDir
            , ghmPkgNames       = [if T.null pkgDir then ghrRepo repo else pkgDir]
            , ghmVersion        = "(unknown — .SRCINFO missing)"
            , ghmDesc           = fromMaybe "" (ghrDescription repo)
            , ghmUrl            = Just (ghrHtmlUrl repo)
            , ghmDepends        = []
            , ghmMakeDepends    = []
            , ghmCheckDepends   = []
            , ghmOptDepends     = []
            , ghmProvides       = []
            , ghmConflicts      = []
            , ghmHasKbuild      = False
            , ghmHasSrcInfo     = False
            , ghmFeedbackUri    = mXdata >>= xrFeedbackUri
            , ghmParityWarnings = "metadata: missing (.SRCINFO not found; PKGBUILD will not be executed)" : maybe [] xrWarnings mXdata
            }
        Nothing ->
          Left ("no KBUILD.kl, .SRCINFO, or PKGBUILD found in github/" <> ghrOwner repo <> "/" <> ghrRepo repo
            <> (if T.null pkgDir then "" else "//" <> pkgDir))

-- ---------------------------------------------------------------------------
-- Live GitHub API / raw blob operations

-- | Resolve a GitHub repository + optional ref to its canonical owner/repo,
-- permanent numeric @repo_id@/@owner_id@, and pinned 40-char @commit_oid@.
githubResolve
  :: Text        -- ^ owner
  -> Text        -- ^ repo
  -> Text        -- ^ normalized pkg_dir (@""@ for repo root)
  -> Maybe Text  -- ^ optional branch/tag/commit ref
  -> IO (Either Text GithubResolvedRepo)
githubResolve owner repo pkgDir mRef = do
  mTok <- discoverGithubToken
  let repoUrl = githubApiBase <> "/repos/" <> urlEncode owner <> "/" <> urlEncode repo
  eRepoRaw <- githubCurlGet mTok "application/vnd.github+json" repoUrl
  case eRepoRaw >>= decodeGithubRepoJson of
    Left err -> pure (Left err)
    Right (cOwner, cRepo, repoId, ownerId, defBr, desc, stars, isPriv, gitUrl, htmlUrl) -> do
      let targetRef = fromMaybe defBr mRef
          commitUrl = githubApiBase <> "/repos/" <> urlEncode cOwner <> "/" <> urlEncode cRepo <> "/commits/" <> urlEncode targetRef
      eCommitRaw <- githubCurlGet mTok "application/vnd.github+json" commitUrl
      pure $ case eCommitRaw >>= decodeGithubCommitSha of
        Left err  -> Left err
        Right oid -> Right GithubResolvedRepo
          { ghrOwner         = cOwner
          , ghrRepo          = cRepo
          , ghrRepoId        = repoId
          , ghrOwnerId       = ownerId
          , ghrPkgDir        = pkgDir
          , ghrDefaultBranch = defBr
          , ghrResolvedRef   = targetRef
          , ghrCommitOid     = oid
          , ghrGitUrl        = gitUrl
          , ghrHtmlUrl       = htmlUrl
          , ghrDescription   = desc
          , ghrStars         = stars
          , ghrPrivate       = isPriv
          }

fetchGithubBlob :: Maybe Text -> GithubResolvedRepo -> Text -> IO (Maybe Text)
fetchGithubBlob mTok repo relPath = do
  let (hdr, url) =
        if ghrPrivate repo
          then ( "application/vnd.github.raw+json"
               , githubApiBase <> "/repos/" <> urlEncode (ghrOwner repo) <> "/" <> urlEncode (ghrRepo repo)
                   <> "/contents/" <> relPath <> "?ref=" <> urlEncode (ghrCommitOid repo)
               )
          else ( "text/plain"
               , githubRawBlobUrl (ghrOwner repo) (ghrRepo repo) (ghrCommitOid repo) relPath
               )
  eRaw <- githubCurlGet mTok hdr url
  pure (either (const Nothing) Just eRaw)

-- | Fetch @KBUILD.kl@, @.SRCINFO@, and @PKGBUILD@ directly at the pinned
-- @commit_oid@ without cloning or executing shell code.
fetchGithubRemoteRecipe :: MaurConfig -> GithubResolvedRepo -> IO (Either Text GithubRemoteRecipe)
fetchGithubRemoteRecipe cfg repo = do
  mTok <- discoverGithubToken
  let pkgDir = ghrPkgDir repo
  mKb <- fetchGithubBlob mTok repo (joinRel pkgDir "KBUILD.kl")
  mSi <- fetchGithubBlob mTok repo (joinRel pkgDir ".SRCINFO")
  mPb <- fetchGithubBlob mTok repo (joinRel pkgDir "PKGBUILD")
  pure (parseGithubRemoteRecipe (cfgArch cfg) repo mKb mSi mPb)

-- | Search GitHub for packages containing @KBUILD.kl@ / @.SRCINFO@ (uses
-- authenticated @/search/code@ when a token is available, falling back to
-- anonymous @/search/repositories@ otherwise).
githubSearch :: Text -> IO (Either Text ([GithubSearchHit], Bool))
githubSearch query = do
  mTok <- discoverGithubToken
  case mTok of
    Just _ -> do
      let qKb = githubApiBase <> "/search/code?per_page=20&q=" <> urlEncode (query <> " filename:KBUILD.kl")
          qSi = githubApiBase <> "/search/code?per_page=20&q=" <> urlEncode (query <> " filename:.SRCINFO")
      vKb <- newEmptyMVar
      vSi <- newEmptyMVar
      _ <- forkIO (try @SomeException (githubCurlGet mTok "application/vnd.github+json" qKb) >>= putMVar vKb)
      _ <- forkIO (try @SomeException (githubCurlGet mTok "application/vnd.github+json" qSi) >>= putMVar vSi)
      eKb <- either (Left . T.pack . show) id <$> takeMVar vKb
      eSi <- either (Left . T.pack . show) id <$> takeMVar vSi
      case (eKb >>= decodeGithubCodeSearch, eSi >>= decodeGithubCodeSearch) of
        (Right hs1, Right hs2) -> pure (Right (mergeHits hs1 hs2, True))
        (Right hs1, Left _)    -> pure (Right (hs1, True))
        (Left _, Right hs2)    -> pure (Right (hs2, True))
        (Left err, Left _)     -> pure (Left err)
    Nothing -> do
      let qRepo = githubApiBase <> "/search/repositories?per_page=20&q=" <> urlEncode (query <> " KBUILD.kl OR PKGBUILD")
      eRes <- githubCurlGet Nothing "application/vnd.github+json" qRepo
      pure ((\hs -> (hs, False)) <$> (eRes >>= decodeGithubRepoSearch))
  where
    mergeHits a b =
      let toKey h = (T.toLower (gshOwner h), T.toLower (gshRepo h), gshPkgDir h)
          m1 = Map.fromList [(toKey h, h) | h <- a]
          m2 = F.foldl' (\acc h -> Map.insertWith (\n o -> o { gshRecipeFiles = nub (gshRecipeFiles o ++ gshRecipeFiles n) }) (toKey h) h acc) m1 b
      in Map.elems m2
