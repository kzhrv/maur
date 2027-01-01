-- | Fast local completion index (@$XDG_CACHE_HOME/maur/index/@) and zero-network
-- context-aware shell completion engine for @maur __complete@.
--
-- Design invariants:
--   * @maur __complete@ NEVER performs network I/O and targets @< 30 ms@.
--   * Installed packages are scanned directly from @\/var\/lib\/pacman\/local\/@
--     (with fallback to @pacman -Qsq@ when a custom @pacman@ binary is configured).
--   * Official repo names (@repos.txt@) are derived locally from @pacman -Ssq@
--     and auto-invalidated when @\/var\/lib\/pacman\/sync\/*.db@ mtimes advance.
--   * AUR package names (@aur.txt@) are synced from @packages.gz@ using HTTP
--     @If-None-Match@ (@ETag@) and a 6-hour TTL, piggybacked on upgrades and
--     explicitly triggerable via @maur index refresh@.
--   * Tangled and GitHub package refs (@tangled.txt@, @github.txt@) are
--     passively upserted whenever @maur@ searches, inspects, installs, inits,
--     or pushes, plus merged live with @bindings.json@ and optionally seeded
--     via bounded @maur index refresh --tangled@.
module Maur.Index
  ( -- * Index file paths
    indexDir
  , reposIndexFile
  , reposStampFile
  , aurIndexFile
  , aurEtagFile
  , aurStampFile
  , tangledIndexFile
  , githubIndexFile
    -- * Pure parsers & formatters (unit-tested)
  , parseLocalPacmanDirName
  , parseAurPackagesText
  , extractEtagHeader
  , formatTangledIndexRef
  , formatGithubIndexRef
    -- * Fast zero-network readers
  , listInstalledPackagesFast
  , listTrackedPackagesFast
  , readLinesFile
  , readReposIndexFast
  , readAurIndexFast
  , readTangledIndexFast
  , readGithubIndexFast
    -- * Passive upserts & explicit refresh
  , IndexRefreshOutcome (..)
  , IndexSourceStats (..)
  , IndexStatusReport (..)
  , defaultAurIndexTtlSecs
  , recordTangledRefs
  , recordGithubRefs
  , refreshReposIndex
  , refreshAurIndex
  , refreshTangledIndex
  , getIndexStatus
    -- * Context-aware completion engine
  , CompleteFormat (..)
  , CompleteItem (..)
  , CompleteContext (..)
  , classifyCompleteContext
  , formatCompleteItem
  , runComplete
  ) where

import Control.Exception (IOException, bracket, displayException, try)
import Data.ByteString qualified as BS
import Data.Foldable qualified as F
import Data.Int (Int64)
import Data.List (isSuffixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Foreign.C.Types (CTime (..))
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  , renameFile
  )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (getFileStatus, modificationTime)
import System.Posix.Process (getProcessID)
import System.Posix.Time (epochTime)
import System.Process (readProcessWithExitCode)

import Maur.Bindings (BindingsStore (..), PkgBinding (..), emptyBindingsStore, readBindings)
import Maur.Config (MaurConfig (..), ledgerGitDir)
import Maur.Tangled (TangledSearchHit (..), TangledSearchResult (..), renderTangledError, tangledSearch)

-- ---------------------------------------------------------------------------
-- Paths & constants

indexDir :: MaurConfig -> FilePath
indexDir cfg = cfgCacheDir cfg </> "index"

reposIndexFile :: MaurConfig -> FilePath
reposIndexFile cfg = indexDir cfg </> "repos.txt"

reposStampFile :: MaurConfig -> FilePath
reposStampFile cfg = indexDir cfg </> "repos.stamp"

aurIndexFile :: MaurConfig -> FilePath
aurIndexFile cfg = indexDir cfg </> "aur.txt"

aurEtagFile :: MaurConfig -> FilePath
aurEtagFile cfg = indexDir cfg </> "aur.etag"

aurStampFile :: MaurConfig -> FilePath
aurStampFile cfg = indexDir cfg </> "aur.ts"

tangledIndexFile :: MaurConfig -> FilePath
tangledIndexFile cfg = indexDir cfg </> "tangled.txt"

githubIndexFile :: MaurConfig -> FilePath
githubIndexFile cfg = indexDir cfg </> "github.txt"

defaultAurIndexTtlSecs :: Int64
defaultAurIndexTtlSecs = 6 * 3600

maxAvailableCompletions :: Int
maxAvailableCompletions = 500

maxEmptyAvailableCompletions :: Int
maxEmptyAvailableCompletions = 200

maxInstalledCompletions :: Int
maxInstalledCompletions = 3500

epochToInt64 :: CTime -> Int64
epochToInt64 (CTime s) = s

nowEpochSecs :: IO Int64
nowEpochSecs = epochToInt64 <$> epochTime

-- ---------------------------------------------------------------------------
-- Pure parsers & formatters

-- | Parse a @\/var\/lib\/pacman\/local\/@ directory entry name
-- (@<pkgname>-<pkgver>-<pkgrel>@) into @<pkgname>@.
-- Because Arch @pkgver@ and @pkgrel@ never contain hyphens, dropping the final
-- two hyphen-separated components recovers @pkgname@ unambiguously while
-- naturally skipping metadata files like @ALPM_DB_VERSION@ and dotfiles.
parseLocalPacmanDirName :: Text -> Maybe Text
parseLocalPacmanDirName raw
  | T.null raw = Nothing
  | "." `T.isPrefixOf` raw = Nothing
  | raw == "ALPM_DB_VERSION" = Nothing
  | otherwise =
      let parts = T.splitOn "-" raw
      in if length parts >= 3
           then
             let nm = T.intercalate "-" (take (length parts - 2) parts)
             in if T.null nm then Nothing else Just nm
           else Nothing

-- | Parse decompressed @packages.gz@ text into sorted, deduplicated package names,
-- skipping empty lines and leading @#@ comments.
parseAurPackagesText :: Text -> [Text]
parseAurPackagesText raw =
  Set.toAscList $ Set.fromList
    [ s
    | ln <- T.lines raw
    , let s = T.strip ln
    , not (T.null s)
    , not ("#" `T.isPrefixOf` s)
    ]

-- | Extract the last HTTP @ETag:@ header value from a @curl -D@ header dump.
extractEtagHeader :: Text -> Maybe Text
extractEtagHeader raw =
  F.foldl' (\acc ln -> case matchLine ln of Just v -> Just v; Nothing -> acc) Nothing (T.lines raw)
  where
    matchLine ln =
      let clean = T.strip (T.dropWhileEnd (== '\r') ln)
          (k, rest) = T.breakOn ":" clean
      in if T.toLower (T.strip k) == "etag" && not (T.null rest)
           then
             let v = T.strip (T.drop 1 rest)
             in if T.null v then Nothing else Just v
           else Nothing

-- | Format a Tangled repository hit into a canonical completable ref
-- (@<owner_handle>/<slug>[//<pkg_dir>]@).
formatTangledIndexRef :: Text -> Text -> Text -> Maybe Text
formatTangledIndexRef ownerHandle slug pkgDir =
  let o = T.strip ownerHandle
      s = T.strip slug
      d = T.strip pkgDir
  in if T.null o || T.null s || o == "handle.invalid"
       then Nothing
       else Just (o <> "/" <> s <> (if T.null d then "" else "//" <> d))

-- | Format a GitHub repository hit into a canonical completable ref
-- (@gh:<owner>/<repo>[//<pkg_dir>]@).
formatGithubIndexRef :: Text -> Text -> Text -> Maybe Text
formatGithubIndexRef owner repo pkgDir =
  let o = T.toLower (T.strip owner)
      r = T.toLower (T.strip repo)
      d = T.strip pkgDir
  in if T.null o || T.null r
       then Nothing
       else Just ("gh:" <> o <> "/" <> r <> (if T.null d then "" else "//" <> d))

-- ---------------------------------------------------------------------------
-- Atomic file helpers

writeTextAtomic :: FilePath -> Text -> IO ()
writeTextAtomic path content = do
  createDirectoryIfMissing True (takeDir path)
  pid <- getProcessID
  let tmp = path <> ".tmp." <> show pid
  eRes <- try @IOException $ do
    BS.writeFile tmp (TE.encodeUtf8 content)
    renameFile tmp path
  case eRes of
    Right () -> pure ()
    Left _   -> voidIO (removeFile tmp)
  where
    takeDir fp = case T.breakOnEnd "/" (T.pack fp) of
      ("", _) -> "."
      (d, _)  -> T.unpack (T.dropEnd 1 d)

voidIO :: IO a -> IO ()
voidIO act = do
  _ <- try @IOException act
  pure ()

readLinesFile :: FilePath -> IO [Text]
readLinesFile path = do
  eBytes <- try @IOException (BS.readFile path)
  pure $ case eBytes of
    Left _   -> []
    Right bs -> filter (not . T.null) (T.lines (TE.decodeUtf8Lenient bs))

readStampInt64 :: FilePath -> IO (Maybe Int64)
readStampInt64 path = do
  eBytes <- try @IOException (BS.readFile path)
  pure $ case eBytes of
    Left _   -> Nothing
    Right bs ->
      case reads (T.unpack (T.strip (TE.decodeUtf8Lenient bs))) of
        [(n, "")] -> Just n
        _         -> Nothing

-- ---------------------------------------------------------------------------
-- Fast zero-network package readers

-- | List installed package names directly from @\/var\/lib\/pacman\/local\/@
-- (~2-3 ms, zero subprocesses), falling back to @pacman -Qsq@ if unavailable
-- or when a custom @pacman@ binary is configured.
listInstalledPackagesFast :: MaurConfig -> IO [Text]
listInstalledPackagesFast cfg = do
  let localDbDir = "/var/lib/pacman/local"
  useFast <- if cfgPacmanBin cfg == "pacman"
    then doesDirectoryExist localDbDir
    else pure False
  if useFast
    then do
      eEntries <- try @IOException (listDirectory localDbDir)
      case eEntries of
        Right entries ->
          pure (sort (mapMaybe (parseLocalPacmanDirName . T.pack) entries))
        Left _ -> fallbackPacmanQsq cfg
    else fallbackPacmanQsq cfg

fallbackPacmanQsq :: MaurConfig -> IO [Text]
fallbackPacmanQsq cfg = do
  eRes <- try @IOException (readProcessWithExitCode (T.unpack (cfgPacmanBin cfg)) ["-Qsq"] "")
  pure $ case eRes of
    Right (ExitSuccess, out, _) -> sort (filter (not . T.null) (T.lines (T.pack out)))
    _                           -> []

-- | List packages tracked in @bindings.json@, @ledger.git@ (@refs/heads/pkg/*@),
-- @state/reviewed/@, and @cache/packages/@ (strictly local filesystem reads).
listTrackedPackagesFast :: MaurConfig -> IO [Text]
listTrackedPackagesFast cfg = do
  bindings <- either (const emptyBindingsStore) id <$> readBindings cfg
  let bindKeys = Map.keys (bsPackages bindings)
  ledgerPkgs <- listLedgerPkgRefs (ledgerGitDir cfg)
  revPkgs <- listSafeDir (cfgStateDir cfg </> "reviewed")
  cachePkgs <- filter (`notElem` ["tangled", "github"]) <$> listSafeDir (cfgCacheDir cfg </> "packages")
  pure (Set.toAscList (Set.fromList (bindKeys ++ ledgerPkgs ++ revPkgs ++ cachePkgs)))

listSafeDir :: FilePath -> IO [Text]
listSafeDir dir = do
  eEntries <- try @IOException (listDirectory dir)
  pure $ case eEntries of
    Right xs ->
      [ t
      | x <- xs
      , let t = T.pack x
      , not ("." `T.isPrefixOf` t)
      , not (".lock" `T.isSuffixOf` t)
      ]
    Left _ -> []

listLedgerPkgRefs :: FilePath -> IO [Text]
listLedgerPkgRefs gitDir = do
  loose <- listSafeDir (gitDir </> "refs" </> "heads" </> "pkg")
  packedLines <- readLinesFile (gitDir </> "packed-refs")
  let packed =
        [ pkg
        | ln <- packedLines
        , not ("#" `T.isPrefixOf` ln)
        , not ("^" `T.isPrefixOf` ln)
        , (_ : ref : _) <- [T.words ln]
        , Just pkg <- [T.stripPrefix "refs/heads/pkg/" ref]
        , not (T.null pkg)
        ]
  pure (loose ++ packed)

-- | Compute the newest modification timestamp across @\/var\/lib\/pacman\/sync\/*.db@.
syncDbNewestEpoch :: IO (Maybe Int64)
syncDbNewestEpoch = do
  let syncDir = "/var/lib/pacman/sync"
  eEntries <- try @IOException (listDirectory syncDir)
  case eEntries of
    Left _ -> pure Nothing
    Right entries -> do
      let dbs = [syncDir </> f | f <- entries, ".db" `isSuffixOf` f]
      mtimes <- mapM (\p -> do
        eSt <- try @IOException (getFileStatus p)
        pure (either (const Nothing) (Just . epochToInt64 . modificationTime) eSt)) dbs
      case catMaybes mtimes of
        [] -> pure Nothing
        ts -> pure (Just (maximum ts))

-- | Read cached official repo package list, refreshing locally via @pacman -Ssq@
-- only when @repos.txt@ is missing or @\/var\/lib\/pacman\/sync\/*.db@ changed.
readReposIndexFast :: MaurConfig -> IO [Text]
readReposIndexFast cfg = do
  let path = reposIndexFile cfg
  exists <- doesFileExist path
  if exists
    then do
      mCurStamp <- syncDbNewestEpoch
      mSaved    <- readStampInt64 (reposStampFile cfg)
      case (mCurStamp, mSaved) of
        (Just cur, Just saved) | cur == saved -> readLinesFile path
        (Nothing, _)                          -> readLinesFile path
        _ -> do
          -- Sync DB updated since last cache write; refresh locally (~180ms once)
          eRes <- refreshReposIndex cfg True
          case eRes of
            Right _ -> readLinesFile path
            Left _  -> readLinesFile path
    else do
      eRes <- refreshReposIndex cfg True
      case eRes of
        Right _ -> readLinesFile path
        Left _  -> pure []

readAurIndexFast :: MaurConfig -> IO [Text]
readAurIndexFast cfg = readLinesFile (aurIndexFile cfg)

readTangledIndexFast :: MaurConfig -> IO [Text]
readTangledIndexFast cfg = do
  cached <- readLinesFile (tangledIndexFile cfg)
  bindings <- either (const emptyBindingsStore) id <$> readBindings cfg
  let fromBindings =
        [ ref
        | b <- Map.elems (bsPackages bindings)
        , pbSourceKind b == "tangled"
        , Just h <- [pbOwnerHandle b]
        , Just s <- [pbSlug b]
        , Just ref <- [formatTangledIndexRef h s (pbPkgDir b)]
        ]
  pure (Set.toAscList (Set.fromList (cached ++ fromBindings)))

readGithubIndexFast :: MaurConfig -> IO [Text]
readGithubIndexFast cfg = do
  cached <- readLinesFile (githubIndexFile cfg)
  bindings <- either (const emptyBindingsStore) id <$> readBindings cfg
  let fromBindings =
        [ ref
        | b <- Map.elems (bsPackages bindings)
        , pbSourceKind b == "github"
        , Just o <- [pbOwnerHandle b]
        , Just r <- [pbSlug b]
        , Just ref <- [formatGithubIndexRef o r (pbPkgDir b)]
        ]
  pure (Set.toAscList (Set.fromList (cached ++ fromBindings)))

-- ---------------------------------------------------------------------------
-- Passive upserts & explicit refresh

upsertIndexFile :: FilePath -> [Text] -> IO ()
upsertIndexFile _ [] = pure ()
upsertIndexFile path newItems = do
  let cleaned = filter (not . T.null) (map T.strip newItems)
  if null cleaned
    then pure ()
    else do
      existing <- readLinesFile path
      let oldSet = Set.fromList existing
          newSet = Set.union oldSet (Set.fromList cleaned)
      if Set.size newSet == Set.size oldSet
        then pure ()
        else writeTextAtomic path (T.unlines (Set.toAscList newSet))

-- | Passively record discovered Tangled package refs into @tangled.txt@.
recordTangledRefs :: MaurConfig -> [Text] -> IO ()
recordTangledRefs cfg refs = voidIO (upsertIndexFile (tangledIndexFile cfg) refs)

-- | Passively record discovered GitHub package refs into @github.txt@.
recordGithubRefs :: MaurConfig -> [Text] -> IO ()
recordGithubRefs cfg refs = voidIO (upsertIndexFile (githubIndexFile cfg) refs)

data IndexRefreshOutcome
  = RefreshUpdated !Int       -- ^ Downloaded / rebuilt fresh index with N entries
  | RefreshNotModified !Int   -- ^ Conditional ETag returned 304 Not Modified (N entries)
  | RefreshFresh !Int         -- ^ Skipped within TTL / matching sync DB stamp (N entries)
  deriving (Eq, Show)

-- | Refresh official Arch repo package names locally from @pacman -Ssq@.
refreshReposIndex :: MaurConfig -> Bool -> IO (Either Text IndexRefreshOutcome)
refreshReposIndex cfg force = do
  let path = reposIndexFile cfg
  exists <- doesFileExist path
  mSyncTs <- syncDbNewestEpoch
  mSavedTs <- readStampInt64 (reposStampFile cfg)
  if not force && exists && isJustMatch mSyncTs mSavedTs
    then do
      cur <- readLinesFile path
      pure (Right (RefreshFresh (length cur)))
    else do
      eRes <- try @IOException (readProcessWithExitCode (T.unpack (cfgPacmanBin cfg)) ["-Ssq"] "")
      case eRes of
        Left err -> pure (Left ("failed executing pacman -Ssq: " <> T.pack (displayException err)))
        Right (ExitSuccess, out, _) -> do
          let pkgs = Set.toAscList (Set.fromList (filter (not . T.null) (map T.strip (T.lines (T.pack out)))))
          writeTextAtomic path (T.unlines pkgs)
          case mSyncTs of
            Just ts -> writeTextAtomic (reposStampFile cfg) (T.pack (show ts) <> "\n")
            Nothing -> do
              now <- nowEpochSecs
              writeTextAtomic (reposStampFile cfg) (T.pack (show now) <> "\n")
          pure (Right (RefreshUpdated (length pkgs)))
        Right (ExitFailure c, _, err) ->
          pure (Left ("pacman -Ssq exited " <> T.pack (show c) <> ": " <> T.strip (T.pack err)))
  where
    isJustMatch (Just a) (Just b) = a == b
    isJustMatch _ _               = False

-- | Refresh the AUR completion index from @<aur_url>/packages.gz@ using
-- HTTP @If-None-Match@ (@ETag@) and 'defaultAurIndexTtlSecs'.
refreshAurIndex :: MaurConfig -> Bool -> IO (Either Text IndexRefreshOutcome)
refreshAurIndex cfg force = do
  let path     = aurIndexFile cfg
      etagPath = aurEtagFile cfg
      tsPath   = aurStampFile cfg
      url      = cfgAurUrl cfg <> "/packages.gz"
  exists <- doesFileExist path
  now <- nowEpochSecs
  mLastTs <- readStampInt64 tsPath
  let isFresh = case mLastTs of
        Just ts -> exists && (now - ts) < defaultAurIndexTtlSecs
        Nothing -> False
  if not force && isFresh
    then do
      cur <- readLinesFile path
      pure (Right (RefreshFresh (length cur)))
    else do
      mEtag <- if exists
        then do
          ls <- readLinesFile etagPath
          pure $ case ls of
            (e : _) -> Just (T.strip e)
            []      -> Nothing
        else pure Nothing
      eTmp <- try @IOException (readProcessWithExitCode "mktemp" ["-d", "/tmp/maur-idx-XXXXXX"] "")
      case eTmp of
        Left err -> pure (Left ("mktemp failed: " <> T.pack (displayException err)))
        Right (ExitFailure _, _, err) -> pure (Left ("mktemp failed: " <> T.strip (T.pack err)))
        Right (ExitSuccess, tmpOut, _) -> do
          let tmpDir  = T.unpack (T.strip (T.pack tmpOut))
              hdrFile = tmpDir </> "headers.txt"
              gzFile  = tmpDir </> "packages.gz"
          bracket (pure tmpDir) (\d -> voidIO (removeDirectoryRecursive d)) $ \_ -> do
            let curlArgs =
                  [ "-sS", "-L", "--max-time", "25"
                  , "-D", hdrFile
                  , "-o", gzFile
                  , "-w", "%{http_code}"
                  ]
                  ++ maybe [] (\e -> ["-H", "If-None-Match: " <> T.unpack e]) mEtag
                  ++ [T.unpack url]
            eCurl <- try @IOException (readProcessWithExitCode "curl" curlArgs "")
            case eCurl of
              Left err -> pure (Left ("curl failed: " <> T.pack (displayException err)))
              Right (ExitFailure c, _, err) ->
                pure (Left ("AUR index download failed (curl exit " <> T.pack (show c) <> "): " <> T.strip (T.pack err)))
              Right (ExitSuccess, codeRaw, _) ->
                case T.strip (T.pack codeRaw) of
                  "304" -> do
                    writeTextAtomic tsPath (T.pack (show now) <> "\n")
                    cur <- readLinesFile path
                    pure (Right (RefreshNotModified (length cur)))
                  "200" -> do
                    eGz <- try @IOException (readProcessWithExitCode "gzip" ["-dc", gzFile] "")
                    case eGz of
                      Left err -> pure (Left ("gzip failed: " <> T.pack (displayException err)))
                      Right (ExitFailure c, _, err) ->
                        pure (Left ("gzip decompress failed (exit " <> T.pack (show c) <> "): " <> T.strip (T.pack err)))
                      Right (ExitSuccess, plain, _) -> do
                        let pkgs = parseAurPackagesText (T.pack plain)
                        writeTextAtomic path (T.unlines pkgs)
                        writeTextAtomic tsPath (T.pack (show now) <> "\n")
                        eHdrs <- try @IOException (BS.readFile hdrFile)
                        case eHdrs of
                          Right hbs -> case extractEtagHeader (TE.decodeUtf8Lenient hbs) of
                            Just et -> writeTextAtomic etagPath (et <> "\n")
                            Nothing -> pure ()
                          Left _ -> pure ()
                        pure (Right (RefreshUpdated (length pkgs)))
                  other ->
                    pure (Left ("AUR index download returned HTTP " <> other <> " for " <> url))

-- | Explicitly seed @tangled.txt@ with a bounded Bobbin sweep
-- (never run automatically during @<TAB>@).
refreshTangledIndex :: MaurConfig -> Int -> IO (Either Text (Int, Int))
refreshTangledIndex cfg maxPages = do
  let pages = max 1 maxPages
  eSr <- tangledSearch cfg "file:(^|/)(PKGBUILD|KBUILD\\.kl)$" [] pages
  case eSr of
    Left err -> pure (Left (renderTangledError err))
    Right sr -> do
      let refs = mapMaybe (\h -> formatTangledIndexRef (tshOwnerHandle h) (tshSlug h) (tshPkgDir h)) (tsrHits sr)
      upsertIndexFile (tangledIndexFile cfg) refs
      total <- length <$> readLinesFile (tangledIndexFile cfg)
      pure (Right (length refs, total))

-- ---------------------------------------------------------------------------
-- Index status report (`maur index status`)

data IndexSourceStats = IndexSourceStats
  { issExists  :: !Bool
  , issCount   :: !Int
  , issAgeSecs :: !(Maybe Int64)
  , issDetail  :: !(Maybe Text)
  }
  deriving (Eq, Show)

data IndexStatusReport = IndexStatusReport
  { isrDir       :: !FilePath
  , isrInstalled :: !Int
  , isrTracked   :: !Int
  , isrRepos     :: !IndexSourceStats
  , isrAur       :: !IndexSourceStats
  , isrTangled   :: !IndexSourceStats
  , isrGithub    :: !IndexSourceStats
  }
  deriving (Eq, Show)

getIndexStatus :: MaurConfig -> IO IndexStatusReport
getIndexStatus cfg = do
  now <- nowEpochSecs
  inst <- listInstalledPackagesFast cfg
  trk  <- listTrackedPackagesFast cfg
  rSt  <- statFile now (reposIndexFile cfg) Nothing
  aEtag <- readLinesFile (aurEtagFile cfg)
  aTs   <- readStampInt64 (aurStampFile cfg)
  aCnt  <- readLinesFile (aurIndexFile cfg)
  aEx   <- doesFileExist (aurIndexFile cfg)
  let aAge = fmap (max 0 . (now -)) aTs
      aDet = case aEtag of
        (e : _) -> Just ("etag=" <> e)
        []      -> Nothing
      aSt = IndexSourceStats aEx (length aCnt) aAge aDet
  tSt  <- statFile now (tangledIndexFile cfg) Nothing
  gSt  <- statFile now (githubIndexFile cfg) Nothing
  pure IndexStatusReport
    { isrDir       = indexDir cfg
    , isrInstalled = length inst
    , isrTracked   = length trk
    , isrRepos     = rSt
    , isrAur       = aSt
    , isrTangled   = tSt
    , isrGithub    = gSt
    }
  where
    statFile now fp mDet = do
      ex <- doesFileExist fp
      if not ex
        then pure (IndexSourceStats False 0 Nothing mDet)
        else do
          cnt <- length <$> readLinesFile fp
          eSt <- try @IOException (getFileStatus fp)
          let age = either (const Nothing) (\st -> Just (max 0 (now - epochToInt64 (modificationTime st)))) eSt
          pure (IndexSourceStats True cnt age mDet)

-- ---------------------------------------------------------------------------
-- Context-aware completion engine (`maur __complete`)

data CompleteFormat = CmpPlain | CmpFish | CmpZsh
  deriving (Eq, Show)

data CompleteItem = CompleteItem
  { ciValue :: !Text
  , ciDesc  :: !Text
  }
  deriving (Eq, Show)

data CompleteScope = CmpScopeDefault | CmpScopeAur | CmpScopeTangled | CmpScopeGithub
  deriving (Eq, Show)

data CompleteContext
  = CtxTopLevel
  | CtxFlags ![CompleteItem]
  | CtxWords ![CompleteItem]
  | CtxInstalled !(Set Text)              -- ^ Installed packages (excluding already-typed args)
  | CtxTracked !(Set Text)                -- ^ Tracked/ledger/reviewed/bound packages
  | CtxReviewTarget !CompleteScope !(Set Text) -- ^ Tracked first + available remote targets
  | CtxAvailable !Bool !CompleteScope !(Set Text) -- ^ includeOfficialRepos?, scope, exclude set
  | CtxTangledRefs !(Set Text)            -- ^ Bound Tangled + tangled.txt
  | CtxFeedbackRefs !(Set Text)           -- ^ Bound + tangled.txt + github.txt + aur/
  | CtxLocalPath                          -- ^ Delegate to shell filesystem completion
  deriving (Eq, Show)

formatCompleteItem :: CompleteFormat -> CompleteItem -> Text
formatCompleteItem CmpPlain it = ciValue it
formatCompleteItem CmpFish it
  | T.null (ciDesc it) = ciValue it
  | otherwise          = ciValue it <> "\t" <> ciDesc it
formatCompleteItem CmpZsh it =
  let esc = T.replace ":" "\\:" (ciValue it)
  in if T.null (ciDesc it)
       then esc
       else esc <> ":" <> ciDesc it

topLevelCommands :: [CompleteItem]
topLevelCommands =
  [ CompleteItem "upgrade"      "Full official pacman -Syu + AUR/Tangled/GitHub upgrade"
  , CompleteItem "build"        "Build AUR/Tangled/GitHub or local recipes in sandbox"
  , CompleteItem "install"      "Install official, AUR, Tangled, and/or GitHub packages"
  , CompleteItem "search"       "Search AUR, Tangled, and GitHub packages live"
  , CompleteItem "info"         "Show AUR, Tangled, or GitHub package metadata"
  , CompleteItem "get"          "Clone an AUR, Tangled, or GitHub package repo locally"
  , CompleteItem "auth"         "Manage Tangled ATProto sessions & git credentials"
  , CompleteItem "sources"      "List, verify, or prune local bindings.json provenance"
  , CompleteItem "index"        "Inspect or refresh local completion index"
  , CompleteItem "vote"         "Explicitly star a Tangled repository on your PDS"
  , CompleteItem "unvote"       "Remove star records for a Tangled repository"
  , CompleteItem "feedback"     "Inspect, post to, or set up canonical feedback threads"
  , CompleteItem "init"         "Initialize dual KBUILD.kl + PKGBUILD package repo"
  , CompleteItem "pull"         "Fast-forward pull with hygiene checks or clone push-ready"
  , CompleteItem "push"         "Verify recipe/parity/aurweb gates and sync-push across forges"
  , CompleteItem "bump"         "Discover or bump upstream version via .nvchecker.toml"
  , CompleteItem "export"       "Compile KBUILD.kl into PKGBUILD + .SRCINFO"
  , CompleteItem "inspect"      "Statically inspect local, AUR, Tangled, or GitHub recipe"
  , CompleteItem "review"       "Review/diff packages, inspect ledger history, or reset watermarks"
  , CompleteItem "plan"         "Print static executable kline continuation plan.kl"
  , CompleteItem "shell"        "Open interactive kline sandbox shell for a plan.kl entry"
  , CompleteItem "fetch"        "Clone/update AUR, Tangled, or GitHub repo in fetch sandbox"
  , CompleteItem "checkupdates" "Check installed foreign packages for updates"
  , CompleteItem "clean"        "Remove build artifacts (--all for cached repos)"
  , CompleteItem "pack"         "Generate .PKGINFO and pack root-owned .pkg.tar.zst"
  , CompleteItem "config"       "Show active resolved configuration"
  , CompleteItem "completions"  "Emit bash, zsh, or fish shell completion script"
  , CompleteItem "version"      "Print maur version"
  , CompleteItem "help"         "Show usage help"
  ]

topLevelFlags :: [CompleteItem]
topLevelFlags =
  [ CompleteItem "-Syu"              "Full official + AUR/Tangled/GitHub upgrade"
  , CompleteItem "-Syyu"             "Force refresh sync DBs + AUR index and upgrade"
  , CompleteItem "-Sua"              "Upgrade AUR/Tangled/GitHub packages only"
  , CompleteItem "-S"                "Install official, AUR, Tangled, or GitHub packages"
  , CompleteItem "-Ss"               "Search official repos + AUR + Tangled + GitHub"
  , CompleteItem "-Si"               "Show official, AUR, Tangled, or GitHub package info"
  , CompleteItem "-G"                "Clone an AUR, Tangled, or GitHub package repo"
  , CompleteItem "-Q"                "Query installed packages (pacman pass-through)"
  , CompleteItem "-Qi"               "Show detailed info for installed packages"
  , CompleteItem "-Ql"               "List files owned by installed packages"
  , CompleteItem "-Qm"               "List installed foreign (AUR/Tangled/local) packages"
  , CompleteItem "-Qs"               "Search installed packages"
  , CompleteItem "-Qo"               "Query which package owns a file"
  , CompleteItem "-R"                "Remove installed packages (reconciles bindings.json)"
  , CompleteItem "-Rs"               "Remove installed packages and unused dependencies"
  , CompleteItem "-Rns"              "Remove installed packages, deps, and config backups"
  , CompleteItem "-U"                "Install local package archive via pacman -U"
  , CompleteItem "-v"                "Print maur version"
  , CompleteItem "--version"         "Print maur version"
  , CompleteItem "-h"                "Show usage help"
  , CompleteItem "--help"            "Show usage help"
  , CompleteItem "--aur-only"        "Limit upgrade to AUR/Tangled/GitHub"
  , CompleteItem "--repo-only"       "Limit upgrade to official repositories"
  , CompleteItem "--aur"             "Scope operation to AUR"
  , CompleteItem "--tangled"         "Scope operation to Tangled"
  , CompleteItem "--github"          "Scope operation to GitHub"
  , CompleteItem "--devel"           "Check floating git+ VCS packages"
  , CompleteItem "--dry-run"         "Preview plan without executing"
  , CompleteItem "--noconfirm"       "Disable interactive prompts"
  , CompleteItem "--clean"           "Wipe prior build artifacts before prepare/build"
  , CompleteItem "--rebuild"         "Rebuild even when already up-to-date"
  , CompleteItem "--step"            "Step through compiled plan.kl interactively"
  , CompleteItem "--color=auto"      "Auto-detect color output"
  , CompleteItem "--color=always"    "Always emit color output"
  , CompleteItem "--color=never"     "Disable color output"
  ]

commonActionFlags :: [CompleteItem]
commonActionFlags =
  [ CompleteItem "--aur"             "Scope to AUR"
  , CompleteItem "--tangled"         "Scope to Tangled"
  , CompleteItem "--github"          "Scope to GitHub"
  , CompleteItem "--install"         "Install built packages via pacman -U"
  , CompleteItem "--allow-net-build" "Keep network enabled during build stage"
  , CompleteItem "--no-check"        "Skip check() / entry check"
  , CompleteItem "--skip-review"     "Skip interactive review prompt"
  , CompleteItem "--force-review"    "Force review prompt even when clean"
  , CompleteItem "--noconfirm"       "Disable interactive prompts"
  , CompleteItem "--devel"           "Check floating git+ VCS packages"
  , CompleteItem "--dry-run"         "Preview plan without mutating"
  , CompleteItem "--import-pgp-keys" "Receive validpgpkeys into isolated .gnupg"
  , CompleteItem "--clean"           "Wipe prior build artifacts"
  , CompleteItem "--rebuild"         "Rebuild even when up-to-date"
  , CompleteItem "--step"            "Execute compiled plan.kl interactively"
  , CompleteItem "--account="        "Acting ATProto handle or DID"
  , CompleteItem "--dir="            "Monorepo package subdirectory"
  , CompleteItem "--branch="         "Git branch override"
  , CompleteItem "--rev="            "Git commit or ref override"
  , CompleteItem "--color=auto"      "Auto color output"
  , CompleteItem "--color=always"    "Always color output"
  , CompleteItem "--color=never"     "Never color output"
  , CompleteItem "--sandbox-rx="     "Grant extra read+exec Landlock path"
  , CompleteItem "--sandbox-ro="     "Grant extra read-only Landlock path"
  ]

flagsForSubcmd :: Text -> [Text] -> [CompleteItem]
flagsForSubcmd cmd subArgs = case cmd of
  "upgrade" ->
    [ CompleteItem "--aur-only"        "Limit upgrade to AUR/Tangled/GitHub"
    , CompleteItem "--repo-only"       "Limit upgrade to official repos"
    ] ++ commonActionFlags
  "search" ->
    [ CompleteItem "--aur"          "Search AUR only"
    , CompleteItem "--tangled"      "Search Tangled only"
    , CompleteItem "--github"       "Search GitHub only"
    , CompleteItem "--color=auto"   "Auto color output"
    , CompleteItem "--color=always" "Always color output"
    , CompleteItem "--color=never"  "Never color output"
    ]
  "-Ss" -> flagsForSubcmd "search" subArgs
  "info" -> flagsForSubcmd "search" subArgs
  "-Si"  -> flagsForSubcmd "search" subArgs
  "index" ->
    if "refresh" `elem` subArgs
      then
        [ CompleteItem "--aur"        "Refresh AUR packages.gz index (ETag conditional)"
        , CompleteItem "--tangled"    "Seed Tangled refs via bounded Bobbin sweep"
        , CompleteItem "--repos"      "Refresh official repo index from pacman -Ssq"
        , CompleteItem "--force"      "Bypass local TTL / sync DB stamp"
        , CompleteItem "--max-pages=" "Page cap for Tangled sweep (default 5)"
        ]
      else []
  "init" ->
    [ CompleteItem "--here"          "Initialize in current directory"
    , CompleteItem "--aur"           "Wire AUR SSH remote"
    , CompleteItem "--github"        "Create/wire GitHub remote"
    , CompleteItem "--no-tangled"    "Skip Tangled repo creation"
    , CompleteItem "--kbuild-only"   "Scaffold KBUILD.kl only"
    , CompleteItem "--pkgbuild-only" "Scaffold PKGBUILD + .SRCINFO only"
    , CompleteItem "--local-only"    "Skip remote repository creation"
    , CompleteItem "--no-feedback"   "Skip canonical feedback thread setup"
    , CompleteItem "--private"       "Create private repository"
    , CompleteItem "--knot="         "Target Tangled knot host"
    , CompleteItem "--description="  "Repository description"
    , CompleteItem "--account="      "Acting ATProto handle or DID"
    ]
  "push" ->
    [ CompleteItem "--to="           "Target specific remote(s)/forge(s)"
    , CompleteItem "--only="         "Push only to the named remote/forge"
    , CompleteItem "--tags"          "Also push release tags (skipped on AUR)"
    , CompleteItem "--status"        "Show multi-forge sync & AUR gate status"
    , CompleteItem "--dry-run"       "Run all gates and preview push plan"
    , CompleteItem "--create"        "Create Tangled origin repo if absent"
    , CompleteItem "--dir="          "Monorepo package subdirectory"
    , CompleteItem "--regen-srcinfo" "Regenerate .SRCINFO and stop before pushing"
    , CompleteItem "--no-check"      "Bypass pre-push hygiene gates"
    , CompleteItem "--private"       "Create private repo (with --create)"
    , CompleteItem "--knot="         "Target Tangled knot host"
    ]
  "bump" ->
    [ CompleteItem "--check"   "Check upstream version without writing"
    , CompleteItem "--dry-run" "Preview planned rewrites without downloading"
    , CompleteItem "--force"   "Allow same version, downgrade, or prerelease"
    , CompleteItem "--dir="    "Monorepo package subdirectory"
    ]
  "export" ->
    [ CompleteItem "--check"  "Verify PKGBUILD and .SRCINFO match KBUILD.kl"
    , CompleteItem "--stdout" "Print generated PKGBUILD to stdout"
    , CompleteItem "--dir="   "Monorepo package subdirectory"
    ]
  "review" ->
    [ CompleteItem "--list"         "List reviewed commit watermarks"
    , CompleteItem "--history"      "Inspect approved ledger.git history"
    , CompleteItem "--patch"        "Include stored diff.patch in --history"
    , CompleteItem "--plan"         "Include stored plan.kl in --history"
    , CompleteItem "--builds"       "Show build receipts from builds/<pkg>"
    , CompleteItem "--window"       "Show collapsed net diff over last N approvals"
    , CompleteItem "--from-anchor"  "Show net diff since anchor/<pkg>"
    , CompleteItem "--anchor"       "Move anchor/<pkg> to latest approval"
    , CompleteItem "--since="       "Review diff since explicit git revision"
    , CompleteItem "--reset"        "Clear mutable reviewed commit watermark"
    , CompleteItem "--all"          "Reset all watermarks (with --reset)"
    , CompleteItem "--force-review" "Force prompt even when clean"
    ]
  "shell" ->
    [ CompleteItem "--from-ledger" "Load approved plan.kl from ledger.git"
    , CompleteItem "--from-build"  "Load executed plan.kl from builds/<pkg>"
    ] ++ commonActionFlags
  "clean" ->
    [ CompleteItem "--all"     "Remove cached git repositories too"
    , CompleteItem "--dry-run" "List paths without deleting"
    ]
  "checkupdates" ->
    [ CompleteItem "--devel"   "Also check floating git+ VCS packages"
    , CompleteItem "--aur"     "Check AUR packages only"
    , CompleteItem "--tangled" "Check bound Tangled packages only"
    , CompleteItem "--github"  "Check bound GitHub packages only"
    ]
  "vote" ->
    [ CompleteItem "--dedup"    "Remove duplicate star records on your PDS"
    , CompleteItem "--account=" "Acting ATProto handle or DID"
    ]
  "feedback" ->
    [ CompleteItem "-m"         "Comment body text"
    , CompleteItem "--editor"   "Compose comment in $VISUAL/$EDITOR"
    , CompleteItem "--reply="   "Reply to an existing comment rkey"
    , CompleteItem "--resume"   "Resume interrupted write from journal"
    , CompleteItem "--title="   "Canonical feedback ticket title (setup)"
    , CompleteItem "--ticket="  "Adopt existing ticket URI/rkey (setup)"
    , CompleteItem "--account=" "Acting ATProto handle or DID"
    ]
  _ -> commonActionFlags

isLocalPathPrefix :: Text -> Bool
isLocalPathPrefix cur =
  cur == "."
    || cur == ".."
    || "./" `T.isPrefixOf` cur
    || "../" `T.isPrefixOf` cur
    || "/" `T.isPrefixOf` cur
    || "~" `T.isPrefixOf` cur

detectScope :: [Text] -> CompleteScope
detectScope ws
  | "--aur"     `elem` ws = CmpScopeAur
  | "--tangled" `elem` ws = CmpScopeTangled
  | "--github"  `elem` ws = CmpScopeGithub
  | otherwise             = CmpScopeDefault

-- | Classify the completion context purely from @(prevWords, curWord)@.
classifyCompleteContext :: [Text] -> Text -> CompleteContext
classifyCompleteContext prevWords cur =
  case reverse prevWords of
    [] ->
      if "-" `T.isPrefixOf` cur
        then CtxFlags topLevelFlags
        else CtxTopLevel
    (prev : _) ->
      case prev of
        "--color" ->
          CtxWords [CompleteItem "auto" "Auto-detect TTY", CompleteItem "always" "Always colorize", CompleteItem "never" "Disable color"]
        f | f `elem` ["--dir", "--sandbox-rx", "--sandbox-ro"] ->
          CtxLocalPath
        f | f `elem` ["--to", "--only", "--remote"] ->
          CtxWords [CompleteItem "tangled" "Tangled forge", CompleteItem "github" "GitHub mirror", CompleteItem "aur" "Arch User Repository", CompleteItem "origin" "origin remote"]
        _ -> classifyByCmd prevWords cur

classifyByCmd :: [Text] -> Text -> CompleteContext
classifyByCmd prevWords cur =
  let (cmd, afterCmd) = findPrimaryCmd prevWords
      scope           = detectScope prevWords
      posArgs         = extractPositional afterCmd
      usedSet         = Set.fromList posArgs
  in if "-" `T.isPrefixOf` cur
       then CtxFlags (flagsForSubcmd cmd afterCmd)
       else if isLocalPathPrefix cur
         then CtxLocalPath
         else case cmd of
           "auth"
             | null posArgs ->
                 CtxWords
                   [ CompleteItem "login"     "Authenticate ATProto Tangled account"
                   , CompleteItem "status"    "Show Tangled session status"
                   , CompleteItem "switch"    "Switch default Tangled account"
                   , CompleteItem "logout"    "Remove stored Tangled session"
                   , CompleteItem "setup-git" "Wire git credential helper in current repo"
                   ]
             | otherwise -> CtxWords []
           "sources"
             | null posArgs ->
                 CtxWords
                   [ CompleteItem "list"   "List local bindings.json provenance"
                   , CompleteItem "verify" "Verify bound repos against upstream"
                   , CompleteItem "prune"  "Remove externally uninstalled bindings"
                   ]
             | otherwise -> CtxWords []
           "index"
             | null posArgs ->
                 CtxWords
                   [ CompleteItem "status"  "Show local completion index counts and ages"
                   , CompleteItem "refresh" "Refresh local completion index (repos, AUR, optional --tangled)"
                   ]
             | otherwise -> CtxFlags (flagsForSubcmd "index" afterCmd)
           "completions"
             | null posArgs ->
                 CtxWords
                   [ CompleteItem "bash" "Bash completion script"
                   , CompleteItem "zsh"  "Zsh completion script"
                   , CompleteItem "fish" "Fish completion script"
                   ]
             | otherwise -> CtxWords []
           "feedback" -> case posArgs of
             [] ->
               CtxWords
                 [ CompleteItem "list"  "List comments on canonical feedback thread"
                 , CompleteItem "post"  "Post a comment to canonical feedback thread"
                 , CompleteItem "setup" "Create or adopt canonical feedback thread in current repo"
                 ]
             [sub] | sub `elem` ["list", "post"] ->
               CtxFeedbackRefs Set.empty
             _ -> CtxWords []
           "pack" -> CtxLocalPath
           "inspect" -> CtxAvailable False scope usedSet
           "vote"    -> CtxTangledRefs usedSet
           "unvote"  -> CtxTangledRefs usedSet
           "review"
             | "--reset" `elem` afterCmd ->
                 CtxTracked usedSet
             | any (`elem` afterCmd) ["--history", "--window", "--from-anchor", "--anchor"] ->
                 CtxTracked usedSet
             | otherwise ->
                 CtxReviewTarget scope usedSet
           "shell"
             | "--from-ledger" `elem` afterCmd || "--from-build" `elem` afterCmd ->
                 if null posArgs
                   then CtxTracked Set.empty
                   else CtxWords [CompleteItem "prepare" "Prepare stage", CompleteItem "build" "Build stage", CompleteItem "check" "Check stage", CompleteItem "package" "Package stage"]
             | null posArgs -> CtxAvailable False scope Set.empty
             | otherwise ->
                 CtxWords [CompleteItem "prepare" "Prepare stage", CompleteItem "build" "Build stage", CompleteItem "check" "Check stage", CompleteItem "package" "Package stage"]
           "-S"      -> CtxAvailable True scope usedSet
           "install" -> CtxAvailable True scope usedSet
           "-Si"     -> CtxAvailable True scope usedSet
           "-Ss"     -> CtxAvailable True scope usedSet
           "search"  -> CtxAvailable False scope usedSet
           "info"    -> CtxAvailable False scope usedSet
           "build"   -> CtxAvailable False scope usedSet
           "get"     -> if null posArgs then CtxAvailable False scope Set.empty else CtxLocalPath
           "-G"      -> if null posArgs then CtxAvailable False scope Set.empty else CtxLocalPath
           "pull"    -> if null posArgs then CtxAvailable False scope Set.empty else CtxLocalPath
           "plan"    -> CtxAvailable False scope Set.empty
           "fetch"   -> CtxAvailable False scope Set.empty
           c | "-R" `T.isPrefixOf` c -> CtxInstalled usedSet
           c | "-D" `T.isPrefixOf` c -> CtxInstalled usedSet
           c | "-Q" `T.isPrefixOf` c ->
               if "o" `T.isInfixOf` T.drop 2 c || "p" `T.isInfixOf` T.drop 2 c
                 then CtxLocalPath
                 else CtxInstalled usedSet
           c | "-U" `T.isPrefixOf` c -> CtxLocalPath
           _ -> CtxWords []

findPrimaryCmd :: [Text] -> (Text, [Text])
findPrimaryCmd [] = ("", [])
findPrimaryCmd (w : ws)
  | w `elem` ["-S", "-Ss", "-Si", "-Syu", "-Syyu", "-Sua", "-G"] = (w, ws)
  | any (`T.isPrefixOf` w) ["-R", "-Q", "-U", "-D", "-F"]        = (w, ws)
  | "-" `T.isPrefixOf` w                                         = findPrimaryCmd ws
  | otherwise                                                    = (w, ws)

extractPositional :: [Text] -> [Text]
extractPositional = go
  where
    go [] = []
    go (w : ws)
      | w `elem` ["--color", "--account", "--user", "--dir", "--branch", "--rev", "--ref", "--since", "--to", "--only", "--remote", "--knot", "--description", "--window", "-m", "--message", "--reply", "--title", "--ticket", "--max-pages"] =
          case ws of
            (_ : rest) -> go rest
            []         -> []
      | "-" `T.isPrefixOf` w = go ws
      | otherwise            = w : go ws

-- | Execute @maur __complete@ strictly locally (zero network).
runComplete :: MaurConfig -> [Text] -> IO [CompleteItem]
runComplete cfg allWords = do
  let (prevWords, cur) = case reverse allWords of
        []       -> ([], "")
        (c : ps) -> (reverse ps, c)
      ctx = classifyCompleteContext prevWords cur
      prefixFilter items = filter (\it -> cur `T.isPrefixOf` ciValue it) items
  case ctx of
    CtxLocalPath -> pure []
    CtxTopLevel ->
      pure (prefixFilter topLevelCommands)
    CtxFlags fs ->
      pure (prefixFilter fs)
    CtxWords ws ->
      pure (prefixFilter ws)
    CtxInstalled excl -> do
      pkgs <- listInstalledPackagesFast cfg
      pure $ take maxInstalledCompletions
        [ CompleteItem p "installed"
        | p <- pkgs
        , cur `T.isPrefixOf` p
        , not (Set.member p excl)
        ]
    CtxTracked excl -> do
      tracked <- listTrackedPackagesFast cfg
      let baseItems =
            [ CompleteItem p "tracked"
            | p <- tracked
            , cur `T.isPrefixOf` p
            , not (Set.member p excl)
            ]
      if "--reset" `elem` prevWords
        then
          let allOpt = [CompleteItem "--all" "Reset all watermarks" | "--all" `T.isPrefixOf` cur || T.null cur]
          in pure (baseItems ++ allOpt)
        else pure baseItems
    CtxReviewTarget scope excl -> do
      tracked <- listTrackedPackagesFast cfg
      let trkItems =
            [ CompleteItem p "tracked"
            | p <- tracked
            , cur `T.isPrefixOf` p
            , not (Set.member p excl)
            ]
      extra <- if T.null cur
        then pure []
        else completeAvailable cfg False scope excl cur
      pure (take maxAvailableCompletions (dedupItems (trkItems ++ extra)))
    CtxTangledRefs excl -> do
      tRefs <- readTangledIndexFast cfg
      bindings <- either (const emptyBindingsStore) id <$> readBindings cfg
      let boundNames =
            [ CompleteItem nm "bound-tangled"
            | (nm, b) <- Map.toAscList (bsPackages bindings)
            , pbSourceKind b == "tangled"
            , cur `T.isPrefixOf` nm
            , not (Set.member nm excl)
            ]
          tItems = matchTangledRefs True cur excl tRefs
      pure (take maxAvailableCompletions (dedupItems (boundNames ++ tItems)))
    CtxFeedbackRefs excl -> do
      tRefs <- readTangledIndexFast cfg
      gRefs <- readGithubIndexFast cfg
      bindings <- either (const emptyBindingsStore) id <$> readBindings cfg
      let boundNames =
            [ CompleteItem nm ("bound-" <> pbSourceKind b)
            | (nm, b) <- Map.toAscList (bsPackages bindings)
            , cur `T.isPrefixOf` nm
            , not (Set.member nm excl)
            ]
          tItems = [CompleteItem r "tangled" | r <- tRefs, cur `T.isPrefixOf` r, not (Set.member r excl)]
          gItems = matchGithubPrefix cur excl gRefs
      aurItems <- if "aur/" `T.isPrefixOf` cur
        then matchAurPrefixed cur excl <$> readAurIndexFast cfg
        else pure []
      pure (take maxAvailableCompletions (dedupItems (boundNames ++ tItems ++ gItems ++ aurItems)))
    CtxAvailable incRepos scope excl ->
      completeAvailable cfg incRepos scope excl cur

completeAvailable :: MaurConfig -> Bool -> CompleteScope -> Set Text -> Text -> IO [CompleteItem]
completeAvailable cfg incRepos scope excl cur
  -- Explicit `aur/<prefix>` narrowing
  | "aur/" `T.isPrefixOf` cur = do
      aurs <- readAurIndexFast cfg
      let cap = if cur == "aur/" then maxEmptyAvailableCompletions else maxAvailableCompletions
      pure (take cap (matchAurPrefixed cur excl aurs))
  -- Explicit `gh:<prefix>` or `github/<prefix>` narrowing
  | "gh:" `T.isPrefixOf` cur || "github/" `T.isPrefixOf` cur = do
      ghs <- readGithubIndexFast cfg
      pure (take maxAvailableCompletions (matchGithubPrefix cur excl ghs))
  -- Slash-containing ref (`owner/slug`) narrows to Tangled (+ GitHub owner/repo)
  | T.any (== '/') cur = do
      tRefs <- readTangledIndexFast cfg
      pure $ take maxAvailableCompletions
        [ CompleteItem r "tangled"
        | r <- tRefs
        , cur `T.isPrefixOf` r
        , not (Set.member r excl)
        ]
  | otherwise = do
      let srcs = cfgSources cfg
          wantRepos   = incRepos && scope == CmpScopeDefault
          wantAur     = scope == CmpScopeAur || (scope == CmpScopeDefault && "aur" `elem` srcs)
          wantTangled = scope == CmpScopeTangled || (scope == CmpScopeDefault && "tangled" `elem` srcs)
          wantGithub  = scope == CmpScopeGithub || (scope == CmpScopeDefault && "github" `elem` srcs)
      bindings <- either (const emptyBindingsStore) id <$> readBindings cfg
      let boundItems =
            [ CompleteItem nm ("bound-" <> pbSourceKind b)
            | (nm, b) <- Map.toAscList (bsPackages bindings)
            , scopeAllowsKind scope (pbSourceKind b)
            , cur `T.isPrefixOf` nm
            , not (Set.member nm excl)
            ]
      tItems <- if wantTangled
        then matchTangledRefs (scope == CmpScopeTangled) cur excl <$> readTangledIndexFast cfg
        else pure []
      gItems <- if wantGithub
        then matchGithubPrefixScoped (scope == CmpScopeGithub) cur excl <$> readGithubIndexFast cfg
        else pure []
      -- When prefix is empty, avoid flooding 110k repo+AUR names unless scoped explicitly
      if T.null cur
        then do
          let primary = dedupItems (boundItems ++ tItems ++ gItems)
          if not (null primary) && scope /= CmpScopeAur
            then pure (take maxEmptyAvailableCompletions primary)
            else do
              rItems <- if wantRepos
                then map (`CompleteItem` "repo") . take maxEmptyAvailableCompletions . filter (`Set.notMember` excl) <$> readReposIndexFast cfg
                else pure []
              aItems <- if wantAur && length rItems < maxEmptyAvailableCompletions
                then map (`CompleteItem` "aur") . take (maxEmptyAvailableCompletions - length rItems) . filter (`Set.notMember` excl) <$> readAurIndexFast cfg
                else pure []
              pure (take maxEmptyAvailableCompletions (dedupItems (primary ++ rItems ++ aItems)))
        else do
          rItems <- if wantRepos
            then do
              rs <- readReposIndexFast cfg
              pure [CompleteItem r "repo" | r <- rs, cur `T.isPrefixOf` r, not (Set.member r excl)]
            else pure []
          aItems <- if wantAur
            then do
              as <- readAurIndexFast cfg
              pure [CompleteItem a "aur" | a <- as, cur `T.isPrefixOf` a, not (Set.member a excl)]
            else pure []
          pure (take maxAvailableCompletions (dedupItems (boundItems ++ tItems ++ gItems ++ rItems ++ aItems)))

scopeAllowsKind :: CompleteScope -> Text -> Bool
scopeAllowsKind CmpScopeDefault _        = True
scopeAllowsKind CmpScopeAur "aur"        = True
scopeAllowsKind CmpScopeTangled "tangled"= True
scopeAllowsKind CmpScopeGithub "github"  = True
scopeAllowsKind _ _                      = False

matchAurPrefixed :: Text -> Set Text -> [Text] -> [CompleteItem]
matchAurPrefixed cur excl aurs =
  let sub = T.drop 4 cur
  in [ CompleteItem ("aur/" <> a) "aur"
     | a <- aurs
     , sub `T.isPrefixOf` a
     , not (Set.member ("aur/" <> a) excl)
     ]

matchGithubPrefix :: Text -> Set Text -> [Text] -> [CompleteItem]
matchGithubPrefix = matchGithubPrefixScoped False

matchGithubPrefixScoped :: Bool -> Text -> Set Text -> [Text] -> [CompleteItem]
matchGithubPrefixScoped matchSlug cur excl gRefs =
  case T.stripPrefix "github/" cur of
    Just sub ->
      [ CompleteItem ("github/" <> bare) "github"
      | r <- gRefs
      , let bare = fromMaybe r (T.stripPrefix "gh:" r)
      , sub `T.isPrefixOf` bare
      , not (Set.member ("github/" <> bare) excl)
      ]
    Nothing ->
      let direct =
            [ CompleteItem r "github"
            | r <- gRefs
            , cur `T.isPrefixOf` r
            , not (Set.member r excl)
            ]
          bySlug =
            if matchSlug && not (T.null cur) && not (T.any (== '/') cur) && not ("gh:" `T.isPrefixOf` cur)
              then
                [ CompleteItem r "github"
                | r <- gRefs
                , refSlugMatches cur (fromMaybe r (T.stripPrefix "gh:" r))
                , not (Set.member r excl)
                ]
              else []
      in dedupItems (direct ++ bySlug)

matchTangledRefs :: Bool -> Text -> Set Text -> [Text] -> [CompleteItem]
matchTangledRefs matchSlug cur excl tRefs =
  let direct =
        [ CompleteItem r "tangled"
        | r <- tRefs
        , cur `T.isPrefixOf` r
        , not (Set.member r excl)
        ]
      bySlug =
        if matchSlug && not (T.null cur) && not (T.any (== '/') cur)
          then
            [ CompleteItem r "tangled"
            | r <- tRefs
            , refSlugMatches cur r
            , not (Set.member r excl)
            ]
          else []
  in dedupItems (direct ++ bySlug)

-- | Check whether @cur@ is a prefix of the repository slug or monorepo
-- @pkg_dir@ leaf inside an @owner/slug[//pkg_dir]@ ref.
refSlugMatches :: Text -> Text -> Bool
refSlugMatches cur ref =
  let (base, mDir) = case T.breakOn "//" ref of
        (b, d) | not (T.null d) -> (b, Just (T.drop 2 d))
        _                       -> (ref, Nothing)
      slug = case T.breakOn "/" base of
        (_, s) | not (T.null s) -> T.drop 1 s
        _                       -> ""
      dirLeaf = case mDir of
        Just d  -> snd (T.breakOnEnd "/" d)
        Nothing -> ""
  in (not (T.null slug) && cur `T.isPrefixOf` slug)
       || (not (T.null dirLeaf) && cur `T.isPrefixOf` dirLeaf)

dedupItems :: [CompleteItem] -> [CompleteItem]
dedupItems = go Set.empty []
  where
    go _ acc [] = reverse acc
    go seen acc (it : rest)
      | Set.member (ciValue it) seen = go seen acc rest
      | otherwise                    = go (Set.insert (ciValue it) seen) (it : acc) rest
