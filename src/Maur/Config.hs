-- | Configuration, XDG paths, declarative @config.kl@ loader (powered by
-- @kline@'s static @meta { ... }@ parser), and per-package sandbox policies.
module Maur.Config
  ( maurVersion
  , ColorMode (..)
  , parseColorMode
  , renderColorMode
  , ReviewArtifactMode (..)
  , parseReviewArtifactMode
  , renderReviewArtifactMode
  , SharedCache (..)
  , SandboxPolicy (..)
  , defaultSandboxPolicy
  , MaurConfig (..)
  , mkMaurConfig
  , defaultMaurConfig
  , loadConfigFile
  , applyConfigMeta
  , effectiveSandboxFor
  , withAutoOptPaths
  , expandHomePrefix
  , splitCmdWords
  , pkgCacheDir
  , pkgReviewFile
  , pkgCapsFile
  , listPkgCaps
  , ledgerGitDir
  , pkgVcsFile
  , bindingsJsonFile
  , bindingsLockFile
  ) where

import Control.Exception (IOException, try)
import Data.Char (isSpace)
import Data.List (isPrefixOf, nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Version (showVersion)
import Data.Word (Word64)
import Paths_maur qualified as Paths
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, findExecutable, getHomeDirectory, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath (dropExtension, takeExtension, (</>))

import Kline.Backend.Posix (matchGlob)
import Kline.Frontend.AST (Script (..), Stmt (..))
import Kline.Frontend.Meta (Meta, metaBool, metaInt, metaText, metaTextList)
import Kline.Frontend.Parser (parseScript)
import Kline.Frontend.Span (Diag (..), Located (..), formatDiag)

-- | Package version compiled from @maur.cabal@ (@Paths_maur@).
maurVersion :: Text
maurVersion = T.pack (showVersion Paths.version)

-- | Output coloring policy for @pacman@ and @maur@ diff views.
data ColorMode = ColorAuto | ColorAlways | ColorNever
  deriving (Eq, Show)

parseColorMode :: Text -> Maybe ColorMode
parseColorMode raw = case T.toLower (T.strip raw) of
  "auto"   -> Just ColorAuto
  "always" -> Just ColorAlways
  "never"  -> Just ColorNever
  _        -> Nothing

renderColorMode :: ColorMode -> Text
renderColorMode ColorAuto   = "auto"
renderColorMode ColorAlways = "always"
renderColorMode ColorNever  = "never"

-- | Policy for the post-@pack@ pre-install artifact review gate.
data ReviewArtifactMode
  = ArtifactOnDrift -- ^ Prompt only when capabilities widened mid-build or SUID/.INSTALL/risky files appeared (default)
  | ArtifactAlways  -- ^ Always inspect built archive summary before @pacman -U@
  | ArtifactNever   -- ^ Never prompt after @pack@ (still records @builds/\<pkg\>@ receipt)
  deriving (Eq, Show)

parseReviewArtifactMode :: Text -> Maybe ReviewArtifactMode
parseReviewArtifactMode raw = case T.toLower (T.strip raw) of
  "on-drift" -> Just ArtifactOnDrift
  "always"   -> Just ArtifactAlways
  "never"    -> Just ArtifactNever
  _          -> Nothing

renderReviewArtifactMode :: ReviewArtifactMode -> Text
renderReviewArtifactMode ArtifactOnDrift = "on-drift"
renderReviewArtifactMode ArtifactAlways  = "always"
renderReviewArtifactMode ArtifactNever   = "never"

-- | Opt-in host build cache bind-mounted into the isolated sandbox @$HOME@.
data SharedCache = SharedCache
  { scName          :: !Text     -- ^ Short mount name (e.g. @"ccache"@, @"gomodcache"@, @"cargo"@, @"rustup"@)
  , scEnvVar        :: !Text     -- ^ Environment variable exported inside sandbox
  , scHostPath      :: !FilePath -- ^ Host cache directory
  , scReadOnlyBuild :: !Bool     -- ^ Mount read-only during offline @build@ (always rw in @prepare@)
  , scExec          :: !Bool     -- ^ Grant Landlock execute permission (e.g. @rustup_home@ toolchains)
  }
  deriving (Eq, Show)

-- | Per-stage Linux isolation policy lowered into @kline@ 'Prefix' combinators.
data SandboxPolicy = SandboxPolicy
  { spOfflineBuild       :: !Bool          -- ^ Isolate network during build/package (default True)
  , spAllowNetBuildGlobs :: ![Text]        -- ^ Per-pkgbase globs permitted network during build (e.g. ["yay"])
  , spEnableLandlock     :: !Bool          -- ^ Enforce kernel Landlock FS/net/scope rules (default True)
  , spEnableSeccomp      :: !Bool          -- ^ Enforce hardened cBPF seccomp filter (default True)
  , spExtraSeccompDeny   :: ![Text]        -- ^ Extra Linux syscalls denied on top of SeccompHardened (config.kl seccomp_deny)
  , spEnablePivotRoot    :: !Bool          -- ^ Assemble isolated tmpfs root via ns.pivot_root (default True)
  , spEnablePidNs        :: !Bool          -- ^ Isolate PID namespace + mount private /proc when pivot_root is active (default True)
  , spTmpfsBuild         :: !(Maybe Word64) -- ^ Optional tmpfs build scratch limit in bytes
  , spNofileLimit        :: !(Maybe Word64) -- ^ RLIMIT_NOFILE cap for build stages
  , spFetchTimeoutMs     :: !Int           -- ^ Timeout for AUR RPC / git fetch operations
  , spExtraRxPaths       :: ![FilePath]    -- ^ Host-granted extra read+exec toolchain paths (e.g. ~/.ghcup)
  , spExtraRoPaths       :: ![FilePath]    -- ^ Host-granted extra read-only paths (e.g. local sibling checkout)
  , spAutoOptPaths       :: ![FilePath]    -- ^ Per-package dependency-derived /opt/<subdir> read+exec paths
  , spResolvConfTarget   :: !(Maybe FilePath) -- ^ Canonical /run/... target of /etc/resolv.conf when symlinked
  , spSharedCaches       :: ![SharedCache] -- ^ Opt-in host caches bind-mounted via ns.bind_rw / ns.bind_ro
  }
  deriving (Eq, Show)

defaultSandboxPolicy :: SandboxPolicy
defaultSandboxPolicy = SandboxPolicy
  { spOfflineBuild       = True
  , spAllowNetBuildGlobs = []
  , spEnableLandlock     = True
  , spEnableSeccomp      = True
  , spExtraSeccompDeny   = []
  , spEnablePivotRoot    = True
  , spEnablePidNs        = True
  , spTmpfsBuild         = Nothing
  , spNofileLimit        = Just 4096
  , spFetchTimeoutMs     = 120000
  , spExtraRxPaths       = []
  , spExtraRoPaths       = []
  , spAutoOptPaths       = []
  , spResolvConfTarget   = Nothing
  , spSharedCaches       = []
  }

-- | Runtime configuration for @maur@.
data MaurConfig = MaurConfig
  { cfgCacheDir       :: !FilePath           -- ^ Cloned AUR repos & build artifacts (~/.cache/maur)
  , cfgStateDir       :: !FilePath           -- ^ Reviewed commits, caps & ledger.git (~/.local/state/maur)
  , cfgConfigDir      :: !FilePath           -- ^ User configuration dir (~/.config/maur)
  , cfgReviewers      :: ![[Text]]           -- ^ External diff reviewer commands (argv lists, no shell)
  , cfgReviewArtifact :: !ReviewArtifactMode -- ^ Pre-install artifact review policy (default on-drift)
  , cfgAurUrl         :: !Text               -- ^ AUR base URL (default https://aur.archlinux.org)
  , cfgPacmanBin      :: !Text               -- ^ pacman binary (never touches libalpm directly)
  , cfgMakepkgBin     :: !Text               -- ^ makepkg binary (fallback for exotic VCS/PGP prepare)
  , cfgSudoBin        :: !Text               -- ^ Privilege escalation command for pacman -U/-S
  , cfgPager          :: !(Maybe Text)       -- ^ Optional review pager from config.kl / MAUR_PAGER
  , cfgColor          :: !ColorMode          -- ^ Color mode passed to pacman and diff views (default auto)
  , cfgArch           :: !Text               -- ^ Host architecture (default x86_64)
  , cfgSandbox        :: !SandboxPolicy
  , cfgRunCheck       :: !Bool               -- ^ Run check() during build (default True)
  , cfgSkipReview     :: !Bool               -- ^ Skip interactive PKGBUILD diff prompt
  , cfgForceReview    :: !Bool               -- ^ Prompt even when HEAD == last reviewed SHA
  , cfgNoConfirm      :: !Bool               -- ^ Refuse interactive prompts (fail closed unless --skip-review)
  , cfgDevel          :: !Bool               -- ^ Also check floating git+ VCS packages for upstream updates
  , cfgImportPgpKeys  :: !Bool               -- ^ Auto-fetch validpgpkeys into isolated .gnupg during prepare
  , cfgCleanBuild         :: !Bool               -- ^ Wipe prior build artifacts before prepare/build
  , cfgRebuild            :: !Bool               -- ^ Rebuild even when an AUR package is already up-to-date
  , cfgStep               :: !Bool               -- ^ Execute compiled plan.kl interactively step-by-step
  , cfgSources            :: ![Text]             -- ^ Enabled remote sources in priority order (e.g. ["aur", "tangled", "github"])
  , cfgSourcesExplicit    :: !Bool               -- ^ True if user explicitly configured sources via config.kl or MAUR_SOURCES
  , cfgTangledHelper      :: !Text               -- ^ Companion helper binary name or path (default "maur-tangled")
  , cfgTangledAppview     :: !Text               -- ^ Tangled appview URL (default "https://api.tangled.org")
  , cfgTangledKnot        :: !Text               -- ^ Default Tangled knot host (default "knot1.tangled.sh")
  , cfgTangledPlc         :: !Text               -- ^ ATProto PLC directory URL (default "https://plc.directory")
  , cfgTangledAccount     :: !(Maybe Text)       -- ^ Optional default acting ATProto handle/DID
  , cfgTangledRemoteStyle :: !Text               -- ^ "did" (default) | "named"
  , cfgProviders          :: !(Map Text Text)    -- ^ Explicit user-approved third-party dep -> qualified ref bindings
  }
  deriving (Eq, Show)

-- | Deterministic pure configuration rooted at a given base directory
-- (ideal for @Sim@, @Plan@, and unit tests).
mkMaurConfig :: FilePath -> MaurConfig
mkMaurConfig root = MaurConfig
  { cfgCacheDir           = root </> "cache"
  , cfgStateDir           = root </> "state"
  , cfgConfigDir          = root </> "config"
  , cfgReviewers          = []
  , cfgReviewArtifact     = ArtifactOnDrift
  , cfgAurUrl             = "https://aur.archlinux.org"
  , cfgPacmanBin          = "pacman"
  , cfgMakepkgBin         = "makepkg"
  , cfgSudoBin            = "sudo"
  , cfgPager              = Nothing
  , cfgColor              = ColorAuto
  , cfgArch               = "x86_64"
  , cfgSandbox            = defaultSandboxPolicy
  , cfgRunCheck           = True
  , cfgSkipReview         = False
  , cfgForceReview        = False
  , cfgNoConfirm          = False
  , cfgDevel              = False
  , cfgImportPgpKeys      = False
  , cfgCleanBuild         = False
  , cfgRebuild            = False
  , cfgStep               = False
  , cfgSources            = ["aur"]
  , cfgSourcesExplicit    = False
  , cfgTangledHelper      = "maur-tangled"
  , cfgTangledAppview     = "https://api.tangled.org"
  , cfgTangledKnot        = "knot1.tangled.sh"
  , cfgTangledPlc         = "https://plc.directory"
  , cfgTangledAccount     = Nothing
  , cfgTangledRemoteStyle = "did"
  , cfgProviders          = Map.empty
  }

-- | Expand a leading @~/@ prefix using the provided @home@ directory.
expandHomePrefix :: FilePath -> Text -> FilePath
expandHomePrefix home raw =
  case T.stripPrefix "~/" raw of
    Just rest -> home </> T.unpack rest
    Nothing   -> if raw == "~" then home else T.unpack raw

-- | Minimal shell-free tokenizer supporting single and double quotes, plus
-- @~/@ expansion on standalone args or @--flag=~/path@ values.
splitCmdWords :: FilePath -> Text -> [Text]
splitCmdWords home raw = map expandArg (go (T.unpack raw) [] [] Nothing)
  where
    expandArg arg =
      case T.breakOn "=~/" arg of
        (pre, suf) | not (T.null suf) -> pre <> "=" <> T.pack (home </> T.unpack (T.drop 3 suf))
        _ -> T.pack (expandHomePrefix home arg)

    go [] cur acc _ =
      reverse (if null cur then acc else T.pack (reverse cur) : acc)
    go (c : cs) cur acc Nothing
      | isSpace c =
          let acc' = if null cur then acc else T.pack (reverse cur) : acc
          in go cs [] acc' Nothing
      | c == '\'' || c == '"' = go cs cur acc (Just c)
      | otherwise             = go cs (c : cur) acc Nothing
    go (c : cs) cur acc (Just q)
      | c == q    = go cs cur acc Nothing
      | otherwise = go cs (c : cur) acc (Just q)

-- | Load and statically verify a pure declarative @config.kl@ file.
-- Rejects any executable statement so config files can never run commands.
loadConfigFile :: FilePath -> IO (Either Text Meta)
loadConfigFile path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right Map.empty)
    else do
      src <- TIO.readFile path
      case parseScript path src of
        Left diag            -> pure (Left (formatDiag diag))
        Right (Script stmts) -> pure (extractOnlyMeta stmts)
  where
    extractOnlyMeta = go Map.empty
      where
        go acc [] = Right acc
        go acc (Located _ (StmtMeta fields) : rest) =
          go (Map.union (fmap locVal fields) acc) rest
        go _ (Located sp _ : _) =
          Left (formatDiag (Diag sp "config.kl may only contain static 'meta { ... }' blocks"))

-- | Overlay declarative settings from a parsed @config.kl@ 'Meta' onto a base
-- 'MaurConfig'.
applyConfigMeta :: FilePath -> Meta -> MaurConfig -> MaurConfig
applyConfigMeta home m cfg0 =
  let sp0 = cfgSandbox cfg0
      sp1 = sp0
        { spOfflineBuild       = fromMaybe (spOfflineBuild sp0) (metaBool "offline_build" m)
        , spAllowNetBuildGlobs = nub (spAllowNetBuildGlobs sp0 ++ fromMaybe [] (metaTextList "allow_net_build" m))
        , spEnableLandlock     = fromMaybe (spEnableLandlock sp0) (metaBool "enable_landlock" m)
        , spEnableSeccomp      = fromMaybe (spEnableSeccomp sp0) (metaBool "enable_seccomp" m)
        , spExtraSeccompDeny   = nub (spExtraSeccompDeny sp0 ++ fromMaybe [] (metaTextList "seccomp_deny" m))
        , spEnablePivotRoot    = fromMaybe (spEnablePivotRoot sp0) (metaBool "pivot_root" m)
        , spEnablePidNs        = fromMaybe (spEnablePidNs sp0) (metaBool "pid_ns" m)
        , spNofileLimit        = case metaInt "nofile_limit" m of
            Just n | n > 0 -> Just (fromIntegral n)
            _              -> spNofileLimit sp0
        , spFetchTimeoutMs     = case metaInt "fetch_timeout_s" m of
            Just s | s > 0 -> s * 1000
            _              -> spFetchTimeoutMs sp0
        , spExtraRxPaths       = nub (spExtraRxPaths sp0 ++ map (expandHomePrefix home) (fromMaybe [] (metaTextList "sandbox_rx" m)))
        , spExtraRoPaths       = nub (spExtraRoPaths sp0 ++ map (expandHomePrefix home) (fromMaybe [] (metaTextList "sandbox_ro" m)))
        , spSharedCaches       = mergeSharedCaches (spSharedCaches sp0) (parseSharedCaches home m)
        }
      rawRevs =
        maybe [] (\r -> [r | not (T.null (T.strip r))]) (metaText "reviewer" m)
          ++ fromMaybe [] (metaTextList "reviewers" m)
      parsedRevs = filter (not . null) (map (splitCmdWords home) rawRevs)
      mSrcList = metaTextList "sources" m
      normSources = nub . filter (`elem` ["aur", "tangled", "github"]) . map (T.toLower . T.strip)
      parsedProviders = Map.fromList
        [ (k, v)
        | entry <- fromMaybe [] (metaTextList "providers" m)
        , Right (k, v) <- [parseProviderPair entry]
        ]
      tangledHelper' = case metaText "tangled_helper" m of
        Just h | not (T.null (T.strip h)) -> T.pack (expandHomePrefix home (T.strip h))
        _                                 -> cfgTangledHelper cfg0
      tangledAccount' = case metaText "tangled_account" m of
        Just a | not (T.null (T.strip a)) -> Just (T.strip a)
        _                                 -> cfgTangledAccount cfg0
  in cfg0
       { cfgAurUrl         = fromMaybe (cfgAurUrl cfg0) (metaText "aur_url" m)
       , cfgPacmanBin      = fromMaybe (cfgPacmanBin cfg0) (metaText "pacman" m)
       , cfgMakepkgBin     = fromMaybe (cfgMakepkgBin cfg0) (metaText "makepkg" m)
       , cfgSudoBin        = fromMaybe (cfgSudoBin cfg0) (metaText "sudo" m)
       , cfgPager          = case metaText "pager" m of
           Just p | not (T.null p) -> Just p
           _                       -> cfgPager cfg0
       , cfgColor          = case metaText "color" m >>= parseColorMode of
           Just cm -> cm
           Nothing -> cfgColor cfg0
       , cfgReviewers      = nub (cfgReviewers cfg0 ++ parsedRevs)
       , cfgReviewArtifact = case metaText "review_artifact" m >>= parseReviewArtifactMode of
           Just rm -> rm
           Nothing -> cfgReviewArtifact cfg0
       , cfgSandbox        = sp1
       , cfgRunCheck       = fromMaybe (cfgRunCheck cfg0) (metaBool "run_check" m)
       , cfgDevel          = fromMaybe (cfgDevel cfg0) (metaBool "devel" m)
       , cfgImportPgpKeys  = fromMaybe (cfgImportPgpKeys cfg0) (metaBool "import_pgp_keys" m)
       , cfgCleanBuild     = fromMaybe (cfgCleanBuild cfg0) (metaBool "clean_build" m)
       , cfgSources        = case mSrcList of
           Just xs | not (null (normSources xs)) -> normSources xs
           _                                     -> cfgSources cfg0
       , cfgSourcesExplicit = cfgSourcesExplicit cfg0 || isJust mSrcList
       , cfgTangledHelper  = tangledHelper'
       , cfgTangledAppview = fromMaybe (cfgTangledAppview cfg0) (metaText "tangled_appview" m)
       , cfgTangledKnot    = fromMaybe (cfgTangledKnot cfg0) (metaText "tangled_knot" m)
       , cfgTangledPlc     = fromMaybe (cfgTangledPlc cfg0) (metaText "tangled_plc" m)
       , cfgTangledAccount = tangledAccount'
       , cfgTangledRemoteStyle = case metaText "tangled_remote_style" m of
           Just s | T.toLower (T.strip s) `elem` ["did", "named"] -> T.toLower (T.strip s)
           _                                                      -> cfgTangledRemoteStyle cfg0
       , cfgProviders      = Map.union parsedProviders (cfgProviders cfg0)
       }

parseProviderPair :: Text -> Either Text (Text, Text)
parseProviderPair raw0 =
  let raw = T.strip raw0
  in case T.breakOn "->" raw of
       (lhs, rhs) | not (T.null rhs) ->
         let k = T.strip lhs
             v = T.strip (T.drop 2 rhs)
         in if T.null k || T.null v then Left raw0 else Right (k, v)
       _ -> case T.breakOn "=" raw of
         (lhs, rhs) | not (T.null rhs) ->
           let k = T.strip lhs
               v = T.strip (T.drop 1 rhs)
           in if T.null k || T.null v || T.any (\c -> c == '<' || c == '>') k
                then Left raw0
                else Right (k, v)
         _ -> Left raw0

mergeSharedCaches :: [SharedCache] -> [SharedCache] -> [SharedCache]
mergeSharedCaches base extra =
  let overNames = map scName extra
  in filter (\sc -> scName sc `notElem` overNames) base ++ extra

parseSharedCaches :: FilePath -> Meta -> [SharedCache]
parseSharedCaches home m =
  [ SharedCache nm envVar (expandHomePrefix home raw) roBuild allowExec
  | (key, nm, envVar, roBuild, allowExec) <-
      [ ("ccache_dir",  "ccache",     "CCACHE_DIR",  False, False)
      , ("gomodcache",  "gomodcache", "GOMODCACHE",  True,  False)
      , ("cargo_home",  "cargo",      "CARGO_HOME",  True,  False)
      , ("rustup_home", "rustup",     "RUSTUP_HOME", True,  True)
      ]
  , Just raw <- [metaText key m]
  , not (T.null (T.strip raw))
  ]

-- | Resolve the effective 'SandboxPolicy' for a specific @pkgBase@, applying
-- per-package @allow_net_build@ glob exceptions without weakening other packages.
effectiveSandboxFor :: MaurConfig -> Text -> SandboxPolicy
effectiveSandboxFor cfg pkgBase =
  let sp = cfgSandbox cfg
      netAllowed = any (\pat -> matchGlob (T.unpack pat) (T.unpack pkgBase)) (spAllowNetBuildGlobs sp)
  in if netAllowed
       then sp { spOfflineBuild = False }
       else sp

-- | Attach per-package dependency-derived @/opt/\<subdir\>@ read+exec grants
-- strictly to this package's 'MaurConfig' (never leaking to sibling packages).
withAutoOptPaths :: [FilePath] -> MaurConfig -> MaurConfig
withAutoOptPaths optPaths cfg =
  let sp = cfgSandbox cfg
  in cfg { cfgSandbox = sp { spAutoOptPaths = nub (spAutoOptPaths sp ++ optPaths) } }

detectResolvConfRunTarget :: IO (Maybe FilePath)
detectResolvConfRunTarget = do
  eRes <- try @IOException (canonicalizePath "/etc/resolv.conf")
  pure $ case eRes of
    Right p | "/run/" `isPrefixOf` p -> Just p
    _                                -> Nothing

-- | Resolve XDG-standard @maur@ directories, optional @$XDG_CONFIG_HOME/maur/config.kl@,
-- and environment overrides (precedence: defaults < config.kl < env < CLI).
defaultMaurConfig :: IO (Either Text MaurConfig)
defaultMaurConfig = do
  home <- getHomeDirectory
  mCache  <- lookupEnv "XDG_CACHE_HOME"
  mState  <- lookupEnv "XDG_STATE_HOME"
  mConfig <- lookupEnv "XDG_CONFIG_HOME"
  mRev    <- lookupEnv "MAUR_REVIEWER"
  mSudo   <- lookupEnv "MAUR_SUDO"
  mPager  <- lookupEnv "MAUR_PAGER"
  mColor  <- lookupEnv "MAUR_COLOR"
  mNoCol  <- lookupEnv "NO_COLOR"
  mDevel  <- lookupEnv "MAUR_DEVEL"
  mRx     <- lookupEnv "MAUR_SANDBOX_RX"
  mRo     <- lookupEnv "MAUR_SANDBOX_RO"
  mSrcs   <- lookupEnv "MAUR_SOURCES"
  mTBin   <- lookupEnv "MAUR_TANGLED_BIN"
  mTApp   <- lookupEnv "MAUR_TANGLED_APPVIEW"
  mTKnot  <- lookupEnv "MAUR_TANGLED_KNOT"
  mTPlc   <- lookupEnv "MAUR_TANGLED_PLC"
  mTUser  <- lookupEnv "MAUR_TANGLED_USER"
  resolvRun <- detectResolvConfRunTarget
  let cacheDir  = fromMaybe (home </> ".cache") mCache </> "maur"
      stateDir  = fromMaybe (home </> ".local" </> "state") mState </> "maur"
      configDir = fromMaybe (home </> ".config") mConfig </> "maur"
      baseCfg   = (mkMaurConfig cacheDir)
        { cfgCacheDir  = cacheDir
        , cfgStateDir  = stateDir
        , cfgConfigDir = configDir
        , cfgSandbox   = defaultSandboxPolicy { spResolvConfTarget = resolvRun }
        }
  eMeta <- loadConfigFile (configDir </> "config.kl")
  case eMeta of
    Left err -> pure (Left err)
    Right meta -> do
      let cfg1 = applyConfigMeta home meta baseCfg
          splitColon = maybe [] (filter (not . null) . map (expandHomePrefix home) . T.splitOn ":" . T.pack)
          sp1  = cfgSandbox cfg1
          sp2  = sp1
            { spExtraRxPaths = nub (spExtraRxPaths sp1 ++ splitColon mRx)
            , spExtraRoPaths = nub (spExtraRoPaths sp1 ++ splitColon mRo)
            }
          develEnv = mDevel == Just "1" || mDevel == Just "true"
          revEnv   = case mRev of
            Just r | not (null r) ->
              let ws = splitCmdWords home (T.pack r)
              in [ws | not (null ws)]
            _ -> []
          colorEnv = case mColor >>= parseColorMode . T.pack of
            Just cm -> cm
            Nothing -> case mNoCol of
              Just v | not (null v) -> ColorNever
              _                     -> cfgColor cfg1
          tangledHelperEnv = case mTBin of
            Just b | not (null b) -> T.pack (expandHomePrefix home (T.pack b))
            _                     -> cfgTangledHelper cfg1
          envSrcs = case mSrcs of
            Just s | not (null s) ->
              let parsed = nub (filter (`elem` ["aur", "tangled", "github"]) (map (T.toLower . T.strip) (T.splitOn "," (T.pack s))))
              in if null parsed then Nothing else Just parsed
            _ -> Nothing
      hasHelper <- helperExistsOnSystem tangledHelperEnv
      let (finalSources, finalExplicit) = case envSrcs of
            Just xs -> (xs, True)
            Nothing
              | cfgSourcesExplicit cfg1 -> (cfgSources cfg1, True)
              | hasHelper               -> (["aur", "tangled"], False)
              | otherwise               -> (["aur"], False)
      pure $ Right cfg1
        { cfgSudoBin        = maybe (cfgSudoBin cfg1) T.pack mSudo
        , cfgPager          = maybe (cfgPager cfg1) (Just . T.pack) mPager
        , cfgColor          = colorEnv
        , cfgReviewers      = nub (cfgReviewers cfg1 ++ revEnv)
        , cfgDevel          = cfgDevel cfg1 || develEnv
        , cfgSandbox        = sp2
        , cfgSources        = finalSources
        , cfgSourcesExplicit = finalExplicit
        , cfgTangledHelper  = tangledHelperEnv
        , cfgTangledAppview = maybe (cfgTangledAppview cfg1) T.pack mTApp
        , cfgTangledKnot    = maybe (cfgTangledKnot cfg1) T.pack mTKnot
        , cfgTangledPlc     = maybe (cfgTangledPlc cfg1) T.pack mTPlc
        , cfgTangledAccount = case mTUser of
            Just u | not (null u) -> Just (T.pack u)
            _                     -> cfgTangledAccount cfg1
        }

helperExistsOnSystem :: Text -> IO Bool
helperExistsOnSystem binTxt =
  let bin = T.unpack binTxt
  in if '/' `elem` bin
       then doesFileExist bin
       else isJust <$> findExecutable bin

-- | Local clone/build directory for an AUR @pkgbase@.
pkgCacheDir :: MaurConfig -> Text -> FilePath
pkgCacheDir cfg pkgBase = cfgCacheDir cfg </> "packages" </> T.unpack pkgBase

-- | File storing the last reviewed git commit hash for an AUR @pkgbase@.
pkgReviewFile :: MaurConfig -> Text -> FilePath
pkgReviewFile cfg pkgBase = cfgStateDir cfg </> "reviewed" </> T.unpack pkgBase

-- | Per-package declarative capability override file (@$XDG_STATE_HOME/maur/caps/\<pkgbase\>.kl@),
-- using the exact same static @meta { ... }@ format as @config.kl@.
pkgCapsFile :: MaurConfig -> Text -> FilePath
pkgCapsFile cfg pkgBase = cfgStateDir cfg </> "caps" </> (T.unpack pkgBase <> ".kl")

-- | List all persisted per-package capability override files in @$XDG_STATE_HOME/maur/caps/@.
listPkgCaps :: MaurConfig -> IO [(Text, FilePath)]
listPkgCaps cfg = do
  let dir = cfgStateDir cfg </> "caps"
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      names <- sort <$> listDirectory dir
      pure [(T.pack (dropExtension f), dir </> f) | f <- names, takeExtension f == ".kl"]

-- | Bare secondary attestation git ledger (@$XDG_STATE_HOME/maur/ledger.git@)
-- storing hash-linked per-package linear chains (@pkg/<base>@, @builds/<base>@,
-- @anchor/<base>@) with @review.json@, @plan.kl@, @diff.patch@, @snapshot/@,
-- optional @attestations/@, and @build.json@ receipts.
ledgerGitDir :: MaurConfig -> FilePath
ledgerGitDir cfg = cfgStateDir cfg </> "ledger.git"

-- | File storing the last built upstream VCS commit SHAs for a @*-git@ @pkgbase@.
pkgVcsFile :: MaurConfig -> Text -> FilePath
pkgVcsFile cfg pkgBase = cfgStateDir cfg </> "vcs" </> T.unpack pkgBase

-- | Persistent local package source binding store (@$XDG_STATE_HOME/maur/bindings.json@).
bindingsJsonFile :: MaurConfig -> FilePath
bindingsJsonFile cfg = cfgStateDir cfg </> "bindings.json"

-- | Advisory lock file guarding atomic writes to @bindings.json@.
bindingsLockFile :: MaurConfig -> FilePath
bindingsLockFile cfg = cfgStateDir cfg </> "bindings.lock"
