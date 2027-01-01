-- | Pure CLI argument parser supporting bare @maur@, clean subcommands
-- (@upgrade@, @build@, @search@, @info@, @review@, @plan@, @inspect@, @config@),
-- and @pacman@-style muscle-memory flags (@-Syu@, @-Syyu@, @-Sua@, @-Ss@, @-Si@,
-- @-S@, @-Q*@, @-R*@, @-U*@, @-D*@, @-F*@).
module Maur.Cli
  ( SourceScope (..)
  , SourcesOp (..)
  , IndexRefreshOpts (..)
  , defaultIndexRefreshOpts
  , IndexOp (..)
  , InitOpts (..)
  , defaultInitOpts
  , PushOpts (..)
  , defaultPushOpts
  , BumpOpts (..)
  , defaultBumpOpts
  , ExportOpts (..)
  , defaultExportOpts
  , CommonFlags (..)
  , defaultCommonFlags
  , UpgradeOpts (..)
  , defaultUpgradeOpts
  , CliAction (..)
  , parseCliArgs
  ) where

import Data.List (stripPrefix)
import Data.Text (Text)
import Data.Text qualified as T

import Maur.Completions (ShellKind, parseShellKind)
import Maur.Config (ColorMode, parseColorMode)
import Maur.Index (CompleteFormat (..))

-- | Optional CLI source scoping filter (@--aur@ / @--tangled@).
data SourceScope = ScopeDefault | ScopeAurOnly | ScopeTangledOnly | ScopeGithubOnly
  deriving (Eq, Show)

-- | Subcommands for @maur sources [list|verify|prune]@.
data SourcesOp = SourcesList | SourcesVerify | SourcesPrune
  deriving (Eq, Show)

-- | Options for @maur index refresh@.
data IndexRefreshOpts = IndexRefreshOpts
  { iroAur      :: !Bool
  , iroTangled  :: !Bool
  , iroRepos    :: !Bool
  , iroForce    :: !Bool
  , iroMaxPages :: !Int
  }
  deriving (Eq, Show)

defaultIndexRefreshOpts :: IndexRefreshOpts
defaultIndexRefreshOpts = IndexRefreshOpts
  { iroAur      = False
  , iroTangled  = False
  , iroRepos    = False
  , iroForce    = False
  , iroMaxPages = 5
  }

-- | Subcommands for @maur index [status|refresh]@.
data IndexOp
  = IndexStatus
  | IndexRefresh !IndexRefreshOpts
  deriving (Eq, Show)

-- | Flags shared across @upgrade@, @build@, @plan@, and @-S*@ commands.
data CommonFlags = CommonFlags
  { cfInstall       :: !Bool
  , cfAllowNetBuild :: !Bool
  , cfNoCheck       :: !Bool
  , cfSkipReview    :: !Bool
  , cfForceReview   :: !Bool
  , cfNoConfirm     :: !Bool
  , cfDevel         :: !Bool
  , cfDryRun        :: !Bool
  , cfImportPgpKeys :: !Bool
  , cfCleanBuild    :: !Bool
  , cfRebuild       :: !Bool
  , cfStep          :: !Bool
  , cfColor         :: !(Maybe ColorMode)
  , cfReviewSince   :: !(Maybe Text)
  , cfSandboxRx     :: ![FilePath]
  , cfSandboxRo     :: ![FilePath]
  , cfSourceScope   :: !SourceScope
  , cfAccount       :: !(Maybe Text)
  , cfDir           :: !(Maybe Text)
  , cfGitRef        :: !(Maybe Text)
  }
  deriving (Eq, Show)

defaultCommonFlags :: CommonFlags
defaultCommonFlags = CommonFlags
  { cfInstall       = False
  , cfAllowNetBuild = False
  , cfNoCheck       = False
  , cfSkipReview    = False
  , cfForceReview   = False
  , cfNoConfirm     = False
  , cfDevel         = False
  , cfDryRun        = False
  , cfImportPgpKeys = False
  , cfCleanBuild    = False
  , cfRebuild       = False
  , cfStep          = False
  , cfColor         = Nothing
  , cfReviewSince   = Nothing
  , cfSandboxRx     = []
  , cfSandboxRo     = []
  , cfSourceScope   = ScopeDefault
  , cfAccount       = Nothing
  , cfDir           = Nothing
  , cfGitRef        = Nothing
  }

data UpgradeOpts = UpgradeOpts
  { uoAurOnly      :: !Bool
  , uoRepoOnly     :: !Bool
  , uoForceRefresh :: !Bool -- ^ -Syyu
  , uoCommon       :: !CommonFlags
  }
  deriving (Eq, Show)

defaultUpgradeOpts :: UpgradeOpts
defaultUpgradeOpts = UpgradeOpts
  { uoAurOnly      = False
  , uoRepoOnly     = False
  , uoForceRefresh = False
  , uoCommon       = defaultCommonFlags { cfInstall = True }
  }

-- | Options for @maur init@.
data InitOpts = InitOpts
  { ioName         :: !(Maybe Text)
  , ioHere         :: !Bool
  , ioKbuildOnly   :: !Bool
  , ioPkgbuildOnly :: !Bool
  , ioKnot         :: !(Maybe Text)
  , ioLocalOnly    :: !Bool
  , ioNoFeedback   :: !Bool
  , ioNoTangled    :: !Bool
  , ioAur          :: !Bool
  , ioGithub       :: !Bool
  , ioGithubRepo   :: !(Maybe Text)
  , ioPrivate      :: !Bool
  , ioDescription  :: !(Maybe Text)
  , ioCommon       :: !CommonFlags
  }
  deriving (Eq, Show)

defaultInitOpts :: InitOpts
defaultInitOpts = InitOpts
  { ioName         = Nothing
  , ioHere         = False
  , ioKbuildOnly   = False
  , ioPkgbuildOnly = False
  , ioKnot         = Nothing
  , ioLocalOnly    = False
  , ioNoFeedback   = False
  , ioNoTangled    = False
  , ioAur          = False
  , ioGithub       = False
  , ioGithubRepo   = Nothing
  , ioPrivate      = False
  , ioDescription  = Nothing
  , ioCommon       = defaultCommonFlags
  }

-- | Options for @maur push@.
data PushOpts = PushOpts
  { poCreate       :: !Bool
  , poDir          :: !(Maybe Text)
  , poRegenSrcInfo :: !Bool
  , poNoCheck      :: !Bool
  , poPrivate      :: !Bool
  , poKnot         :: !(Maybe Text)
  , poTargets      :: ![Text]
  , poTags         :: !Bool
  , poDryRun       :: !Bool
  , poStatus       :: !Bool
  , poCommon       :: !CommonFlags
  }
  deriving (Eq, Show)

defaultPushOpts :: PushOpts
defaultPushOpts = PushOpts
  { poCreate       = False
  , poDir          = Nothing
  , poRegenSrcInfo = False
  , poNoCheck      = False
  , poPrivate      = False
  , poKnot         = Nothing
  , poTargets      = []
  , poTags         = False
  , poDryRun       = False
  , poStatus       = False
  , poCommon       = defaultCommonFlags
  }

-- | Options for @maur bump@.
data BumpOpts = BumpOpts
  { boVersion :: !(Maybe Text)
  , boCheck   :: !Bool
  , boForce   :: !Bool
  , boDryRun  :: !Bool
  , boDir     :: !(Maybe Text)
  , boCommon  :: !CommonFlags
  }
  deriving (Eq, Show)

defaultBumpOpts :: BumpOpts
defaultBumpOpts = BumpOpts
  { boVersion = Nothing
  , boCheck   = False
  , boForce   = False
  , boDryRun  = False
  , boDir     = Nothing
  , boCommon  = defaultCommonFlags
  }

-- | Options for @maur export@.
data ExportOpts = ExportOpts
  { eoCheck  :: !Bool
  , eoStdout :: !Bool
  , eoDir    :: !(Maybe Text)
  , eoCommon :: !CommonFlags
  }
  deriving (Eq, Show)

defaultExportOpts :: ExportOpts
defaultExportOpts = ExportOpts
  { eoCheck  = False
  , eoStdout = False
  , eoDir    = Nothing
  , eoCommon = defaultCommonFlags
  }

data CliAction
  = ActHelp
  | ActVersion
  | ActUpgrade !UpgradeOpts
  | ActBuild !CommonFlags ![Text]
  | ActSyncInstall !CommonFlags ![Text]              -- ^ -S <pkgs...>: official repo + AUR/Tangled install
  | ActSearch !(Maybe ColorMode) !Bool ![Text]       -- ^ color override, includeOfficialRepos?, query terms
  | ActSearchScoped !SourceScope !(Maybe ColorMode) !Bool ![Text] -- ^ explicit --tangled/--aur search
  | ActInfo !(Maybe ColorMode) !Bool ![Text]         -- ^ color override, includeOfficialRepos?, pkg names
  | ActInfoScoped !SourceScope !(Maybe ColorMode) !Bool ![Text]   -- ^ explicit --tangled/--aur info
  | ActGet !CommonFlags !Text !(Maybe FilePath)      -- ^ -G / get <ref> [dest]
  | ActAuth ![Text]                                  -- ^ auth <login|status|switch|logout> ...
  | ActAuthSetupGit !CommonFlags                     -- ^ auth setup-git
  | ActSources !SourcesOp                            -- ^ sources [list|verify|prune]
  | ActIndex !IndexOp                                -- ^ index [status|refresh]
  | ActComplete !CompleteFormat ![Text]              -- ^ hidden fast-path completion engine
  | ActVote !CommonFlags !Text !Bool                 -- ^ flags, ref, dedup?
  | ActUnvote !CommonFlags !Text                     -- ^ flags, ref
  | ActFeedbackList !CommonFlags !Text               -- ^ feedback [list] <ref>
  | ActFeedbackPost !CommonFlags !Text !(Maybe Text) !Bool !(Maybe Text) !Bool -- ^ flags, ref, -m msg, --editor, --reply, --resume
  | ActFeedbackSetup !CommonFlags !(Maybe Text) !(Maybe Text) !Bool -- ^ flags, --title, --ticket, --resume
  | ActInit !InitOpts                                -- ^ init [<name>] [--here] [--kbuild-only|--pkgbuild-only] ...
  | ActPull !CommonFlags !(Maybe Text) !(Maybe FilePath) -- ^ pull [<ref>] [dest]
  | ActPush !PushOpts                                -- ^ push [--create] [--dir <d>] [--regen-srcinfo] [--no-check]
  | ActBump !BumpOpts                                -- ^ bump [<version>] [--check] [--force] [--dry-run] [--dir <d>]
  | ActExport !ExportOpts                            -- ^ export [--check] [--stdout] [--dir <d>]
  | ActInspect !FilePath
  | ActReview !CommonFlags !Text
  | ActReviewList
  | ActReviewHistory !Bool !Bool !Bool !Text   -- ^ showPatch?, showPlan?, showBuilds?, pkgBase
  | ActReviewWindow !(Maybe ColorMode) !(Maybe Int) !Text -- ^ color override, Just N (--window) | Nothing (--from-anchor), pkgBase
  | ActReviewAnchor !Text
  | ActReviewReset !(Maybe Text)               -- ^ Just pkgBase | Nothing (--all)
  | ActConfig
  | ActPlan !CommonFlags !Text
  | ActShell !CommonFlags !Bool !Bool !Text !(Maybe Text) -- ^ flags, fromLedger?, fromBuild?, pkg|dir, optional entry
  | ActFetch !Text
  | ActCheckUpdates !Bool                     -- ^ devel?
  | ActCheckUpdatesScoped !SourceScope !Bool  -- ^ explicit --tangled/--aur checkupdates
  | ActClean !Bool !Bool                      -- ^ cleanAll?, dryRun?
  | ActPack !FilePath !FilePath !(Maybe FilePath) -- ^ recipeDir, stagingPkgDir, optional outFile
  | ActCompletions !ShellKind
  | ActPacmanPass !Bool ![String]             -- ^ needsSudo?, raw pacman args
  deriving (Eq, Show)

-- | Purely parse CLI arguments into a structured 'CliAction'.
-- Bare @maur@ (empty arg list) maps directly to full official + AUR upgrade.
parseCliArgs :: [String] -> Either Text CliAction
parseCliArgs []             = Right (ActUpgrade defaultUpgradeOpts)
parseCliArgs ["-h"]         = Right ActHelp
parseCliArgs ["--help"]     = Right ActHelp
parseCliArgs ["help"]       = Right ActHelp
parseCliArgs ["-v"]         = Right ActVersion
parseCliArgs ["-V"]         = Right ActVersion
parseCliArgs ["--version"]  = Right ActVersion
parseCliArgs ["version"]    = Right ActVersion
parseCliArgs ["config"]     = Right ActConfig

parseCliArgs ("upgrade" : rest) = parseUpgradeArgs defaultUpgradeOpts rest
parseCliArgs ("build"   : rest) = do
  (fl, targets) <- parseCommonFlags defaultCommonFlags rest
  if null targets
    then Left "build requires at least one package name"
    else Right (ActBuild fl targets)
parseCliArgs ("install" : rest) = do
  (fl, targets) <- parseCommonFlags defaultCommonFlags { cfInstall = True } rest
  if null targets
    then Left "install requires at least one package name"
    else Right (ActSyncInstall fl targets)
parseCliArgs ("search"  : qs) = do
  (scope, mCol, terms) <- extractSearchInfoFlags qs
  if null terms
    then Left "search requires a query"
    else Right (mkSearchAct scope mCol False (map T.pack terms))
parseCliArgs ("info"    : ns) = do
  (scope, mCol, names) <- extractSearchInfoFlags ns
  if null names
    then Left "info requires at least one package name"
    else Right (mkInfoAct scope mCol False (map T.pack names))
parseCliArgs ("get" : rest) = parseGetArgs rest
parseCliArgs ("auth" : "setup-git" : rest) = do
  (fl, extra) <- parseCommonFlags defaultCommonFlags rest
  if null extra
    then Right (ActAuthSetupGit fl)
    else Left ("auth setup-git does not accept positional arguments: " <> T.unwords extra)
parseCliArgs ("auth" : rest) =
  if null rest
    then Left "auth expects a subcommand: login, status, switch, logout, or setup-git"
    else Right (ActAuth (map T.pack rest))
parseCliArgs ["sources"]           = Right (ActSources SourcesList)
parseCliArgs ["sources", "list"]   = Right (ActSources SourcesList)
parseCliArgs ["sources", "verify"] = Right (ActSources SourcesVerify)
parseCliArgs ["sources", "prune"]  = Right (ActSources SourcesPrune)
parseCliArgs ("sources" : _)       = Left "sources expects one of: list, verify, prune"
parseCliArgs ["index"]                  = Right (ActIndex IndexStatus)
parseCliArgs ["index", "status"]        = Right (ActIndex IndexStatus)
parseCliArgs ("index" : "refresh" : xs) = parseIndexRefreshArgs defaultIndexRefreshOpts xs
parseCliArgs ("index" : _)              = Left "index expects one of: status, refresh"
parseCliArgs ("__complete" : rest)      = parseCompleteArgs CmpPlain rest
parseCliArgs ("vote" : rest) = parseVoteArgs rest
parseCliArgs ("unvote" : rest) = do
  (fl, pos) <- parseCommonFlags defaultCommonFlags rest
  case pos of
    [ref] -> Right (ActUnvote fl ref)
    _     -> Left "unvote expects a single Tangled package ref"
parseCliArgs ("feedback" : "list" : rest) = do
  (fl, pos) <- parseCommonFlags defaultCommonFlags rest
  case pos of
    [ref] -> Right (ActFeedbackList fl ref)
    _     -> Left "feedback list expects a single package ref"
parseCliArgs ("feedback" : "post" : rest) = parseFeedbackPostArgs rest
parseCliArgs ("feedback" : "setup" : rest) = parseFeedbackSetupArgs rest
parseCliArgs ("feedback" : rest) = do
  (fl, pos) <- parseCommonFlags defaultCommonFlags rest
  case pos of
    [ref] -> Right (ActFeedbackList fl ref)
    _     -> Left "feedback expects: maur feedback [list|post|setup] <ref>"
parseCliArgs ("init" : rest) = parseInitArgs defaultInitOpts rest
parseCliArgs ("pull" : rest) = parsePullArgs rest
parseCliArgs ("push" : rest) = parsePushArgs defaultPushOpts rest
parseCliArgs ("bump" : rest) = parseBumpArgs defaultBumpOpts rest
parseCliArgs ("export" : rest) = parseExportArgs defaultExportOpts rest
parseCliArgs ["inspect", dir] = Right (ActInspect dir)
parseCliArgs ("inspect" : _)  = Left "inspect expects a single directory path"
parseCliArgs ["review", "--list"]            = Right ActReviewList
parseCliArgs ("review" : "--history" : rest) = parseReviewHistoryArgs False False False Nothing rest
parseCliArgs ("review" : "--window"  : rest) = parseReviewWindowArgs Nothing rest
parseCliArgs ("review" : "--from-anchor" : rest) = parseReviewAnchorDiffArgs rest
parseCliArgs ["review", "--anchor", pkg]     = Right (ActReviewAnchor (T.pack pkg))
parseCliArgs ("review" : "--anchor"  : _)    = Left "review --anchor expects a single package name"
parseCliArgs ["review", "--reset", "--all"]  = Right (ActReviewReset Nothing)
parseCliArgs ["review", "--reset", pkg]      = Right (ActReviewReset (Just (T.pack pkg)))
parseCliArgs ("review" : "--reset" : _)      = Left "review --reset expects a package name or --all"
parseCliArgs ("review" : rest) = do
  (fl, targets) <- parseCommonFlags defaultCommonFlags rest
  case targets of
    [pkg] -> Right (ActReview fl pkg)
    _     -> Left "review expects exactly one package name"
parseCliArgs ("plan" : rest) = do
  (fl, targets) <- parseCommonFlags defaultCommonFlags rest
  case targets of
    [pkg] -> Right (ActPlan fl pkg)
    _     -> Left "plan expects exactly one package name"
parseCliArgs ("shell" : rest) = parseShellArgs rest
parseCliArgs ["fetch", pkg] = Right (ActFetch (T.pack pkg))
parseCliArgs ("fetch" : _)  = Left "fetch expects exactly one package name"
parseCliArgs ("checkupdates" : rest) = do
  (fl, extra) <- parseCommonFlags defaultCommonFlags rest
  if null extra
    then Right $ case cfSourceScope fl of
      ScopeDefault -> ActCheckUpdates (cfDevel fl)
      sc           -> ActCheckUpdatesScoped sc (cfDevel fl)
    else Left ("unexpected argument to checkupdates: " <> T.unwords extra)
parseCliArgs ("clean" : rest) = parseCleanArgs False False rest
parseCliArgs ["pack", rDir, pDir]      = Right (ActPack rDir pDir Nothing)
parseCliArgs ["pack", rDir, pDir, out] = Right (ActPack rDir pDir (Just out))
parseCliArgs ("pack" : _)              = Left "pack expects: maur pack <recipe-dir> <staging-pkgdir> [out.pkg.tar.zst]"
parseCliArgs ["completions", sh] =
  case parseShellKind (T.pack sh) of
    Just sk -> Right (ActCompletions sk)
    Nothing -> Left ("unknown shell for completions: '" <> T.pack sh <> "' (expected bash, zsh, or fish)")
parseCliArgs ("completions" : _) = Left "completions expects one of: bash, zsh, fish"

-- Pacman-style flags & pass-throughs
parseCliArgs allArgs@(('-' : flag) : rest)
  | flag `elem` ["Syu", "Suy", "Syyu", "Suyy"] =
      let refresh = flag == "Syyu" || flag == "Suyy"
      in parseUpgradeArgs defaultUpgradeOpts { uoForceRefresh = refresh } rest
  | flag `elem` ["Sua", "Sau", "Syua", "Suya"] =
      parseUpgradeArgs defaultUpgradeOpts { uoAurOnly = True } rest
  | flag == "Ss" = do
      (scope, mCol, terms) <- extractSearchInfoFlags rest
      if null terms
        then Left "-Ss requires a search query"
        else Right (mkSearchAct scope mCol True (map T.pack terms))
  | flag == "Si" = do
      (scope, mCol, names) <- extractSearchInfoFlags rest
      if null names
        then Left "-Si requires at least one package name"
        else Right (mkInfoAct scope mCol True (map T.pack names))
  | flag == "G" = parseGetArgs rest
  | flag == "S" = do
      (fl, targets) <- parseCommonFlags defaultCommonFlags { cfInstall = True } rest
      if null targets
        then Left "-S requires at least one package name"
        else Right (ActSyncInstall fl targets)
  | "Q" `isPref` flag = Right (ActPacmanPass False allArgs)
  | any (`isPref` flag) ["R", "U", "D", "F"] = Right (ActPacmanPass True allArgs)
  | "-" `isPref` flag =
      -- Top-level flags without a subcommand (e.g. `maur --devel`, `maur --aur-only`, `maur --dry-run`)
      -- apply directly to bare `maur` upgrade!
      parseUpgradeArgs defaultUpgradeOpts allArgs
  | otherwise = Left ("unknown option: -" <> T.pack flag)

parseCliArgs (bad : _) =
  Left ("unknown command: " <> T.pack bad)

isPref :: String -> String -> Bool
isPref [] _ = True
isPref _ [] = False
isPref (p : ps) (x : xs) = p == x && isPref ps xs

parseUpgradeArgs :: UpgradeOpts -> [String] -> Either Text CliAction
parseUpgradeArgs = go
  where
    go uo [] = Right (ActUpgrade uo)
    go uo ("--aur-only"        : rest) = go uo { uoAurOnly = True } rest
    go uo ("--repo-only"       : rest) = go uo { uoRepoOnly = True } rest
    go uo ("--devel"           : rest) = go uo { uoCommon = (uoCommon uo) { cfDevel = True } } rest
    go uo ("--dry-run"         : rest) = go uo { uoCommon = (uoCommon uo) { cfDryRun = True } } rest
    go uo ("--allow-net-build" : rest) = go uo { uoCommon = (uoCommon uo) { cfAllowNetBuild = True } } rest
    go uo ("--no-check"        : rest) = go uo { uoCommon = (uoCommon uo) { cfNoCheck = True } } rest
    go uo ("--skip-review"     : rest) = go uo { uoCommon = (uoCommon uo) { cfSkipReview = True } } rest
    go uo ("--force-review"    : rest) = go uo { uoCommon = (uoCommon uo) { cfForceReview = True } } rest
    go uo ("--noconfirm"       : rest) = go uo { uoCommon = (uoCommon uo) { cfNoConfirm = True } } rest
    go uo ("--import-pgp-keys" : rest) = go uo { uoCommon = (uoCommon uo) { cfImportPgpKeys = True } } rest
    go uo ("--clean"           : rest) = go uo { uoCommon = (uoCommon uo) { cfCleanBuild = True } } rest
    go uo ("--rebuild"         : rest) = go uo { uoCommon = (uoCommon uo) { cfRebuild = True } } rest
    go uo ("--step"            : rest) = go uo { uoCommon = (uoCommon uo) { cfStep = True } } rest
    go uo ("--tangled"         : rest) = go uo { uoCommon = (uoCommon uo) { cfSourceScope = ScopeTangledOnly } } rest
    go uo ("--aur"             : rest) = go uo { uoCommon = (uoCommon uo) { cfSourceScope = ScopeAurOnly } } rest
    go uo ("--github"          : rest) = go uo { uoCommon = (uoCommon uo) { cfSourceScope = ScopeGithubOnly } } rest
    go uo ("--account" : a     : rest) = go uo { uoCommon = (uoCommon uo) { cfAccount = Just (T.pack a) } } rest
    go uo ("--user" : a        : rest) = go uo { uoCommon = (uoCommon uo) { cfAccount = Just (T.pack a) } } rest
    go uo ("--color" : v       : rest) = do
      cm <- parseColorArg v
      go uo { uoCommon = (uoCommon uo) { cfColor = Just cm } } rest
    go _  ["--color"]                  = Left "--color requires one of: always, auto, never"
    go uo (arg : rest)
      | Just v <- stripPrefix "--color=" arg = do
          cm <- parseColorArg v
          go uo { uoCommon = (uoCommon uo) { cfColor = Just cm } } rest
      | Just p <- stripPrefix "--sandbox-rx=" arg, not (null p) =
          go uo { uoCommon = (uoCommon uo) { cfSandboxRx = cfSandboxRx (uoCommon uo) ++ [p] } } rest
      | Just p <- stripPrefix "--sandbox-ro=" arg, not (null p) =
          go uo { uoCommon = (uoCommon uo) { cfSandboxRo = cfSandboxRo (uoCommon uo) ++ [p] } } rest
    go _  (bad                 : _)    = Left ("unknown upgrade option: " <> T.pack bad)

parseCommonFlags :: CommonFlags -> [String] -> Either Text (CommonFlags, [Text])
parseCommonFlags fl0 = go fl0 []
  where
    go fl acc [] = Right (fl, reverse acc)
    go fl acc ("--install"         : rest) = go fl { cfInstall = True } acc rest
    go fl acc ("--allow-net-build" : rest) = go fl { cfAllowNetBuild = True } acc rest
    go fl acc ("--no-check"        : rest) = go fl { cfNoCheck = True } acc rest
    go fl acc ("--skip-review"     : rest) = go fl { cfSkipReview = True } acc rest
    go fl acc ("--force-review"    : rest) = go fl { cfForceReview = True } acc rest
    go fl acc ("--noconfirm"       : rest) = go fl { cfNoConfirm = True } acc rest
    go fl acc ("--devel"           : rest) = go fl { cfDevel = True } acc rest
    go fl acc ("--dry-run"         : rest) = go fl { cfDryRun = True } acc rest
    go fl acc ("--import-pgp-keys" : rest) = go fl { cfImportPgpKeys = True } acc rest
    go fl acc ("--clean"           : rest) = go fl { cfCleanBuild = True } acc rest
    go fl acc ("--rebuild"         : rest) = go fl { cfRebuild = True } acc rest
    go fl acc ("--step"            : rest) = go fl { cfStep = True } acc rest
    go fl acc ("--tangled"         : rest) = go fl { cfSourceScope = ScopeTangledOnly } acc rest
    go fl acc ("--aur"             : rest) = go fl { cfSourceScope = ScopeAurOnly } acc rest
    go fl acc ("--github"          : rest) = go fl { cfSourceScope = ScopeGithubOnly } acc rest
    go fl acc ("--account" : a     : rest)
      | null a    = Left "--account requires a handle or DID"
      | otherwise = go fl { cfAccount = Just (T.pack a) } acc rest
    go fl acc ("--user" : a        : rest)
      | null a    = Left "--user requires a handle or DID"
      | otherwise = go fl { cfAccount = Just (T.pack a) } acc rest
    go fl acc ("--dir" : d         : rest)
      | null d    = Left "--dir requires a relative package directory"
      | otherwise = go fl { cfDir = Just (T.pack d) } acc rest
    go fl acc ("--branch" : r      : rest)
      | null r    = Left "--branch requires a git branch name"
      | otherwise = go fl { cfGitRef = Just (T.pack r) } acc rest
    go fl acc ("--rev" : r         : rest)
      | null r    = Left "--rev requires a git ref or commit"
      | otherwise = go fl { cfGitRef = Just (T.pack r) } acc rest
    go fl acc ("--ref" : r         : rest)
      | null r    = Left "--ref requires a git ref or commit"
      | otherwise = go fl { cfGitRef = Just (T.pack r) } acc rest
    go fl acc ("--color" : v       : rest) = do
      cm <- parseColorArg v
      go fl { cfColor = Just cm } acc rest
    go _  _   ["--color"]                  = Left "--color requires one of: always, auto, never"
    go fl acc ("--since" : rev     : rest)
      | null rev  = Left "--since requires a git revision"
      | otherwise = go fl { cfReviewSince = Just (T.pack rev) } acc rest
    go _  _   ["--since"]                  = Left "--since requires a git revision"
    go fl acc (arg : rest)
      | Just v <- stripPrefix "--color=" arg = do
          cm <- parseColorArg v
          go fl { cfColor = Just cm } acc rest
      | Just rev <- stripPrefix "--since=" arg, not (null rev) =
          go fl { cfReviewSince = Just (T.pack rev) } acc rest
      | Just p <- stripPrefix "--sandbox-rx=" arg, not (null p) =
          go fl { cfSandboxRx = cfSandboxRx fl ++ [p] } acc rest
      | Just p <- stripPrefix "--sandbox-ro=" arg, not (null p) =
          go fl { cfSandboxRo = cfSandboxRo fl ++ [p] } acc rest
      | Just a <- stripPrefix "--account=" arg, not (null a) =
          go fl { cfAccount = Just (T.pack a) } acc rest
      | Just a <- stripPrefix "--user=" arg, not (null a) =
          go fl { cfAccount = Just (T.pack a) } acc rest
      | Just d <- stripPrefix "--dir=" arg, not (null d) =
          go fl { cfDir = Just (T.pack d) } acc rest
      | Just r <- stripPrefix "--branch=" arg, not (null r) =
          go fl { cfGitRef = Just (T.pack r) } acc rest
      | Just r <- stripPrefix "--rev=" arg, not (null r) =
          go fl { cfGitRef = Just (T.pack r) } acc rest
      | Just r <- stripPrefix "--ref=" arg, not (null r) =
          go fl { cfGitRef = Just (T.pack r) } acc rest
    go _  _   (bad@('-' : _)       : _)    = Left ("unknown flag: " <> T.pack bad)
    go fl acc (t                   : rest) = go fl (T.pack t : acc) rest

parseColorArg :: String -> Either Text ColorMode
parseColorArg v = case parseColorMode (T.pack v) of
  Just cm -> Right cm
  Nothing -> Left ("invalid --color mode '" <> T.pack v <> "' (expected always, auto, or never)")

mkSearchAct :: SourceScope -> Maybe ColorMode -> Bool -> [Text] -> CliAction
mkSearchAct ScopeDefault mCol incRepo terms = ActSearch mCol incRepo terms
mkSearchAct sc           mCol incRepo terms = ActSearchScoped sc mCol incRepo terms

mkInfoAct :: SourceScope -> Maybe ColorMode -> Bool -> [Text] -> CliAction
mkInfoAct ScopeDefault mCol incRepo names = ActInfo mCol incRepo names
mkInfoAct sc           mCol incRepo names = ActInfoScoped sc mCol incRepo names

parseGetArgs :: [String] -> Either Text CliAction
parseGetArgs raw = do
  (fl, pos) <- parseCommonFlags defaultCommonFlags raw
  case pos of
    [ref]       -> Right (ActGet fl ref Nothing)
    [ref, dest] -> Right (ActGet fl ref (Just (T.unpack dest)))
    []          -> Left "get / -G expects: maur get <ref> [dest]"
    _           -> Left "get / -G expects at most <ref> [dest]"

parseVoteArgs :: [String] -> Either Text CliAction
parseVoteArgs raw = do
  let (dedup, rest) = stripFlag "--dedup" raw
  (fl, pos) <- parseCommonFlags defaultCommonFlags rest
  case pos of
    [ref] -> Right (ActVote fl ref dedup)
    _     -> Left "vote expects: maur vote [--dedup] <ref>"

stripFlag :: String -> [String] -> (Bool, [String])
stripFlag flag = go False []
  where
    go found acc [] = (found, reverse acc)
    go found acc (x : xs)
      | x == flag = go True acc xs
      | otherwise = go found (x : acc) xs

parseFeedbackPostArgs :: [String] -> Either Text CliAction
parseFeedbackPostArgs = go defaultCommonFlags Nothing False Nothing False []
  where
    go fl mMsg useEd mRep res pos [] = case reverse pos of
      [ref] -> Right (ActFeedbackPost fl ref mMsg useEd mRep res)
      _     -> Left "feedback post expects: maur feedback post <ref> [-m <text>|--editor] [--reply <rkey>] [--resume]"
    go fl _ useEd mRep res pos ("-m" : msg : xs)        = go fl (Just (T.pack msg)) useEd mRep res pos xs
    go fl _ useEd mRep res pos ("--message" : msg : xs) = go fl (Just (T.pack msg)) useEd mRep res pos xs
    go fl mMsg _ mRep res pos ("--editor" : xs)         = go fl mMsg True mRep res pos xs
    go fl mMsg useEd _ res pos ("--reply" : r : xs)     = go fl mMsg useEd (Just (T.pack r)) res pos xs
    go fl mMsg useEd mRep _ pos ("--resume" : xs)       = go fl mMsg useEd mRep True pos xs
    go fl mMsg useEd mRep res pos ("--account" : a : xs)= go fl { cfAccount = Just (T.pack a) } mMsg useEd mRep res pos xs
    go fl mMsg useEd mRep res pos ("--user" : a : xs)   = go fl { cfAccount = Just (T.pack a) } mMsg useEd mRep res pos xs
    go fl mMsg useEd mRep res pos (arg : xs)
      | Just m <- stripPrefix "--message=" arg = go fl (Just (T.pack m)) useEd mRep res pos xs
      | Just r <- stripPrefix "--reply=" arg   = go fl mMsg useEd (Just (T.pack r)) res pos xs
      | Just a <- stripPrefix "--account=" arg = go fl { cfAccount = Just (T.pack a) } mMsg useEd mRep res pos xs
      | Just d <- stripPrefix "--dir=" arg     = go fl { cfDir = Just (T.pack d) } mMsg useEd mRep res pos xs
      | "-" `isPref` arg                       = Left ("unknown feedback post flag: " <> T.pack arg)
      | otherwise                              = go fl mMsg useEd mRep res (T.pack arg : pos) xs

parseFeedbackSetupArgs :: [String] -> Either Text CliAction
parseFeedbackSetupArgs = go defaultCommonFlags Nothing Nothing False
  where
    go fl mTitle mTick res [] = Right (ActFeedbackSetup fl mTitle mTick res)
    go fl mTitle mTick _ ("--resume" : xs)            = go fl mTitle mTick True xs
    go fl _ mTick res ("--title" : t : xs)            = go fl (Just (T.pack t)) mTick res xs
    go fl mTitle _ res ("--ticket" : tk : xs)         = go fl mTitle (Just (T.pack tk)) res xs
    go fl mTitle mTick res ("--dir" : d : xs)         = go fl { cfDir = Just (T.pack d) } mTitle mTick res xs
    go fl mTitle mTick res ("--account" : a : xs)     = go fl { cfAccount = Just (T.pack a) } mTitle mTick res xs
    go fl mTitle mTick res ("--user" : a : xs)        = go fl { cfAccount = Just (T.pack a) } mTitle mTick res xs
    go fl mTitle mTick res (arg : xs)
      | Just t  <- stripPrefix "--title=" arg   = go fl (Just (T.pack t)) mTick res xs
      | Just tk <- stripPrefix "--ticket=" arg  = go fl mTitle (Just (T.pack tk)) res xs
      | Just d  <- stripPrefix "--dir=" arg     = go fl { cfDir = Just (T.pack d) } mTitle mTick res xs
      | Just a  <- stripPrefix "--account=" arg = go fl { cfAccount = Just (T.pack a) } mTitle mTick res xs
      | otherwise                               = Left ("unknown feedback setup argument: " <> T.pack arg)

parseInitArgs :: InitOpts -> [String] -> Either Text CliAction
parseInitArgs opts []
  | ioKbuildOnly opts && ioPkgbuildOnly opts =
      Left "init: --kbuild-only and --pkgbuild-only are mutually exclusive"
  | ioKbuildOnly opts && ioAur opts =
      Left "init: --aur requires PKGBUILD + .SRCINFO (incompatible with --kbuild-only)"
  | otherwise = Right (ActInit opts)
parseInitArgs opts ("--here" : xs)           = parseInitArgs opts { ioHere = True } xs
parseInitArgs opts ("--kbuild-only" : xs)    = parseInitArgs opts { ioKbuildOnly = True } xs
parseInitArgs opts ("--pkgbuild-only" : xs)  = parseInitArgs opts { ioPkgbuildOnly = True } xs
parseInitArgs opts ("--local-only" : xs)     = parseInitArgs opts { ioLocalOnly = True } xs
parseInitArgs opts ("--no-feedback" : xs)    = parseInitArgs opts { ioNoFeedback = True } xs
parseInitArgs opts ("--no-tangled" : xs)     = parseInitArgs opts { ioNoTangled = True } xs
parseInitArgs opts ("--aur" : xs)            = parseInitArgs opts { ioAur = True } xs
parseInitArgs opts ("--github" : xs)         = parseInitArgs opts { ioGithub = True } xs
parseInitArgs opts ("--github-repo" : r : xs)= parseInitArgs opts { ioGithub = True, ioGithubRepo = Just (T.pack r) } xs
parseInitArgs opts ("--private" : xs)        = parseInitArgs opts { ioPrivate = True } xs
parseInitArgs opts ("--knot" : k : xs)       = parseInitArgs opts { ioKnot = Just (T.pack k) } xs
parseInitArgs opts ("--description" : d : xs)= parseInitArgs opts { ioDescription = Just (T.pack d) } xs
parseInitArgs opts ("--account" : a : xs)    = parseInitArgs opts { ioCommon = (ioCommon opts) { cfAccount = Just (T.pack a) } } xs
parseInitArgs opts ("--user" : a : xs)       = parseInitArgs opts { ioCommon = (ioCommon opts) { cfAccount = Just (T.pack a) } } xs
parseInitArgs opts (arg : xs)
  | Just r <- stripPrefix "--github=" arg      = parseInitArgs opts { ioGithub = True, ioGithubRepo = Just (T.pack r) } xs
  | Just r <- stripPrefix "--github-repo=" arg = parseInitArgs opts { ioGithub = True, ioGithubRepo = Just (T.pack r) } xs
  | Just k <- stripPrefix "--knot=" arg        = parseInitArgs opts { ioKnot = Just (T.pack k) } xs
  | Just d <- stripPrefix "--description=" arg = parseInitArgs opts { ioDescription = Just (T.pack d) } xs
  | Just a <- stripPrefix "--account=" arg     = parseInitArgs opts { ioCommon = (ioCommon opts) { cfAccount = Just (T.pack a) } } xs
  | "-" `isPref` arg                           = Left ("unknown init option: " <> T.pack arg)
  | otherwise = case ioName opts of
      Nothing -> parseInitArgs opts { ioName = Just (T.pack arg) } xs
      Just _  -> Left "init expects at most one package name"

parsePullArgs :: [String] -> Either Text CliAction
parsePullArgs raw = do
  (fl, pos) <- parseCommonFlags defaultCommonFlags raw
  case pos of
    []          -> Right (ActPull fl Nothing Nothing)
    [ref]       -> Right (ActPull fl (Just ref) Nothing)
    [ref, dest] -> Right (ActPull fl (Just ref) (Just (T.unpack dest)))
    _           -> Left "pull expects: maur pull [<ref>] [dest]"

splitCsvTargets :: String -> [Text]
splitCsvTargets = filter (not . T.null) . map T.strip . T.splitOn "," . T.pack

parsePushArgs :: PushOpts -> [String] -> Either Text CliAction
parsePushArgs opts [] = Right (ActPush opts)
parsePushArgs opts ("--create" : xs)        = parsePushArgs opts { poCreate = True } xs
parsePushArgs opts ("--regen-srcinfo" : xs) = parsePushArgs opts { poRegenSrcInfo = True } xs
parsePushArgs opts ("--no-check" : xs)      = parsePushArgs opts { poNoCheck = True } xs
parsePushArgs opts ("--private" : xs)       = parsePushArgs opts { poPrivate = True } xs
parsePushArgs opts ("--tags" : xs)          = parsePushArgs opts { poTags = True } xs
parsePushArgs opts ("--dry-run" : xs)       = parsePushArgs opts { poDryRun = True } xs
parsePushArgs opts ("--status" : xs)        = parsePushArgs opts { poStatus = True } xs
parsePushArgs opts ("--to" : t : xs)        = parsePushArgs opts { poTargets = poTargets opts ++ splitCsvTargets t } xs
parsePushArgs opts ("--only" : t : xs)      = parsePushArgs opts { poTargets = poTargets opts ++ splitCsvTargets t } xs
parsePushArgs opts ("--remote" : t : xs)    = parsePushArgs opts { poTargets = poTargets opts ++ splitCsvTargets t } xs
parsePushArgs opts ("--dir" : d : xs)       = parsePushArgs opts { poDir = Just (T.pack d) } xs
parsePushArgs opts ("--knot" : k : xs)      = parsePushArgs opts { poKnot = Just (T.pack k) } xs
parsePushArgs opts ("--account" : a : xs)   = parsePushArgs opts { poCommon = (poCommon opts) { cfAccount = Just (T.pack a) } } xs
parsePushArgs opts ("--user" : a : xs)      = parsePushArgs opts { poCommon = (poCommon opts) { cfAccount = Just (T.pack a) } } xs
parsePushArgs opts (arg : xs)
  | Just t <- stripPrefix "--to=" arg      = parsePushArgs opts { poTargets = poTargets opts ++ splitCsvTargets t } xs
  | Just t <- stripPrefix "--only=" arg    = parsePushArgs opts { poTargets = poTargets opts ++ splitCsvTargets t } xs
  | Just t <- stripPrefix "--remote=" arg  = parsePushArgs opts { poTargets = poTargets opts ++ splitCsvTargets t } xs
  | Just d <- stripPrefix "--dir=" arg     = parsePushArgs opts { poDir = Just (T.pack d) } xs
  | Just k <- stripPrefix "--knot=" arg    = parsePushArgs opts { poKnot = Just (T.pack k) } xs
  | Just a <- stripPrefix "--account=" arg = parsePushArgs opts { poCommon = (poCommon opts) { cfAccount = Just (T.pack a) } } xs
  | otherwise                              = Left ("unknown push option: " <> T.pack arg)

parseBumpArgs :: BumpOpts -> [String] -> Either Text CliAction
parseBumpArgs opts [] = Right (ActBump opts)
parseBumpArgs opts ("--check" : xs)     = parseBumpArgs opts { boCheck = True } xs
parseBumpArgs opts ("--force" : xs)     = parseBumpArgs opts { boForce = True } xs
parseBumpArgs opts ("--dry-run" : xs)   = parseBumpArgs opts { boDryRun = True } xs
parseBumpArgs opts ("--dir" : d : xs)
  | null d    = Left "--dir requires a relative package directory"
  | otherwise = parseBumpArgs opts { boDir = Just (T.pack d) } xs
parseBumpArgs opts ("--account" : a : xs)
  | null a    = Left "--account requires a handle or DID"
  | otherwise = parseBumpArgs opts { boCommon = (boCommon opts) { cfAccount = Just (T.pack a) } } xs
parseBumpArgs opts ("--user" : a : xs)
  | null a    = Left "--user requires a handle or DID"
  | otherwise = parseBumpArgs opts { boCommon = (boCommon opts) { cfAccount = Just (T.pack a) } } xs
parseBumpArgs opts (arg : xs)
  | Just d <- stripPrefix "--dir=" arg, not (null d) =
      parseBumpArgs opts { boDir = Just (T.pack d) } xs
  | Just a <- stripPrefix "--account=" arg, not (null a) =
      parseBumpArgs opts { boCommon = (boCommon opts) { cfAccount = Just (T.pack a) } } xs
  | Just a <- stripPrefix "--user=" arg, not (null a) =
      parseBumpArgs opts { boCommon = (boCommon opts) { cfAccount = Just (T.pack a) } } xs
  | "-" `isPref` arg = Left ("unknown bump option: " <> T.pack arg)
  | otherwise = case boVersion opts of
      Nothing -> parseBumpArgs opts { boVersion = Just (T.pack arg) } xs
      Just _  -> Left "bump expects at most one target version"

parseExportArgs :: ExportOpts -> [String] -> Either Text CliAction
parseExportArgs opts [] = Right (ActExport opts)
parseExportArgs opts ("--check" : xs)  = parseExportArgs opts { eoCheck = True } xs
parseExportArgs opts ("--stdout" : xs) = parseExportArgs opts { eoStdout = True } xs
parseExportArgs opts ("--dir" : d : xs)
  | null d    = Left "--dir requires a relative package directory"
  | otherwise = parseExportArgs opts { eoDir = Just (T.pack d) } xs
parseExportArgs opts (arg : xs)
  | Just d <- stripPrefix "--dir=" arg, not (null d) =
      parseExportArgs opts { eoDir = Just (T.pack d) } xs
  | otherwise = Left ("unknown export argument: " <> T.pack arg)

parseIndexRefreshArgs :: IndexRefreshOpts -> [String] -> Either Text CliAction
parseIndexRefreshArgs opts [] = Right (ActIndex (IndexRefresh opts))
parseIndexRefreshArgs opts ("--aur" : xs)     = parseIndexRefreshArgs opts { iroAur = True } xs
parseIndexRefreshArgs opts ("--tangled" : xs) = parseIndexRefreshArgs opts { iroTangled = True } xs
parseIndexRefreshArgs opts ("--repos" : xs)   = parseIndexRefreshArgs opts { iroRepos = True } xs
parseIndexRefreshArgs opts ("--force" : xs)   = parseIndexRefreshArgs opts { iroForce = True } xs
parseIndexRefreshArgs opts ("--max-pages" : nStr : xs) =
  case reads nStr of
    [(n, "")] | n > 0 -> parseIndexRefreshArgs opts { iroMaxPages = n } xs
    _ -> Left ("--max-pages expects a positive integer, got: " <> T.pack nStr)
parseIndexRefreshArgs _ ["--max-pages"] = Left "--max-pages expects a positive integer"
parseIndexRefreshArgs opts (arg : xs)
  | Just nStr <- stripPrefix "--max-pages=" arg =
      case reads nStr of
        [(n, "")] | n > 0 -> parseIndexRefreshArgs opts { iroMaxPages = n } xs
        _ -> Left ("--max-pages expects a positive integer, got: " <> T.pack nStr)
  | otherwise = Left ("unknown index refresh option: " <> T.pack arg)

parseCompleteArgs :: CompleteFormat -> [String] -> Either Text CliAction
parseCompleteArgs fmt ("--" : ws) = Right (ActComplete fmt (map T.pack ws))
parseCompleteArgs _ ("--format" : f : rest) = do
  fmt <- parseFmt f
  parseCompleteArgs fmt rest
parseCompleteArgs fmt (arg : rest)
  | Just f <- stripPrefix "--format=" arg = do
      fmt' <- parseFmt f
      parseCompleteArgs fmt' rest
  | otherwise = Right (ActComplete fmt (map T.pack (arg : rest)))
parseCompleteArgs fmt [] = Right (ActComplete fmt [""])

parseFmt :: String -> Either Text CompleteFormat
parseFmt "plain" = Right CmpPlain
parseFmt "fish"  = Right CmpFish
parseFmt "zsh"   = Right CmpZsh
parseFmt other   = Left ("unknown __complete format: " <> T.pack other)

extractSearchInfoFlags :: [String] -> Either Text (SourceScope, Maybe ColorMode, [String])
extractSearchInfoFlags = go ScopeDefault Nothing []
  where
    go sc mCol acc [] = Right (sc, mCol, reverse acc)
    go _  mCol acc ("--tangled" : rest) = go ScopeTangledOnly mCol acc rest
    go _  mCol acc ("--aur"     : rest) = go ScopeAurOnly mCol acc rest
    go _  mCol acc ("--github"  : rest) = go ScopeGithubOnly mCol acc rest
    go sc _    acc ("--color" : v : rest) = do
      cm <- parseColorArg v
      go sc (Just cm) acc rest
    go _  _    _   ["--color"] = Left "--color requires one of: always, auto, never"
    go sc mCol acc (arg : rest)
      | Just v <- stripPrefix "--color=" arg = do
          cm <- parseColorArg v
          go sc (Just cm) acc rest
      | otherwise = go sc mCol (arg : acc) rest

extractColorFlag :: [String] -> Either Text (Maybe ColorMode, [String])
extractColorFlag = go Nothing []
  where
    go mCol acc [] = Right (mCol, reverse acc)
    go _    acc ("--color" : v : rest) = do
      cm <- parseColorArg v
      go (Just cm) acc rest
    go _    _   ["--color"] = Left "--color requires one of: always, auto, never"
    go mCol acc (arg : rest)
      | Just v <- stripPrefix "--color=" arg = do
          cm <- parseColorArg v
          go (Just cm) acc rest
      | otherwise = go mCol (arg : acc) rest

parseCleanArgs :: Bool -> Bool -> [String] -> Either Text CliAction
parseCleanArgs cleanAll dryRun [] = Right (ActClean cleanAll dryRun)
parseCleanArgs _        dryRun ("--all"     : rest) = parseCleanArgs True dryRun rest
parseCleanArgs cleanAll _      ("--dry-run" : rest) = parseCleanArgs cleanAll True rest
parseCleanArgs _        _      (bad         : _)    = Left ("unknown clean option: " <> T.pack bad)

parseShellArgs :: [String] -> Either Text CliAction
parseShellArgs raw = do
  let (fromLedger, fromBuild, rest) = stripLedgerFlags False False [] raw
  (fl, pos) <- parseCommonFlags defaultCommonFlags rest
  case pos of
    [target]        -> Right (ActShell fl fromLedger fromBuild target Nothing)
    [target, entry] -> Right (ActShell fl fromLedger fromBuild target (Just entry))
    []              -> Left "shell expects: maur shell [--from-ledger|--from-build] <pkg|dir> [entry]"
    _               -> Left "shell expects at most <pkg|dir> [entry]"
  where
    stripLedgerFlags fl fb acc [] = (fl, fb, reverse acc)
    stripLedgerFlags _  fb acc ("--from-ledger" : xs) = stripLedgerFlags True fb acc xs
    stripLedgerFlags fl _  acc ("--from-build"  : xs) = stripLedgerFlags fl True acc xs
    stripLedgerFlags fl fb acc (x : xs)               = stripLedgerFlags fl fb (x : acc) xs

parseReviewHistoryArgs :: Bool -> Bool -> Bool -> Maybe Text -> [String] -> Either Text CliAction
parseReviewHistoryArgs showPatch showPlan showBuilds mPkg [] = case mPkg of
  Just pkg -> Right (ActReviewHistory showPatch showPlan showBuilds pkg)
  Nothing  -> Left "review --history expects a package name"
parseReviewHistoryArgs _         showPlan showBuilds mPkg ("-p"       : rest) = parseReviewHistoryArgs True showPlan showBuilds mPkg rest
parseReviewHistoryArgs _         showPlan showBuilds mPkg ("--patch"  : rest) = parseReviewHistoryArgs True showPlan showBuilds mPkg rest
parseReviewHistoryArgs showPatch _        showBuilds mPkg ("--plan"   : rest) = parseReviewHistoryArgs showPatch True showBuilds mPkg rest
parseReviewHistoryArgs showPatch showPlan _          mPkg ("--builds" : rest) = parseReviewHistoryArgs showPatch showPlan True mPkg rest
parseReviewHistoryArgs _         _        _          _    (bad@('-':_) : _)   = Left ("unknown review --history option: " <> T.pack bad)
parseReviewHistoryArgs showPatch showPlan showBuilds mPkg (pkg        : rest) = case mPkg of
  Nothing -> parseReviewHistoryArgs showPatch showPlan showBuilds (Just (T.pack pkg)) rest
  Just _  -> Left "review --history expects a single package name"

parseReviewWindowArgs :: Maybe ColorMode -> [String] -> Either Text CliAction
parseReviewWindowArgs mCol (nStr : rest) =
  case reads nStr of
    [(n, "")] | n > 0 -> do
      (mCol2, remArgs) <- extractColorFlag rest
      case remArgs of
        [pkg] -> Right (ActReviewWindow (maybe mCol Just mCol2) (Just n) (T.pack pkg))
        _     -> Left "review --window expects: maur review --window <N> <pkg>"
    _ -> Left ("review --window expects a positive integer step count, got: " <> T.pack nStr)
parseReviewWindowArgs _ [] = Left "review --window expects: maur review --window <N> <pkg>"

parseReviewAnchorDiffArgs :: [String] -> Either Text CliAction
parseReviewAnchorDiffArgs rest = do
  (mCol, remArgs) <- extractColorFlag rest
  case remArgs of
    [pkg] -> Right (ActReviewWindow mCol Nothing (T.pack pkg))
    _     -> Left "review --from-anchor expects a single package name"
