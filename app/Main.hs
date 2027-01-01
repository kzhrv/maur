-- | CLI entrypoint for @maur@ — sandboxed Arch Linux AUR orchestrator on @kline@.
--
-- Bare @maur@ (no arguments) performs a full official repo (@pacman -Syu@) +
-- AUR upgrade. Supports both clean subcommands (@upgrade@, @build@, @search@,
-- @info@, @review@, @plan@, @inspect@, @config@) and @pacman@-style flags
-- (@-Syu@, @-Syyu@, @-Sua@, @-Ss@, @-Si@, @-S@, @-Q*@, @-R*@, @-U*@, @-D*@, @-F*@).
module Main (main) where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (filterM, forM, forM_, void, when)
import Data.ByteString qualified as BS
import Data.Foldable qualified as F
import Data.Int (Int64)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, partition, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Numeric (showFFloat)
import System.Directory (canonicalizePath, copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getCurrentDirectory, listDirectory, removeDirectoryRecursive)
import System.Environment (getArgs, getEnvironment, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeFileName, (</>))
import System.IO (hFlush, hIsEOF, hIsTerminalDevice, stderr, stdin, stdout)
import System.Process (CreateProcess (..), createProcess, proc, readCreateProcessWithExitCode, readProcessWithExitCode, waitForProcess)

import Kline (Closed, closed, exit, guard)
import Kline.Backend.Posix (Posix, runPosix)
import Kline.Backend.Verify (VerifySummary (..), verifyReport)
import Kline.Frontend.Check (CheckedModule (..))
import Kline.Frontend.Lower (lowerScript)
import Kline.Frontend.Meta (metaText, metaTextList)
import Kline.Frontend.Span (formatDiag)
import Kline.Hooks (loadModuleFile)

import Maur.Aur (AurPkg (..), AurRemoteRecipe (..), aurGitUrl, aurInfo, aurSearch, fetchAurRemoteRecipe, sortSearchResults)
import Maur.Bindings
  ( BindingsStore (..)
  , PkgBinding (..)
  , ReconcileStatus (..)
  , TrackingMode (..)
  , bindingSourceId
  , detectProviderSwitch
  , emptyBindingsStore
  , readBindings
  , reconcileBindings
  , removeBindings
  , renderTrackingMode
  , upsertBindings
  )
import Maur.Cache (cleanPackageCache, cleanPkgArtifacts, prepareSharedCacheMounts, resolveHostGnupgDir, seedPublicKeyring)
import Maur.Cli
  ( BumpOpts (..)
  , CliAction (..)
  , CommonFlags (..)
  , ExportOpts (..)
  , IndexOp (..)
  , IndexRefreshOpts (..)
  , InitOpts (..)
  , PushOpts (..)
  , SourceScope (..)
  , SourcesOp (..)
  , UpgradeOpts (..)
  , defaultCommonFlags
  , parseCliArgs
  )
import Maur.Export
  ( exportKbuildFile
  , isGeneratedPkgbuild
  )
import Maur.Bump
  ( ChecksumKind (..)
  , NvCheckerEntry (..)
  , NvSource (..)
  , UpstreamRelease (..)
  , compareArchVersion
  , detectPkgbuildChecksumKind
  , downloadAndVerifySources
  , parseNvCheckerToml
  , resolveGithubTagCommitOid
  , resolveUpstreamRelease
  , rewriteKbuildMeta
  , rewritePkgbuildChecksums
  , rewritePkgbuildVersion
  , rewriteSourceEntry
  , runSandboxedMakepkgRead
  , runSandboxedPrintSrcInfo
  , selectNvEntry
  , verifySrcInfoFiles
  )
import Maur.Completions (renderCompletions)
import Maur.Config
  ( ColorMode
  , MaurConfig (..)
  , ReviewArtifactMode (..)
  , SandboxPolicy (..)
  , SharedCache (..)
  , bindingsJsonFile
  , defaultMaurConfig
  , ledgerGitDir
  , listPkgCaps
  , maurVersion
  , pkgCacheDir
  , pkgCapsFile
  , renderColorMode
  , renderReviewArtifactMode
  , withAutoOptPaths
  )
import Maur.Forge
  ( ForgeKind (..)
  , GitRemote (..)
  , SyncState (..)
  , checkRemoteSyncState
  , discoverGitRemotes
  , forgeKindLabel
  , forgePushRefspec
  , forgeSupportsTags
  , forgeTargetBranch
  , remoteTangledDid
  , selectPushRemotes
  , validateAurPushRemote
  )
import Maur.Github
  ( GithubRemoteRecipe (..)
  , GithubResolvedRepo (..)
  , GithubSearchHit (..)
  , fetchGithubRemoteRecipe
  , githubFetchToken
  , githubResolve
  , githubSearch
  )
import Maur.Graph
  ( BuildPlan (..)
  , DepEnv (..)
  , PkgMeta (..)
  , PlanError (..)
  , TangledDepChoice (..)
  , UnifiedBuildPlan (..)
  , UnifiedDepEnv (..)
  , aurPkgToMeta
  , classifyTangledDepChoice
  , emptyUnifiedDepEnv
  , githubRecipeToMeta
  , planBuildOrder
  , planUnifiedBuildOrder
  , resolveDepEnv
  , tangledRecipeToMeta
  )
import Maur.Index
  ( CompleteFormat
  , IndexRefreshOutcome (..)
  , IndexSourceStats (..)
  , IndexStatusReport (..)
  , formatCompleteItem
  , formatGithubIndexRef
  , formatTangledIndexRef
  , getIndexStatus
  , recordGithubRefs
  , recordTangledRefs
  , refreshAurIndex
  , refreshReposIndex
  , refreshTangledIndex
  , runComplete
  )
import Maur.Kbuild (SourceSpec (..), defaultPkgArchivePath, packArchiveProg, parseSourceSpec, renderPkgInfo)
import Maur.Ledger
  ( BuildReceipt (..)
  , BuildStepTrace (..)
  , BuiltArchiveInfo (..)
  , LedgerRecord (..)
  , ReviewAttestation (..)
  , ReviewProvenance (..)
  , SnapshotOmitted (..)
  , WindowDiffResult (..)
  , archivePkgKey
  , commitBuildReceipt
  , computeLedgerWindowDiff
  , currentUtcIso8601
  , defaultAurProvenance
  , latestApprovedLedgerCommit
  , pkgBuildsRef
  , readBuildHistory
  , readLatestBuildMtree
  , readLedgerCommitPlanKl
  , readLedgerDiffPatch
  , readLedgerHistory
  , readLedgerPlanKl
  , setLedgerAnchor
  )
import Maur.Pacman
  ( InstalledPkg (..)
  , filterRequestedPkgFiles
  , pacmanInstallExplicitRepoProg
  , pacmanInstallRepoProg
  , pacmanPassProg
  , queryForeign
  , queryInstalled
  , queryRepoNames
  , queryRepoProvider
  , queryUnsatisfiedDeps
  , resolveRecipeOptPrefixes
  , vercmpGt
  )
import Maur.Pipeline
  ( stageFetch
  , stageFetchSource
  , stageInstallFiles
  , stageInstallIn
  , stageSync
  )
import Maur.Plan
  ( BuildStep (..)
  , CompiledBuildPlan (..)
  , applyPkgCaps
  , compileBuildPlan
  , diffCompiledPlans
  , enterPlanStepRepl
  , enterRawPlanKlRepl
  , hasPlanCapWidening
  , inspectBuiltArchives
  , runCompiledSteps
  , summarizeMtreeDiff
  )
import Maur.Recipe
  ( Recipe (..)
  , loadRecipeDir
  , recipeBaseName
  , recipeConflicts
  , recipeDepends
  , recipeDesc
  , recipeKindLabel
  , recipeMakeDepends
  , recipeOptDepends
  , recipeProvides
  , recipeSources
  , recipeValidPgpKeys
  , recipeVersion
  )
import Maur.Review
  ( PreparedBatchReview (..)
  , ReviewBatchItem (..)
  , ReviewSnapshot (..)
  , ReviewTarget (..)
  , colorizeDiff
  , commitReviewSnapshots
  , displayInPagerWith
  , listReviewedCommits
  , materializeWorktree
  , prepareBatchReviewTargetsWithSince
  , promptBatchReview
  , promptProceed
  , recordBatchLedger
  , resetReviewedCommit
  , runExternalReviewers
  , sanitizeTerminalText
  , shouldUseColor
  , verifyReviewSnapshots
  )
import Maur.Source
  ( SourceId (..)
  , TargetRef (..)
  , classifyTargetRef
  , githubCloneDir
  , mergeGitRefOverride
  , mergePkgDirOverride
  , parseTargetRef
  , renderSourceId
  , sourceKey
  , sourceWorkDir
  , tangledCloneDir
  )
import Maur.SrcInfo (ChecksumAlgo (..), DepSpec (..), SrcInfo (..), parseDepSpec, parseSrcInfo, renderDepSpec)
import Maur.SrcInfo qualified as SI
import Maur.Tangled
  ( TangledAccountEntry (..)
  , TangledAuthStatus (..)
  , TangledCoverage (..)
  , TangledCreatedRepo (..)
  , TangledError (..)
  , TangledFeedbackComment (..)
  , TangledFeedbackHint (..)
  , TangledFeedbackList (..)
  , TangledFeedbackPostResult (..)
  , TangledFeedbackResolve (..)
  , TangledFeedbackSetupResult (..)
  , TangledFeedbackTicket (..)
  , TangledRemoteRecipe (..)
  , TangledResolvedRepo (..)
  , TangledSearchHit (..)
  , TangledSearchResult (..)
  , TangledStarCounts (..)
  , TangledVoteResult (..)
  , fetchTangledRemoteRecipe
  , renderProvenance
  , renderTangledError
  , tangledAuthInteractive
  , tangledAuthStatus
  , tangledFeedbackList
  , tangledFeedbackPost
  , tangledFeedbackResolve
  , tangledFeedbackSetup
  , tangledFetchToken
  , tangledRepoCreate
  , tangledResolve
  , tangledSearch
  , tangledUnvote
  , tangledVote
  )
import Maur.Xdata
  ( XdataResult (..)
  , checkLocalDualRecipeParity
  , extractFeedbackUriRepoDid
  , parsePkgbuildXdata
  , readKbuildFeedbackMeta
  , scaffoldKbuildTemplate
  , scaffoldPkgbuildTemplate
  , scaffoldSrcInfoTemplate
  , upsertKbuildFeedbackMeta
  , upsertPkgbuildFeedbackXdata
  )
import Maur.Vcs
  ( extractGitSources
  , fetchAurSrcInfoOnline
  , isDevelPkgName
  , probeVcsSources
  , readVcsShas
  , vcsNeedsUpdate
  , writeVcsShas
  )

usage :: String
usage = unlines
  [ "maur — sandboxed Arch Linux AUR orchestrator powered by kline"
  , ""
  , "Usage:"
  , "  maur [upgrade flags]                 Full system + AUR upgrade (same as -Syu / upgrade)"
  , "  maur upgrade [flags]                 Official pacman -Syu + AUR upgrade"
  , "  maur -Syu | -Syyu | -Sua [flags]     Pacman-style full / refresh / AUR-only upgrade"
  , "  maur -S | install [flags] <ref...>   Install official, AUR, Tangled, and/or GitHub packages"
  , "  maur build [flags] <ref...>          Build AUR/Tangled/GitHub/local packages in rootless sandbox (add --install)"
  , "  maur -Ss [--tangled|--aur|--github] <q...> Search official repos + AUR + Tangled + GitHub"
  , "  maur search [--tangled|--aur|--github] <q...> Search AUR, Tangled, and/or GitHub"
  , "  maur -Si | info <ref...>             Show package metadata & verified provenance"
  , "  maur -G | get <ref> [dest]           Clone an AUR, Tangled, or GitHub package repo locally"
  , "  maur auth <login|status|switch|logout|setup-git> Manage Tangled ATProto sessions & git credentials"
  , "  maur sources [list|verify|prune]     Inspect, verify, or prune local bindings.json provenance"
  , "  maur index [status|refresh]          Inspect or refresh local shell-completion package index"
  , "  maur vote [--dedup] <ref>            Explicitly star a Tangled repository on your PDS"
  , "  maur unvote <ref>                    Remove all star records for a Tangled repo on your PDS"
  , "  maur feedback [list|post|setup] ...  Inspect, post to, or set up canonical Tangled feedback threads"
  , "  maur init [<name>] [--here] [--aur] [--github[=<o/r>]] [--no-tangled] [--kbuild-only|--pkgbuild-only] [--local-only]"
  , "                                       Initialize dual KBUILD.kl + PKGBUILD package repo (Tangled / GitHub / AUR)"
  , "  maur pull [<ref>] [dest]             Fast-forward pull with hygiene checks or clone push-ready"
  , "  maur push [--to <r,...>|--only <r>] [--tags] [--status] [--dry-run] [--create] [--regen-srcinfo] [--no-check]"
  , "                                       Verify KBUILD.kl/.SRCINFO/parity/aurweb gates and sync-push across all forges"
  , "  maur bump [<ver>] [--check] [--dry-run] [--force] [--dir <d>]"
  , "                                       Discover or bump upstream version via .nvchecker.toml (GitHub/Tangled/Git)"
  , "  maur export [--check] [--stdout] [--dir <d>]"
  , "                                       Compile KBUILD.kl (with entry package) into PKGBUILD + .SRCINFO"
  , "  maur review [flags] <ref>            Inspect/diff (hiding .SRCINFO), run configured reviewers, and approve"
  , "  maur review --list                   List reviewed package commit watermarks"
  , "  maur review --history [-p] [--plan] [--builds] <pkg>"
  , "                                       Inspect approved ledger.git history (add -p diffs, --plan plan.kl, --builds receipts)"
  , "  maur review --window <N> <pkg>       Show collapsed net diff across the last N approved reviews"
  , "  maur review --from-anchor <pkg>      Show collapsed net diff from anchor/<pkg> to latest approval"
  , "  maur review --anchor <pkg>           Move anchor/<pkg> tag to latest approved ledger commit"
  , "  maur review --reset <pkg|--all>      Clear mutable reviewed commit watermarks (ledger.git preserved)"
  , "  maur config                          Show active resolved configuration (including config.kl & caps/*.kl)"
  , "  maur inspect <dir|aur/<p>|tangled|github> Statically inspect PKGBUILD/.SRCINFO or KBUILD.kl (zero execution)"
  , "  maur plan [flags] <ref|dir>          Emit canonical executable multi-entry kline plan.kl"
  , "  maur shell [flags] <ref|dir> [entry] Open interactive kline sandbox shell for a plan.kl entry"
  , "                                       (default entry: build; add --from-ledger or --from-build)"
  , "  maur fetch <ref>                     Clone/update AUR or Tangled repo inside the fetch sandbox"
  , "  maur checkupdates [--devel] [--tangled|--aur|--github] Check installed AUR, Tangled, and GitHub packages"
  , "  maur clean [--all] [--dry-run]       Remove build artifacts (or --all cached repos)"
  , "  maur pack <dir> <pkgdir> [out]       Generate .PKGINFO and pack root-owned .pkg.tar.zst"
  , "  maur completions bash|zsh|fish       Print shell completion script to stdout"
  , "  maur -v | --version | version        Print maur version"
  , "  maur -Q* | -R* | -U* | -D* | -F*     Pass-through to pacman (-R* reconciles bindings.json)"
  , ""
  , "Flags:"
  , "  --aur-only / --repo-only             Limit upgrade to AUR/Tangled or official repos"
  , "  --tangled / --aur / --github         Scope search, install, upgrade, or checkupdates to one source"
  , "  --account=<handle|did>               Acting AT Protocol account for Tangled operations"
  , "  --dir=<pkg_dir> / --branch=<ref>     Explicit Tangled monorepo subdirectory or git ref override"
  , "  --devel                              Also check floating git+ VCS packages (or MAUR_DEVEL=1)"
  , "  --dry-run                            Print upgrade/install plan without executing"
  , "  --install                            Install built packages via pacman -U (for build/plan)"
  , "  --allow-net-build                    Keep network enabled during the build stage"
  , "  --no-check                           Skip check() during build"
  , "  --skip-review                        Skip interactive review prompt (does not mark reviewed)"
  , "  --force-review                       Prompt for review even when HEAD matches last review"
  , "  --since=<rev>                        Review changes since an explicit git revision (e.g. HEAD~1; read-only)"
  , "  --noconfirm                          Disable interactive prompts (refuses unreviewed diffs)"
  , "  --import-pgp-keys                    Receive validpgpkeys into isolated .gnupg during prepare"
  , "  --clean                              Wipe prior build artifacts before prepare/build"
  , "  --rebuild                            Rebuild even when an AUR package is already up-to-date"
  , "  --step                               Step through compiled plan.kl interactively (view/debug/ops/skip/grant caps)"
  , "  --color=<always|auto|never>          Color output mode for pacman and diff views (default auto)"
  , "  --sandbox-rx=<path>                  Grant extra read+exec toolchain path in Landlock (e.g. ~/.ghcup)"
  , "  --sandbox-ro=<path>                  Grant extra read-only path in Landlock (e.g. sibling repo)"
  ]

die :: Text -> IO a
die msg = do
  TIO.hPutStrLn stderr ("maur: " <> msg)
  exitWith (ExitFailure 1)

dieCode :: Int -> Text -> IO a
dieCode code msg = do
  TIO.hPutStrLn stderr ("maur: " <> msg)
  exitWith (ExitFailure code)

dieTangled :: TangledError -> IO a
dieTangled err = dieCode (tangledExitCode err) (renderTangledError err)
  where
    tangledExitCode = \case
      TangledErrInvalid {}      -> 2
      TangledErrAuth {}         -> 3
      TangledErrNotFound {}     -> 4
      TangledErrProvenance {}   -> 6
      TangledErrForbidden {}    -> 7
      TangledErrMaybeWritten {} -> 8
      TangledErrMissingHelper {}-> 1
      TangledErrOther {}        -> 1

effectiveSources :: SourceScope -> MaurConfig -> [Text]
effectiveSources ScopeAurOnly     _   = ["aur"]
effectiveSources ScopeTangledOnly _   = ["tangled"]
effectiveSources ScopeGithubOnly  _   = ["github"]
effectiveSources ScopeDefault     cfg = cfgSources cfg

isTangledTargetRef :: TargetRef -> Bool
isTangledTargetRef RefTangledDid {}   = True
isTangledTargetRef RefTangledNamed {} = True
isTangledTargetRef RefTangledUrl {}   = True
isTangledTargetRef _                  = False

isGithubTargetRef :: TargetRef -> Bool
isGithubTargetRef RefGithub {} = True
isGithubTargetRef _            = False

exitInt :: Int -> IO a
exitInt 0 = exitWith ExitSuccess
exitInt c = exitWith (ExitFailure c)

-- | Execute a @kline@ stage in an isolated child (preserving in-process
-- syscall fusion + @execve@ vanishing inside the child) and return its exit
-- code cleanly to @maur@.
runStage :: Closed Posix -> IO Int
runStage stage = runPosix [] (closed (guard stage >> exit 0))

applyCommonFlags :: CommonFlags -> MaurConfig -> MaurConfig
applyCommonFlags fl cfg =
  let sp0 = cfgSandbox cfg
  in cfg
    { cfgSandbox     = sp0
        { spOfflineBuild = if cfAllowNetBuild fl then False else spOfflineBuild sp0
        , spExtraRxPaths = nub (spExtraRxPaths sp0 ++ cfSandboxRx fl)
        , spExtraRoPaths = nub (spExtraRoPaths sp0 ++ cfSandboxRo fl)
        }
    , cfgRunCheck      = if cfNoCheck fl then False else cfgRunCheck cfg
    , cfgSkipReview    = cfSkipReview fl
    , cfgForceReview   = cfForceReview fl
    , cfgNoConfirm     = cfNoConfirm fl
    , cfgDevel         = cfgDevel cfg || cfDevel fl
    , cfgImportPgpKeys = cfgImportPgpKeys cfg || cfImportPgpKeys fl
    , cfgCleanBuild    = cfgCleanBuild cfg || cfCleanBuild fl
    , cfgRebuild       = cfRebuild fl
    , cfgStep          = cfStep fl
    , cfgColor         = fromMaybe (cfgColor cfg) (cfColor fl)
    , cfgTangledAccount = case cfAccount fl of
        Just a  -> Just a
        Nothing -> cfgTangledAccount cfg
    }

ensureWorkDirs :: MaurConfig -> IO ()
ensureWorkDirs cfg = do
  createDirectoryIfMissing True (cfgCacheDir cfg </> "packages")
  createDirectoryIfMissing True (cfgCacheDir cfg </> "packages" </> "tangled")
  createDirectoryIfMissing True (cfgCacheDir cfg </> "packages" </> "github")
  createDirectoryIfMissing True (cfgCacheDir cfg </> "work")
  createDirectoryIfMissing True (cfgStateDir cfg </> "reviewed")
  createDirectoryIfMissing True (cfgStateDir cfg </> "vcs")

partitionDirs :: [Text] -> IO ([Text], [Text])
partitionDirs = go [] []
  where
    go ds ns [] = pure (reverse ds, reverse ns)
    go ds ns (t : ts) = do
      isD <- doesDirectoryExist (T.unpack t)
      if isD
        then go (t : ds) ns ts
        else go ds (t : ns) ts

promptConfirmDefaultNo :: Text -> IO Bool
promptConfirmDefaultNo msg = do
  isTty <- hIsTerminalDevice stdin
  if not isTty
    then pure False
    else do
      TIO.putStr (":: " <> msg <> " [y/N] ")
      hFlush stdout
      eof <- hIsEOF stdin
      if eof
        then TIO.putStrLn "" >> pure False
        else do
          ans <- T.toLower . T.strip <$> TIO.getLine
          pure (ans `elem` ["y", "yes"])

-- ---------------------------------------------------------------------------
-- Native unified batch review & approve-only Checkpoint 1 (refs/heads/pkg/<base>)

recordBatchLedgerLogged
  :: MaurConfig
  -> Text
  -> PreparedBatchReview
  -> Map Text [ReviewAttestation]
  -> IO ()
recordBatchLedgerLogged cfg modeLabel pbr atts = do
  eRes <- recordBatchLedger cfg modeLabel pbr atts
  case eRes of
    Right () -> pure ()
    Left err -> TIO.hPutStrLn stderr ("maur: warning: failed committing review ledger: " <> err)

-- | Execute native batch review (Checkpoint 1):
-- 1. Snapshot all target repos with TOCTOU SHA-256 verification and compile
--    each canonical @plan.kl@ + @plan_delta@.
-- 2. Execute any configured external @reviewer@/@reviewers@ commands directly
--    over raw unified diff stdin with O(1) @ledger.git@ attestation cache reuse.
-- 3. Display the unified colorized scrollable batch diff in the pager and
--    run the fail-closed 3-tier prompt (automatically downgrading to @[y/N]@
--    if @plan_delta@ widens capabilities).
-- 4. Approve-only: on decline, tamper, or @--since@ replay, NOTHING is
--    committed to @ledger.git@ and no review watermarks advance.
--
-- Returns 'True' if changed package(s) were freshly reviewed and approved.
runNativeBatchReview
  :: MaurConfig
  -> Maybe Text         -- ^ Optional explicit @--since=<rev>@ range override (read-only)
  -> [(Text, FilePath)]
  -> IO Bool
runNativeBatchReview cfg mSince pkgPairs = do
  let targets = [ReviewTarget base dir "" defaultAurProvenance | (base, dir) <- pkgPairs]
  (fresh, _) <- runNativeBatchReviewTargets cfg mSince targets
  pure fresh

runNativeBatchReviewTargets
  :: MaurConfig
  -> Maybe Text         -- ^ Optional explicit @--since=<rev>@ range override (read-only)
  -> [ReviewTarget]
  -> IO (Bool, Map Text Text)
runNativeBatchReviewTargets cfg mSince targets
  | cfgSkipReview cfg = do
      pbr <- prepareBatchReviewTargetsWithSince cfg mSince targets >>= either die pure
      let heads = Map.fromList [(rsBase s, rsHeadSha s) | s <- pbrSnapshots pbr]
      pure (False, heads)
  | otherwise = do
      pbr <- prepareBatchReviewTargetsWithSince cfg mSince targets >>= either die pure
      let heads = Map.fromList [(rsBase s, rsHeadSha s) | s <- pbrSnapshots pbr]
      if not (pbrHasChanges pbr)
        then do
          verifyReviewSnapshots cfg (pbrSnapshots pbr) >>= either die pure
          TIO.putStrLn
            ("==> All " <> T.pack (show (length targets)) <> " package(s) already reviewed (clean).")
          pure (False, heads)
        else do
          when (cfgNoConfirm cfg) $
            die "unreviewed changes under --noconfirm (pass --skip-review to bypass)"
          let changedItems = filter rbiChanged (pbrItems pbr)
              reviewers    = cfgReviewers cfg
          attsByBase <- if null reviewers
            then pure Map.empty
            else do
              TIO.putStrLn
                ("==> Running " <> T.pack (show (length reviewers))
                  <> " reviewer(s) for " <> T.pack (show (length changedItems))
                  <> " changed package(s)...")
              pairs <- forM changedItems $ \it -> do
                atts <- runExternalReviewers cfg it
                pure (rbiBase it, atts)
              pure (Map.fromList pairs)
          approved <- promptBatchReview cfg pbr attsByBase
          when (not approved) $ do
            TIO.hPutStrLn stderr
              "maur: review declined; nothing committed to ledger and no review markers advanced."
            exitWith (ExitFailure 1)
          eVerifyOrCommit <- case mSince of
            Nothing -> commitReviewSnapshots cfg (pbrSnapshots pbr)
            Just _  -> verifyReviewSnapshots cfg (pbrSnapshots pbr)
          case eVerifyOrCommit of
            Left err -> do
              TIO.hPutStrLn stderr
                ("maur: post-review verification failed (" <> err <> "); nothing committed to ledger.")
              exitWith (ExitFailure 1)
            Right () -> do
              case mSince of
                Nothing -> do
                  let modeLbl = if length targets == 1 then "interactive" else "batch"
                  recordBatchLedgerLogged cfg modeLbl pbr attsByBase
                Just _ -> pure ()
              pure (True, heads)

-- ---------------------------------------------------------------------------
-- Post-pack artifact inspection, pre-install drift gate, and Checkpoint 2
-- (refs/heads/builds/<base>)

isHighSeverityRisk :: Text -> Bool
isHighSeverityRisk f =
  "suid/sgid" `T.isPrefixOf` f || "privileged-etc:" `T.isPrefixOf` f

-- | Inspect built archives, commit Checkpoint 2 (@refs/heads/builds/\<base\>@)
-- into @ledger.git@, and apply the @review_artifact@ pre-install gate.
-- Returns 'True' when installation should proceed.
finalizeBuiltPackage
  :: MaurConfig
  -> Text                  -- ^ pkgBase
  -> Text                  -- ^ package version label
  -> CompiledBuildPlan     -- ^ reviewed plan compiled before running steps
  -> CompiledBuildPlan     -- ^ executed plan (including any mid-build @--step@ grants)
  -> [BuildStepTrace]      -- ^ per-step execution + @seccomp_unotify@ trace
  -> [FilePath]            -- ^ built @.pkg.tar.*@ archive paths
  -> Bool                  -- ^ doInstall
  -> IO Bool
finalizeBuiltPackage cfg pkgBase verLabel reviewedPlan execPlan stepTrace pkgFiles doInstall = do
  archives   <- inspectBuiltArchives pkgFiles
  ts         <- currentUtcIso8601
  mRevCommit <- latestApprovedLedgerCommit cfg pkgBase
  prevBuilds <- readBuildHistory cfg pkgBase
  let prevRiskSet = case reverse prevBuilds of
        ((_, prevBr) : _) -> Set.fromList (concatMap baiRiskFlags (brArchives prevBr))
        []                -> Set.empty
      execDelta   = diffCompiledPlans (Just (cbpPlanKl reviewedPlan)) execPlan
      drifted     = not (null execDelta)
      capWidened  = hasPlanCapWidening execDelta
      allRisks    = concatMap baiRiskFlags archives
      highRisks   = filter isHighSeverityRisk allRisks
      newRisks    = filter (`Set.notMember` prevRiskSet) allRisks

  mtreeDeltas <- fmap concat $ forM archives $ \a -> do
    mOld <- readLatestBuildMtree cfg pkgBase (archivePkgKey a)
    pure $ case mOld of
      Nothing   -> []
      Just oldM ->
        let d = summarizeMtreeDiff oldM (baiMtree a)
        in if null d then [] else [(baiName a, d)]

  let receipt = BuildReceipt
        { brTimestamp    = ts
        , brBase         = pkgBase
        , brVersion      = verLabel
        , brReviewCommit = mRevCommit
        , brPlanSha256   = cbpPlanSha256 execPlan
        , brPlanDrifted  = drifted
        , brPlanDelta    = execDelta
        , brStepTrace    = stepTrace
        , brArchives     = archives
        }

  when (not (null archives)) $ do
    eCommit <- commitBuildReceipt cfg receipt (cbpPlanKl execPlan)
    case eCommit of
      Right cSha ->
        TIO.putStrLn ("  -> Recorded build receipt: builds/" <> pkgBase <> " @ " <> T.take 12 cSha)
      Left err ->
        TIO.hPutStrLn stderr ("maur: warning: failed committing build receipt: " <> err)

  let triggerReasons :: [Text]
      triggerReasons =
        ["capability/plan drift during build" | drifted || capWidened]
          ++ ["high-severity archive flags" | not (null highRisks)]
          ++ ["new archive risk flags" | not (null newRisks) && not (null prevBuilds)]
      needsGate = case cfgReviewArtifact cfg of
        ArtifactNever   -> False
        ArtifactAlways  -> not (null archives)
        ArtifactOnDrift -> not (null triggerReasons)

  when needsGate $ do
    TIO.putStrLn ("==> Artifact inspection for " <> pkgBase <> " (" <> verLabel <> "):")
    forM_ archives $ \a ->
      TIO.putStrLn $
        "  archive : " <> baiName a
          <> " (" <> T.pack (show (baiBytes a)) <> " bytes, sha256=" <> T.take 12 (baiSha256 a) <> ")"
    when drifted $ do
      TIO.putStrLn "  plan_delta (mid-build drift):"
      forM_ execDelta (\d -> TIO.putStrLn ("    " <> d))
    when (not (null allRisks)) $ do
      TIO.putStrLn "  risk flags:"
      forM_ (nub allRisks) (\f -> TIO.putStrLn ("    ! " <> f))
    forM_ mtreeDeltas $ \(aname, diffs) -> do
      let added   = filter ("+ " `T.isPrefixOf`) diffs
          removed = filter ("- " `T.isPrefixOf`) diffs
      TIO.putStrLn $
        "  mtree delta (" <> aname <> "): +" <> T.pack (show (length added))
          <> " / -" <> T.pack (show (length removed)) <> " path(s)"
      forM_ (take 10 diffs) (\d -> TIO.putStrLn ("    " <> d))
      when (length diffs > 10) $
        TIO.putStrLn ("    ... (" <> T.pack (show (length diffs - 10)) <> " more)")

  if not doInstall
    then pure False
    else if not needsGate
      then if cfgStep cfg
        then promptProceed ("Install built archive(s) via " <> cfgSudoBin cfg <> " " <> cfgPacmanBin cfg <> " -U (" <> T.unwords (map T.pack pkgFiles) <> ")?")
        else pure True
      else if cfgNoConfirm cfg
        then if drifted || capWidened || not (null highRisks)
          then do
            TIO.hPutStrLn stderr ("maur: refusing to install " <> pkgBase <> " under --noconfirm due to artifact drift/risk flags.")
            pure False
          else pure True
        else if drifted || capWidened || not (null highRisks)
          then promptConfirmDefaultNo ("Install built archive(s) for " <> pkgBase <> " despite drift/risk flags?")
          else promptProceed ("Install built archive(s) for " <> pkgBase <> "?")

-- ---------------------------------------------------------------------------
-- VCS (--devel) update helper

checkDevelForPkg :: MaurConfig -> Text -> Text -> IO (Maybe (Map Text Text))
checkDevelForPkg cfg pkgBase localVer = do
  let workDir = pkgCacheDir cfg pkgBase
  eRecipe <- loadRecipeDir workDir
  rawSources <- case eRecipe of
    Right r -> pure (recipeSources r)
    Left _  -> do
      eRaw <- fetchAurSrcInfoOnline cfg pkgBase
      case eRaw >>= parseSrcInfo of
        Right si -> pure (siSources si)
        Left _   -> pure []
  let gitSrcs = extractGitSources rawSources
  if null gitSrcs
    then pure Nothing
    else do
      eRemote <- probeVcsSources gitSrcs
      case eRemote of
        Left err -> do
          TIO.hPutStrLn stderr ("maur: warning: --devel check skipped for " <> pkgBase <> ": " <> err)
          pure Nothing
        Right remoteShas -> do
          saved <- readVcsShas cfg pkgBase
          if vcsNeedsUpdate (Just localVer) saved remoteShas
            then pure (Just remoteShas)
            else pure Nothing

recordVcsAfterBuild :: MaurConfig -> Text -> Map Text (Map Text Text) -> IO ()
recordVcsAfterBuild cfg pkgBase preProbed =
  case Map.lookup pkgBase preProbed of
    Just shas | not (Map.null shas) -> writeVcsShas cfg pkgBase shas
    _ -> when (isDevelPkgName pkgBase) $ do
      eRecipe <- loadRecipeDir (pkgCacheDir cfg pkgBase)
      case eRecipe of
        Right r -> do
          let gitSrcs = extractGitSources (recipeSources r)
          when (not (null gitSrcs)) $ do
            eRemote <- probeVcsSources gitSrcs
            case eRemote of
              Right shas -> writeVcsShas cfg pkgBase shas
              Left _     -> pure ()
        Left _ -> pure ()

-- ---------------------------------------------------------------------------
-- Shared batch fetch -> native batch review -> topological build & receipt

executeAurPlan
  :: MaurConfig
  -> BuildPlan
  -> Set Text                  -- ^ Explicit or already-installed pkg names (do NOT mark --asdeps)
  -> Map Text (Map Text Text)  -- ^ Pre-probed VCS SHAs to persist after build
  -> Bool                      -- ^ Install via pacman -U?
  -> IO ()
executeAurPlan cfg plan keepExplicit vcsMap doInstall = do
  ensureWorkDirs cfg
  let aurOrder = bpAurOrder plan

  -- Up-front sandboxed fetch of every planned AUR pkgbase
  forM_ aurOrder $ \pkg -> do
    let base = aurPkgBase pkg
    TIO.putStrLn ("==> Fetching AUR repo: " <> base <> " (" <> aurVersion pkg <> ")")
    rc <- runStage (stageFetch cfg base)
    when (rc /= 0) (exitInt rc)

  -- Up-front native unified batch review (Checkpoint 1)
  let pkgPairs = [(aurPkgBase p, pkgCacheDir cfg (aurPkgBase p)) | p <- aurOrder]
  _ <- runNativeBatchReview cfg Nothing pkgPairs

  -- Install official repo dependencies once (before AUR builds)
  when (doInstall && not (null (bpRepoDeps plan))) $ do
    TIO.putStrLn ("==> Installing official repo dependencies: " <> T.unwords (bpRepoDeps plan))
    rc <- runStage (pacmanInstallRepoProg cfg (bpRepoDeps plan))
    when (rc /= 0) (exitInt rc)

  -- Sequential topological build -> Checkpoint 2 receipt [-> pre-install gate -> install]
  hostGnupg <- resolveHostGnupgDir
  withSudoKeepalive cfg doInstall $
    forM_ aurOrder $ \pkg -> do
      let base    = aurPkgBase pkg
          workDir = pkgCacheDir cfg base
          wanted  = Map.findWithDefault (Set.singleton (aurName pkg)) base (bpWantedByBase plan)
          asDeps  = Set.null (Set.intersection wanted keepExplicit)
                      && not (Set.member (aurName pkg) keepExplicit || Set.member base keepExplicit)
      TIO.putStrLn ("==> Building AUR package: " <> base <> " (" <> aurVersion pkg <> ")")
      TIO.putStrLn ("  -> Workdir ($WORKDIR): " <> T.pack workDir)
      when (cfgCleanBuild cfg) $ do
        removed <- cleanPkgArtifacts False workDir
        when (not (null removed)) $
          TIO.putStrLn ("  -> Cleaned " <> T.pack (show (length removed)) <> " prior build artifact(s)")
      _ <- seedPublicKeyring hostGnupg workDir
      mRecipe <- either (const Nothing) Just <$> loadRecipeDir workDir
      pkgCfg0 <- applyPkgCaps cfg base >>= either die pure
      hasCaps <- doesFileExist (pkgCapsFile cfg base)
      when hasCaps $
        TIO.putStrLn ("  -> Loaded persisted capabilities: " <> T.pack (pkgCapsFile cfg base))
      optPaths <- resolveRecipeOptPrefixes pkgCfg0 mRecipe
      let pkgCfg = withAutoOptPaths optPaths pkgCfg0
      when (not (null optPaths)) $
        TIO.putStrLn ("  -> Auto-granted /opt toolchain(s): " <> T.unwords (map T.pack optPaths))
      prepareSharedCacheMounts pkgCfg workDir
      when (maybe False (const True) (spTmpfsBuild (cfgSandbox pkgCfg))) $
        createDirectoryIfMissing True (workDir </> ".build")
      let recompile c = compileBuildPlan c base workDir mRecipe False False
      reviewedPlan <- recompile pkgCfg
      eStepRes <- runCompiledSteps (cfgStep pkgCfg) recompile (`prepareSharedCacheMounts` workDir) pkgCfg base
      case eStepRes of
        Left rc -> do
          let pgpKeys = maybe [] recipeValidPgpKeys mRecipe
          when (not (null pgpKeys) && not (cfgImportPgpKeys pkgCfg)) $
            TIO.hPutStrLn stderr
              ("maur: hint: " <> base <> " declares validpgpkeys (" <> T.unwords pgpKeys <> "); re-run with --import-pgp-keys if GPG verification failed")
          exitInt rc
        Right (finalCfg, execPlan, stepTrace) -> do
          pkgFiles <- resolveBuiltPkgFiles finalCfg workDir mRecipe wanted
          when (doInstall && null pkgFiles) $
            die ("no built package archive found in " <> T.pack workDir)
          doRunInst <- finalizeBuiltPackage finalCfg base (aurVersion pkg) reviewedPlan execPlan stepTrace pkgFiles doInstall
          when (doInstall && doRunInst) $ do
            rcInst <- runStage (stageInstallFiles finalCfg base workDir pkgFiles asDeps)
            when (rcInst /= 0) (exitInt rcInst)
          when (doInstall && not doRunInst) $ do
            TIO.hPutStrLn stderr ("maur: installation declined for " <> base <> ".")
            exitWith (ExitFailure 1)
          recordVcsAfterBuild finalCfg base vcsMap

resolveBuiltPkgFiles :: MaurConfig -> FilePath -> Maybe Recipe -> Set Text -> IO [FilePath]
resolveBuiltPkgFiles cfg workDir mRecipe wanted = do
  candidates <- resolveAllBuiltPkgFiles cfg workDir mRecipe
  pure (filterRequestedPkgFiles wanted candidates)

resolveAllBuiltPkgFiles :: MaurConfig -> FilePath -> Maybe Recipe -> IO [FilePath]
resolveAllBuiltPkgFiles cfg workDir mRecipe = do
  let maurList = workDir </> ".maur-packagelist"
  hasMaurList <- doesFileExist maurList
  candidates <- if hasMaurList
    then filter (not . null) . lines . T.unpack <$> TIO.readFile maurList
    else case mRecipe of
      Just (NativeKbuild _ _) -> do
        entries <- sort <$> listDirectory workDir
        pure [workDir </> f | f <- entries, ".pkg.tar" `isInfixOf` f, not (".sig" `isSuffixOf` f)]
      _ -> do
        eOut <- runSandboxedMakepkgRead cfg workDir ["--packagelist"]
        pure $ case eOut of
          Right out -> filter (not . null) (lines (T.unpack out))
          Left _    -> []
  filterM doesFileExist candidates

filterUpToDateAur :: MaurConfig -> Map Text Text -> Map Text AurPkg -> [Text] -> IO [Text]
filterUpToDateAur cfg installedMap aurMap targets
  | cfgRebuild cfg = pure targets
  | otherwise = fmap concat $ mapM checkOne targets
  where
    checkOne nm = case (Map.lookup nm installedMap, Map.lookup nm aurMap) of
      (Just localVer, Just ap) -> do
        newer <- vercmpGt (aurVersion ap) localVer
        if newer
          then pure [nm]
          else do
            TIO.putStrLn ("warning: " <> nm <> "-" <> localVer <> " is up to date -- skipping (use --rebuild to force)")
            pure []
      _ -> pure [nm]

-- | Refresh an active @sudo@ credential ticket in the background during long
-- multi-package builds (interactive TTY + @sudo@ only; never prompts).
withSudoKeepalive :: MaurConfig -> Bool -> IO a -> IO a
withSudoKeepalive cfg doInstall action
  | not doInstall || cfgSudoBin cfg /= "sudo" || cfgNoConfirm cfg = action
  | otherwise = do
      isTty <- hIsTerminalDevice stdin
      if not isTty
        then action
        else bracket (forkIO keepaliveLoop) killThread (const action)
  where
    keepaliveLoop = do
      threadDelay (240 * 1000000)
      (ec, _, _) <- readProcessWithExitCode "sudo" ["-n", "-v"] ""
      when (ec == ExitSuccess) keepaliveLoop

-- ---------------------------------------------------------------------------
-- Tangled helpers (resolution, search, info, get, auth, sources, unified plan)

resolveTangledTarget :: MaurConfig -> CommonFlags -> Text -> IO TangledResolvedRepo
resolveTangledTarget cfg fl target = do
  parsed <- either (dieCode 2) pure (parseTargetRef target)
  let (inlineDir, inlineRef) = case parsed of
        RefTangledDid _ d r     -> (d, r)
        RefTangledNamed _ _ d r -> (d, r)
        RefTangledUrl _ d r     -> (d, r)
        _                       -> ("", Nothing)
  _ <- either (dieCode 2) pure (mergePkgDirOverride inlineDir (cfDir fl))
  _ <- either (dieCode 2) pure (mergeGitRefOverride inlineRef (cfGitRef fl))
  repo <- tangledResolve cfg target (cfDir fl) (cfGitRef fl) >>= either dieTangled pure
  recordTangledRefs cfg (maybeToList (trrOwnerHandle repo >>= \h -> formatTangledIndexRef h (trrSlug repo) (trrPkgDir repo)))
  pure repo

tangledTrackingModeFor :: Maybe Text -> TangledResolvedRepo -> TrackingMode
tangledTrackingModeFor Nothing _ = TrackDefaultBranch
tangledTrackingModeFor (Just r) repo
  | Just r == trrDefaultBranch repo = TrackDefaultBranch
  | T.length r >= 40 && T.all (\c -> c `elem` ("0123456789abcdefABCDEF" :: String)) r = TrackCommit
  | otherwise = TrackBranch

resolveGithubTarget :: MaurConfig -> CommonFlags -> Text -> IO GithubResolvedRepo
resolveGithubTarget cfg fl target = do
  parsed <- either (dieCode 2) pure (parseTargetRef target)
  case parsed of
    RefGithub owner repo inlineDir inlineRef -> do
      dir  <- either (dieCode 2) pure (mergePkgDirOverride inlineDir (cfDir fl))
      mRef <- either (dieCode 2) pure (mergeGitRefOverride inlineRef (cfGitRef fl))
      res <- githubResolve owner repo dir mRef >>= either die pure
      recordGithubRefs cfg (maybeToList (formatGithubIndexRef (ghrOwner res) (ghrRepo res) (ghrPkgDir res)))
      pure res
    _ -> dieCode 2 ("expected a GitHub reference (github/<owner>/<repo>, gh:<owner>/<repo>, or https://github.com/...), got: " <> target)

githubTrackingModeFor :: Maybe Text -> GithubResolvedRepo -> TrackingMode
githubTrackingModeFor Nothing _ = TrackDefaultBranch
githubTrackingModeFor (Just r) repo
  | r == ghrDefaultBranch repo = TrackDefaultBranch
  | T.length r >= 40 && T.all (\c -> c `elem` ("0123456789abcdefABCDEF" :: String)) r = TrackCommit
  | otherwise = TrackBranch

printGithubInfo :: GithubRemoteRecipe -> IO ()
printGithubInfo rec = do
  let r = ghmResolved rec
  TIO.putStrLn ("Source      : github")
  TIO.putStrLn ("Repo        : " <> ghrOwner r <> "/" <> ghrRepo r <> " (repo_id=" <> ghrRepoId r <> ", owner_id=" <> ghrOwnerId r <> ")")
  when (not (T.null (ghrPkgDir r))) $
    TIO.putStrLn ("Pkg Dir     : " <> ghrPkgDir r)
  TIO.putStrLn ("Ref/Commit  : " <> ghrResolvedRef r <> " @ " <> T.take 12 (ghrCommitOid r))
  TIO.putStrLn ("Stars       : " <> T.pack (show (ghrStars r)))
  TIO.putStrLn ("Recipe      : " <> ghmKind rec)
  TIO.putStrLn ("PackageBase : " <> ghmPkgBase rec)
  TIO.putStrLn ("Packages    : " <> T.unwords (ghmPkgNames rec))
  TIO.putStrLn ("Version     : " <> ghmVersion rec)
  TIO.putStrLn ("Description : " <> ghmDesc rec)
  TIO.putStrLn ("URL         : " <> fromMaybe (ghrHtmlUrl r) (ghmUrl rec))
  TIO.putStrLn ("Depends     : " <> T.unwords (map renderDepSpec (ghmDepends rec)))
  TIO.putStrLn ("MakeDepends : " <> T.unwords (map renderDepSpec (ghmMakeDepends rec)))
  when (not (null (ghmProvides rec))) $
    TIO.putStrLn ("Provides    : " <> T.unwords (ghmProvides rec))
  when (not (null (ghmConflicts rec))) $
    TIO.putStrLn ("Conflicts   : " <> T.unwords (ghmConflicts rec))
  when (not (null (ghmOptDepends rec))) $
    TIO.putStrLn ("OptDepends  : " <> T.intercalate "; " (ghmOptDepends rec))
  when (maybe False (const True) (ghmFeedbackUri rec)) $
    TIO.putStrLn ("Feedback    : " <> fromMaybe "" (ghmFeedbackUri rec))
  forM_ (ghmParityWarnings rec) $ \w ->
    TIO.putStrLn ("Warning     : " <> w)
  TIO.putStrLn ""

printAurRemoteInfo :: AurRemoteRecipe -> IO ()
printAurRemoteInfo rec = do
  TIO.putStrLn ("Source      : aur")
  TIO.putStrLn ("Recipe      : " <> armKind rec)
  TIO.putStrLn ("PackageBase : " <> armPkgBase rec)
  TIO.putStrLn ("Packages    : " <> T.unwords (armPkgNames rec))
  TIO.putStrLn ("Version     : " <> armVersion rec)
  TIO.putStrLn ("Description : " <> armDesc rec)
  when (maybe False (const True) (armMaintainer rec)) $
    TIO.putStrLn ("Maintainer  : " <> fromMaybe "(orphan)" (armMaintainer rec))
  when (maybe False (const True) (armVotes rec)) $
    TIO.putStrLn ("Votes       : " <> T.pack (show (fromMaybe 0 (armVotes rec))))
  TIO.putStrLn ("URL         : " <> fromMaybe "(none)" (armUrl rec))
  TIO.putStrLn ("Depends     : " <> T.unwords (map renderDepSpec (armDepends rec)))
  TIO.putStrLn ("MakeDepends : " <> T.unwords (map renderDepSpec (armMakeDepends rec)))
  when (not (null (armProvides rec))) $
    TIO.putStrLn ("Provides    : " <> T.unwords (armProvides rec))
  when (not (null (armConflicts rec))) $
    TIO.putStrLn ("Conflicts   : " <> T.unwords (armConflicts rec))
  when (not (null (armOptDepends rec))) $
    TIO.putStrLn ("OptDepends  : " <> T.intercalate "; " (armOptDepends rec))
  when (maybe False (const True) (armFeedbackUri rec)) $
    TIO.putStrLn ("Feedback    : " <> fromMaybe "" (armFeedbackUri rec))
  forM_ (armParityWarnings rec) $ \w ->
    TIO.putStrLn ("Warning     : " <> w)
  TIO.putStrLn ""

printTangledInfo :: TangledRemoteRecipe -> IO ()
printTangledInfo rec = do
  let r = trmResolved rec
      ownerDisp = maybe (trrOwnerDid r) (\h -> h <> " (" <> trrOwnerDid r <> ")") (trrOwnerHandle r)
      starsDisp = case trrStars r of
        Just sc -> T.pack (show (tscDistinctAuthors sc)) <> " distinct (" <> T.pack (show (tscRawCount sc)) <> " raw)"
        Nothing -> "(unavailable)"
  TIO.putStrLn ("Source      : tangled")
  TIO.putStrLn ("Repo DID    : " <> trrRepoDid r)
  TIO.putStrLn ("Knot        : " <> trrKnotHost r <> " (" <> trrKnotUrl r <> ")")
  TIO.putStrLn ("Owner       : " <> ownerDisp)
  TIO.putStrLn ("Slug        : " <> trrSlug r)
  when (not (T.null (trrPkgDir r))) $
    TIO.putStrLn ("Pkg Dir     : " <> trrPkgDir r)
  TIO.putStrLn ("Provenance  : " <> renderProvenance (trrProvenance r))
  TIO.putStrLn ("Ref/Commit  : " <> fromMaybe "(unknown)" (trrResolvedRef r) <> " @ " <> maybe "(unknown)" (T.take 12) (trrCommitOid r))
  TIO.putStrLn ("Stars       : " <> starsDisp)
  TIO.putStrLn ("Recipe      : " <> trmKind rec)
  TIO.putStrLn ("PackageBase : " <> trmPkgBase rec)
  TIO.putStrLn ("Packages    : " <> T.unwords (trmPkgNames rec))
  TIO.putStrLn ("Version     : " <> trmVersion rec)
  TIO.putStrLn ("Description : " <> trmDesc rec)
  TIO.putStrLn ("URL         : " <> fromMaybe "(none)" (trmUrl rec))
  TIO.putStrLn ("Depends     : " <> T.unwords (map renderDepSpec (trmDepends rec)))
  TIO.putStrLn ("MakeDepends : " <> T.unwords (map renderDepSpec (trmMakeDepends rec)))
  when (maybe False (const True) (trmFeedbackUri rec)) $
    TIO.putStrLn ("Feedback    : " <> fromMaybe "" (trmFeedbackUri rec))
  forM_ (trmParityWarnings rec) $ \w ->
    TIO.putStrLn ("Warning     : " <> w)
  TIO.putStrLn ""

spawnAsync :: IO a -> IO (IO a)
spawnAsync act = do
  mv <- newEmptyMVar
  _ <- forkIO (try @SomeException act >>= putMVar mv)
  pure (takeMVar mv >>= either throwIO pure)

runSearchAction :: MaurConfig -> SourceScope -> Maybe ColorMode -> Bool -> [Text] -> IO ()
runSearchAction cfg0 scope mCol includeRepo qs = do
  let cfg  = cfg0 { cfgColor = fromMaybe (cfgColor cfg0) mCol }
      srcs = effectiveSources scope cfg
  when includeRepo $ do
    _ <- runStage (pacmanPassProg cfg False ("-Ss" : map T.unpack qs))
    pure ()
  let q = T.unwords qs
      wantAur     = "aur" `elem` srcs
      wantTangled = "tangled" `elem` srcs
      wantGithub  = "github" `elem` srcs

  -- Launch all enabled remote forge queries concurrently (safe on -V0 RTS
  -- because child subprocess pipes multiplex via GHC's non-blocking IO manager).
  mWaitAur <- if wantAur
    then Just <$> spawnAsync ((,) <$> (either (const Map.empty) id <$> queryInstalled cfg) <*> aurSearch cfg q)
    else pure Nothing
  mWaitTangled <- if wantTangled
    then
      let zq  = q <> " file:(^|/)(PKGBUILD|KBUILD\\.kl)$"
          fbs = [q <> " file:(^|/)PKGBUILD$", q <> " file:(^|/)KBUILD\\.kl$"]
      in Just <$> spawnAsync (tangledSearch cfg zq fbs 10)
    else pure Nothing
  mWaitGithub <- if wantGithub
    then Just <$> spawnAsync (githubSearch q)
    else pure Nothing

  -- Print results in deterministic AUR -> Tangled -> GitHub order as each completes
  forM_ mWaitAur $ \awaitAur -> do
    (installedMap, eAur) <- awaitAur
    pkgs <- sortSearchResults q <$> either die pure eAur
    forM_ pkgs $ \p -> do
      let instTag = case Map.lookup (aurName p) installedMap of
            Nothing -> ""
            Just lv
              | lv == aurVersion p -> " [Installed]"
              | otherwise          -> " [Installed: " <> lv <> "]"
          ood = maybe "" (\_ -> " [Out-of-Date]") (aurOutOfDate p)
          pop = T.pack (show (fromIntegral (round (aurPopularity p * 100) :: Int) / (100.0 :: Double)))
      TIO.putStrLn $
        "aur/" <> aurName p <> " " <> aurVersion p
          <> " (+" <> T.pack (show (aurVotes p)) <> " " <> pop <> ")"
          <> ood <> instTag
      when (not (T.null (aurDesc p))) $
        TIO.putStrLn ("    " <> aurDesc p)

  forM_ mWaitTangled $ \awaitTangled -> do
    eSr <- awaitTangled
    case eSr of
      Left err@(TangledErrAuth _ _) | scope /= ScopeTangledOnly ->
        TIO.hPutStrLn stderr ("note: Tangled search skipped (" <> renderTangledError err <> ")")
      Left err@(TangledErrMissingHelper _) | scope /= ScopeTangledOnly ->
        TIO.hPutStrLn stderr ("note: Tangled search skipped (" <> renderTangledError err <> ")")
      Left err -> dieTangled err
      Right sr -> do
        recordTangledRefs cfg
          (mapMaybe (\h -> formatTangledIndexRef (tshOwnerHandle h) (tshSlug h) (tshPkgDir h)) (tsrHits sr))
        forM_ (tsrHits sr) $ \h -> do
          let dirPart = if T.null (tshPkgDir h) then "" else "//" <> tshPkgDir h
              recipes = T.intercalate "+" (tshRecipeFiles h)
          TIO.putStrLn $
            "tangled/" <> tshOwnerHandle h <> "/" <> tshSlug h <> dirPart
              <> " [" <> recipes <> "] (+" <> T.pack (show (tshStars h)) <> ") "
              <> tshRepoDid h
          when (maybe False (not . T.null) (tshDescription h)) $
            TIO.putStrLn ("    " <> fromMaybe "" (tshDescription h))
        case tsrCoverage sr of
          CovComplete -> pure ()
          CovCapped ->
            TIO.hPutStrLn stderr "warning: Tangled search coverage was capped (hit page budget); refine query for complete results."
          CovErrorPartial ->
            TIO.hPutStrLn stderr "warning: Tangled search returned partial results due to an upstream error."

  forM_ mWaitGithub $ \awaitGithub -> do
    eGh <- awaitGithub
    case eGh of
      Left err | scope /= ScopeGithubOnly ->
        TIO.hPutStrLn stderr ("note: GitHub search skipped (" <> err <> ")")
      Left err -> die err
      Right (hits, usedCode) -> do
        recordGithubRefs cfg
          (mapMaybe (\h -> formatGithubIndexRef (gshOwner h) (gshRepo h) (gshPkgDir h)) hits)
        forM_ hits $ \h -> do
          let dirPart = if T.null (gshPkgDir h) then "" else "//" <> gshPkgDir h
              recipes = T.intercalate "+" (gshRecipeFiles h)
          TIO.putStrLn $
            "github/" <> gshOwner h <> "/" <> gshRepo h <> dirPart
              <> " [" <> recipes <> "] (+" <> T.pack (show (gshStars h)) <> ")"
          when (maybe False (not . T.null) (gshDescription h)) $
            TIO.putStrLn ("    " <> fromMaybe "" (gshDescription h))
        when (not usedCode) $
          TIO.hPutStrLn stderr "note: GitHub search ran anonymously against repositories (set GH_TOKEN or run `gh auth login` for KBUILD.kl/.SRCINFO code search)."

runInfoAction :: MaurConfig -> SourceScope -> Maybe ColorMode -> Bool -> [Text] -> IO ()
runInfoAction cfg0 scope mCol includeRepo rawNames = do
  let cfg      = cfg0 { cfgColor = fromMaybe (cfgColor cfg0) mCol }
      srcs     = effectiveSources scope cfg
  bindings <- either (const emptyBindingsStore) id <$> readBindings cfg
  let (tangledRefs, rest1) = partition isTangledSyntax rawNames
      (githubRefs, nonForge) = partition isGithubSyntax rest1
  when (not (null tangledRefs)) $
    forM_ tangledRefs $ \tref -> do
      repo <- resolveTangledTarget cfg defaultCommonFlags tref
      rec  <- fetchTangledRemoteRecipe cfg repo >>= either die pure
      printTangledInfo rec
  when (not (null githubRefs)) $
    forM_ githubRefs $ \gref -> do
      repo <- resolveGithubTarget cfg defaultCommonFlags gref
      rec  <- fetchGithubRemoteRecipe cfg repo >>= either die pure
      printGithubInfo rec
  let (explAur, bareNames) = partition ("aur/" `T.isPrefixOf`) nonForge
      aurExplicitNames = map (T.drop 4) explAur
      -- Check if bare names are bound to Tangled or GitHub in bindings.json
      (boundTangled, bareAfterT) =
        if "tangled" `elem` srcs
          then partition (\nm -> maybe False (\b -> pbSourceKind b == "tangled") (Map.lookup nm (bsPackages bindings))) bareNames
          else ([], bareNames)
      (boundGithub, remainingBare) =
        partition (\nm -> maybe False (\b -> pbSourceKind b == "github") (Map.lookup nm (bsPackages bindings))) bareAfterT
  forM_ boundTangled $ \nm ->
    case Map.lookup nm (bsPackages bindings) of
      Just b | Just rdid <- pbRepoDid b -> do
        let dirArg = if T.null (pbPkgDir b) then Nothing else Just (pbPkgDir b)
        repo <- tangledResolve cfg rdid dirArg (pbTrackedRef b) >>= either dieTangled pure
        rec  <- fetchTangledRemoteRecipe cfg repo >>= either die pure
        printTangledInfo rec
      _ -> pure ()
  forM_ boundGithub $ \nm ->
    case Map.lookup nm (bsPackages bindings) of
      Just b | Just o <- pbOwnerHandle b, Just r <- pbSlug b -> do
        repo <- githubResolve o r (pbPkgDir b) (pbTrackedRef b) >>= either die pure
        rec  <- fetchGithubRemoteRecipe cfg repo >>= either die pure
        printGithubInfo rec
      _ -> pure ()
  (repoNames, aurBare) <- if includeRepo
    then do
      repoSet <- queryRepoNames cfg >>= either die pure
      pure (partition (`Set.member` repoSet) remainingBare)
    else pure ([], remainingBare)
  when (not (null repoNames)) $ do
    _ <- runStage (pacmanPassProg cfg False ("-Si" : map T.unpack repoNames))
    pure ()
  let allAur = aurExplicitNames ++ (if "aur" `elem` srcs then aurBare else [])
  when (not (null allAur)) $ do
    pkgs <- aurInfo cfg allAur >>= either die pure
    when (null pkgs && null repoNames && null tangledRefs && null githubRefs && null boundTangled && null boundGithub) (die "no matching packages found")
    forM_ pkgs $ \p -> do
      TIO.putStrLn ("Name        : " <> aurName p)
      TIO.putStrLn ("PackageBase : " <> aurPkgBase p)
      TIO.putStrLn ("Version     : " <> aurVersion p)
      TIO.putStrLn ("Description : " <> aurDesc p)
      TIO.putStrLn ("Maintainer  : " <> fromMaybe "(orphan)" (aurMaintainer p))
      TIO.putStrLn ("URL         : " <> fromMaybe "(none)" (aurUrl p))
      TIO.putStrLn ("Depends     : " <> T.unwords (map renderDepSpec (aurDepends p)))
      TIO.putStrLn ("MakeDepends : " <> T.unwords (map renderDepSpec (aurMakeDepends p)))
      TIO.putStrLn ""

runGetAction :: MaurConfig -> CommonFlags -> Text -> Maybe FilePath -> IO ()
runGetAction cfg0 fl rawRef mDest = do
  let cfg = applyCommonFlags fl cfg0
  parsed <- either (dieCode 2) pure (parseTargetRef rawRef)
  case parsed of
    RefAur nm -> cloneAur nm
    RefBare nm -> cloneAur nm
    RefGithub {} -> do
      repo <- resolveGithubTarget cfg fl rawRef
      let dest = fromMaybe (T.unpack (ghrRepo repo)) mDest
      TIO.putStrLn ("==> Cloning GitHub repo " <> ghrOwner repo <> "/" <> ghrRepo repo <> " (repo_id=" <> ghrRepoId repo <> ") -> " <> T.pack dest)
      (ec, _, err) <- readProcessWithExitCode "git" ["clone", T.unpack (ghrGitUrl repo), dest] ""
      when (ec /= ExitSuccess) (die ("git clone failed: " <> T.strip (T.pack err)))
      (ecCo, _, errCo) <- readProcessWithExitCode "git" ["-C", dest, "checkout", "--quiet", T.unpack (ghrCommitOid repo)] ""
      when (ecCo /= ExitSuccess) (TIO.hPutStrLn stderr ("maur: warning: could not checkout " <> ghrCommitOid repo <> ": " <> T.strip (T.pack errCo)))
      TIO.putStrLn ("  -> Provenance: repo_id=" <> ghrRepoId repo <> " owner_id=" <> ghrOwnerId repo
        <> " (" <> ghrOwner repo <> "/" <> ghrRepo repo
        <> (if T.null (ghrPkgDir repo) then "" else "//" <> ghrPkgDir repo)
        <> " @ " <> T.take 12 (ghrCommitOid repo) <> ")")
    _ | isTangledTargetRef parsed -> do
      repo <- resolveTangledTarget cfg fl rawRef
      let dest = fromMaybe (T.unpack (trrSlug repo)) mDest
      TIO.putStrLn ("==> Cloning Tangled repo " <> trrRepoDid repo <> " (" <> trrSlug repo <> ") -> " <> T.pack dest)
      let cloneArgs =
            if trrVisibility repo /= "public"
              then
                let kh      = trrKnotHost repo
                    scheme  = if "127.0.0.1" `T.isPrefixOf` kh || "localhost" `T.isPrefixOf` kh then "http" else "https"
                    credKey = "credential." <> scheme <> "://" <> kh <> ".helper"
                    helper  = "!" <> cfgTangledHelper cfg <> " git-credential"
                in ["-c", T.unpack (credKey <> "="), "-c", T.unpack (credKey <> "=" <> helper), "clone", T.unpack (trrGitUrl repo), dest]
              else ["clone", T.unpack (trrGitUrl repo), dest]
      cloneEnv <- case cfgTangledAccount cfg of
        Nothing  -> pure Nothing
        Just acc -> Just . (("MAUR_TANGLED_USER", T.unpack acc) :) . filter ((/= "MAUR_TANGLED_USER") . fst) <$> getEnvironment
      (ec, _, err) <- readCreateProcessWithExitCode (proc "git" cloneArgs) { env = cloneEnv } ""
      when (ec /= ExitSuccess) (die ("git clone failed: " <> T.strip (T.pack err)))
      case trrCommitOid repo of
        Just oid -> do
          (ecCo, _, errCo) <- readProcessWithExitCode "git" ["-C", dest, "checkout", "--quiet", T.unpack oid] ""
          when (ecCo /= ExitSuccess) (TIO.hPutStrLn stderr ("maur: warning: could not checkout " <> oid <> ": " <> T.strip (T.pack errCo)))
        Nothing -> pure ()
      -- Wire push-ready credential helper locally (resets global helpers + uses cfgTangledHelper)
      wireGitCredentialHelper cfg dest (trrKnotHost repo)
      TIO.putStrLn ("  -> Provenance: " <> renderProvenance (trrProvenance repo)
        <> " (" <> fromMaybe (trrOwnerDid repo) (trrOwnerHandle repo) <> "/" <> trrSlug repo
        <> (if T.null (trrPkgDir repo) then "" else "//" <> trrPkgDir repo) <> ")")
    _ -> die ("unsupported target for get/-G: " <> rawRef)
  where
    cloneAur nm = do
      let dest = fromMaybe (T.unpack nm) mDest
      TIO.putStrLn ("==> Cloning AUR repo " <> nm <> " -> " <> T.pack dest)
      (ec, _, err) <- readProcessWithExitCode "git" ["clone", T.unpack (aurGitUrl cfg0 nm), dest] ""
      when (ec /= ExitSuccess) (die ("git clone failed: " <> T.strip (T.pack err)))

runAuthAction :: MaurConfig -> [Text] -> IO ()
runAuthAction cfg ["status"] = do
  eSt <- tangledAuthStatus cfg False
  case eSt of
    Left err -> dieTangled err
    Right st -> printAuthStatus st
runAuthAction cfg ["status", "--offline"] = do
  eSt <- tangledAuthStatus cfg True
  case eSt of
    Left err -> dieTangled err
    Right st -> printAuthStatus st
runAuthAction cfg rawArgs = do
  rc <- tangledAuthInteractive cfg rawArgs
  when (rc == 127) $
    die ("Tangled companion binary '" <> cfgTangledHelper cfg <> "' was not found on PATH.")
  exitInt rc

printAuthStatus :: TangledAuthStatus -> IO ()
printAuthStatus st = do
  TIO.putStrLn ("state_dir : " <> tasStateDir st)
  if null (tasAccounts st)
    then TIO.putStrLn "(no Tangled accounts logged in; run 'maur auth login <handle>')"
    else forM_ (tasAccounts st) $ \a -> do
      let defTag = if taeDefault a then " [default]" else ""
          valTag = case taeStatus a of
            Just s  -> " (" <> s <> ")"
            Nothing -> ""
      TIO.putStrLn ("  " <> taeHandle a <> "  " <> taeDid a <> "  [" <> taeMethod a <> "]" <> defTag <> valTag)

runSourcesAction :: MaurConfig -> SourcesOp -> IO ()
runSourcesAction cfg op = do
  store <- readBindings cfg >>= either die pure
  installedMap <- queryInstalled cfg >>= either die pure
  let rows = reconcileBindings installedMap store
  case op of
    SourcesList ->
      if null rows
        then TIO.putStrLn "(no local package bindings recorded in bindings.json)"
        else forM_ rows $ \(nm, b, st) -> do
          let srcLabel = case pbSourceKind b of
                "tangled" ->
                  "tangled:" <> fromMaybe (fromMaybe "?" (pbOwnerDid b)) (pbOwnerHandle b)
                    <> "/" <> fromMaybe "?" (pbSlug b)
                    <> (if T.null (pbPkgDir b) then "" else "//" <> pbPkgDir b)
                    <> " (" <> fromMaybe "?" (pbRepoDid b) <> ")"
                "github" ->
                  "github:" <> fromMaybe "?" (pbOwnerHandle b)
                    <> "/" <> fromMaybe "?" (pbSlug b)
                    <> (if T.null (pbPkgDir b) then "" else "//" <> pbPkgDir b)
                    <> " (repo_id=" <> fromMaybe "?" (pbGithubRepoId b)
                    <> ", owner_id=" <> fromMaybe "?" (pbGithubOwnerId b) <> ")"
                _ -> "aur/" <> pbPkgBase b
              stLabel = case st of
                BindOk                  -> "ok"
                BindLocallyModified ver -> "locally_modified (pacman=" <> ver <> ")"
                BindExternallyRemoved   -> "externally_removed"
          TIO.putStrLn $
            nm <> "  " <> pbInstalledVer b
              <> "  [" <> srcLabel <> "]"
              <> "  ref=" <> fromMaybe "default" (pbTrackedRef b) <> " (" <> renderTrackingMode (pbTrackingMode b) <> ")"
              <> "  commit=" <> maybe "-" (T.take 12) (pbInstalledCommit b)
              <> "  status=" <> stLabel
    SourcesVerify ->
      if null rows
        then TIO.putStrLn "(no local package bindings to verify)"
        else forM_ rows $ \(nm, b, st) ->
          case (pbSourceKind b, pbRepoDid b) of
            ("tangled", Just rdid) -> do
              let dirArg = if T.null (pbPkgDir b) then Nothing else Just (pbPkgDir b)
              eRes <- tangledResolve cfg rdid dirArg (pbTrackedRef b)
              case eRes of
                Left err ->
                  TIO.putStrLn (nm <> ": ERROR (" <> renderTangledError err <> ")")
                Right repo -> do
                  let drifts =
                        [ "owner_did changed" | Just o <- [pbOwnerDid b], o /= trrOwnerDid repo ]
                        ++ [ "knot_host changed" | Just k <- [pbKnotHost b], k /= trrKnotHost repo ]
                        ++ [ "slug changed" | Just s <- [pbSlug b], s /= trrSlug repo ]
                      upNote = case (pbInstalledCommit b, trrCommitOid repo) of
                        (Just oldC, Just newC) | oldC /= newC -> "update:" <> T.take 12 oldC <> "->" <> T.take 12 newC
                        _ -> "commit-ok"
                      stNote = case st of
                        BindOk -> ""
                        BindLocallyModified v -> " [locally_modified:" <> v <> "]"
                        BindExternallyRemoved -> " [externally_removed]"
                      driftNote = if null drifts then "" else " [DRIFT: " <> T.intercalate ", " drifts <> "]"
                  TIO.putStrLn $
                    nm <> ": claim=" <> renderProvenance (trrProvenance repo)
                      <> " " <> upNote <> stNote <> driftNote
            ("github", _) | Just o <- pbOwnerHandle b, Just r <- pbSlug b -> do
              eRes <- githubResolve o r (pbPkgDir b) (pbTrackedRef b)
              case eRes of
                Left err ->
                  TIO.putStrLn (nm <> ": ERROR (" <> err <> ")")
                Right repo -> do
                  let drifts =
                        [ "repo_id changed (" <> prevId <> " -> " <> ghrRepoId repo <> ")" | Just prevId <- [pbGithubRepoId b], prevId /= ghrRepoId repo ]
                        ++ [ "owner_id changed (" <> prevO <> " -> " <> ghrOwnerId repo <> ")" | Just prevO <- [pbGithubOwnerId b], prevO /= ghrOwnerId repo ]
                        ++ [ "owner renamed (" <> o <> " -> " <> T.toLower (ghrOwner repo) <> ")" | o /= T.toLower (ghrOwner repo) ]
                        ++ [ "repo renamed (" <> r <> " -> " <> T.toLower (ghrRepo repo) <> ")" | r /= T.toLower (ghrRepo repo) ]
                      upNote = case pbInstalledCommit b of
                        Just oldC | oldC /= ghrCommitOid repo -> "update:" <> T.take 12 oldC <> "->" <> T.take 12 (ghrCommitOid repo)
                        _ -> "commit-ok"
                      stNote = case st of
                        BindOk -> ""
                        BindLocallyModified v -> " [locally_modified:" <> v <> "]"
                        BindExternallyRemoved -> " [externally_removed]"
                      driftNote = if null drifts then "" else " [DRIFT: " <> T.intercalate ", " drifts <> "]"
                  TIO.putStrLn $
                    nm <> ": github/" <> ghrOwner repo <> "/" <> ghrRepo repo
                      <> " repo_id=" <> ghrRepoId repo <> " owner_id=" <> ghrOwnerId repo
                      <> " " <> upNote <> stNote <> driftNote
            _ ->
              TIO.putStrLn (nm <> ": aur/" <> pbPkgBase b <> " (ok)")
    SourcesPrune -> do
      let dead = [nm | (nm, _, BindExternallyRemoved) <- rows]
      if null dead
        then TIO.putStrLn ":: bindings.json has no externally removed entries to prune."
        else do
          _ <- removeBindings cfg dead >>= either die pure
          TIO.putStrLn ("==> Pruned " <> T.pack (show (length dead)) <> " externally removed binding(s): " <> T.unwords dead)

-- | Build a 'ReviewProvenance' record from a 'PkgMeta' + operation label.
metaToProvenance :: Text -> PkgMeta -> ReviewProvenance
metaToProvenance op meta = case pmSource meta of
  AurSource _ -> defaultAurProvenance { rpOperation = op }
  LocalSource _ -> defaultAurProvenance { rpSourceKind = "local", rpOperation = op }
  TangledSource rdid pdir -> ReviewProvenance
    { rpSourceKind      = "tangled"
    , rpRepoDid         = Just rdid
    , rpPkgDir          = if T.null pdir then Nothing else Just pdir
    , rpKnotHost        = pmKnotHost meta
    , rpOwnerDid        = pmOwnerDid meta
    , rpOwnerHandle     = pmOwnerHandle meta
    , rpSlug            = pmSlug meta
    , rpProvenanceClaim = renderProvenance <$> pmProvenance meta
    , rpOperation       = op
    }
  GithubSource _ _ pdir -> ReviewProvenance
    { rpSourceKind      = "github"
    , rpRepoDid         = ("github:repo:" <>) <$> pmGithubRepoId meta
    , rpPkgDir          = if T.null pdir then Nothing else Just pdir
    , rpKnotHost        = Just "github.com"
    , rpOwnerDid        = ("github:owner:" <>) <$> pmGithubOwnerId meta
    , rpOwnerHandle     = pmOwnerHandle meta
    , rpSlug            = pmSlug meta
    , rpProvenanceClaim = Just "verified"
    , rpOperation       = op
    }

-- | Resolve a Tangled dependency interactively or via bindings/config providers,
-- enforcing §4.6: never resolve an unbound third-party Tangled dependency silently!
resolveUnboundTangledDep :: MaurConfig -> Text -> IO (Either Text (Maybe TangledRemoteRecipe))
resolveUnboundTangledDep cfg depNameTxt = do
  let zq = depNameTxt <> " file:(^|/)(KBUILD\\.kl|\\.SRCINFO)$"
      fbs = [depNameTxt <> " file:(^|/)KBUILD\\.kl$", depNameTxt <> " file:(^|/)\\.SRCINFO$"]
  eSr <- tangledSearch cfg zq fbs 5
  case eSr of
    Left (TangledErrAuth _ _) -> pure (Right Nothing)
    Left (TangledErrMissingHelper _) -> pure (Right Nothing)
    Left err -> pure (Left (renderTangledError err))
    Right sr -> do
      cands <- fmap concat $ forM (take 8 (tsrHits sr)) $ \h -> do
        let dirArg = if T.null (tshPkgDir h) then Nothing else Just (tshPkgDir h)
        eRepo <- tangledResolve cfg (tshRepoDid h) dirArg Nothing
        case eRepo of
          Left _ -> pure []
          Right repo -> do
            eRec <- fetchTangledRemoteRecipe cfg repo
            case eRec of
              Right rec
                | (trmHasKbuild rec || trmHasSrcInfo rec)
                    && (depNameTxt `elem` trmPkgNames rec
                        || depNameTxt == trmPkgBase rec
                        || any (\pr -> depName (parseDepSpec pr) == depNameTxt) (trmProvides rec)) ->
                    pure [rec]
              _ -> pure []
      case classifyTangledDepChoice (cfgNoConfirm cfg) cands of
        TdcMissing -> pure (Right Nothing)
        TdcRefuseNoConfirm xs ->
          dieCode 5 $
            "unbound third-party Tangled dependency '" <> depNameTxt <> "' ("
              <> T.pack (show (length xs))
              <> " candidate(s)) cannot be approved under --noconfirm; bind it in config.kl `providers = [\""
              <> depNameTxt <> " -> <ref>\"]` or install interactively."
        TdcConfirmSingle rec -> do
          let r = trmResolved rec
              lbl = fromMaybe (trrOwnerDid r) (trrOwnerHandle r) <> "/" <> trrSlug r
                      <> (if T.null (trrPkgDir r) then "" else "//" <> trrPkgDir r)
          TIO.putStrLn ("\n:: Unbound Tangled dependency '" <> depNameTxt <> "' matched 1 candidate:")
          TIO.putStrLn ("   source     : " <> lbl <> " (" <> trrRepoDid r <> " on " <> trrKnotHost r <> ")")
          TIO.putStrLn ("   version    : " <> trmVersion rec <> "  [" <> trmKind rec <> "]")
          TIO.putStrLn ("   provenance : " <> renderProvenance (trrProvenance r)
            <> "  stars=" <> T.pack (show (maybe 0 tscDistinctAuthors (trrStars r))))
          ok <- promptConfirmDefaultNo ("Use this Tangled source for dependency '" <> depNameTxt <> "' and save binding?")
          if ok then pure (Right (Just rec)) else die ("dependency resolution declined for " <> depNameTxt)
        TdcPromptMany xs -> do
          TIO.putStrLn ("\n:: Multiple Tangled providers found for dependency '" <> depNameTxt <> "':")
          forM_ (zip [1 :: Int ..] xs) $ \(idx, rec) -> do
            let r = trmResolved rec
                lbl = fromMaybe (trrOwnerDid r) (trrOwnerHandle r) <> "/" <> trrSlug r
                        <> (if T.null (trrPkgDir r) then "" else "//" <> trrPkgDir r)
            TIO.putStrLn ("  " <> T.pack (show idx) <> ") " <> lbl <> "  " <> trmVersion rec
              <> "  claim=" <> renderProvenance (trrProvenance r)
              <> "  stars=" <> T.pack (show (maybe 0 tscDistinctAuthors (trrStars r)))
              <> "  (" <> trrRepoDid r <> ")")
          TIO.putStr (":: Select provider [1-" <> T.pack (show (length xs)) <> ", or Enter to abort]: ")
          hFlush stdout
          eof <- hIsEOF stdin
          if eof
            then die "aborted provider selection"
            else do
              ans <- T.strip <$> TIO.getLine
              case reads (T.unpack ans) of
                [(n, "")] | n >= 1 && n <= length xs -> pure (Right (Just (xs !! (n - 1))))
                _ -> die "provider selection cancelled"

-- | Resolve a list of initial 'PkgMeta's and all their transitive dependencies
-- across local DB, official sync repos, bindings.json, config.kl providers,
-- AUR, and Tangled.
resolveUnifiedDepEnv
  :: MaurConfig
  -> SourceScope
  -> [PkgMeta]
  -> Set Text
  -> Set Text
  -> BindingsStore
  -> IO (Either Text UnifiedDepEnv)
resolveUnifiedDepEnv cfg scope initialMetas installed repoSet bindings =
  let srcs = effectiveSources scope cfg
      env0 = emptyUnifiedDepEnv
        { udeMetaMap   = Map.fromList [(nm, m) | m <- initialMetas, nm <- nub (pmName m : pmSplitNames m)]
        , udeBySource  = Map.fromListWith pickMetaRep [(pmSource m, m) | m <- initialMetas]
        , udeInstalled = installed
        , udeRepoNames = repoSet
        }
  in go srcs env0 Set.empty initialMetas
  where
    pickMetaRep a b
      | pmName a == pmPkgBase a = a
      | pmName b == pmPkgBase b = b
      | otherwise               = a
    go _ env _ [] = pure (Right env)
    go srcs env queried newMetas = do
      let rawDeps = nub
            [ d
            | m <- newMetas
            , d <- pmDepends m ++ pmMakeDepends m ++ (if cfgRunCheck cfg then pmCheckDepends m else [])
            ]
          unknownDeps =
            [ d
            | d <- rawDeps
            , let spec = renderDepSpec d
                  nm   = depName d
            , not (Set.member spec (udeSatisfiedDeps env))
            , not (Set.member nm (udeSatisfiedDeps env))
            , not (depConstraint d == Nothing && Set.member nm installed)
            , not (Map.member spec (udeRepoProviders env))
            , not (Map.member nm (udeRepoProviders env))
            , not (Map.member nm (udeMetaMap env))
            , not (Set.member nm queried)
            ]
      if null unknownDeps
        then pure (Right env)
        else do
          eUnsat <- queryUnsatisfiedDeps cfg unknownDeps
          case eUnsat of
            Left err -> pure (Left err)
            Right unsatSpecs -> do
              let unsatSet   = Set.fromList unsatSpecs
                  newlySat   = Set.fromList [renderDepSpec d | d <- unknownDeps, not (Set.member (renderDepSpec d) unsatSet)]
                  stillUnsat = [d | d <- unknownDeps, Set.member (renderDepSpec d) unsatSet]
              (repoProvs, thirdPartyDeps) <- classifyRepo stillUnsat
              eFound <- resolveThirdParty srcs thirdPartyDeps
              case eFound of
                Left err -> pure (Left err)
                Right foundMetas -> do
                  let queried' = Set.union queried (Set.fromList (map depName thirdPartyDeps))
                      env' = env
                        { udeMetaMap       = F.foldl' (\m pm -> F.foldl' (\m2 n -> Map.insert n pm m2) m (nub (pmName pm : pmSplitNames pm))) (udeMetaMap env) foundMetas
                        , udeBySource      = F.foldl' (\m pm -> Map.insertWith (\new old -> pickMetaRep old new) (pmSource pm) pm m) (udeBySource env) foundMetas
                        , udeSatisfiedDeps = Set.union (udeSatisfiedDeps env) newlySat
                        , udeRepoProviders = Map.union repoProvs (udeRepoProviders env)
                        }
                  go srcs env' queried' foundMetas

    classifyRepo [] = pure (Map.empty, [])
    classifyRepo (d : ds)
      | depConstraint d == Nothing && Set.member (depName d) repoSet = do
          (rp, tp) <- classifyRepo ds
          pure (Map.insert (depName d) (depName d) rp, tp)
      | otherwise = do
          mProv <- queryRepoProvider cfg d
          (rp, tp) <- classifyRepo ds
          case mProv of
            Just p  -> pure (Map.insert (renderDepSpec d) p rp, tp)
            Nothing -> pure (rp, d : tp)

    resolveThirdParty _ [] = pure (Right [])
    resolveThirdParty srcs ds = do
      let names = nub (map depName ds)
      goOne srcs [] names

    goOne _ acc [] = pure (Right (reverse acc))
    goOne srcs acc (nm : rest) = do
      -- Priority 3: existing bindings.json or explicit config.kl providers
      case Map.lookup nm (cfgProviders cfg) of
        Just qualRef ->
          if isGithubSyntax qualRef
            then do
              repo <- resolveGithubTarget cfg defaultCommonFlags qualRef
              rec  <- fetchGithubRemoteRecipe cfg repo >>= either die pure
              let pm = githubRecipeToMeta rec (githubTrackingModeFor Nothing repo) nm
              goOne srcs (pm : acc) rest
            else do
              repo <- resolveTangledTarget cfg defaultCommonFlags qualRef
              rec  <- fetchTangledRemoteRecipe cfg repo >>= either die pure
              let pm = tangledRecipeToMeta rec (tangledTrackingModeFor Nothing repo) nm
              goOne srcs (pm : acc) rest
        Nothing -> case Map.lookup nm (bsPackages bindings) of
          Just b | pbSourceKind b == "tangled", Just rdid <- pbRepoDid b -> do
            let dirArg = if T.null (pbPkgDir b) then Nothing else Just (pbPkgDir b)
            repo <- tangledResolve cfg rdid dirArg (pbTrackedRef b) >>= either dieTangled pure
            rec  <- fetchTangledRemoteRecipe cfg repo >>= either die pure
            let pm = tangledRecipeToMeta rec (pbTrackingMode b) nm
            goOne srcs (pm : acc) rest
          Just b | pbSourceKind b == "github", Just o <- pbOwnerHandle b, Just r <- pbSlug b -> do
            repo <- githubResolve o r (pbPkgDir b) (pbTrackedRef b) >>= either die pure
            rec  <- fetchGithubRemoteRecipe cfg repo >>= either die pure
            let pm = githubRecipeToMeta rec (pbTrackingMode b) nm
            goOne srcs (pm : acc) rest
          _ -> do
            -- Priority 4: classic AUR (if enabled)
            mAur <- if "aur" `elem` srcs
              then do
                eInfo <- aurInfo cfg [nm]
                pure $ case eInfo of
                  Right (p : _) -> Just (aurPkgToMeta cfg p)
                  _             -> Nothing
              else pure Nothing
            case mAur of
              Just pm -> goOne srcs (pm : acc) rest
              Nothing ->
                -- Priority 5: Tangled search (if enabled) with mandatory provenance approval
                if "tangled" `elem` srcs
                  then do
                    eT <- resolveUnboundTangledDep cfg nm
                    case eT of
                      Left err         -> pure (Left err)
                      Right (Just rec) -> goOne srcs (tangledRecipeToMeta rec TrackDefaultBranch nm : acc) rest
                      Right Nothing    -> goOne srcs acc rest
                  else goOne srcs acc rest

-- | End-to-end unified execution for mixed AUR + Tangled 'UnifiedBuildPlan':
-- Fetch (with sealed memfd push-token for private knots) -> Checkpoint 1 Batch
-- Review (monorepo-safe + provenance-hardened) -> git archive worktree
-- materialization -> Sandboxed build -> Checkpoint 2 receipt -> pacman -U ->
-- Atomic bindings.json update (ONLY after pacman -U exits 0!).
executeUnifiedPlan
  :: MaurConfig
  -> UnifiedBuildPlan
  -> Set Text
  -> Map Text (Map Text Text)
  -> Bool
  -> BindingsStore
  -> Map SourceId Text        -- ^ Explicit operation overrides (e.g. "provider_switch")
  -> IO ()
executeUnifiedPlan cfg plan keepExplicit vcsMap doInstall bindings opOverrides = do
  ensureWorkDirs cfg
  let order = ubpOrder plan

  -- Detect provider switches against bindings.json up front!
  switches <- fmap Map.fromList $ fmap concat $ forM order $ \meta -> do
    let namesToCheck = nub (pmName meta : pmSplitNames meta)
        hits = [ (nm, oldB) | nm <- namesToCheck, Just oldB <- [detectProviderSwitch nm (pmSource meta) bindings] ]
    forM_ hits $ \(nm, oldB) -> do
      TIO.putStrLn $
        "WARNING: provider switch for '" <> nm <> "': "
          <> pbSourceKey oldB <> " -> " <> renderSourceId (pmSource meta)
    when (not (null hits) && cfgNoConfirm cfg) $
      die ("refusing provider switch under --noconfirm for " <> pmPkgBase meta)
    pure [(pmSource meta, "provider_switch") | not (null hits)]

  let effOps = Map.union switches opOverrides

  -- Up-front sandboxed fetch of every planned AUR / Tangled / GitHub source
  -- Deduplicate by shared repo identity so a monorepo is cloned/fetched only once!
  let fetchItems = nubByRepo order
  forM_ fetchItems $ \meta -> do
    let src = pmSource meta
    TIO.putStrLn ("==> Fetching " <> renderSourceId src <> " (" <> pmVersion meta <> ")")
    mTok <- case (src, pmIsPrivate meta, pmKnotHost meta) of
      (TangledSource _ _, True, Just kh) -> do
        tok <- tangledFetchToken cfg kh >>= either dieTangled pure
        pure (Just tok)
      (GithubSource _ _ _, True, _) ->
        githubFetchToken
      _ -> pure Nothing
    rc <- runStage (stageFetchSource cfg src (pmGitUrl meta) (pmGitRef meta) (pmCommitOid meta) mTok)
    when (rc /= 0) (exitInt rc)

  -- Up-front monorepo-safe Checkpoint 1 batch review
  let reviewTargets =
        [ let src = pmSource meta
              sKey = sourceKey src
              (cloneDir, pkgDir) = case src of
                AurSource base       -> (pkgCacheDir cfg base, "")
                TangledSource did d  -> (tangledCloneDir (cfgCacheDir cfg) did, d)
                GithubSource o r d   -> (githubCloneDir (cfgCacheDir cfg) o r, d)
                LocalSource p        -> (p, "")
              op = Map.findWithDefault "install" src effOps
          in ReviewTarget sKey cloneDir pkgDir (metaToProvenance op meta)
        | meta <- order
        ]
  (_, approvedHeads) <- runNativeBatchReviewTargets cfg Nothing reviewTargets

  -- Zero-TOCTOU worktree materialization for Tangled and GitHub sources
  forM_ order $ \meta ->
    case pmSource meta of
      src@(TangledSource repoDid pkgDir) -> do
        let sKey     = sourceKey src
            cloneDir = tangledCloneDir (cfgCacheDir cfg) repoDid
            workDir  = sourceWorkDir (cfgCacheDir cfg) src
            headSha  = fromMaybe (fromMaybe "" (pmCommitOid meta)) (Map.lookup sKey approvedHeads)
        materializeWorktree cloneDir pkgDir headSha workDir >>= either die pure
      src@(GithubSource o r pkgDir) -> do
        let sKey     = sourceKey src
            cloneDir = githubCloneDir (cfgCacheDir cfg) o r
            workDir  = sourceWorkDir (cfgCacheDir cfg) src
            headSha  = fromMaybe (fromMaybe "" (pmCommitOid meta)) (Map.lookup sKey approvedHeads)
        materializeWorktree cloneDir pkgDir headSha workDir >>= either die pure
      _ -> pure ()

  -- Install official repo dependencies once
  when (doInstall && not (null (ubpRepoDeps plan))) $ do
    TIO.putStrLn ("==> Installing official repo dependencies: " <> T.unwords (ubpRepoDeps plan))
    rc <- runStage (pacmanInstallRepoProg cfg (ubpRepoDeps plan))
    when (rc /= 0) (exitInt rc)

  -- Sequential topological build -> Checkpoint 2 receipt -> install -> bindings.json
  hostGnupg <- resolveHostGnupgDir
  withSudoKeepalive cfg doInstall $
    forM_ order $ \meta -> do
      let src     = pmSource meta
          sKey    = sourceKey src
          workDir = sourceWorkDir (cfgCacheDir cfg) src
          wanted  = Map.findWithDefault (Set.singleton (pmName meta)) src (ubpWantedBySource plan)
          asDeps  = Set.null (Set.intersection wanted keepExplicit)
                      && not (Set.member (pmName meta) keepExplicit || Set.member (pmPkgBase meta) keepExplicit)
      TIO.putStrLn ("==> Building " <> renderSourceId src <> " (" <> pmVersion meta <> ")")
      TIO.putStrLn ("  -> Workdir ($WORKDIR): " <> T.pack workDir)
      when (cfgCleanBuild cfg) $ do
        removed <- cleanPkgArtifacts False workDir
        when (not (null removed)) $
          TIO.putStrLn ("  -> Cleaned " <> T.pack (show (length removed)) <> " prior build artifact(s)")
      _ <- seedPublicKeyring hostGnupg workDir
      mRecipe <- either (const Nothing) Just <$> loadRecipeDir workDir
      pkgCfg0 <- applyPkgCaps cfg sKey >>= either die pure
      hasCaps <- doesFileExist (pkgCapsFile cfg sKey)
      when hasCaps $
        TIO.putStrLn ("  -> Loaded persisted capabilities: " <> T.pack (pkgCapsFile cfg sKey))
      optPaths <- resolveRecipeOptPrefixes pkgCfg0 mRecipe
      let pkgCfg = withAutoOptPaths optPaths pkgCfg0
      when (not (null optPaths)) $
        TIO.putStrLn ("  -> Auto-granted /opt toolchain(s): " <> T.unwords (map T.pack optPaths))
      prepareSharedCacheMounts pkgCfg workDir
      when (maybe False (const True) (spTmpfsBuild (cfgSandbox pkgCfg))) $
        createDirectoryIfMissing True (workDir </> ".build")
      let recompile c = compileBuildPlan c sKey workDir mRecipe False False
      reviewedPlan <- recompile pkgCfg
      eStepRes <- runCompiledSteps (cfgStep pkgCfg) recompile (`prepareSharedCacheMounts` workDir) pkgCfg sKey
      case eStepRes of
        Left rc -> do
          let pgpKeys = maybe [] recipeValidPgpKeys mRecipe
          when (not (null pgpKeys) && not (cfgImportPgpKeys pkgCfg)) $
            TIO.hPutStrLn stderr
              ("maur: hint: " <> sKey <> " declares validpgpkeys (" <> T.unwords pgpKeys <> "); re-run with --import-pgp-keys if GPG verification failed")
          exitInt rc
        Right (finalCfg, execPlan, stepTrace) -> do
          pkgFiles <- resolveBuiltPkgFiles finalCfg workDir mRecipe wanted
          when (doInstall && null pkgFiles) $
            die ("no built package archive found in " <> T.pack workDir)
          doRunInst <- finalizeBuiltPackage finalCfg sKey (pmVersion meta) reviewedPlan execPlan stepTrace pkgFiles doInstall
          when (doInstall && doRunInst) $ do
            rcInst <- runStage (stageInstallFiles finalCfg sKey workDir pkgFiles asDeps)
            when (rcInst /= 0) (exitInt rcInst)
            -- Persist Tangled/GitHub provenance in bindings.json ONLY AFTER pacman -U exits 0!
            case src of
              TangledSource repoDid pkgDir -> do
                installedNow <- either (const Map.empty) id <$> queryInstalled finalCfg
                let approvedSha = Map.lookup sKey approvedHeads
                    siblings = nub (Set.toList wanted)
                    entries =
                      [ ( nm
                        , PkgBinding
                            { pbSourceKind      = "tangled"
                            , pbSourceKey       = sKey
                            , pbRepoDid         = Just repoDid
                            , pbGithubRepoId    = Nothing
                            , pbGithubOwnerId   = Nothing
                            , pbPkgDir          = pkgDir
                            , pbPkgBase         = pmPkgBase meta
                            , pbKnotHost        = pmKnotHost meta
                            , pbOwnerDid        = pmOwnerDid meta
                            , pbOwnerHandle     = pmOwnerHandle meta
                            , pbSlug            = pmSlug meta
                            , pbTrackingMode    = pmTrackingMode meta
                            , pbTrackedRef      = pmGitRef meta
                            , pbInstalledCommit = case approvedSha of Just s -> Just s; Nothing -> pmCommitOid meta
                            , pbInstalledVer    = fromMaybe (pmVersion meta) (Map.lookup nm installedNow)
                            , pbSplitSiblings   = siblings
                            }
                        )
                      | nm <- siblings
                      ]
                upsertBindings finalCfg entries >>= either (\e -> TIO.hPutStrLn stderr ("maur: warning: failed updating bindings.json: " <> e)) (\_ -> pure ())
              GithubSource o r pkgDir -> do
                installedNow <- either (const Map.empty) id <$> queryInstalled finalCfg
                let approvedSha = Map.lookup sKey approvedHeads
                    siblings = nub (Set.toList wanted)
                    entries =
                      [ ( nm
                        , PkgBinding
                            { pbSourceKind      = "github"
                            , pbSourceKey       = sKey
                            , pbRepoDid         = Nothing
                            , pbGithubRepoId    = pmGithubRepoId meta
                            , pbGithubOwnerId   = pmGithubOwnerId meta
                            , pbPkgDir          = pkgDir
                            , pbPkgBase         = pmPkgBase meta
                            , pbKnotHost        = Just "github.com"
                            , pbOwnerDid        = pmOwnerDid meta
                            , pbOwnerHandle     = Just o
                            , pbSlug            = Just r
                            , pbTrackingMode    = pmTrackingMode meta
                            , pbTrackedRef      = pmGitRef meta
                            , pbInstalledCommit = case approvedSha of Just s -> Just s; Nothing -> pmCommitOid meta
                            , pbInstalledVer    = fromMaybe (pmVersion meta) (Map.lookup nm installedNow)
                            , pbSplitSiblings   = siblings
                            }
                        )
                      | nm <- siblings
                      ]
                upsertBindings finalCfg entries >>= either (\e -> TIO.hPutStrLn stderr ("maur: warning: failed updating bindings.json: " <> e)) (\_ -> pure ())
              _ -> pure ()
          when (doInstall && not doRunInst) $ do
            TIO.hPutStrLn stderr ("maur: installation declined for " <> sKey <> ".")
            exitWith (ExitFailure 1)
          recordVcsAfterBuild finalCfg sKey vcsMap
  where
    nubByRepo = go Set.empty []
      where
        go _ acc [] = reverse acc
        go seen acc (m : ms) = case pmSource m of
          TangledSource did _
            | Set.member ("t:" <> did) seen -> go seen acc ms
            | otherwise                     -> go (Set.insert ("t:" <> did) seen) (m : acc) ms
          GithubSource o r _
            | Set.member ("g:" <> o <> "/" <> r) seen -> go seen acc ms
            | otherwise                               -> go (Set.insert ("g:" <> o <> "/" <> r) seen) (m : acc) ms
          _ -> go seen (m : acc) ms

-- | Detect updates for installed bound Tangled packages from bindings.json.
detectTangledUpdates
  :: MaurConfig
  -> Map Text Text        -- ^ pacman -Q installed packages
  -> BindingsStore
  -> IO [(Text, PkgBinding, PkgMeta, Text)]  -- ^ (pkgName, binding, resolvedMeta, targetLabel)
detectTangledUpdates cfg installedMap store = do
  let active =
        [ (nm, b, st)
        | (nm, b, st) <- reconcileBindings installedMap store
        , pbSourceKind b == "tangled"
        , st /= BindExternallyRemoved
        ]
  fmap concat $ forM active $ \(nm, b, st) ->
    case pbRepoDid b of
      Nothing -> pure []
      Just rdid -> do
        when (st /= BindOk) $ case st of
          BindLocallyModified v ->
            TIO.hPutStrLn stderr ("maur: warning: " <> nm <> " was locally modified (pacman=" <> v <> ", bound=" <> pbInstalledVer b <> ")")
          _ -> pure ()
        let dirArg = if T.null (pbPkgDir b) then Nothing else Just (pbPkgDir b)
        eRes <- tangledResolve cfg rdid dirArg (pbTrackedRef b)
        case eRes of
          Left err -> do
            TIO.hPutStrLn stderr ("maur: warning: Tangled update check failed for " <> nm <> ": " <> renderTangledError err)
            pure []
          Right repo -> do
            when (maybe False (/= trrOwnerDid repo) (pbOwnerDid b)) $
              TIO.hPutStrLn stderr ("maur: WARNING: owner_did changed for " <> nm <> " (" <> fromMaybe "?" (pbOwnerDid b) <> " -> " <> trrOwnerDid repo <> ")")
            when (maybe False (/= trrKnotHost repo) (pbKnotHost b)) $
              TIO.hPutStrLn stderr ("maur: WARNING: knot_host changed for " <> nm <> " (" <> fromMaybe "?" (pbKnotHost b) <> " -> " <> trrKnotHost repo <> ")")
            when (maybe False (/= trrSlug repo) (pbSlug b)) $
              TIO.hPutStrLn stderr ("maur: WARNING: repo slug changed for " <> nm <> " (" <> fromMaybe "?" (pbSlug b) <> " -> " <> trrSlug repo <> ")")
            let commitChanged = case (pbInstalledCommit b, trrCommitOid repo) of
                  (Just oldC, Just newC) -> oldC /= newC
                  (_, Just _)            -> True
                  _                      -> False
            if commitChanged
              then do
                eRec <- fetchTangledRemoteRecipe cfg repo
                case eRec of
                  Left err -> do
                    TIO.hPutStrLn stderr ("maur: warning: could not inspect Tangled recipe for " <> nm <> ": " <> err)
                    pure []
                  Right rec ->
                    let pm = tangledRecipeToMeta rec (pbTrackingMode b) nm
                        lbl = trmVersion rec <> " @" <> maybe "?" (T.take 8) (trrCommitOid repo)
                    in pure [(nm, b, pm, lbl)]
              else pure []

-- | Detect updates (and immutable @repo_id@/@owner_id@ provenance drift) for
-- installed bound GitHub packages from @bindings.json@.
detectGithubUpdates
  :: MaurConfig
  -> Map Text Text        -- ^ pacman -Q installed packages
  -> BindingsStore
  -> IO [(Text, PkgBinding, PkgMeta, Text, Bool)]  -- ^ (pkgName, binding, resolvedMeta, targetLabel, provDrifted?)
detectGithubUpdates cfg installedMap store = do
  let active =
        [ (nm, b, st)
        | (nm, b, st) <- reconcileBindings installedMap store
        , pbSourceKind b == "github"
        , st /= BindExternallyRemoved
        ]
  fmap concat $ forM active $ \(nm, b, st) ->
    case (pbOwnerHandle b, pbSlug b) of
      (Just o, Just r) -> do
        when (st /= BindOk) $ case st of
          BindLocallyModified v ->
            TIO.hPutStrLn stderr ("maur: warning: " <> nm <> " was locally modified (pacman=" <> v <> ", bound=" <> pbInstalledVer b <> ")")
          _ -> pure ()
        eRes <- githubResolve o r (pbPkgDir b) (pbTrackedRef b)
        case eRes of
          Left err -> do
            TIO.hPutStrLn stderr ("maur: warning: GitHub update check failed for " <> nm <> ": " <> err)
            pure []
          Right repo -> do
            let repoIdChanged  = maybe False (/= ghrRepoId repo) (pbGithubRepoId b)
                ownerIdChanged = maybe False (/= ghrOwnerId repo) (pbGithubOwnerId b)
                drifted        = repoIdChanged || ownerIdChanged
            when repoIdChanged $
              TIO.hPutStrLn stderr ("maur: WARNING: GitHub repo_id changed for " <> nm <> " (" <> fromMaybe "?" (pbGithubRepoId b) <> " -> " <> ghrRepoId repo <> ")")
            when ownerIdChanged $
              TIO.hPutStrLn stderr ("maur: WARNING: GitHub owner_id changed for " <> nm <> " (" <> fromMaybe "?" (pbGithubOwnerId b) <> " -> " <> ghrOwnerId repo <> ")")
            let commitChanged = case pbInstalledCommit b of
                  Just oldC -> oldC /= ghrCommitOid repo
                  Nothing   -> True
            if commitChanged || drifted
              then do
                eRec <- fetchGithubRemoteRecipe cfg repo
                case eRec of
                  Left err -> do
                    TIO.hPutStrLn stderr ("maur: warning: could not inspect GitHub recipe for " <> nm <> ": " <> err)
                    pure []
                  Right rec ->
                    let pm  = githubRecipeToMeta rec (pbTrackingMode b) nm
                        lbl = ghmVersion rec <> " @" <> T.take 8 (ghrCommitOid repo)
                                <> (if drifted then " [PROVENANCE DRIFT]" else "")
                    in pure [(nm, b, pm, lbl, drifted)]
              else pure []
      _ -> pure []

-- ---------------------------------------------------------------------------
-- Upgrade workflow (`maur`, `maur upgrade`, `maur -Syu`, `maur -Syyu`, `maur -Sua`)

data OutdatedEntry = OutdatedEntry
  { oeName      :: !Text
  , oePkgBase   :: !Text
  , oeLocalVer  :: !Text
  , oeTargetVer :: !Text
  }

detectAurUpdates
  :: MaurConfig
  -> [InstalledPkg]
  -> IO ([OutdatedEntry], Map Text (Map Text Text), [Text], [Text])
detectAurUpdates _ [] = pure ([], Map.empty, [], [])
detectAurUpdates cfg foreignPkgs = do
  aurPkgs <- aurInfo cfg (map ipName foreignPkgs) >>= either die pure
  let aurByName = Map.fromList [(aurName p, p) | p <- aurPkgs]
  go aurByName [] Map.empty [] [] foreignPkgs
  where
    go _ ups vcs oods dropped [] =
      pure (reverse ups, vcs, reverse oods, reverse dropped)
    go aurByName ups vcs oods dropped (ip : rest) =
      case Map.lookup (ipName ip) aurByName of
        Nothing ->
          go aurByName ups vcs oods (ipName ip : dropped) rest
        Just ap -> do
          let oods' = maybe oods (\_ -> ipName ip : oods) (aurOutOfDate ap)
          newer <- vercmpGt (aurVersion ap) (ipVersion ip)
          if newer
            then
              let entry = OutdatedEntry (ipName ip) (aurPkgBase ap) (ipVersion ip) (aurVersion ap)
              in go aurByName (entry : ups) vcs oods' dropped rest
            else if cfgDevel cfg && isDevelPkgName (ipName ip)
              then do
                mShas <- checkDevelForPkg cfg (aurPkgBase ap) (ipVersion ip)
                case mShas of
                  Just shas ->
                    let entry = OutdatedEntry (ipName ip) (aurPkgBase ap) (ipVersion ip) (aurVersion ap <> " [devel]")
                    in go aurByName (entry : ups) (Map.insert (aurPkgBase ap) shas vcs) oods' dropped rest
                  Nothing ->
                    go aurByName ups vcs oods' dropped rest
              else
                go aurByName ups vcs oods' dropped rest

runUpgrade :: MaurConfig -> UpgradeOpts -> IO ()
runUpgrade cfg0 uo = do
  let fl    = uoCommon uo
      cfg   = applyCommonFlags fl cfg0
      scope = cfSourceScope fl
      srcs  = effectiveSources scope cfg

  -- Step 1: Official repo sync first (prevents partial upgrades!)
  when (not (uoAurOnly uo) && scope == ScopeDefault) $ do
    let syncCmd = if uoForceRefresh uo then "-Syyu" else "-Syu"
    if cfDryRun fl
      then TIO.putStrLn ("==> [dry-run] official sync: " <> cfgSudoBin cfg <> " " <> cfgPacmanBin cfg <> " " <> syncCmd)
      else do
        TIO.putStrLn ("==> Syncing official repositories (" <> syncCmd <> ")...")
        rc <- runStage (stageSync cfg (uoForceRefresh uo))
        when (rc /= 0) (exitInt rc)

  -- Refresh local completion index (repos from updated sync DB; AUR conditional ETag if >6h stale or -Syyu)
  when (not (cfDryRun fl)) $
    refreshIndexOnUpgrade cfg srcs (uoRepoOnly uo) (uoForceRefresh uo)

  when (uoRepoOnly uo) (exitWith ExitSuccess)

  bindings     <- either (const emptyBindingsStore) id <$> readBindings cfg
  installedMap <- queryInstalled cfg >>= either die pure
  foreignPkgs  <- queryForeign cfg >>= either die pure
  let boundNonAurNames = Set.fromList [nm | (nm, b) <- Map.toList (bsPackages bindings), pbSourceKind b `elem` ["tangled", "github"]]
      boundTangledNames = Set.fromList [nm | (nm, b) <- Map.toList (bsPackages bindings), pbSourceKind b == "tangled"]
      boundGithubNames  = Set.fromList [nm | (nm, b) <- Map.toList (bsPackages bindings), pbSourceKind b == "github"]
      aurForeignPkgs    = filter (\ip -> not (Set.member (ipName ip) boundNonAurNames)) foreignPkgs

  -- Check bound Tangled packages
  tangledUpdates <- if "tangled" `elem` srcs
    then do
      when (not (Set.null boundTangledNames)) $ TIO.putStrLn ":: Checking bound Tangled packages for updates..."
      detectTangledUpdates cfg installedMap bindings
    else pure []

  -- Check bound GitHub packages (always checked on default scope when bound, or under --github)
  githubUpdates <- if "github" `elem` srcs || (scope == ScopeDefault && not (Set.null boundGithubNames))
    then do
      when (not (Set.null boundGithubNames)) $ TIO.putStrLn ":: Checking bound GitHub packages for updates..."
      detectGithubUpdates cfg installedMap bindings
    else pure []

  -- Check classic AUR foreign packages
  (outdated, vcsMap, oods, dropped) <- if "aur" `elem` srcs
    then do
      TIO.putStrLn ":: Checking AUR for updates..."
      detectAurUpdates cfg aurForeignPkgs
    else pure ([], Map.empty, [], [])

  when (not (null oods)) $
    TIO.putStrLn ("-> Flagged out-of-date in AUR: " <> T.unwords oods)
  when (not (null dropped)) $
    TIO.putStrLn ("-> Missing from AUR (local/dropped): " <> T.unwords dropped)

  if null outdated && null tangledUpdates && null githubUpdates
    then TIO.putStrLn ":: All AUR / Tangled / GitHub packages are up to date."
    else if null tangledUpdates && null githubUpdates
      then do
        repoSet <- queryRepoNames cfg >>= either die pure
        let installedSet = Map.keysSet installedMap
            targets = nub (map oeName outdated)
        depEnv <- resolveDepEnv cfg (cfgRunCheck cfg) targets installedSet repoSet >>= either die pure
        plan <- case planBuildOrder (cfgRunCheck cfg) targets depEnv of
          Left (DepCycle cs)   -> die ("AUR dependency cycle: " <> T.intercalate " -> " cs)
          Left (MissingPkg nm) -> die ("package not found in repos or AUR: " <> nm)
          Right p              -> pure p

        let outdatedByBase = Map.fromList [(oePkgBase e, e) | e <- outdated]
        when (not (null (bpRepoDeps plan))) $
          TIO.putStrLn ("\n:: Official repo dependencies (" <> T.pack (show (length (bpRepoDeps plan))) <> "):\n   " <> T.unwords (bpRepoDeps plan))
        TIO.putStrLn ("\n:: AUR packages to build (" <> T.pack (show (length (bpAurOrder plan))) <> "):")
        forM_ (bpAurOrder plan) $ \pkg ->
          case Map.lookup (aurPkgBase pkg) outdatedByBase of
            Just e ->
              TIO.putStrLn ("   aur/" <> aurPkgBase pkg <> "  " <> oeLocalVer e <> " -> " <> oeTargetVer e)
            Nothing ->
              TIO.putStrLn ("   aur/" <> aurPkgBase pkg <> "  (new dep) " <> aurVersion pkg)
        TIO.putStrLn ""

        if cfDryRun fl
          then TIO.putStrLn "==> [dry-run] stopping before fetch/build."
          else do
            proceed <- if cfgNoConfirm cfg
              then pure True
              else promptProceed "Proceed with AUR upgrade?"
            if proceed
              then executeAurPlan cfg plan installedSet vcsMap True
              else TIO.putStrLn ":: Upgrade cancelled."
      else do
        -- Unified AUR + Tangled + GitHub upgrade
        repoSet <- queryRepoNames cfg >>= either die pure
        let installedSet = Map.keysSet installedMap
        aurMetas <- if null outdated
          then pure []
          else map (aurPkgToMeta cfg) <$> (aurInfo cfg (nub (map oeName outdated)) >>= either die pure)
        let tMetas = map (\(_, _, pm, _) -> pm) tangledUpdates
            gMetas = map (\(_, _, pm, _, _) -> pm) githubUpdates
            initMetas = tMetas ++ gMetas ++ aurMetas
            initTargets = map (Left . pmSource) (tMetas ++ gMetas) ++ map (Right . pmName) aurMetas
            driftOps = Map.fromList [(pmSource pm, "provenance_drift") | (_, _, pm, _, True) <- githubUpdates]
        uEnv <- resolveUnifiedDepEnv cfg scope initMetas installedSet repoSet bindings >>= either die pure
        uPlan <- case planUnifiedBuildOrder (cfgRunCheck cfg) initTargets uEnv of
          Left (DepCycle cs)   -> die ("dependency cycle: " <> T.intercalate " -> " cs)
          Left (MissingPkg nm) -> die ("package not found: " <> nm)
          Right p              -> pure p
        when (not (null (ubpRepoDeps uPlan))) $
          TIO.putStrLn ("\n:: Official repo dependencies (" <> T.pack (show (length (ubpRepoDeps uPlan))) <> "):\n   " <> T.unwords (ubpRepoDeps uPlan))
        TIO.putStrLn ("\n:: Packages to build (" <> T.pack (show (length (ubpOrder uPlan))) <> "):")
        forM_ (ubpOrder uPlan) $ \pm ->
          TIO.putStrLn ("   " <> renderSourceId (pmSource pm) <> "  " <> pmPkgBase pm <> "  " <> pmVersion pm)
        TIO.putStrLn ""
        if cfDryRun fl
          then TIO.putStrLn "==> [dry-run] stopping before fetch/build."
          else do
            proceed <- if cfgNoConfirm cfg then pure True else promptProceed "Proceed with upgrade?"
            if proceed
              then executeUnifiedPlan cfg uPlan installedSet vcsMap True bindings
                     (Map.union driftOps (Map.fromList [(pmSource pm, "upgrade") | pm <- ubpOrder uPlan]))
              else TIO.putStrLn ":: Upgrade cancelled."

-- ---------------------------------------------------------------------------
-- Ledger history formatters (Checkpoint 1 reviews & Checkpoint 2 builds)

formatAttestationLines :: ReviewAttestation -> [Text]
formatAttestationLines a =
  let cachedTag = if raCached a then " [cached]" else ""
      modelTag  = maybe "" (\m -> " (" <> m <> maybe "" (\rid -> ", id=" <> rid) (raResponseId a) <> ")") (raModel a)
      body
        | raStatus a == "checked" && not (Map.null (raProbabilities a)) =
            let pct k = case Map.lookup k (raProbabilities a) of
                  Just p  -> T.pack (showFFloat (Just 1) (p * 100) "%")
                  Nothing -> "—"
            in "nothing=" <> pct "no_obvious_red_flags"
                 <> " manual=" <> pct "needs_manual_review"
                 <> " suspicious=" <> pct "suspicious_behavior"
        | otherwise =
            raStatus a <> maybe "" (": " <>) (raReason a)
      hdr = "  [" <> raHook a <> "] " <> body <> modelTag <> cachedTag
      ws  = ["    warning: " <> w | w <- raWarnings a]
  in hdr : ws

formatLedgerEntry :: (Text, LedgerRecord) -> Text
formatLedgerEntry (cSha, r) =
  let range = case lrFromCommit r of
        Just f  -> T.take 12 f <> ".." <> T.take 12 (lrToCommit r)
        Nothing -> "(initial).." <> T.take 12 (lrToCommit r)
      diffTag = if T.null (lrDiffSha256 r) then "" else "  diff=" <> T.take 12 (lrDiffSha256 r)
      planTag = maybe "" (\ps -> "  plan=" <> T.take 12 ps) (lrPlanSha256 r)
      modeTag = if lrMode r == "batch" then "" else "  (" <> lrMode r <> ")"
      brkTag  = if lrChainContinuous r
                  then ""
                  else "  [CHAIN BREAK" <> maybe "" (": " <>) (lrChainBreakReason r) <> "]"
      hdr = lrTimestamp r <> "  APPROVED  ledger=" <> T.take 12 cSha
              <> "  " <> range <> diffTag <> planTag <> "  [" <> lrKind r <> "]" <> modeTag <> brkTag
      depLines  = ["  dep_delta: " <> d | d <- lrDepDelta r]
      omitLines =
        [ "  snapshot omitted: " <> soPath o
            <> " (" <> T.pack (show (soBytes o)) <> " bytes, sha256=" <> T.take 12 (soSha256 o) <> ")"
        | o <- lrSnapshotOmitted r
        ]
      attLines =
        if null (lrAttestations r)
          then ["  [diff-only] (no external attestations)"]
          else concatMap formatAttestationLines (lrAttestations r)
  in T.unlines (hdr : depLines ++ omitLines ++ attLines)

formatBuildEntry :: (Text, BuildReceipt) -> Text
formatBuildEntry (cSha, br) =
  let revTag   = maybe "" (\rc -> "  review=" <> T.take 12 rc) (brReviewCommit br)
      driftTag = if brPlanDrifted br then "  [CAP-DRIFT]" else ""
      hdr = brTimestamp br <> "  BUILT " <> brVersion br
              <> "  build=" <> T.take 12 cSha <> revTag
              <> "  plan=" <> T.take 12 (brPlanSha256 br) <> driftTag
      deltaLs = ["  plan_delta: " <> d | d <- brPlanDelta br]
      stepLs =
        [ "  step " <> bstName s <> ": " <> bstStatus s
            <> (if null (bstGrants s) then "" else " grants=[" <> T.intercalate ", " (bstGrants s) <> "]")
            <> (if null (bstAuditEvents s) then "" else " audit=[" <> T.intercalate "; " (bstAuditEvents s) <> "]")
        | s <- brStepTrace br
        ]
      archLs =
        [ "  archive " <> baiName a
            <> " (" <> T.pack (show (baiBytes a)) <> " bytes, sha256=" <> T.take 12 (baiSha256 a) <> ")"
            <> (if null (baiRiskFlags a) then "" else " flags=[" <> T.intercalate ", " (baiRiskFlags a) <> "]")
        | a <- brArchives br
        ]
  in T.unlines (hdr : deltaLs ++ stepLs ++ archLs)

-- ---------------------------------------------------------------------------
-- Main dispatcher

main :: IO ()
main = do
  args <- getArgs
  action <- either die pure (parseCliArgs args)
  case action of
    ActHelp    -> putStr usage
    ActVersion -> TIO.putStrLn ("maur " <> maurVersion)
    _ -> do
      cfg0 <- defaultMaurConfig >>= either die pure
      dispatchAction cfg0 action

dispatchAction :: MaurConfig -> CliAction -> IO ()
dispatchAction cfg0 action =
  case action of
    ActHelp    -> putStr usage
    ActVersion -> TIO.putStrLn ("maur " <> maurVersion)

    ActUpgrade uo -> runUpgrade cfg0 uo

    ActSearch mCol includeRepo qs ->
      runSearchAction cfg0 ScopeDefault mCol includeRepo qs

    ActSearchScoped scope mCol includeRepo qs ->
      runSearchAction cfg0 scope mCol includeRepo qs

    ActInfo mCol includeRepo names ->
      runInfoAction cfg0 ScopeDefault mCol includeRepo names

    ActInfoScoped scope mCol includeRepo names ->
      runInfoAction cfg0 scope mCol includeRepo names

    ActGet fl ref mDest ->
      runGetAction cfg0 fl ref mDest

    ActAuth authArgs ->
      runAuthAction cfg0 authArgs

    ActAuthSetupGit fl ->
      runAuthSetupGitAction (applyCommonFlags fl cfg0)

    ActSources op ->
      runSourcesAction cfg0 op

    ActIndex op ->
      runIndexAction cfg0 op

    ActComplete fmt ws ->
      runCompleteAction cfg0 fmt ws

    ActVote fl ref dedup ->
      runVoteAction (applyCommonFlags fl cfg0) fl ref dedup

    ActUnvote fl ref ->
      runUnvoteAction (applyCommonFlags fl cfg0) fl ref

    ActFeedbackList fl ref ->
      runFeedbackListAction (applyCommonFlags fl cfg0) fl ref

    ActFeedbackPost fl ref mMsg useEd mRep resume ->
      runFeedbackPostAction (applyCommonFlags fl cfg0) fl ref mMsg useEd mRep resume

    ActFeedbackSetup fl mTitle mTick resume ->
      runFeedbackSetupAction (applyCommonFlags fl cfg0) fl mTitle mTick resume

    ActInit opts ->
      runInitAction (applyCommonFlags (ioCommon opts) cfg0) opts

    ActPull fl mRef mDest ->
      runPullAction (applyCommonFlags fl cfg0) fl mRef mDest

    ActPush opts ->
      runPushAction (applyCommonFlags (poCommon opts) cfg0) opts

    ActBump opts ->
      runBumpAction (applyCommonFlags (boCommon opts) cfg0) opts

    ActExport opts ->
      runExportAction (applyCommonFlags (eoCommon opts) cfg0) opts

    ActInspect target -> do
      parsed <- classifyTargetRef (T.pack target) >>= either (dieCode 2) pure
      let printLocalInspect dir = do
            let arch = cfgArch cfg0
            r <- loadRecipeDir dir >>= either die pure
            TIO.putStrLn ("Kind        : " <> recipeKindLabel r)
            TIO.putStrLn ("PackageBase : " <> recipeBaseName r)
            TIO.putStrLn ("Version     : " <> recipeVersion r)
            TIO.putStrLn ("Description : " <> recipeDesc r)
            TIO.putStrLn ("Depends     : " <> T.unwords (map renderDepSpec (recipeDepends arch r)))
            TIO.putStrLn ("MakeDepends : " <> T.unwords (map renderDepSpec (recipeMakeDepends arch r)))
            let provs = recipeProvides arch r
                confs = recipeConflicts arch r
                odeps = recipeOptDepends r
            when (not (null provs)) $
              TIO.putStrLn ("Provides    : " <> T.unwords provs)
            when (not (null confs)) $
              TIO.putStrLn ("Conflicts   : " <> T.unwords confs)
            when (not (null odeps)) $
              TIO.putStrLn ("OptDepends  : " <> T.intercalate "; " odeps)
            pWarns <- checkLocalDualRecipeParity arch dir
            forM_ pWarns (\w -> TIO.putStrLn ("Warning     : " <> w))
      case parsed of
        RefLocalDir dir -> printLocalInspect dir
        RefAur nm -> do
          rec <- fetchAurRemoteRecipe cfg0 nm >>= either die pure
          printAurRemoteInfo rec
        RefGithub {} -> do
          repo <- resolveGithubTarget cfg0 defaultCommonFlags (T.pack target)
          rec  <- fetchGithubRemoteRecipe cfg0 repo >>= either die pure
          printGithubInfo rec
        _ | isTangledTargetRef parsed -> do
          repo <- resolveTangledTarget cfg0 defaultCommonFlags (T.pack target)
          rec  <- fetchTangledRemoteRecipe cfg0 repo >>= either die pure
          printTangledInfo rec
        _ -> printLocalInspect target

    ActCheckUpdates develFlag ->
      runCheckUpdates cfg0 ScopeDefault develFlag

    ActCheckUpdatesScoped scope develFlag ->
      runCheckUpdates cfg0 scope develFlag

    ActClean cleanAll dryRun -> do
      paths <- cleanPackageCache cfg0 cleanAll dryRun
      if null paths
        then TIO.putStrLn ":: Cache is already clean."
        else do
          let verb = if dryRun then "[dry-run] would remove: " else "removed: "
          forM_ paths (\fp -> TIO.putStrLn ("  " <> verb <> T.pack fp))
          TIO.putStrLn $
            ":: " <> (if dryRun then "Would remove " else "Removed ")
              <> T.pack (show (length paths)) <> " item(s)."

    ActPack rDir pDir mOut -> do
      canonRecipe <- canonicalizePath rDir
      canonPkgDir <- canonicalizePath pDir
      recipe <- loadRecipeDir canonRecipe >>= either die pure
      entries <- sort . filter (\e -> e /= ".PKGINFO" && e /= ".MTREE") <$> listDirectory canonPkgDir
      when (null entries) (die ("staging directory is empty: " <> T.pack canonPkgDir))
      (_, duOut, _)   <- readProcessWithExitCode "du" ["-sb", canonPkgDir] ""
      (_, dateOut, _) <- readProcessWithExitCode "date" ["+%s"] ""
      mPackager       <- lookupEnv "PACKAGER"
      let sizeBytes = case words duOut of
            (n : _) -> case reads n of [(v, "")] -> v; _ -> 0
            _       -> 0
          buildTs = case reads (T.unpack (T.strip (T.pack dateOut))) of
            [(v, "")] -> v
            _         -> 0
          packager = case mPackager of
            Just raw | let t = T.strip (T.pack raw), not (T.null t) -> t
            _                                                       -> "Unknown Packager"
          pkgInfo  = renderPkgInfo (cfgArch cfg0) packager buildTs sizeBytes recipe
          outPath  = fromMaybe (defaultPkgArchivePath (cfgArch cfg0) canonRecipe recipe) mOut
      TIO.writeFile (canonPkgDir </> ".PKGINFO") pkgInfo
      rc <- runStage (packArchiveProg canonPkgDir (map T.pack entries) outPath)
      when (rc /= 0) (exitInt rc)
      TIO.putStrLn ("packaged: " <> T.pack outPath)

    ActCompletions sh ->
      TIO.putStr (renderCompletions sh)

    ActPlan fl target -> do
      let cfg = applyCommonFlags fl cfg0
      parsed <- classifyTargetRef target >>= either (dieCode 2) pure
      case parsed of
        RefLocalDir dir -> do
          canon <- canonicalizePath dir
          recipe <- loadRecipeDir canon >>= either die pure
          let base = recipeBaseName recipe
          pkgCfg0 <- applyPkgCaps cfg base >>= either die pure
          optPaths <- resolveRecipeOptPrefixes pkgCfg0 (Just recipe)
          let pkgCfg = withAutoOptPaths optPaths pkgCfg0
          compiled <- compileBuildPlan pkgCfg base canon (Just recipe) False (cfInstall fl)
          TIO.putStr (cbpPlanKl compiled)
        RefGithub {} -> do
          ensureWorkDirs cfg
          repo <- resolveGithubTarget cfg fl target
          let src      = GithubSource (T.toLower (ghrOwner repo)) (T.toLower (ghrRepo repo)) (ghrPkgDir repo)
              sKey     = sourceKey src
              cloneDir = githubCloneDir (cfgCacheDir cfg) (ghrOwner repo) (ghrRepo repo)
              workDir  = sourceWorkDir (cfgCacheDir cfg) src
          mTok <- if ghrPrivate repo then githubFetchToken else pure Nothing
          rcFetch <- runStage (stageFetchSource cfg src (ghrGitUrl repo) (Just (ghrResolvedRef repo)) (Just (ghrCommitOid repo)) mTok)
          when (rcFetch /= 0) (exitInt rcFetch)
          materializeWorktree cloneDir (ghrPkgDir repo) (ghrCommitOid repo) workDir >>= either die pure
          mRecipe <- either (const Nothing) Just <$> loadRecipeDir workDir
          pkgCfg0 <- applyPkgCaps cfg sKey >>= either die pure
          optPaths <- resolveRecipeOptPrefixes pkgCfg0 mRecipe
          let pkgCfg = withAutoOptPaths optPaths pkgCfg0
          compiled <- compileBuildPlan pkgCfg sKey workDir mRecipe False (cfInstall fl)
          TIO.putStr (cbpPlanKl compiled)
        _ | isTangledTargetRef parsed -> do
          ensureWorkDirs cfg
          repo <- resolveTangledTarget cfg fl target
          let src      = TangledSource (trrRepoDid repo) (trrPkgDir repo)
              sKey     = sourceKey src
              cloneDir = tangledCloneDir (cfgCacheDir cfg) (trrRepoDid repo)
              workDir  = sourceWorkDir (cfgCacheDir cfg) src
          mTok <- if trrVisibility repo /= "public"
            then Just <$> (tangledFetchToken cfg (trrKnotHost repo) >>= either dieTangled pure)
            else pure Nothing
          rcFetch <- runStage (stageFetchSource cfg src (trrGitUrl repo) (trrResolvedRef repo) (trrCommitOid repo) mTok)
          when (rcFetch /= 0) (exitInt rcFetch)
          oid <- maybe (die "resolved Tangled repo missing commit_oid") pure (trrCommitOid repo)
          materializeWorktree cloneDir (trrPkgDir repo) oid workDir >>= either die pure
          mRecipe <- either (const Nothing) Just <$> loadRecipeDir workDir
          pkgCfg0 <- applyPkgCaps cfg sKey >>= either die pure
          optPaths <- resolveRecipeOptPrefixes pkgCfg0 mRecipe
          let pkgCfg = withAutoOptPaths optPaths pkgCfg0
          compiled <- compileBuildPlan pkgCfg sKey workDir mRecipe False (cfInstall fl)
          TIO.putStr (cbpPlanKl compiled)
        _ -> do
          let base = case parsed of RefAur nm -> nm; _ -> target
              workDir = pkgCacheDir cfg base
          mRecipe <- either (const Nothing) Just <$> loadRecipeDir workDir
          pkgCfg0 <- applyPkgCaps cfg base >>= either die pure
          optPaths <- resolveRecipeOptPrefixes pkgCfg0 mRecipe
          let pkgCfg = withAutoOptPaths optPaths pkgCfg0
          compiled <- compileBuildPlan pkgCfg base workDir mRecipe True (cfInstall fl)
          TIO.putStr (cbpPlanKl compiled)

    ActShell fl fromLedger fromBuild target mEntry -> do
      let cfg = applyCommonFlags fl cfg0
          chosenEntryFallback steps =
            if any (\s -> bsName s == "build") steps
              then "build"
              else case steps of
                (s : _) -> bsName s
                []      -> "build"
      if fromBuild
        then do
          mPlan <- readLedgerCommitPlanKl cfg (pkgBuildsRef target)
          planKl <- maybe (die ("no build receipt plan.kl found in ledger.git for " <> target)) pure mPlan
          rc <- enterRawPlanKlRepl target planKl (fromMaybe "build" mEntry) >>= either die pure
          exitInt rc
        else if fromLedger
          then do
            mPlan <- readLedgerPlanKl cfg target
            planKl <- maybe (die ("no approved plan.kl found in ledger.git for " <> target)) pure mPlan
            rc <- enterRawPlanKlRepl target planKl (fromMaybe "build" mEntry) >>= either die pure
            exitInt rc
          else do
            isDir <- doesDirectoryExist (T.unpack target)
            (base, workDir, mRecipe) <- if isDir
              then do
                canon <- canonicalizePath (T.unpack target)
                recipe <- loadRecipeDir canon >>= either die pure
                pure (recipeBaseName recipe, canon, Just recipe)
              else if isGithubSyntax target
                then do
                  ensureWorkDirs cfg
                  repo <- resolveGithubTarget cfg fl target
                  let src      = GithubSource (T.toLower (ghrOwner repo)) (T.toLower (ghrRepo repo)) (ghrPkgDir repo)
                      sKey     = sourceKey src
                      cloneDir = githubCloneDir (cfgCacheDir cfg) (ghrOwner repo) (ghrRepo repo)
                      wd       = sourceWorkDir (cfgCacheDir cfg) src
                  hasWd <- doesDirectoryExist wd
                  when (not hasWd) $ do
                    mTok <- if ghrPrivate repo then githubFetchToken else pure Nothing
                    rcFetch <- runStage (stageFetchSource cfg src (ghrGitUrl repo) (Just (ghrResolvedRef repo)) (Just (ghrCommitOid repo)) mTok)
                    when (rcFetch /= 0) (exitInt rcFetch)
                    materializeWorktree cloneDir (ghrPkgDir repo) (ghrCommitOid repo) wd >>= either die pure
                  mRec <- either (const Nothing) Just <$> loadRecipeDir wd
                  pure (sKey, wd, mRec)
              else if isTangledSyntax target
                then do
                  ensureWorkDirs cfg
                  repo <- resolveTangledTarget cfg fl target
                  let src      = TangledSource (trrRepoDid repo) (trrPkgDir repo)
                      sKey     = sourceKey src
                      cloneDir = tangledCloneDir (cfgCacheDir cfg) (trrRepoDid repo)
                      wd       = sourceWorkDir (cfgCacheDir cfg) src
                  hasWd <- doesDirectoryExist wd
                  when (not hasWd) $ do
                    mTok <- if trrVisibility repo /= "public"
                      then Just <$> (tangledFetchToken cfg (trrKnotHost repo) >>= either dieTangled pure)
                      else pure Nothing
                    rcFetch <- runStage (stageFetchSource cfg src (trrGitUrl repo) (trrResolvedRef repo) (trrCommitOid repo) mTok)
                    when (rcFetch /= 0) (exitInt rcFetch)
                    oid <- maybe (die "resolved Tangled repo missing commit_oid") pure (trrCommitOid repo)
                    materializeWorktree cloneDir (trrPkgDir repo) oid wd >>= either die pure
                  mRec <- either (const Nothing) Just <$> loadRecipeDir wd
                  pure (sKey, wd, mRec)
                else do
                  let wd = pkgCacheDir cfg target
                  hasWd <- doesDirectoryExist wd
                  when (not hasWd) $
                    die ("cached package directory not found: " <> T.pack wd <> " (run 'maur fetch " <> target <> "' or pass --from-ledger)")
                  mRec <- either (const Nothing) Just <$> loadRecipeDir wd
                  pure (target, wd, mRec)
            pkgCfg0 <- applyPkgCaps cfg base >>= either die pure
            optPaths <- resolveRecipeOptPrefixes pkgCfg0 mRecipe
            let pkgCfg = withAutoOptPaths optPaths pkgCfg0
            createDirectoryIfMissing True (workDir </> ".home")
            prepareSharedCacheMounts pkgCfg workDir
            when (maybe False (const True) (spTmpfsBuild (cfgSandbox pkgCfg))) $
              createDirectoryIfMissing True (workDir </> ".build")
            compiled <- compileBuildPlan pkgCfg base workDir mRecipe False False
            let entryNm = fromMaybe (chosenEntryFallback (cbpSteps compiled)) mEntry
            rc <- enterPlanStepRepl compiled entryNm >>= either die pure
            exitInt rc

    ActFetch rawTarget -> do
      ensureWorkDirs cfg0
      parsed <- either (dieCode 2) pure (parseTargetRef rawTarget)
      case parsed of
        RefGithub {} -> do
          repo <- resolveGithubTarget cfg0 defaultCommonFlags rawTarget
          let src = GithubSource (T.toLower (ghrOwner repo)) (T.toLower (ghrRepo repo)) (ghrPkgDir repo)
          mTok <- if ghrPrivate repo then githubFetchToken else pure Nothing
          rc <- runPosix [] (stageFetchSource cfg0 src (ghrGitUrl repo) (Just (ghrResolvedRef repo)) (Just (ghrCommitOid repo)) mTok)
          exitInt rc
        _ | isTangledTargetRef parsed -> do
          repo <- resolveTangledTarget cfg0 defaultCommonFlags rawTarget
          let src = TangledSource (trrRepoDid repo) (trrPkgDir repo)
          mTok <- if trrVisibility repo /= "public"
            then Just <$> (tangledFetchToken cfg0 (trrKnotHost repo) >>= either dieTangled pure)
            else pure Nothing
          rc <- runPosix [] (stageFetchSource cfg0 src (trrGitUrl repo) (trrResolvedRef repo) (trrCommitOid repo) mTok)
          exitInt rc
        RefAur nm -> do
          rc <- runPosix [] (stageFetch cfg0 nm)
          exitInt rc
        _ -> do
          rc <- runPosix [] (stageFetch cfg0 rawTarget)
          exitInt rc

    ActReview fl rawTarget -> do
      let cfg = applyCommonFlags fl cfg0
      ensureWorkDirs cfg
      parsed <- either (dieCode 2) pure (parseTargetRef rawTarget)
      case parsed of
        RefGithub {} -> do
          repo <- resolveGithubTarget cfg fl rawTarget
          let src      = GithubSource (T.toLower (ghrOwner repo)) (T.toLower (ghrRepo repo)) (ghrPkgDir repo)
              sKey     = sourceKey src
              cloneDir = githubCloneDir (cfgCacheDir cfg) (ghrOwner repo) (ghrRepo repo)
              prov     = ReviewProvenance
                { rpSourceKind      = "github"
                , rpRepoDid         = Just ("github:repo:" <> ghrRepoId repo)
                , rpPkgDir          = if T.null (ghrPkgDir repo) then Nothing else Just (ghrPkgDir repo)
                , rpKnotHost        = Just "github.com"
                , rpOwnerDid        = Just ("github:owner:" <> ghrOwnerId repo)
                , rpOwnerHandle     = Just (T.toLower (ghrOwner repo))
                , rpSlug            = Just (T.toLower (ghrRepo repo))
                , rpProvenanceClaim = Just "verified"
                , rpOperation       = "review"
                }
          TIO.putStrLn ("==> Fetching GitHub repo: " <> renderSourceId src)
          mTok <- if ghrPrivate repo then githubFetchToken else pure Nothing
          rcFetch <- runStage (stageFetchSource cfg src (ghrGitUrl repo) (Just (ghrResolvedRef repo)) (Just (ghrCommitOid repo)) mTok)
          when (rcFetch /= 0) (exitInt rcFetch)
          (freshlyApproved, _) <- runNativeBatchReviewTargets cfg (cfReviewSince fl) [ReviewTarget sKey cloneDir (ghrPkgDir repo) prov]
          if cfgSkipReview cfg
            then TIO.putStrLn ("==> Skipped review for " <> sKey)
            else when freshlyApproved $ TIO.putStrLn ("==> Approved " <> sKey)
        _ | isTangledTargetRef parsed -> do
          repo <- resolveTangledTarget cfg fl rawTarget
          let src      = TangledSource (trrRepoDid repo) (trrPkgDir repo)
              sKey     = sourceKey src
              cloneDir = tangledCloneDir (cfgCacheDir cfg) (trrRepoDid repo)
              prov     = ReviewProvenance
                { rpSourceKind      = "tangled"
                , rpRepoDid         = Just (trrRepoDid repo)
                , rpPkgDir          = if T.null (trrPkgDir repo) then Nothing else Just (trrPkgDir repo)
                , rpKnotHost        = Just (trrKnotHost repo)
                , rpOwnerDid        = Just (trrOwnerDid repo)
                , rpOwnerHandle     = trrOwnerHandle repo
                , rpSlug            = Just (trrSlug repo)
                , rpProvenanceClaim = Just (renderProvenance (trrProvenance repo))
                , rpOperation       = "review"
                }
          TIO.putStrLn ("==> Fetching Tangled repo: " <> renderSourceId src)
          mTok <- if trrVisibility repo /= "public"
            then Just <$> (tangledFetchToken cfg (trrKnotHost repo) >>= either dieTangled pure)
            else pure Nothing
          rcFetch <- runStage (stageFetchSource cfg src (trrGitUrl repo) (trrResolvedRef repo) (trrCommitOid repo) mTok)
          when (rcFetch /= 0) (exitInt rcFetch)
          (freshlyApproved, _) <- runNativeBatchReviewTargets cfg (cfReviewSince fl) [ReviewTarget sKey cloneDir (trrPkgDir repo) prov]
          if cfgSkipReview cfg
            then TIO.putStrLn ("==> Skipped review for " <> sKey)
            else when freshlyApproved $ TIO.putStrLn ("==> Approved " <> sKey)
        _ -> do
          let pkgBase = case parsed of RefAur nm -> nm; _ -> rawTarget
              workDir = pkgCacheDir cfg pkgBase
          hasGit <- doesDirectoryExist (workDir </> ".git")
          when (not hasGit) $ do
            TIO.putStrLn ("==> Fetching AUR repo: " <> pkgBase)
            rcFetch <- runStage (stageFetch cfg pkgBase)
            when (rcFetch /= 0) (exitInt rcFetch)
          freshlyApproved <- runNativeBatchReview cfg (cfReviewSince fl) [(pkgBase, workDir)]
          if cfgSkipReview cfg
            then TIO.putStrLn ("==> Skipped review for " <> pkgBase)
            else when freshlyApproved $
              TIO.putStrLn ("==> Approved " <> pkgBase)

    ActReviewList -> do
      entries <- listReviewedCommits cfg0
      if null entries
        then TIO.putStrLn "(no reviewed packages recorded)"
        else forM_ entries $ \(pkg, sha) ->
          TIO.putStrLn (pkg <> "  " <> T.take 12 sha)

    ActReviewHistory showPatch showPlan showBuilds pkgBase ->
      if showBuilds
        then do
          builds <- readBuildHistory cfg0 pkgBase
          if null builds
            then TIO.putStrLn ("(no build receipts in ledger.git for " <> pkgBase <> ")")
            else if not showPlan
              then forM_ builds (TIO.putStr . formatBuildEntry)
              else do
                sections <- forM builds $ \entry@(cSha, br) -> do
                  mPlan <- readLedgerCommitPlanKl cfg0 cSha
                  let hdr = "=== " <> pkgBase <> " @ build " <> T.take 12 cSha <> " (" <> brTimestamp br <> ") ===\n"
                      metaTxt = formatBuildEntry entry
                      planTxt = fromMaybe "(no plan.kl stored for this build)\n" mPlan
                  pure (hdr <> metaTxt <> "\n--- Executed plan.kl ---\n" <> planTxt)
                displayInPagerWith (cfgPager cfg0) (sanitizeTerminalText (T.intercalate "\n" sections))
        else do
          entries <- readLedgerHistory cfg0 pkgBase
          if null entries
            then TIO.putStrLn ("(no review ledger entries for " <> pkgBase <> ")")
            else if not showPatch && not showPlan
              then forM_ entries (TIO.putStr . formatLedgerEntry)
              else do
                sections <- mapM renderWithExtras entries
                isTty <- hIsTerminalDevice stdout
                let useColor = shouldUseColor (cfgColor cfg0) isTty
                    rawDoc   = T.intercalate "\n" sections
                    rendered = if useColor && showPatch then colorizeDiff rawDoc else sanitizeTerminalText rawDoc
                displayInPagerWith (cfgPager cfg0) rendered
      where
        renderWithExtras entry@(cSha, r) = do
          mPatch <- if showPatch then readLedgerDiffPatch cfg0 cSha else pure Nothing
          mPlan  <- if showPlan  then readLedgerCommitPlanKl cfg0 cSha else pure Nothing
          let hdr = "=== " <> pkgBase <> " @ ledger " <> T.take 12 cSha <> " (" <> lrTimestamp r <> ") ===\n"
              metaTxt = formatLedgerEntry entry
              patchSec = if not showPatch then "" else
                "\n" <> case mPatch of
                  Just bs | not (BS.null bs) -> TE.decodeUtf8Lenient bs
                  _ -> if lrDiffBytes r > 0 && not (lrDiffStored r)
                         then "(diff.patch omitted: " <> T.pack (show (lrDiffBytes r)) <> " bytes exceeded storage cap)\n"
                         else "(no diff.patch stored for this commit)\n"
              planSec = if not showPlan then "" else
                "\n--- Reviewed plan.kl ---\n" <> fromMaybe "(no plan.kl stored for this commit)\n" mPlan
          pure (hdr <> metaTxt <> patchSec <> planSec)

    ActReviewWindow mCol mSteps pkgBase -> do
      let cfg = cfg0 { cfgColor = fromMaybe (cfgColor cfg0) mCol }
      wdr <- computeLedgerWindowDiff cfg pkgBase mSteps >>= either die pure
      isTty <- hIsTerminalDevice stdout
      let useColor = shouldUseColor (cfgColor cfg) isTty
          title =
            "=== " <> pkgBase <> " cumulative window ("
              <> wdrFromLabel wdr <> " -> pkg/" <> pkgBase
              <> ", " <> T.pack (show (wdrSteps wdr)) <> " step(s), ledger "
              <> T.take 12 (wdrFromLedgerCommit wdr) <> ".." <> T.take 12 (wdrToLedgerCommit wdr)
              <> ") ===\n"
          depHdr = case wdrDepDelta wdr of
            [] -> ""
            ds -> "--- Dependency / key delta (.SRCINFO) ---\n"
                    <> T.unlines (map ("  " <>) ds) <> "\n"
      if not isTty && not useColor
        then do
          TIO.hPutStr stderr (title <> depHdr)
          if BS.null (wdrDiffBytes wdr)
            then TIO.hPutStrLn stderr "(no net changes outside .SRCINFO across this window)"
            else BS.hPut stdout (wdrDiffBytes wdr)
        else do
          let diffBody
                | BS.null (wdrDiffBytes wdr) =
                    "(no net changes outside .SRCINFO across this window)\n"
                | otherwise =
                    TE.decodeUtf8Lenient (wdrDiffBytes wdr)
              rawDoc   = title <> depHdr <> diffBody
              rendered = if useColor then colorizeDiff rawDoc else sanitizeTerminalText rawDoc
          displayInPagerWith (cfgPager cfg) rendered

    ActReviewAnchor pkgBase -> do
      sha <- setLedgerAnchor cfg0 pkgBase >>= either die pure
      TIO.putStrLn ("==> Anchored " <> pkgBase <> " at ledger commit " <> T.take 12 sha)

    ActReviewReset mTarget -> do
      cleared <- resetReviewedCommit cfg0 mTarget
      if null cleared
        then TIO.putStrLn "(no matching review state to reset)"
        else TIO.putStrLn ("==> Reset review state for: " <> T.unwords cleared)

    ActConfig -> do
      let sp = cfgSandbox cfg0
          cfgFile = cfgConfigDir cfg0 </> "config.kl"
      hasFile <- doesFileExist cfgFile
      capsList <- listPkgCaps cfg0
      TIO.putStrLn ("config_file     : " <> T.pack cfgFile <> if hasFile then " (loaded)" else " (not found; using defaults)")
      TIO.putStrLn ("cache_dir       : " <> T.pack (cfgCacheDir cfg0))
      TIO.putStrLn ("state_dir       : " <> T.pack (cfgStateDir cfg0))
      TIO.putStrLn ("caps_dir        : " <> T.pack (cfgStateDir cfg0 </> "caps"))
      TIO.putStrLn ("pkg_caps        : [" <> T.intercalate ", " [b <> "=" <> T.pack fp | (b, fp) <- capsList] <> "]")
      TIO.putStrLn ("ledger_repo     : " <> T.pack (ledgerGitDir cfg0))
      TIO.putStrLn ("reviewers       : [" <> T.intercalate ", " (map T.unwords (cfgReviewers cfg0)) <> "]")
      TIO.putStrLn ("review_artifact : " <> renderReviewArtifactMode (cfgReviewArtifact cfg0))
      TIO.putStrLn ("sudo            : " <> cfgSudoBin cfg0)
      TIO.putStrLn ("pager           : " <> fromMaybe "(default: $PAGER / less -RX)" (cfgPager cfg0))
      TIO.putStrLn ("color           : " <> renderColorMode (cfgColor cfg0))
      TIO.putStrLn ("devel           : " <> T.pack (show (cfgDevel cfg0)))
      TIO.putStrLn ("run_check       : " <> T.pack (show (cfgRunCheck cfg0)))
      TIO.putStrLn ("import_pgp_keys : " <> T.pack (show (cfgImportPgpKeys cfg0)))
      TIO.putStrLn ("offline_build   : " <> T.pack (show (spOfflineBuild sp)))
      TIO.putStrLn ("pivot_root      : " <> T.pack (show (spEnablePivotRoot sp)))
      TIO.putStrLn ("allow_net_build : [" <> T.intercalate ", " (spAllowNetBuildGlobs sp) <> "]")
      TIO.putStrLn ("sandbox_rx      : [" <> T.intercalate ", " (map T.pack (spExtraRxPaths sp)) <> "]")
      TIO.putStrLn ("sandbox_ro      : [" <> T.intercalate ", " (map T.pack (spExtraRoPaths sp)) <> "]")
      TIO.putStrLn ("shared_caches   : [" <> T.intercalate ", " [scName c <> "=" <> T.pack (scHostPath c) | c <- spSharedCaches sp] <> "]")
      TIO.putStrLn ("sources         : [" <> T.intercalate ", " (cfgSources cfg0) <> "]")
      TIO.putStrLn ("tangled_helper  : " <> cfgTangledHelper cfg0)
      TIO.putStrLn ("tangled_appview : " <> cfgTangledAppview cfg0)
      TIO.putStrLn ("tangled_knot    : " <> cfgTangledKnot cfg0)
      TIO.putStrLn ("tangled_plc     : " <> cfgTangledPlc cfg0)
      TIO.putStrLn ("tangled_account : " <> fromMaybe "(default from helper)" (cfgTangledAccount cfg0))
      TIO.putStrLn ("bindings_file   : " <> T.pack (bindingsJsonFile cfg0))
      TIO.putStrLn ("providers       : [" <> T.intercalate ", " [k <> " -> " <> v | (k, v) <- Map.toAscList (cfgProviders cfg0)] <> "]")

    ActBuild fl targets -> do
      let cfg = applyCommonFlags fl cfg0
      (localDirs, aurTargets) <- partitionDirs targets
      hostGnupg <- resolveHostGnupgDir
      forM_ localDirs $ \dir -> do
        canon <- canonicalizePath (T.unpack dir)
        recipe <- loadRecipeDir canon >>= either die pure
        let base = recipeBaseName recipe
        pkgCfg0 <- applyPkgCaps cfg base >>= either die pure
        hasCaps <- doesFileExist (pkgCapsFile cfg base)
        optPaths <- resolveRecipeOptPrefixes pkgCfg0 (Just recipe)
        let pkgCfg = withAutoOptPaths optPaths pkgCfg0
        TIO.putStrLn ("==> Building local " <> recipeKindLabel recipe <> " recipe: " <> base <> " (" <> recipeVersion recipe <> ") in " <> T.pack canon)
        TIO.putStrLn ("  -> Workdir ($WORKDIR): " <> T.pack canon)
        when hasCaps $
          TIO.putStrLn ("  -> Loaded persisted capabilities: " <> T.pack (pkgCapsFile cfg base))
        when (not (null optPaths)) $
          TIO.putStrLn ("  -> Auto-granted /opt toolchain(s): " <> T.unwords (map T.pack optPaths))
        if cfDryRun fl
          then do
            compiled <- compileBuildPlan pkgCfg base canon (Just recipe) False (cfInstall fl)
            TIO.putStr (cbpPlanKl compiled)
          else do
            when (cfgCleanBuild pkgCfg) $ do
              _ <- cleanPkgArtifacts False canon
              pure ()
            _ <- seedPublicKeyring hostGnupg canon
            prepareSharedCacheMounts pkgCfg canon
            let recompile c = compileBuildPlan c base canon (Just recipe) False False
            reviewedPlan <- recompile pkgCfg
            eStepRes <- runCompiledSteps (cfgStep pkgCfg) recompile (`prepareSharedCacheMounts` canon) pkgCfg base
            case eStepRes of
              Left rc -> exitInt rc
              Right (finalCfg, execPlan, stepTrace) -> do
                pkgFiles <- resolveAllBuiltPkgFiles finalCfg canon (Just recipe)
                doRunInst <- finalizeBuiltPackage finalCfg base (recipeVersion recipe) reviewedPlan execPlan stepTrace pkgFiles (cfInstall fl)
                when (cfInstall fl && doRunInst) $ do
                  rcInst <- runStage (stageInstallIn finalCfg base canon (Just recipe) False)
                  when (rcInst /= 0) (exitInt rcInst)
                when (cfInstall fl && not doRunInst) $ do
                  TIO.hPutStrLn stderr ("maur: installation declined for " <> base <> ".")
                  exitWith (ExitFailure 1)
      when (not (null aurTargets)) $
        runRemoteBuildOrInstall cfg fl aurTargets (cfInstall fl) False

    ActSyncInstall fl targets -> do
      let cfg = applyCommonFlags fl cfg0
      repoSet <- queryRepoNames cfg >>= either die pure
      let (repoTargets, nonRepoTargets) = partition (\t -> not (isTangledSyntax t || isGithubSyntax t) && Set.member t repoSet) targets
      when (not (null repoTargets)) $
        if cfDryRun fl
          then TIO.putStrLn ("==> [dry-run] official install: " <> T.unwords repoTargets)
          else do
            rc <- runStage (pacmanInstallExplicitRepoProg cfg repoTargets)
            when (rc /= 0) (exitInt rc)
      when (not (null nonRepoTargets)) $
        runRemoteBuildOrInstall cfg fl nonRepoTargets True True

    ActPacmanPass needsSudo rawArgs -> do
      rc <- runPosix [] (pacmanPassProg cfg0 needsSudo rawArgs)
      -- Reconcile bindings.json cleanly after successful `pacman -R*` removal!
      when (rc == 0 && any (\a -> "-R" `isPrefixOf` a) rawArgs) $ do
        eStore <- readBindings cfg0
        eInst  <- queryInstalled cfg0
        case (eStore, eInst) of
          (Right store, Right instMap) -> do
            let dead = [nm | (nm, _, BindExternallyRemoved) <- reconcileBindings instMap store]
            when (not (null dead)) $
              void (removeBindings cfg0 dead)
          _ -> pure ()
      exitInt rc

isTangledSyntax :: Text -> Bool
isTangledSyntax t = case parseTargetRef t of
  Right r -> isTangledTargetRef r
  Left _  -> False

isGithubSyntax :: Text -> Bool
isGithubSyntax t = case parseTargetRef t of
  Right r -> isGithubTargetRef r
  Left _  -> False

runCheckUpdates :: MaurConfig -> SourceScope -> Bool -> IO ()
runCheckUpdates cfg0 scope develFlag = do
  let cfg  = cfg0 { cfgDevel = cfgDevel cfg0 || develFlag }
      srcs = effectiveSources scope cfg
  bindings     <- either (const emptyBindingsStore) id <$> readBindings cfg
  installedMap <- queryInstalled cfg >>= either die pure
  foreignPkgs  <- queryForeign cfg >>= either die pure
  let boundNonAurNames = Set.fromList [nm | (nm, b) <- Map.toList (bsPackages bindings), pbSourceKind b `elem` ["tangled", "github"]]
      boundGithubNames = Set.fromList [nm | (nm, b) <- Map.toList (bsPackages bindings), pbSourceKind b == "github"]
      aurForeignPkgs   = filter (\ip -> not (Set.member (ipName ip) boundNonAurNames)) foreignPkgs
  when ("tangled" `elem` srcs) $ do
    tUps <- detectTangledUpdates cfg installedMap bindings
    forM_ tUps $ \(nm, b, _, tgtLbl) ->
      TIO.putStrLn (nm <> " " <> pbInstalledVer b <> " -> " <> tgtLbl <> " [tangled]")
  when ("github" `elem` srcs || (scope == ScopeDefault && not (Set.null boundGithubNames))) $ do
    gUps <- detectGithubUpdates cfg installedMap bindings
    forM_ gUps $ \(nm, b, _, tgtLbl, _) ->
      TIO.putStrLn (nm <> " " <> pbInstalledVer b <> " -> " <> tgtLbl <> " [github]")
  when ("aur" `elem` srcs) $ do
    (outdated, _, _, _) <- detectAurUpdates cfg aurForeignPkgs
    forM_ outdated $ \e ->
      TIO.putStrLn (oeName e <> " " <> oeLocalVer e <> " -> " <> oeTargetVer e)

runRemoteBuildOrInstall :: MaurConfig -> CommonFlags -> [Text] -> Bool -> Bool -> IO ()
runRemoteBuildOrInstall cfg fl targets doInstall skipUpToDate = do
  let scope = cfSourceScope fl
      srcs  = effectiveSources scope cfg
  bindings     <- either (const emptyBindingsStore) id <$> readBindings cfg
  installedMap <- queryInstalled cfg >>= either die pure
  repoSet      <- queryRepoNames cfg >>= either die pure
  let installedSet = Map.keysSet installedMap
      hasNonAurTarget =
        any (\t -> isTangledSyntax t || isGithubSyntax t) targets
          || scope `elem` [ScopeTangledOnly, ScopeGithubOnly]
          || any (\t -> maybe False (\b -> pbSourceKind b `elem` ["tangled", "github"]) (Map.lookup t (bsPackages bindings))) targets
  if not hasNonAurTarget && "aur" `elem` srcs && not ("tangled" `elem` srcs) && not ("github" `elem` srcs)
    then do
      -- Fast classic AUR path (100% identical to pre-Tangled behavior)
      let aurNames = [maybe t id (T.stripPrefix "aur/" t) | t <- targets]
      depEnv <- resolveDepEnv cfg (cfgRunCheck cfg) aurNames installedSet repoSet >>= either die pure
      aurTargets <- if skipUpToDate
        then filterUpToDateAur cfg installedMap (deAurMap depEnv) aurNames
        else pure aurNames
      when (not (null aurTargets)) $ do
        plan <- case planBuildOrder (cfgRunCheck cfg) aurTargets depEnv of
          Left (DepCycle cs)   -> die ("AUR dependency cycle: " <> T.intercalate " -> " cs)
          Left (MissingPkg nm) -> die ("package not found in repos or AUR: " <> nm)
          Right p              -> pure p
        if cfDryRun fl
          then do
            TIO.putStrLn ("==> [dry-run] repo deps: " <> T.unwords (bpRepoDeps plan))
            TIO.putStrLn ("==> [dry-run] aur build order: " <> T.unwords (map aurPkgBase (bpAurOrder plan)))
          else executeAurPlan cfg plan (Set.union installedSet (Set.fromList aurTargets)) Map.empty doInstall
    else do
      -- Unified AUR + Tangled resolution path!
      (initMetas, explicitTargets, opMap) <- resolveRequestedTargets cfg fl scope srcs bindings targets
      when (not (null explicitTargets)) $ do
        uEnv <- resolveUnifiedDepEnv cfg scope initMetas installedSet repoSet bindings >>= either die pure
        uPlan <- case planUnifiedBuildOrder (cfgRunCheck cfg) explicitTargets uEnv of
          Left (DepCycle cs)   -> die ("dependency cycle: " <> T.intercalate " -> " cs)
          Left (MissingPkg nm) -> die ("package not found in repos, AUR, or Tangled: " <> nm)
          Right p              -> pure p
        if cfDryRun fl
          then do
            TIO.putStrLn ("==> [dry-run] repo deps: " <> T.unwords (ubpRepoDeps uPlan))
            TIO.putStrLn ("==> [dry-run] build order:")
            forM_ (ubpOrder uPlan) $ \pm ->
              TIO.putStrLn ("    " <> renderSourceId (pmSource pm) <> "  " <> pmPkgBase pm <> "  " <> pmVersion pm
                <> maybe "" (\lbl -> "  (" <> lbl <> ")") (pmOwnerLabel pm))
          else do
            let keepExplicit = Set.union installedSet (Set.fromList [pmName m | m <- initMetas])
            executeUnifiedPlan cfg uPlan keepExplicit Map.empty doInstall bindings opMap

resolveRequestedTargets
  :: MaurConfig
  -> CommonFlags
  -> SourceScope
  -> [Text]
  -> BindingsStore
  -> [Text]
  -> IO ([PkgMeta], [Either SourceId Text], Map SourceId Text)
resolveRequestedTargets cfg fl _scope srcs bindings = go [] [] Map.empty
  where
    go metas tgts ops [] = pure (reverse metas, reverse tgts, ops)
    go metas tgts ops (raw : rest) = do
      parsed <- either (dieCode 2) pure (parseTargetRef raw)
      if isGithubTargetRef parsed
        then do
          repo <- resolveGithubTarget cfg fl raw
          rec  <- fetchGithubRemoteRecipe cfg repo >>= either die pure
          when (not (ghmHasKbuild rec || ghmHasSrcInfo rec)) $
            die ("cannot plan GitHub package " <> raw <> ": missing .SRCINFO (and no KBUILD.kl); inspect with `maur inspect " <> raw <> "` first.")
          let mInlineRef = case parsed of RefGithub _ _ _ r -> r; _ -> Nothing
              effRef = case cfGitRef fl of Just r -> Just r; Nothing -> mInlineRef
              tmode  = githubTrackingModeFor effRef repo
              pnames = ghmPkgNames rec
              pms    = [githubRecipeToMeta rec tmode nm | nm <- pnames]
              src    = GithubSource (T.toLower (ghrOwner repo)) (T.toLower (ghrRepo repo)) (ghrPkgDir repo)
              provDrift = any (\nm -> case Map.lookup nm (bsPackages bindings) of
                Just b | pbSourceKind b == "github" ->
                  maybe False (/= ghrRepoId repo) (pbGithubRepoId b)
                    || maybe False (/= ghrOwnerId repo) (pbGithubOwnerId b)
                _ -> False) pnames
              isBranchSwitch = any (\nm -> case Map.lookup nm (bsPackages bindings) of
                Just b | bindingSourceId b == Just src && pbTrackedRef b /= Just (ghrResolvedRef repo) -> True
                _ -> False) pnames
              ops'
                | provDrift      = Map.insert src "provenance_drift" ops
                | isBranchSwitch = Map.insert src "branch_switch" ops
                | otherwise      = ops
          go (reverse pms ++ metas) (Left src : tgts) ops' rest
        else if isTangledTargetRef parsed
        then do
          repo <- resolveTangledTarget cfg fl raw
          rec  <- fetchTangledRemoteRecipe cfg repo >>= either die pure
          when (not (trmHasKbuild rec || trmHasSrcInfo rec)) $
            die ("cannot plan Tangled package " <> raw <> ": missing .SRCINFO (and no KBUILD.kl); inspect with `maur inspect " <> raw <> "` first.")
          let mInlineRef = case parsed of
                RefTangledDid _ _ r     -> r
                RefTangledNamed _ _ _ r -> r
                RefTangledUrl _ _ r     -> r
                _                       -> Nothing
              effRef = case cfGitRef fl of Just r -> Just r; Nothing -> mInlineRef
              tmode  = tangledTrackingModeFor effRef repo
              pnames = trmPkgNames rec
              pms    = [tangledRecipeToMeta rec tmode nm | nm <- pnames]
              src    = TangledSource (trrRepoDid repo) (trrPkgDir repo)
              isBranchSwitch = any (\nm -> case Map.lookup nm (bsPackages bindings) of
                Just b | bindingSourceId b == Just src && pbTrackedRef b /= trrResolvedRef repo -> True
                _ -> False) pnames
              ops' = if isBranchSwitch then Map.insert src "branch_switch" ops else ops
          go (reverse pms ++ metas) (Left src : tgts) ops' rest
        else case parsed of
          RefAur nm -> do
            pkgs <- aurInfo cfg [nm] >>= either die pure
            case pkgs of
              (p : _) ->
                let pm = aurPkgToMeta cfg p
                in go (pm : metas) (Right (pmName pm) : tgts) ops rest
              [] -> die ("AUR package not found: " <> nm)
          RefBare nm ->
            -- 1. Check explicit config.kl providers
            case Map.lookup nm (cfgProviders cfg) of
              Just qualRef -> go metas tgts ops (qualRef : rest)
              Nothing ->
                -- 2. Check existing Tangled or GitHub binding in bindings.json
                case Map.lookup nm (bsPackages bindings) of
                  Just b | pbSourceKind b == "tangled", Just rdid <- pbRepoDid b, "tangled" `elem` srcs -> do
                    let dirArg = if T.null (pbPkgDir b) then Nothing else Just (pbPkgDir b)
                    repo <- tangledResolve cfg rdid dirArg (pbTrackedRef b) >>= either dieTangled pure
                    rec  <- fetchTangledRemoteRecipe cfg repo >>= either die pure
                    let pm = tangledRecipeToMeta rec (pbTrackingMode b) nm
                    go (pm : metas) (Left (pmSource pm) : tgts) ops rest
                  Just b | pbSourceKind b == "github", Just o <- pbOwnerHandle b, Just r <- pbSlug b -> do
                    repo <- githubResolve o r (pbPkgDir b) (pbTrackedRef b) >>= either die pure
                    rec  <- fetchGithubRemoteRecipe cfg repo >>= either die pure
                    let pm = githubRecipeToMeta rec (pbTrackingMode b) nm
                        drifted = maybe False (/= ghrRepoId repo) (pbGithubRepoId b)
                                    || maybe False (/= ghrOwnerId repo) (pbGithubOwnerId b)
                        ops' = if drifted then Map.insert (pmSource pm) "provenance_drift" ops else ops
                    go (pm : metas) (Left (pmSource pm) : tgts) ops' rest
                  _ -> do
                    -- 3. Check AUR (if enabled)
                    mAur <- if "aur" `elem` srcs
                      then do
                        eInfo <- aurInfo cfg [nm]
                        pure $ case eInfo of
                          Right (p : _) -> Just (aurPkgToMeta cfg p)
                          _             -> Nothing
                      else pure Nothing
                    case mAur of
                      Just pm -> go (pm : metas) (Right (pmName pm) : tgts) ops rest
                      Nothing ->
                        -- 4. Check Tangled (if enabled, always surfacing provenance for approval!)
                        if "tangled" `elem` srcs
                          then do
                            eT <- resolveUnboundTangledDep cfg nm
                            case eT of
                              Left err         -> die err
                              Right (Just rec) ->
                                let pm = tangledRecipeToMeta rec TrackDefaultBranch nm
                                in go (pm : metas) (Left (pmSource pm) : tgts) ops rest
                              Right Nothing -> die ("package not found in repos, AUR, or Tangled: " <> nm)
                          else die ("package not found in repos or AUR: " <> nm)
          RefLocalDir _ -> die ("unexpected local directory target: " <> raw)
          _ -> die ("unsupported target reference: " <> raw)

-- ---------------------------------------------------------------------------
-- Native social participation (`vote`, `unvote`, `feedback`)

resolveTangledOrBound :: MaurConfig -> CommonFlags -> Text -> IO TangledResolvedRepo
resolveTangledOrBound cfg fl rawRef = do
  parsed <- either (dieCode 2) pure (parseTargetRef rawRef)
  if isTangledTargetRef parsed
    then resolveTangledTarget cfg fl rawRef
    else do
      bindings <- either (const emptyBindingsStore) id <$> readBindings cfg
      case Map.lookup rawRef (bsPackages bindings) of
        Just b | pbSourceKind b == "tangled", Just rdid <- pbRepoDid b ->
          let dirArg = case cfDir fl of
                Just d  -> Just d
                Nothing -> if T.null (pbPkgDir b) then Nothing else Just (pbPkgDir b)
              refArg = case cfGitRef fl of
                Just r  -> Just r
                Nothing -> pbTrackedRef b
          in tangledResolve cfg rdid dirArg refArg >>= either dieTangled pure
        _ -> dieCode 2 ("expected a Tangled repository reference or bound Tangled package name, got: " <> rawRef)

runVoteAction :: MaurConfig -> CommonFlags -> Text -> Bool -> IO ()
runVoteAction cfg fl ref dedup = do
  repo <- resolveTangledOrBound cfg fl ref
  when (not (T.null (trrPkgDir repo))) $
    TIO.putStrLn ("note: stars on Tangled apply to the entire repository " <> trrRepoDid repo <> " (" <> trrSlug repo <> "), not only //" <> trrPkgDir repo <> ".")
  res <- tangledVote cfg (trrRepoDid repo) dedup >>= either dieTangled pure
  TIO.putStrLn $
    "==> " <> tvrAction res <> " " <> trrSlug repo <> " (" <> tvrRepoDid res <> ") as "
      <> tvrActingHandle res <> " (" <> tvrActingDid res <> ")"
      <> maybe "" (\s -> " [settlement=" <> s <> "]") (tvrSettlement res)
  when (tvrDuplicateRecords res) $
    TIO.putStrLn "warning: multiple duplicate star records exist on your PDS for this repo; pass --dedup to trim extras."

runUnvoteAction :: MaurConfig -> CommonFlags -> Text -> IO ()
runUnvoteAction cfg fl ref = do
  repo <- resolveTangledOrBound cfg fl ref
  when (not (T.null (trrPkgDir repo))) $
    TIO.putStrLn ("note: removing stars for the entire repository " <> trrRepoDid repo <> " (" <> trrSlug repo <> ").")
  res <- tangledUnvote cfg (trrRepoDid repo) >>= either dieTangled pure
  TIO.putStrLn $
    "==> " <> tvrAction res <> " " <> trrSlug repo <> " (" <> tvrRepoDid res <> ") as "
      <> tvrActingHandle res <> " (deleted " <> T.pack (show (tvrDeletedCount res)) <> " record(s))"
      <> maybe "" (\s -> " [settlement=" <> s <> "]") (tvrSettlement res)

-- | Resolve feedback target across Tangled, AUR (@aur/<pkg>@), and GitHub
-- (@gh:<o>/<r>@ / @github/<o>/<r>@ / @https://github.com/...@), following any
-- canonical Tangled @feedback_uri@ declared in @KBUILD.kl@ or @PKGBUILD@ @xdata@.
resolveFeedbackTarget :: MaurConfig -> CommonFlags -> Text -> IO (TangledResolvedRepo, Maybe Text, Text)
resolveFeedbackTarget cfg fl rawRef = do
  parsed <- either (dieCode 2) pure (parseTargetRef rawRef)
  case parsed of
    RefAur nm -> do
      rec <- fetchAurRemoteRecipe cfg nm >>= either die pure
      followCrossForgeUri ("aur/" <> nm) (armFeedbackUri rec)
    RefGithub {} -> do
      ghRepo <- resolveGithubTarget cfg fl rawRef
      rec    <- fetchGithubRemoteRecipe cfg ghRepo >>= either die pure
      let lbl = "github/" <> ghrOwner ghRepo <> "/" <> ghrRepo ghRepo
                  <> (if T.null (ghrPkgDir ghRepo) then "" else "//" <> ghrPkgDir ghRepo)
      followCrossForgeUri lbl (ghmFeedbackUri rec)
    _ -> do
      bindings <- either (const emptyBindingsStore) id <$> readBindings cfg
      case (isTangledTargetRef parsed, Map.lookup rawRef (bsPackages bindings)) of
        (False, Just b) | pbSourceKind b == "github", Just o <- pbOwnerHandle b, Just r <- pbSlug b -> do
          ghRepo <- githubResolve o r (pbPkgDir b) (pbTrackedRef b) >>= either die pure
          rec    <- fetchGithubRemoteRecipe cfg ghRepo >>= either die pure
          followCrossForgeUri ("github/" <> o <> "/" <> r) (ghmFeedbackUri rec)
        _ -> do
          repo <- resolveTangledOrBound cfg fl rawRef
          rec  <- fetchTangledRemoteRecipe cfg repo >>= either die pure
          pure (repo, trmFeedbackUri rec, fromMaybe (trrOwnerDid repo) (trrOwnerHandle repo) <> "/" <> trrSlug repo)
  where
    followCrossForgeUri srcLbl Nothing =
      dieCode 4 ("no canonical Tangled feedback_uri configured in KBUILD.kl or PKGBUILD for " <> srcLbl)
    followCrossForgeUri srcLbl (Just uri) =
      case extractFeedbackUriRepoDid uri of
        Nothing ->
          dieCode 6 ("malformed feedback_uri in " <> srcLbl <> ": " <> uri)
        Just repoDid -> do
          repo <- tangledResolve cfg repoDid Nothing Nothing >>= either dieTangled pure
          pure (repo, Just uri, srcLbl <> " -> " <> fromMaybe (trrOwnerDid repo) (trrOwnerHandle repo) <> "/" <> trrSlug repo)

runFeedbackListAction :: MaurConfig -> CommonFlags -> Text -> IO ()
runFeedbackListAction cfg fl ref = do
  (repo, mUri, dispLbl) <- resolveFeedbackTarget cfg fl ref
  fres <- tangledFeedbackResolve cfg (trrKnotUrl repo) (trrRepoDid repo) mUri True >>= either dieTangled pure
  case tfrCanonical fres of
    Just ticket -> do
      TIO.putStrLn ("=== Feedback: " <> tftTitle ticket <> " [" <> tftState ticket <> "] ===")
      TIO.putStrLn ("  uri      : " <> tftUri ticket <> " (verified)")
      TIO.putStrLn ("  repo     : " <> dispLbl)
      flist <- tangledFeedbackList cfg (trrKnotUrl repo) (trrRepoDid repo) (tftRkey ticket) 50 >>= either dieTangled pure
      if null (tflComments flist)
        then TIO.putStrLn "\n(no comments yet)"
        else forM_ (tflComments flist) $ \c -> do
          let indent = if maybe False (const True) (tfcReplyToRkey c) then "    " else ""
              who    = fromMaybe "(unknown)" (tfcAuthorDid c)
              whenTs = maybe "" (\t -> " @ " <> t) (tfcCreatedAt c)
              repTag = maybe "" (\r -> " (reply to " <> r <> ")") (tfcReplyToRkey c)
          TIO.putStrLn ("\n" <> indent <> "[" <> tfcRkey c <> "] " <> who <> whenTs <> repTag)
          forM_ (T.lines (tfcBody c)) (\ln -> TIO.putStrLn (indent <> "  " <> ln))
    Nothing -> do
      TIO.putStrLn ("(no canonical feedback_uri configured in KBUILD.kl or PKGBUILD for " <> dispLbl <> ")")
      when (not (null (tfrHints fres))) $ do
        TIO.putStrLn "\nNon-authoritative issue hints (NOT canonical; maintainer should run `maur feedback setup`):"
        forM_ (tfrHints fres) $ \h ->
          TIO.putStrLn ("  [UNVERIFIED] #" <> tfhRkey h <> "  " <> tfhTitle h <> "  " <> tfhUri h)

readCommentFromEditor :: IO Text
readCommentFromEditor = do
  mVis <- lookupEnv "VISUAL"
  mEd  <- lookupEnv "EDITOR"
  let editor = fromMaybe "vi" (case mVis of Just v | not (null v) -> Just v; _ -> case mEd of Just e | not (null e) -> Just e; _ -> Nothing)
  cwdDir <- getCurrentDirectory
  let tmpPath = cwdDir </> ".maur-feedback-edit.md"
  TIO.writeFile tmpPath "\n# Enter your package feedback comment above. Lines starting with '#' are ignored.\n"
  (_, _, _, ph) <- createProcess (proc editor [tmpPath])
  ec <- waitForProcess ph
  raw <- if ec == ExitSuccess then TIO.readFile tmpPath else pure ""
  _ <- readProcessWithExitCode "rm" ["-f", tmpPath] ""
  when (ec /= ExitSuccess) (die "editor exited non-zero; feedback post cancelled")
  pure (T.strip (T.unlines (filter (\l -> not ("#" `T.isPrefixOf` T.stripStart l)) (T.lines raw))))

runFeedbackPostAction :: MaurConfig -> CommonFlags -> Text -> Maybe Text -> Bool -> Maybe Text -> Bool -> IO ()
runFeedbackPostAction cfg fl ref mMsg useEd mReply resume = do
  (repo, mUri, dispLbl) <- resolveFeedbackTarget cfg fl ref
  uri <- case mUri of
    Just u  -> pure u
    Nothing -> dieCode 4 ("no canonical feedback_uri configured for " <> dispLbl <> "; refusing to post to unverified issues.")
  fres <- tangledFeedbackResolve cfg (trrKnotUrl repo) (trrRepoDid repo) (Just uri) False >>= either dieTangled pure
  ticket <- case tfrCanonical fres of
    Just t  -> pure t
    Nothing -> dieCode 6 ("canonical feedback ticket could not be verified on " <> trrKnotHost repo)
  body <- case (mMsg, useEd) of
    (Just m, _) -> pure m
    (Nothing, True) -> readCommentFromEditor
    (Nothing, False) -> do
      isTty <- hIsTerminalDevice stdin
      if isTty
        then readCommentFromEditor
        else T.strip <$> TIO.getContents
  when (T.null (T.strip body)) (dieCode 2 "feedback comment body is empty; aborting.")
  res <- tangledFeedbackPost cfg (trrKnotUrl repo) (trrRepoDid repo) (tftRkey ticket) body mReply resume >>= either dieTangled pure
  TIO.putStrLn $
    "==> Posted feedback comment " <> tfpUri res <> " (rkey=" <> tfpRkey res
      <> (if tfpRecovered res then ", recovered from journal without duplicate" else "")
      <> (if tfpRetries res > 0 then ", retries=" <> T.pack (show (tfpRetries res)) else "")
      <> ")"

detectLocalOriginRepo :: MaurConfig -> FilePath -> IO TangledResolvedRepo
detectLocalOriginRepo cfg repoRoot = do
  (ec, out, err) <- readProcessWithExitCode "git" ["-C", repoRoot, "remote", "get-url", "origin"] ""
  when (ec /= ExitSuccess) (die ("no git 'origin' remote found in " <> T.pack repoRoot <> ": " <> T.strip (T.pack err)))
  let originUrl = T.strip (T.pack out)
  tangledResolve cfg originUrl Nothing Nothing >>= either dieTangled pure

runFeedbackSetupAction :: MaurConfig -> CommonFlags -> Maybe Text -> Maybe Text -> Bool -> IO ()
runFeedbackSetupAction cfg fl mTitle mTicket resume = do
  cwdDir <- getCurrentDirectory
  (ecTop, topOut, _) <- readProcessWithExitCode "git" ["-C", cwdDir, "rev-parse", "--show-toplevel"] ""
  when (ecTop /= ExitSuccess) (die "feedback setup must be run inside a git repository")
  let repoRoot = T.unpack (T.strip (T.pack topOut))
      pkgDir   = case cfDir fl of
        Just d  -> repoRoot </> T.unpack d
        Nothing -> cwdDir
  repo <- detectLocalOriginRepo cfg repoRoot
  let title = fromMaybe "package-feedback" mTitle
  setupRes <- tangledFeedbackSetup cfg (trrKnotUrl repo) (trrRepoDid repo) title mTicket resume >>= either dieTangled pure
  let uri = tfsTicketUri setupRes
      kbPath = pkgDir </> "KBUILD.kl"
      pbPath = pkgDir </> "PKGBUILD"
  hasKb <- doesFileExist kbPath
  hasPb <- doesFileExist pbPath
  when (not hasKb && not hasPb) $
    TIO.putStrLn ("warning: neither KBUILD.kl nor PKGBUILD found in " <> T.pack pkgDir <> "; canonical URI is: " <> uri)
  when hasKb $ do
    rawKb <- TE.decodeUtf8Lenient <$> BS.readFile kbPath
    newKb <- either die pure (upsertKbuildFeedbackMeta rawKb uri (Just (tfsTitle setupRes)))
    TIO.writeFile kbPath newKb
    TIO.putStrLn ("  -> Updated " <> T.pack kbPath <> " (meta.feedback_uri)")
  when hasPb $ do
    rawPb <- TE.decodeUtf8Lenient <$> BS.readFile pbPath
    let newPb = upsertPkgbuildFeedbackXdata rawPb uri (Just (tfsTitle setupRes))
    TIO.writeFile pbPath newPb
    TIO.putStrLn ("  -> Updated " <> T.pack pbPath <> " (xdata tangled.feedback.uri)")
  TIO.putStrLn $
    "==> Canonical feedback thread ready: " <> uri
      <> (if tfsAdopted setupRes then " [adopted]" else "")
      <> (if tfsResumed setupRes then " [resumed]" else "")
  TIO.putStrLn "  -> Commit and push your recipe changes to publish the feedback_uri."

-- ---------------------------------------------------------------------------
-- Maintainer publishing (`auth setup-git`, `init`, `pull`, `push`)

extractHostFromUrl :: Text -> Maybe Text
extractHostFromUrl raw =
  case T.stripPrefix "https://" (T.strip raw) of
    Just rest -> Just (fst (T.breakOn "/" rest))
    Nothing -> case T.stripPrefix "http://" (T.strip raw) of
      Just rest -> Just (fst (T.breakOn "/" rest))
      Nothing   -> Nothing

wireGitCredentialHelper :: MaurConfig -> FilePath -> Text -> IO ()
wireGitCredentialHelper cfg repoRoot knotHost = do
  let scheme  = if "127.0.0.1" `T.isPrefixOf` knotHost || "localhost" `T.isPrefixOf` knotHost then "http" else "https"
      credKey = "credential." <> scheme <> "://" <> knotHost <> ".helper"
      helper  = "!" <> cfgTangledHelper cfg <> " git-credential"
  -- Reset any global credential.helper (e.g. cache/libsecret) for this knot host
  -- with an empty value first, then add our short-lived JWT helper (matching tangled-core).
  (ecClr, _, errClr) <- readProcessWithExitCode "git" ["-C", repoRoot, "config", "--local", "--replace-all", T.unpack credKey, ""] ""
  when (ecClr /= ExitSuccess) (die ("failed clearing git credential helper: " <> T.strip (T.pack errClr)))
  (ec, _, err) <- readProcessWithExitCode "git" ["-C", repoRoot, "config", "--local", "--add", T.unpack credKey, T.unpack helper] ""
  when (ec /= ExitSuccess) (die ("failed configuring git credential helper: " <> T.strip (T.pack err)))
  case cfgTangledAccount cfg of
    Just acc -> void (readProcessWithExitCode "git" ["-C", repoRoot, "config", "--local", "maur.user", T.unpack acc] "")
    Nothing  -> pure ()

runAuthSetupGitAction :: MaurConfig -> IO ()
runAuthSetupGitAction cfg = do
  cwdDir <- getCurrentDirectory
  (ecTop, topOut, _) <- readProcessWithExitCode "git" ["-C", cwdDir, "rev-parse", "--show-toplevel"] ""
  when (ecTop /= ExitSuccess) (die "auth setup-git must be run inside a git repository")
  let repoRoot = T.unpack (T.strip (T.pack topOut))
  remotes <- discoverGitRemotes (Just (cfgTangledKnot cfg)) repoRoot
  let tangledRemotes = [r | r <- remotes, ForgeTangled _ <- [grKind r]]
      pickedUrl = case [grUrl r | r <- tangledRemotes, grName r == "origin"]
                    ++ map grUrl tangledRemotes
                    ++ [grUrl r | r <- remotes, grName r == "origin"] of
        (u : _) -> Just u
        []      -> Nothing
  originUrl <- case pickedUrl of
    Just u | not (T.null u) -> pure u
    _ -> die "no Tangled or 'origin' remote found"
  knotHost <- case extractHostFromUrl originUrl of
    Just h | not (T.null h) -> pure h
    _ -> die ("cannot extract HTTPS knot host from remote URL: " <> originUrl)
  wireGitCredentialHelper cfg repoRoot knotHost
  TIO.putStrLn ("==> Wired `!" <> cfgTangledHelper cfg <> " git-credential` for " <> knotHost <> " in " <> T.pack repoRoot)

runInitAction :: MaurConfig -> InitOpts -> IO ()
runInitAction cfg opts = do
  cwdDir <- getCurrentDirectory
  (targetDir, pkgName) <- case (ioHere opts, ioName opts) of
    (True, Just nm)  -> pure (cwdDir, nm)
    (True, Nothing)  -> pure (cwdDir, T.pack (takeFileName cwdDir))
    (False, Just nm) -> pure (cwdDir </> T.unpack nm, nm)
    (False, Nothing) -> dieCode 2 "init expects a package name or `--here`"
  createDirectoryIfMissing True targetDir
  hasGit <- doesDirectoryExist (targetDir </> ".git")
  when (not hasGit) $ do
    (ec, _, err) <- readProcessWithExitCode "git" ["-C", targetDir, "init", "-q", "-b", "main"] ""
    when (ec /= ExitSuccess) (die ("git init failed: " <> T.strip (T.pack err)))

  let desc = fromMaybe ("Arch Linux package for " <> pkgName) (ioDescription opts)
  mFeedbackUri <- if ioLocalOnly opts || ioNoTangled opts
    then pure Nothing
    else do
      created <- tangledRepoCreate cfg pkgName (ioKnot opts) "main" (Just desc) (ioPrivate opts) >>= either dieTangled pure
      let remoteUrl =
            if cfgTangledRemoteStyle cfg == "named"
              then tcrKnotUrl created <> "/" <> tcrOwnerHandle created <> "/" <> tcrSlug created
              else tcrGitUrl created
      _ <- readProcessWithExitCode "git" ["-C", targetDir, "remote", "remove", "origin"] ""
      (ecRem, _, errRem) <- readProcessWithExitCode "git" ["-C", targetDir, "remote", "add", "origin", T.unpack remoteUrl] ""
      when (ecRem /= ExitSuccess) (die ("git remote add origin failed: " <> T.strip (T.pack errRem)))
      wireGitCredentialHelper cfg targetDir (tcrKnotHost created)
      recordTangledRefs cfg (maybeToList (formatTangledIndexRef (tcrOwnerHandle created) (tcrSlug created) ""))
      TIO.putStrLn ("==> Created Tangled repo: " <> tcrRepoDid created <> " (" <> tcrWebUrl created <> ")")
      TIO.putStrLn ("  -> origin = " <> remoteUrl)
      if ioNoFeedback opts
        then pure Nothing
        else do
          eFb <- tangledFeedbackSetup cfg (tcrKnotUrl created) (tcrRepoDid created) "package-feedback" Nothing False
          case eFb of
            Right fb -> do
              TIO.putStrLn ("  -> Canonical feedback thread: " <> tfsTicketUri fb)
              pure (Just (tfsTicketUri fb))
            Left err -> do
              TIO.hPutStrLn stderr ("maur: warning: feedback setup skipped (" <> renderTangledError err <> "); run `maur feedback setup` later.")
              pure Nothing

  when (ioAur opts) $ do
    let aurUrl = "ssh://aur@aur.archlinux.org/" <> pkgName <> ".git"
    _ <- readProcessWithExitCode "git" ["-C", targetDir, "remote", "remove", "aur"] ""
    (ecAur, _, errAur) <- readProcessWithExitCode "git" ["-C", targetDir, "remote", "add", "aur", T.unpack aurUrl] ""
    when (ecAur /= ExitSuccess) (die ("git remote add aur failed: " <> T.strip (T.pack errAur)))
    TIO.putStrLn ("  -> aur = " <> aurUrl <> " (aurweb creates on first HEAD:master push)")

  when (ioGithub opts) $ do
    ghUrl <- case (ioLocalOnly opts, ioGithubRepo opts) of
      (True, Just slug) -> pure ("https://github.com/" <> slug <> ".git")
      (True, Nothing)   -> die "init: --github with --local-only requires --github=<owner>/<repo>"
      (False, mSlug) -> do
        mGh <- findExecutable "gh"
        case mGh of
          Nothing -> die "init: --github requires `gh` CLI on PATH (or use --local-only --github=<owner>/<repo>)"
          Just ghBin -> do
            let targetRepo = fromMaybe pkgName mSlug
                visFlag    = if ioPrivate opts then "--private" else "--public"
            (ecGh, outGh, errGh) <- readProcessWithExitCode ghBin
              ["repo", "create", T.unpack targetRepo, visFlag, "--description", T.unpack desc] ""
            when (ecGh /= ExitSuccess) $
              die ("gh repo create failed: " <> T.strip (T.pack errGh))
            let rawUrl = T.strip (T.pack outGh)
            pure $
              if "https://github.com/" `T.isPrefixOf` rawUrl
                then (if ".git" `T.isSuffixOf` rawUrl then rawUrl else rawUrl <> ".git")
                else "https://github.com/" <> targetRepo <> ".git"
    _ <- readProcessWithExitCode "git" ["-C", targetDir, "remote", "remove", "github"] ""
    (ecGhAdd, _, errGhAdd) <- readProcessWithExitCode "git" ["-C", targetDir, "remote", "add", "github", T.unpack ghUrl] ""
    when (ecGhAdd /= ExitSuccess) (die ("git remote add github failed: " <> T.strip (T.pack errGhAdd)))
    TIO.putStrLn ("  -> github = " <> ghUrl)

  let writeKbuild   = not (ioPkgbuildOnly opts)
      writePkgbuild = not (ioKbuildOnly opts)
      kbPath = targetDir </> "KBUILD.kl"
      pbPath = targetDir </> "PKGBUILD"
      siPath = targetDir </> ".SRCINFO"
  when writeKbuild $ do
    exists <- doesFileExist kbPath
    when (not exists) $ do
      TIO.writeFile kbPath (scaffoldKbuildTemplate pkgName desc mFeedbackUri)
      TIO.putStrLn ("  -> Wrote " <> T.pack kbPath)
  when writePkgbuild $ do
    existsPb <- doesFileExist pbPath
    when (not existsPb) $ do
      TIO.writeFile pbPath (scaffoldPkgbuildTemplate pkgName desc mFeedbackUri)
      TIO.putStrLn ("  -> Wrote " <> T.pack pbPath)
    existsSi <- doesFileExist siPath
    when (not existsSi) $ do
      TIO.writeFile siPath (scaffoldSrcInfoTemplate pkgName desc)
      TIO.putStrLn ("  -> Wrote " <> T.pack siPath)
  TIO.putStrLn ("==> Initialized package repository in " <> T.pack targetDir)

runPullAction :: MaurConfig -> CommonFlags -> Maybe Text -> Maybe FilePath -> IO ()
runPullAction cfg _ Nothing _ = do
  cwdDir <- getCurrentDirectory
  (ec, out, err) <- readProcessWithExitCode "git" ["-C", cwdDir, "pull", "--ff-only"] ""
  when (not (null out)) (putStr out)
  when (ec /= ExitSuccess) (die ("git pull --ff-only failed: " <> T.strip (T.pack err)))
  -- Warn if .SRCINFO is stale or dual-recipe parity drifted
  checkStaleSrcInfoWarn cfg cwdDir
  pWarns <- checkLocalDualRecipeParity (cfgArch cfg) cwdDir
  forM_ pWarns (\w -> TIO.hPutStrLn stderr ("maur: warning: " <> w))
runPullAction cfg fl (Just rawRef) mDest = do
  -- Acting-user bare-name shorthand when logged in (unlike `-G`/`maur get`!)
  resolvedRef <- case parseTargetRef rawRef of
    Right (RefBare bare) -> do
      eSt <- tangledAuthStatus cfg True
      case eSt of
        Right st
          | Just defDid <- tasDefaultDid st
          , Just acc <- findAcc defDid (tasAccounts st) ->
              pure (taeHandle acc <> "/" <> bare)
        _ -> pure rawRef
    _ -> pure rawRef
  runGetAction cfg fl resolvedRef mDest
  where
    findAcc _ [] = Nothing
    findAcc d (a : as)
      | taeDid a == d = Just a
      | otherwise     = findAcc d as

-- | Compute fresh @.SRCINFO@ without ever running unsandboxed host @makepkg@:
-- uses pure Haskell 'exportKbuildFile' when @PKGBUILD@ is generated from
-- @KBUILD.kl@, and strictly offline read-only 'runSandboxedPrintSrcInfo'
-- (@pivot_root@, @net:none@, RO @/work@, Landlock, seccomp) for hand-written
-- @PKGBUILD@ files.
generateFreshSrcInfo :: MaurConfig -> FilePath -> IO (Either Text Text)
generateFreshSrcInfo cfg dir = do
  let kbPath = dir </> "KBUILD.kl"
      pbPath = dir </> "PKGBUILD"
  hasKb <- doesFileExist kbPath
  hasPb <- doesFileExist pbPath
  if hasKb && hasPb
    then do
      pbDisk <- TE.decodeUtf8Lenient <$> BS.readFile pbPath
      if isGeneratedPkgbuild pbDisk
        then fmap snd <$> exportKbuildFile kbPath
        else runSandboxedPrintSrcInfo cfg dir
    else if hasPb
      then runSandboxedPrintSrcInfo cfg dir
      else pure (Left ("no PKGBUILD found in " <> T.pack dir))

checkStaleSrcInfoWarn :: MaurConfig -> FilePath -> IO ()
checkStaleSrcInfoWarn cfg dir = do
  hasPb <- doesFileExist (dir </> "PKGBUILD")
  hasSi <- doesFileExist (dir </> ".SRCINFO")
  when (hasPb && hasSi) $ do
    eFresh <- generateFreshSrcInfo cfg dir
    case eFresh of
      Right freshOut -> do
        diskSi <- TE.decodeUtf8Lenient <$> BS.readFile (dir </> ".SRCINFO")
        when (T.strip freshOut /= T.strip diskSi) $
          TIO.hPutStrLn stderr "maur: warning: .SRCINFO is out of date with PKGBUILD (run `maur push --regen-srcinfo` or `maur export` and commit)."
      Left err ->
        TIO.hPutStrLn stderr ("maur: warning: could not verify .SRCINFO freshness: " <> err)

renderSyncState :: SyncState -> Text
renderSyncState SyncEqual          = "synced"
renderSyncState (SyncAhead n)      = "ahead +" <> T.pack (show n)
renderSyncState (SyncBehind n)     = "behind -" <> T.pack (show n)
renderSyncState (SyncDiverged a b) = "diverged +" <> T.pack (show a) <> "/-" <> T.pack (show b)
renderSyncState SyncUnpushed       = "unpushed"

runPushAction :: MaurConfig -> PushOpts -> IO ()
runPushAction cfg opts = do
  cwdDir <- getCurrentDirectory
  (ecTop, topOut, _) <- readProcessWithExitCode "git" ["-C", cwdDir, "rev-parse", "--show-toplevel"] ""
  when (ecTop /= ExitSuccess) (die "push must be run inside a git repository")
  let repoRoot = T.unpack (T.strip (T.pack topOut))
      pkgDir   = case poDir opts of
        Just d  -> repoRoot </> T.unpack d
        Nothing -> cwdDir

  -- 1. --regen-srcinfo writes .SRCINFO on disk and REFUSES to push until committed!
  when (poRegenSrcInfo opts) $ do
    hasPb <- doesFileExist (pkgDir </> "PKGBUILD")
    when (not hasPb) (die ("--regen-srcinfo: no PKGBUILD found in " <> T.pack pkgDir))
    out <- generateFreshSrcInfo cfg pkgDir >>= either die pure
    TIO.writeFile (pkgDir </> ".SRCINFO") out
    TIO.putStrLn ("==> Regenerated " <> T.pack (pkgDir </> ".SRCINFO"))
    dieCode 2 "refusing to push with newly regenerated .SRCINFO; review and `git commit .SRCINFO` before pushing."

  (_, curBrOut, _) <- readProcessWithExitCode "git" ["-C", repoRoot, "branch", "--show-current"] ""
  let curBr = T.strip (T.pack curBrOut)

  -- 2. Discover configured remotes across Tangled / GitHub / AUR (+ optional --create)
  remotes0 <- discoverGitRemotes (Just (cfgTangledKnot cfg)) repoRoot
  let hasOrigin = any (\r -> grName r == "origin") remotes0
  remotes <- if not hasOrigin && poCreate opts
    then do
      let slug   = T.pack (takeFileName repoRoot)
          branch = if T.null curBr then "main" else curBr
      created <- tangledRepoCreate cfg slug (poKnot opts) branch Nothing (poPrivate opts) >>= either dieTangled pure
      let url = tcrGitUrl created
      (ecAdd, _, errAdd) <- readProcessWithExitCode "git" ["-C", repoRoot, "remote", "add", "origin", T.unpack url] ""
      when (ecAdd /= ExitSuccess) (die ("git remote add origin failed: " <> T.strip (T.pack errAdd)))
      wireGitCredentialHelper cfg repoRoot (tcrKnotHost created)
      TIO.putStrLn ("==> Created Tangled repo " <> tcrRepoDid created <> " and added origin " <> url)
      discoverGitRemotes (Just (cfgTangledKnot cfg)) repoRoot
    else pure remotes0

  -- 2b. --status: display multi-forge sync status & AUR gate readiness without pushing
  when (poStatus opts) $ do
    (_, shaOut, _) <- readProcessWithExitCode "git" ["-C", repoRoot, "rev-parse", "--short", "HEAD"] ""
    (_, stOut, _)  <- readProcessWithExitCode "git" ["-C", repoRoot, "status", "--porcelain"] ""
    let shaTxt   = T.strip (T.pack shaOut)
        dirtyTxt = if T.null (T.strip (T.pack stOut)) then "clean" else "dirty"
        selectedNames = either (const []) (map grName) (selectPushRemotes (poTargets opts) remotes)
    TIO.putStrLn ("HEAD   : " <> (if T.null curBr then "(detached)" else curBr) <> " @ " <> shaTxt <> " (" <> dirtyTxt <> ")")
    siMaybe <- do
      let siP = pkgDir </> ".SRCINFO"
      ex <- doesFileExist siP
      if ex
        then either (const Nothing) Just . parseSrcInfo . TE.decodeUtf8Lenient <$> BS.readFile siP
        else pure Nothing
    if null remotes
      then TIO.putStrLn "Remotes: (none configured)"
      else forM_ remotes $ \r -> do
        st <- checkRemoteSyncState repoRoot r curBr
        let tgtBr   = forgeTargetBranch (grKind r) curBr
            active  = if grName r `elem` selectedNames then "*" else " "
            lbl     = forgeKindLabel (grKind r)
        TIO.putStrLn ("  " <> active <> " " <> grName r <> " [" <> lbl <> "] -> " <> tgtBr <> " (" <> renderSyncState st <> ")  " <> grUrl r)
        case grKind r of
          ForgeAur {} -> do
            aurErrs <- validateAurPushRemote repoRoot r siMaybe
            if null aurErrs
              then TIO.putStrLn "      aurweb gates: ok"
              else TIO.putStrLn ("      aurweb gates: FAIL — " <> T.intercalate "; " aurErrs)
          _ -> pure ()
    exitWith ExitSuccess

  when (null remotes) $
    die "no git remotes configured (pass `--create` or run `maur init`)."

  targets <- either die pure (selectPushRemotes (poTargets opts) remotes)

  -- 3. All-or-nothing pre-push hygiene gates across ALL targeted forges (unless --no-check)
  when (not (poNoCheck opts)) $ do
    let kbPath = pkgDir </> "KBUILD.kl"
        pbPath = pkgDir </> "PKGBUILD"
        siPath = pkgDir </> ".SRCINFO"
    hasKb <- doesFileExist kbPath
    hasPb <- doesFileExist pbPath
    hasSi <- doesFileExist siPath
    when (not hasKb && not hasPb) $
      die ("pre-push check failed: neither KBUILD.kl nor PKGBUILD found in " <> T.pack pkgDir)

    -- 3a. Validate KBUILD.kl statically (`kline check` + `Verify` + boundedness)
    mKbMod <- if hasKb
      then loadModuleFile kbPath >>= \case
        Left diag -> die ("pre-push KBUILD.kl check failed: " <> formatDiag diag)
        Right cm  -> do
          let checkEntries = case cmDefault cm of
                Just c  -> [("default", c)]
                Nothing -> [(nm, c) | nm <- cmEntryOrder cm, Just c <- [Map.lookup nm (cmEntries cm)]]
          forM_ checkEntries $ \(nm, entry) ->
            case verifyReport (lowerScript entry) of
              Left errs ->
                die ("pre-push KBUILD.kl verification failed in entry '" <> nm <> "': " <> T.intercalate "; " errs)
              Right s | vsHasUnboundedRepeat s ->
                die ("pre-push KBUILD.kl check failed: entry '" <> nm <> "' contains an unbounded 'repeat' (specify 'max=N')")
              Right _ -> pure ()
          pure (Just cm)
      else pure Nothing

    -- 3b. Verify generated PKGBUILD freshness against KBUILD.kl (before .SRCINFO check)
    when (hasKb && hasPb) $ do
      pbDisk <- TE.decodeUtf8Lenient <$> BS.readFile pbPath
      when (isGeneratedPkgbuild pbDisk) $ do
        (freshPb, _) <- exportKbuildFile kbPath >>= either (die . ("pre-push generated PKGBUILD check failed: " <>)) pure
        when (T.strip freshPb /= T.strip pbDisk) $
          die "pre-push check failed: generated PKGBUILD is stale compared to KBUILD.kl (run `maur export`, commit, and retry)."

    -- 3c. Validate .SRCINFO exists and matches fresh metadata (pure KBUILD.kl or sandboxed printsrcinfo)
    mParsedSi <- if hasPb
      then do
        when (not hasSi) $
          die "pre-push check failed: PKGBUILD exists without .SRCINFO (run `maur push --regen-srcinfo` or `maur export`, commit, and retry)."
        freshOut <- generateFreshSrcInfo cfg pkgDir >>= either (die . ("pre-push .SRCINFO check failed: " <>)) pure
        diskSi <- TE.decodeUtf8Lenient <$> BS.readFile siPath
        when (T.strip freshOut /= T.strip diskSi) $
          die "pre-push check failed: .SRCINFO is stale compared to PKGBUILD (run `maur push --regen-srcinfo` or `maur export`, commit, and retry)."
        case parseSrcInfo diskSi of
          Left err -> die ("pre-push .SRCINFO parse failed: " <> err)
          Right si -> pure (Just si)
      else pure Nothing

    -- 3d. Cross-recipe parity check when both KBUILD.kl and PKGBUILD exist
    pWarns <- checkLocalDualRecipeParity (cfgArch cfg) pkgDir
    when (not (null pWarns)) $ do
      forM_ pWarns (\w -> TIO.hPutStrLn stderr ("maur: " <> w))
      die "pre-push check failed: dual-recipe parity drift detected between KBUILD.kl and PKGBUILD/.SRCINFO (pass --no-check to override)."

    -- 3d. Feedback URI authority validation against configured Tangled repo DID
    let tangledDids = mapMaybe remoteTangledDid targets ++ mapMaybe remoteTangledDid remotes
        mTangledDid = case tangledDids of
          (d : _) -> Just d
          []      -> Nothing
    pbFbUri <- if hasPb
      then xrFeedbackUri . parsePkgbuildXdata . TE.decodeUtf8Lenient <$> BS.readFile pbPath
      else pure Nothing
    let kbFbUri = mKbMod >>= fst . readKbuildFeedbackMeta
        fbUris  = nub [u | Just u <- [kbFbUri, pbFbUri]]
    case mTangledDid of
      Just repoDid ->
        forM_ fbUris $ \u ->
          when (not (("at://" <> repoDid <> "/org.tangled.track.ticket/") `T.isPrefixOf` u)) $
            dieCode 6 ("pre-push check failed: feedback_uri " <> u <> " does not belong to Tangled repository " <> repoDid)
      Nothing -> pure ()

    -- 3e. Require clean committed working tree
    (ecSt, stOut, _) <- readProcessWithExitCode "git" ["-C", repoRoot, "status", "--porcelain"] ""
    when (ecSt == ExitSuccess && not (T.null (T.strip (T.pack stOut)))) $
      die "pre-push check failed: working tree has uncommitted changes (commit your changes or pass --no-check)."

    -- 3f. AUR (aurweb) tree & transport gates for every targeted AUR remote (before pushing anywhere!)
    aurErrors <- concat <$> forM targets (\r ->
      case grKind r of
        ForgeAur {} -> do
          errs <- validateAurPushRemote repoRoot r mParsedSi
          pure (map (\e -> grName r <> ": " <> e) errs)
        _ -> pure [])
    when (not (null aurErrors)) $ do
      forM_ aurErrors (\e -> TIO.hPutStrLn stderr ("maur: pre-push AUR check: " <> e))
      die "pre-push check failed: AUR (aurweb) policy violation (fix errors, narrow with --only <remote>, or pass --no-check)."

  -- 4. Dry-run preview or execute synchronized push across all targeted forges
  if poDryRun opts
    then do
      TIO.putStrLn "==> [dry-run] Pre-push checks passed. Push plan:"
      forM_ targets $ \r -> do
        let refspec = forgePushRefspec (grKind r) curBr
            lbl     = forgeKindLabel (grKind r)
            tagNote =
              if not (poTags opts)
                then ""
                else if forgeSupportsTags (grKind r)
                  then " + --tags"
                  else " (tags skipped on AUR)"
        TIO.putStrLn ("  -> " <> grName r <> " [" <> lbl <> "]: git push " <> grName r <> " " <> refspec <> tagNote <> "  (" <> grUrl r <> ")")
    else do
      forM_ targets $ \r -> do
        let refspec  = forgePushRefspec (grKind r) curBr
            lbl      = forgeKindLabel (grKind r)
            setUpstr = grName r == "origin" && not (T.null curBr) && case grKind r of ForgeAur {} -> False; _ -> True
            pushArgs = ["push"] ++ ["-u" | setUpstr] ++ [T.unpack (grName r), T.unpack refspec]
        TIO.putStrLn ("==> Pushing " <> refspec <> " -> " <> grName r <> " [" <> lbl <> "] (" <> grUrl r <> ")")
        (_, _, _, ph) <- createProcess (proc "git" (["-C", repoRoot] ++ pushArgs))
        ecPush <- waitForProcess ph
        case ecPush of
          ExitSuccess -> pure ()
          ExitFailure c -> do
            TIO.hPutStrLn stderr ("maur: push failed on remote '" <> grName r <> "' [" <> lbl <> "]")
            exitInt c
        when (poTags opts) $
          if forgeSupportsTags (grKind r)
            then do
              TIO.putStrLn ("  -> Pushing tags -> " <> grName r <> " [" <> lbl <> "]")
              (_, _, _, phT) <- createProcess (proc "git" ["-C", repoRoot, "push", T.unpack (grName r), "--tags"])
              ecTag <- waitForProcess phT
              case ecTag of
                ExitSuccess   -> pure ()
                ExitFailure c -> do
                  TIO.hPutStrLn stderr ("maur: tag push failed on remote '" <> grName r <> "' [" <> lbl <> "]")
                  exitInt c
            else
              TIO.putStrLn ("  -> Skipping --tags on " <> grName r <> " [aur] (aurweb rejects refs/tags/*).")
        case grKind r of
          ForgeGithub o repoNm -> recordGithubRefs cfg (maybeToList (formatGithubIndexRef o repoNm (fromMaybe "" (poDir opts))))
          _                    -> pure ()
      TIO.putStrLn ("==> Push complete (" <> T.intercalate ", " (map grName targets) <> ").")

-- ---------------------------------------------------------------------------
-- Local completion index & fast zero-network completion (`maur index`, `__complete`)

formatAgeSecs :: Maybe Int64 -> Text
formatAgeSecs Nothing = "never"
formatAgeSecs (Just s)
  | s < 60    = T.pack (show s) <> "s ago"
  | s < 3600  = T.pack (show (s `div` 60)) <> "m ago"
  | s < 86400 = T.pack (show (s `div` 3600)) <> "h ago"
  | otherwise = T.pack (show (s `div` 86400)) <> "d ago"

formatIndexStats :: IndexSourceStats -> Text
formatIndexStats st
  | not (issExists st) = "(not cached; run `maur index refresh`)"
  | otherwise =
      T.pack (show (issCount st)) <> " entries (updated " <> formatAgeSecs (issAgeSecs st)
        <> maybe "" (\d -> ", " <> d) (issDetail st) <> ")"

runIndexAction :: MaurConfig -> IndexOp -> IO ()
runIndexAction cfg IndexStatus = do
  rep <- getIndexStatus cfg
  TIO.putStrLn ("index_dir : " <> T.pack (isrDir rep))
  TIO.putStrLn ("installed : " <> T.pack (show (isrInstalled rep)) <> " (live /var/lib/pacman/local)")
  TIO.putStrLn ("tracked   : " <> T.pack (show (isrTracked rep)) <> " (live bindings.json + ledger.git)")
  TIO.putStrLn ("repos     : " <> formatIndexStats (isrRepos rep))
  TIO.putStrLn ("aur       : " <> formatIndexStats (isrAur rep))
  TIO.putStrLn ("tangled   : " <> formatIndexStats (isrTangled rep))
  TIO.putStrLn ("github    : " <> formatIndexStats (isrGithub rep))
runIndexAction cfg (IndexRefresh opts) = do
  let anyExplicit = iroAur opts || iroTangled opts || iroRepos opts
      doRepos     = if anyExplicit then iroRepos opts else True
      doAur       = if anyExplicit then iroAur opts else "aur" `elem` cfgSources cfg
      doTangled   = iroTangled opts
      force       = iroForce opts
  when doRepos $ do
    eR <- refreshReposIndex cfg force
    case eR of
      Left err -> TIO.hPutStrLn stderr ("maur: warning: repos index refresh failed: " <> err)
      Right (RefreshUpdated n)     -> TIO.putStrLn ("==> repos index: updated (" <> T.pack (show n) <> " packages)")
      Right (RefreshNotModified n) -> TIO.putStrLn ("==> repos index: unchanged (" <> T.pack (show n) <> " packages)")
      Right (RefreshFresh n)       -> TIO.putStrLn ("==> repos index: up to date (" <> T.pack (show n) <> " packages)")
  when doAur $ do
    eA <- refreshAurIndex cfg True
    case eA of
      Left err -> TIO.hPutStrLn stderr ("maur: warning: AUR index refresh failed: " <> err)
      Right (RefreshUpdated n)     -> TIO.putStrLn ("==> aur index: downloaded (" <> T.pack (show n) <> " packages)")
      Right (RefreshNotModified n) -> TIO.putStrLn ("==> aur index: 304 Not Modified (" <> T.pack (show n) <> " packages)")
      Right (RefreshFresh n)       -> TIO.putStrLn ("==> aur index: fresh within TTL (" <> T.pack (show n) <> " packages)")
  when doTangled $ do
    eT <- refreshTangledIndex cfg (iroMaxPages opts)
    case eT of
      Left err -> die err
      Right (fetched, total) ->
        TIO.putStrLn ("==> tangled index: seeded " <> T.pack (show fetched) <> " hit(s) (" <> T.pack (show total) <> " unique refs cached)")

refreshIndexOnUpgrade :: MaurConfig -> [Text] -> Bool -> Bool -> IO ()
refreshIndexOnUpgrade cfg srcs repoOnly forceRefresh = do
  _ <- refreshReposIndex cfg False
  when (not repoOnly && "aur" `elem` srcs) $ do
    eA <- refreshAurIndex cfg forceRefresh
    case eA of
      Left err -> TIO.hPutStrLn stderr ("maur: note: AUR completion index refresh skipped (" <> err <> ")")
      Right _  -> pure ()

runCompleteAction :: MaurConfig -> CompleteFormat -> [Text] -> IO ()
runCompleteAction cfg fmt ws = do
  items <- runComplete cfg ws
  forM_ items (TIO.putStrLn . formatCompleteItem fmt)

-- ---------------------------------------------------------------------------
-- Upstream version discovery & atomic recipe bumping (`maur bump`)

nvcheckerHint :: Text
nvcheckerHint = T.unlines
  [ "no .nvchecker.toml found in recipe directory."
  , "Create .nvchecker.toml (supported by both maur bump and aurweb), for example:"
  , ""
  , "  [<pkgbase>]"
  , "  source = \"github\"           # or \"tangled\" / \"git\""
  , "  github = \"owner/repo\"       # or tangled = \"owner/slug\", git = \"https://...\""
  , "  use_max_release = true      # or use_max_tag = true / use_latest_release = true"
  , "  include_regex = 'v[0-9]+\\.[0-9]+\\.[0-9]+'"
  , "  prefix = \"v\""
  , ""
  , "Or pass an explicit target version: maur bump <version>"
  ]

runBumpAction :: MaurConfig -> BumpOpts -> IO ()
runBumpAction cfg opts = do
  cwdDir <- getCurrentDirectory
  (ecTop, topOut, _) <- readProcessWithExitCode "git" ["-C", cwdDir, "rev-parse", "--show-toplevel"] ""
  let mRepoRoot = if ecTop == ExitSuccess then Just (T.unpack (T.strip (T.pack topOut))) else Nothing
      pkgDir = case boDir opts of
        Just d  -> fromMaybe cwdDir mRepoRoot </> T.unpack d
        Nothing -> cwdDir
      kbPath = pkgDir </> "KBUILD.kl"
      pbPath = pkgDir </> "PKGBUILD"
      siPath = pkgDir </> ".SRCINFO"

  hasKb <- doesFileExist kbPath
  hasPb <- doesFileExist pbPath
  hasSi <- doesFileExist siPath
  when (not hasKb && not hasPb) $
    die ("bump: neither KBUILD.kl nor PKGBUILD found in " <> T.pack pkgDir)

  -- 1. Load current recipe metadata
  (pkgBase, oldVer, oldRel, curSources, curSums) <-
    if hasKb
      then do
        cm <- loadModuleFile kbPath >>= either (die . formatDiag) pure
        let m    = cmMeta cm
            nm   = fromMaybe (T.pack (takeFileName pkgDir)) (metaText "name" m)
            ver  = fromMaybe "0" (metaText "version" m)
            rel  = fromMaybe "1" (metaText "release" m)
            srcs = fromMaybe [] (metaTextList "sources" m)
            sums = fromMaybe [] (metaTextList "sha256sums" m)
        pure (nm, ver, rel, srcs, sums)
      else do
        siRaw <- if hasSi
          then TE.decodeUtf8Lenient <$> BS.readFile siPath
          else generateFreshSrcInfo cfg pkgDir >>= either die pure
        si <- either die pure (parseSrcInfo siRaw)
        let srcs = SI.effectiveSources (cfgArch cfg) si
            sums = fromMaybe [] (Map.lookup ChkSha256 (siChecksums si))
        pure (siPkgBase si, siPkgVer si, siPkgRel si, srcs, sums)

  -- 2. Locate and parse optional .nvchecker.toml
  nvPathPkg  <- doesFileExist (pkgDir </> ".nvchecker.toml")
  nvPathRoot <- case mRepoRoot of
    Just rr | rr /= pkgDir -> doesFileExist (rr </> ".nvchecker.toml")
    _                      -> pure False
  mNvEntry <-
    if nvPathPkg
      then do
        raw <- TE.decodeUtf8Lenient <$> BS.readFile (pkgDir </> ".nvchecker.toml")
        entries <- either die pure (parseNvCheckerToml raw)
        Just <$> either die pure (selectNvEntry pkgBase entries)
      else if nvPathRoot
        then do
          let rr = fromMaybe pkgDir mRepoRoot
          raw <- TE.decodeUtf8Lenient <$> BS.readFile (rr </> ".nvchecker.toml")
          entries <- either die pure (parseNvCheckerToml raw)
          Just <$> either die pure (selectNvEntry pkgBase entries)
        else pure Nothing

  -- 3. Resolve upstream release (or construct explicit manual bump when no .nvchecker.toml)
  rel0 <- case (mNvEntry, boVersion opts) of
    (Nothing, Nothing) ->
      die nvcheckerHint
    (Nothing, Just vRaw) -> do
      when (boCheck opts) (die nvcheckerHint)
      let v = T.strip vRaw
      pure UpstreamRelease
        { urVersion      = v
        , urTagName      = v
        , urCommitOid    = Nothing
        , urAssetDigests = Map.empty
        , urAssetBlobs   = Map.empty
        , urSourceLabel  = "explicit"
        }
    (Just nv, mExpRaw) -> do
      let mExp = fmap (\v0 ->
            let v = T.strip v0
            in case nvePrefix nv of
                 Just p | p `T.isPrefixOf` v -> T.drop (T.length p) v
                 _                           -> v) mExpRaw
      resolveUpstreamRelease cfg nv mExp (boForce opts) >>= either die pure

  let newVer = urVersion rel0
      newTag = urTagName rel0
      oldTag = maybe oldVer (<> oldVer) (mNvEntry >>= nvePrefix)
      verCmp = compareArchVersion newVer oldVer

  -- 4. Check-only / up-to-date / downgrade guard
  case verCmp of
    EQ | not (boForce opts) -> do
      TIO.putStrLn (pkgBase <> ": " <> oldVer <> "-" <> oldRel <> " (already up to date; tag " <> newTag <> ", " <> urSourceLabel rel0 <> ")")
      exitWith ExitSuccess
    LT | not (boForce opts) ->
      if boCheck opts
        then do
          TIO.putStrLn (pkgBase <> ": local " <> oldVer <> " is newer than upstream " <> newVer <> " (tag " <> newTag <> ", " <> urSourceLabel rel0 <> ")")
          exitWith ExitSuccess
        else
          die ("refusing to downgrade " <> pkgBase <> " from " <> oldVer <> " to " <> newVer <> " (pass --force to override).")
    _ -> pure ()

  when (boCheck opts) $ do
    let extras =
          [ "tag " <> newTag ]
          ++ maybe [] (\o -> ["commit " <> T.take 12 o]) (urCommitOid rel0)
          ++ [ T.pack (show (Map.size (urAssetDigests rel0))) <> " upstream digest(s)" | not (Map.null (urAssetDigests rel0)) ]
    TIO.putStrLn (pkgBase <> ": " <> oldVer <> " -> " <> newVer <> " (" <> T.intercalate ", " extras <> "; " <> urSourceLabel rel0 <> ")")
    exitWith ExitSuccess

  -- 5. Lazily resolve GitHub tag -> peeled commit OID if any source pins #commit= / _commit=
  pbRaw0 <- if hasPb then TE.decodeUtf8Lenient <$> BS.readFile pbPath else pure ""
  kbRaw0 <- if hasKb then TE.decodeUtf8Lenient <$> BS.readFile kbPath else pure ""
  let needsCommitOid =
        any ("#commit=" `T.isInfixOf`) curSources
          || "#commit=" `T.isInfixOf` pbRaw0
          || "_commit=" `T.isInfixOf` pbRaw0
  rel <- case (needsCommitOid, urCommitOid rel0, mNvEntry) of
    (True, Nothing, Just nv)
      | NvGithub ownerRepo _ _ <- nveSource nv -> do
          oid <- resolveGithubTagCommitOid ownerRepo newTag >>= either die pure
          pure rel0 { urCommitOid = Just oid }
    _ -> pure rel0

  -- 6. --dry-run preview (zero downloads, zero disk writes)
  when (boDryRun opts) $ do
    let rewrittenPreview =
          map (rewriteSourceEntry oldVer newVer oldTag newTag (urCommitOid rel) (urAssetBlobs rel)) curSources
        files =
          ["KBUILD.kl" | hasKb] ++ ["PKGBUILD" | hasPb] ++ [".SRCINFO" | hasPb]
    TIO.putStrLn ("==> [dry-run] Would bump " <> pkgBase <> ": " <> oldVer <> "-" <> oldRel <> " -> " <> newVer <> "-1 (tag " <> newTag <> ", " <> urSourceLabel rel <> ")")
    maybe (pure ()) (\o -> TIO.putStrLn ("  commit : " <> o)) (urCommitOid rel)
    when (not (Map.null (urAssetDigests rel))) $
      TIO.putStrLn ("  digests: " <> T.pack (show (Map.size (urAssetDigests rel))) <> " upstream release asset digest(s) available")
    TIO.putStrLn ("  files  : " <> T.intercalate ", " files)
    when (not (null rewrittenPreview)) $ do
      TIO.putStrLn "  sources:"
      forM_ rewrittenPreview (\s -> TIO.putStrLn ("    " <> s))
    exitWith ExitSuccess

  -- 7. Stage, download, verify, rewrite, and validate atomically in a temp directory
  TIO.putStrLn ("==> Bumping " <> pkgBase <> ": " <> oldVer <> "-" <> oldRel <> " -> " <> newVer <> "-1 (tag " <> newTag <> ", " <> urSourceLabel rel <> ")")
  let bumpCacheDir = cfgCacheDir cfg </> "bump" </> T.unpack pkgBase
      pbKind = if hasPb then detectPkgbuildChecksumKind (cfgArch cfg) pbRaw0 else ChkKindSha256 Nothing

  (ecTmp, tmpOut, tmpErr) <- readProcessWithExitCode "mktemp" ["-d", "/tmp/maur-bump-XXXXXX"] ""
  when (ecTmp /= ExitSuccess) (die ("mktemp -d failed: " <> T.strip (T.pack tmpErr)))
  let stagingDir = T.unpack (T.strip (T.pack tmpOut))

  bracket (pure stagingDir) (\d -> do ex <- doesDirectoryExist d; when ex (removeDirectoryRecursive d)) $ \stDir -> do
    when hasKb (copyFile kbPath (stDir </> "KBUILD.kl"))
    when hasPb (copyFile pbPath (stDir </> "PKGBUILD"))
    when hasSi (copyFile siPath (stDir </> ".SRCINFO"))

    -- Copy local non-URL source files into stagingDir so makepkg --verifysource sees them
    forM_ curSources $ \s -> case parseSourceSpec s of
      SrcLocal fn -> do
        let srcF = pkgDir </> T.unpack fn
        ex <- doesFileExist srcF
        when ex (copyFile srcF (stDir </> T.unpack fn))
      _ -> pure ()

    -- Determine authoritative rewritten target sources
    let genPbMode = hasKb && hasPb && isGeneratedPkgbuild pbRaw0
    (pbVerUpdated, targetSources) <-
      if hasPb && not genPbMode
        then do
          let pbUpdated = rewritePkgbuildVersion newVer (urCommitOid rel) pbRaw0
          TIO.writeFile (stDir </> "PKGBUILD") pbUpdated
          siOut <- runSandboxedPrintSrcInfo cfg stDir >>= either (die . ("updated PKGBUILD .SRCINFO check failed: " <>)) pure
          siTmp <- either die pure (parseSrcInfo siOut)
          let srcs = map (rewriteSourceEntry oldVer newVer oldTag newTag (urCommitOid rel) (urAssetBlobs rel))
                         (SI.effectiveSources (cfgArch cfg) siTmp)
          pure (pbUpdated, srcs)
        else
          let srcs = map (rewriteSourceEntry oldVer newVer oldTag newTag (urCommitOid rel) (urAssetBlobs rel)) curSources
          in pure ("", srcs)

    -- Download HTTP sources into isolated bump cache and cross-check upstream digests
    (sha256Sums, pbSums, logLines) <-
      downloadAndVerifySources pkgDir bumpCacheDir pbKind (Just rel) targetSources curSums
        >>= either die pure
    forM_ logLines TIO.putStrLn

    -- Finalize KBUILD.kl in stagingDir and validate statically (kline check --bounded)
    when hasKb $ do
      kbFinal <- either die pure
        (rewriteKbuildMeta oldVer newVer oldTag newTag (urCommitOid rel) (urAssetBlobs rel) sha256Sums kbRaw0)
      TIO.writeFile (stDir </> "KBUILD.kl") kbFinal
      cmNew <- loadModuleFile (stDir </> "KBUILD.kl") >>= either (die . ("updated KBUILD.kl check failed: " <>) . formatDiag) pure
      let checkEntries = case cmDefault cmNew of
            Just c  -> [("default", c)]
            Nothing -> [(nm, c) | nm <- cmEntryOrder cmNew, Just c <- [Map.lookup nm (cmEntries cmNew)]]
      forM_ checkEntries $ \(nm, entry) ->
        case verifyReport (lowerScript entry) of
          Left errs ->
            die ("updated KBUILD.kl verification failed in entry '" <> nm <> "': " <> T.intercalate "; " errs)
          Right s | vsHasUnboundedRepeat s ->
            die ("updated KBUILD.kl entry '" <> nm <> "' contains an unbounded 'repeat'")
          Right _ -> pure ()

    -- Finalize PKGBUILD + .SRCINFO in stagingDir and run pure offline checksum verification
    when hasPb $ do
      (pbFinal, siOut2) <-
        if genPbMode
          then exportKbuildFile (stDir </> "KBUILD.kl") >>= either die pure
          else do
            let pbFin = rewritePkgbuildChecksums pbKind pbSums pbVerUpdated
            TIO.writeFile (stDir </> "PKGBUILD") pbFin
            siFin <- runSandboxedPrintSrcInfo cfg stDir >>= either die pure
            pure (pbFin, siFin)
      TIO.writeFile (stDir </> "PKGBUILD") pbFinal
      (ecBn, _, errBn) <- readProcessWithExitCode "bash" ["-n", stDir </> "PKGBUILD"] ""
      when (ecBn /= ExitSuccess) (die ("bash -n PKGBUILD failed: " <> T.strip (T.pack errBn)))
      TIO.writeFile (stDir </> ".SRCINFO") siOut2
      siFinal <- either die pure (parseSrcInfo siOut2)
      verifySrcInfoFiles (cfgArch cfg) pkgDir bumpCacheDir siFinal >>= either die pure

    -- Dual-recipe parity gate before touching tracked files
    when (hasKb && hasPb) $ do
      pWarns <- checkLocalDualRecipeParity (cfgArch cfg) stDir
      when (not (null pWarns)) $ do
        forM_ pWarns (\w -> TIO.hPutStrLn stderr ("maur: " <> w))
        die "bump aborted: dual-recipe parity mismatch detected (working tree untouched)."

    -- Commit verified files from stagingDir to pkgDir atomically
    when hasKb $ do
      copyFile (stDir </> "KBUILD.kl") kbPath
      TIO.putStrLn ("  -> Updated " <> T.pack kbPath)
    when hasPb $ do
      copyFile (stDir </> "PKGBUILD") pbPath
      copyFile (stDir </> ".SRCINFO") siPath
      TIO.putStrLn ("  -> Updated " <> T.pack pbPath <> (if genPbMode then " (exported from KBUILD.kl)" else ""))
      TIO.putStrLn ("  -> Updated " <> T.pack siPath)

  let changedFiles = ["KBUILD.kl" | hasKb] ++ ["PKGBUILD" | hasPb] ++ [".SRCINFO" | hasPb]
  TIO.putStrLn ("==> Updated " <> pkgBase <> " " <> oldVer <> "-" <> oldRel <> " -> " <> newVer <> "-1.")
  TIO.putStrLn ("Next: git diff -- " <> T.unwords changedFiles <> " && maur build . && git commit -m \"v" <> newVer <> "-1\" -- " <> T.unwords changedFiles <> " && maur push")

-- ---------------------------------------------------------------------------
-- Single-source-of-truth KBUILD.kl -> PKGBUILD + .SRCINFO export (`maur export`)

runExportAction :: MaurConfig -> ExportOpts -> IO ()
runExportAction cfg opts = do
  cwdDir <- getCurrentDirectory
  (ecTop, topOut, _) <- readProcessWithExitCode "git" ["-C", cwdDir, "rev-parse", "--show-toplevel"] ""
  let mRepoRoot = if ecTop == ExitSuccess then Just (T.unpack (T.strip (T.pack topOut))) else Nothing
      pkgDir = case eoDir opts of
        Just d  -> fromMaybe cwdDir mRepoRoot </> T.unpack d
        Nothing -> cwdDir
      kbPath = pkgDir </> "KBUILD.kl"
      pbPath = pkgDir </> "PKGBUILD"
      siPath = pkgDir </> ".SRCINFO"

  hasKb <- doesFileExist kbPath
  when (not hasKb) $
    die ("export: KBUILD.kl not found in " <> T.pack pkgDir)

  -- Validate KBUILD.kl statically (kline check --bounded)
  cm <- loadModuleFile kbPath >>= either (die . ("KBUILD.kl check failed: " <>) . formatDiag) pure
  let checkEntries = case cmDefault cm of
        Just c  -> [("default", c)]
        Nothing -> [(nm, c) | nm <- cmEntryOrder cm, Just c <- [Map.lookup nm (cmEntries cm)]]
  forM_ checkEntries $ \(nm, entry) ->
    case verifyReport (lowerScript entry) of
      Left errs ->
        die ("KBUILD.kl verification failed in entry '" <> nm <> "': " <> T.intercalate "; " errs)
      Right s | vsHasUnboundedRepeat s ->
        die ("KBUILD.kl entry '" <> nm <> "' contains an unbounded 'repeat'")
      Right _ -> pure ()

  (pbTxt, siPure) <- exportKbuildFile kbPath >>= either die pure

  when (eoStdout opts) $ do
    TIO.putStr pbTxt
    exitWith ExitSuccess

  -- Stage, syntax-check, generate canonical .SRCINFO, and verify zero parity drift
  (ecTmp, tmpOut, tmpErr) <- readProcessWithExitCode "mktemp" ["-d", "/tmp/maur-export-XXXXXX"] ""
  when (ecTmp /= ExitSuccess) (die ("mktemp -d failed: " <> T.strip (T.pack tmpErr)))
  let stagingDir = T.unpack (T.strip (T.pack tmpOut))

  (pbFinal, siFinal) <- bracket (pure stagingDir) (\d -> do ex <- doesDirectoryExist d; when ex (removeDirectoryRecursive d)) $ \stDir -> do
    copyFile kbPath (stDir </> "KBUILD.kl")
    TIO.writeFile (stDir </> "PKGBUILD") pbTxt
    (ecBn, _, errBn) <- readProcessWithExitCode "bash" ["-n", stDir </> "PKGBUILD"] ""
    when (ecBn /= ExitSuccess) (die ("exported PKGBUILD failed bash -n: " <> T.strip (T.pack errBn)))
    TIO.writeFile (stDir </> ".SRCINFO") siPure
    pWarns <- checkLocalDualRecipeParity (cfgArch cfg) stDir
    when (not (null pWarns)) $ do
      forM_ pWarns (\w -> TIO.hPutStrLn stderr ("maur: " <> w))
      die "export aborted: parity mismatch between KBUILD.kl and exported PKGBUILD/.SRCINFO."
    pure (pbTxt, siPure)

  if eoCheck opts
    then do
      hasPb <- doesFileExist pbPath
      hasSi <- doesFileExist siPath
      when (not hasPb) (die ("export --check failed: PKGBUILD missing in " <> T.pack pkgDir))
      when (not hasSi) (die ("export --check failed: .SRCINFO missing in " <> T.pack pkgDir))
      diskPb <- TE.decodeUtf8Lenient <$> BS.readFile pbPath
      diskSi <- TE.decodeUtf8Lenient <$> BS.readFile siPath
      when (T.strip diskPb /= T.strip pbFinal) $
        die "export --check failed: PKGBUILD is out of date with KBUILD.kl (run `maur export`)."
      when (T.strip diskSi /= T.strip siFinal) $
        die "export --check failed: .SRCINFO is out of date with KBUILD.kl (run `maur export`)."
      TIO.putStrLn ("==> export --check: PKGBUILD and .SRCINFO match KBUILD.kl (" <> T.pack pkgDir <> ").")
    else do
      TIO.writeFile pbPath pbFinal
      TIO.writeFile siPath siFinal
      TIO.putStrLn ("==> Exported PKGBUILD and .SRCINFO from " <> T.pack kbPath)
      TIO.putStrLn ("  -> Wrote " <> T.pack pbPath)
      TIO.putStrLn ("  -> Wrote " <> T.pack siPath)
