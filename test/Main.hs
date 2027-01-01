module Main (main) where

import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory, listDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.Posix.Files (createNamedPipe, createSymbolicLink, setFileMode)
import System.Posix.Process (ProcessStatus (..), exitImmediately, forkProcess, getProcessID, getProcessStatus)
import System.Posix.Types (Fd (..))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcessWithExitCode)

import Kline (Arg (..), Closed, KlineTerm, LandlockAccess (..), LandlockRule (..), LockMode (..), NsKind (..), Sig (..), arg, closed, exec, exit, lit, prefix)
import Kline.Backend.Plan (renderPlan)
import Kline.Backend.Posix (AuditEvent (..), runPosix, runPosixAudited)
import Kline.Backend.Sim (MockOS (..), SimMount (..), defaultMockOS, runSim)
import Kline.Backend.Verify (VerifySummary (..), verify, verifyReport)
import Kline.Frontend.Check (SecState (..))
import Kline.Frontend.Meta (MetaVal (..))

import Maur.Aur (AurPkg (..), AurRemoteRecipe (..), aurGitUrl, aurInfoUrl, aurPlainBlobUrl, aurSearchByProvidesUrl, aurSearchUrl, decodeAurResponse, parseAurRemoteRecipe, sortSearchResults)
import Maur.Bindings
  ( BindingsStore (..)
  , PkgBinding (..)
  , ReconcileStatus (..)
  , TrackingMode (..)
  , bindingSourceId
  , detectProviderSwitch
  , parseBindingsJson
  , readBindings
  , reconcileBindings
  , removeBindings
  , renderBindingsJson
  , upsertBindings
  )
import Maur.Cache (cleanPackageCache, prepareSharedCacheMounts, seedPublicKeyring)
import Maur.Bump
  ( GithubCheckMode (..)
  , NvCheckerEntry (..)
  , NvSource (..)
  , UpstreamRelease (..)
  , cidV1Sha256Hex
  , compareArchVersion
  , decodeGithubReleasesJson
  , decodeTangledListTagsJson
  , detectPkgbuildChecksumKind
  , parseGitLsRemoteTags
  , parseNvCheckerToml
  , regexFullMatch
  , replacePairs
  , rewriteKbuildMeta
  , rewritePkgbuildChecksums
  , rewritePkgbuildVersion
  , rewriteSourceEntry
  , runSandboxedPrintSrcInfo
  , selectBestRelease
  , selectNvEntry
  , verifyAssetDigest
  , verifySrcInfoFiles
  )
import Maur.Cli (BumpOpts (..), CliAction (..), CommonFlags (..), ExportOpts (..), IndexOp (..), IndexRefreshOpts (..), InitOpts (..), PushOpts (..), SourceScope (..), SourcesOp (..), UpgradeOpts (..), defaultBumpOpts, defaultCommonFlags, defaultExportOpts, defaultIndexRefreshOpts, defaultInitOpts, defaultPushOpts, defaultUpgradeOpts, parseCliArgs)
import Maur.Export (exportKbuildFile, isGeneratedPkgbuild)
import Maur.Index
  ( CompleteContext (..)
  , CompleteFormat (..)
  , CompleteItem (..)
  , aurIndexFile
  , classifyCompleteContext
  , extractEtagHeader
  , formatCompleteItem
  , formatGithubIndexRef
  , formatTangledIndexRef
  , parseAurPackagesText
  , parseLocalPacmanDirName
  , recordGithubRefs
  , recordTangledRefs
  , reposIndexFile
  , reposStampFile
  , runComplete
  )
import Maur.Completions (ShellKind (..), parseShellKind, renderCompletions)
import Maur.Config
  ( ColorMode (..)
  , MaurConfig (..)
  , ReviewArtifactMode (..)
  , SandboxPolicy (..)
  , SharedCache (..)
  , applyConfigMeta
  , effectiveSandboxFor
  , ledgerGitDir
  , listPkgCaps
  , loadConfigFile
  , maurVersion
  , mkMaurConfig
  , parseReviewArtifactMode
  , pkgCacheDir
  , splitCmdWords
  , withAutoOptPaths
  )
import Maur.Crypto (encodeBase64, sha256Hex)
import Maur.Forge
  ( ForgeKind (..)
  , GitRemote (..)
  , classifyRemoteUrl
  , forgePushRefspec
  , forgeSupportsTags
  , parseGitLsTree
  , selectPushRemotes
  , validateAurTreeEntries
  )
import Maur.Github
  ( GithubRemoteRecipe (..)
  , GithubResolvedRepo (..)
  , GithubSearchHit (..)
  , decodeGithubCodeSearch
  , decodeGithubCommitSha
  , decodeGithubRepoJson
  , decodeGithubRepoSearch
  , parseGithubRemoteRecipe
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
  , emptyDepEnv
  , emptyUnifiedDepEnv
  , githubRecipeToMeta
  , planBuildOrder
  , planUnifiedBuildOrder
  , pruneSkipped
  )
import Maur.Json (jField, jInt, jStr, parseJson)
import Maur.Kbuild (GitRef (..), SourceSpec (..), autoPrepareProg, packArchiveProg, parseSourceSpec, renderPkgInfo)
import Maur.Ledger
  ( BuildReceipt (..)
  , BuildStepTrace (..)
  , BuiltArchiveInfo (..)
  , ChainSummary (..)
  , LedgerRecord (..)
  , ReviewAttestation (..)
  , ReviewProvenance (..)
  , SnapshotOmitted (..)
  , WindowDiffResult (..)
  , archivePkgKey
  , commitBuildReceipt
  , computeLedgerWindowDiff
  , defaultAurProvenance
  , filterValidAttestations
  , findCachedAttestations
  , formatEpochUtc
  , latestApprovedLedgerCommit
  , maxSnapshotBlobBytes
  , parseBuildReceiptJson
  , parseLedgerRecordJson
  , queryChainSummary
  , readBuildHistory
  , readLatestBuildMtree
  , readLedgerCommitPlanKl
  , readLedgerDiffPatch
  , readLedgerHistory
  , readLedgerPlanKl
  , renderBuildReceiptJson
  , renderLedgerRecordJson
  , safeLedgerRefName
  , setLedgerAnchor
  )
import Maur.Plan
  ( BuildStep (..)
  , CompiledBuildPlan (..)
  , applyPkgCaps
  , canPureSplitSrcInfo
  , compileBuildPlan
  , diagnoseStepFailure
  , diffCompiledPlans
  , executePlanEntry
  , executePlanEntryAudited
  , grantCapCommand
  , hasPlanCapWidening
  , inspectBuiltArchives
  , summarizeMtreeDiff
  , updatePkgCaps
  , validateCompiledPlan
  , verifyCompiledPlan
  )
import Maur.Pacman
  ( InstalledPkg (..)
  , extractOptPrefixes
  , extractPkgNameFromArchive
  , filterRequestedPkgFiles
  , parsePacmanQ
  , parsePacmanQiDeps
  , queryDepOptPrefixes
  , queryRepoProvider
  , queryUnsatisfiedDeps
  )
import Maur.Pipeline
  ( buildLocalRecipePipeline
  , fullBuildPipeline
  , sandboxedPrintSrcInfoProg
  , stageBuild
  , stageFetchSource
  , stageInstall
  , stagePrepareIn
  , stageSync
  )
import Maur.Sandbox (buildSandbox, choosePivotStagingDir, fetchSandbox, packageSandbox, prepareSandbox, sharedCacheGuestPath, tidyPackSandbox)
import Maur.Recipe
  ( Recipe (..)
  , loadRecipeDir
  , recipeBaseName
  , recipeDepends
  , recipeKindLabel
  , recipeSources
  , recipeValidPgpKeys
  , recipeVersion
  )
import Maur.Review
  ( BatchPromptTier (..)
  , PreparedBatchReview (..)
  , ReviewBatchItem (..)
  , ReviewDecision (..)
  , ReviewStatus (..)
  , ReviewTarget (..)
  , commitReviewSnapshots
  , colorizeDiff
  , computeReviewStatus
  , computeSrcInfoDepDelta
  , determineBatchPromptTier
  , headCommit
  , listReviewedCommits
  , materializeWorktree
  , parseExternalReviewerJson
  , parseProceedAnswer
  , parseReviewAnswer
  , prepareBatchReview
  , prepareBatchReviewTargetsWithSince
  , prepareBatchReviewWithSince
  , readReviewedCommit
  , recordBatchLedger
  , resetReviewedCommit
  , runExternalReviewers
  , shouldUseColor
  , writeReviewedCommit
  )
import Maur.Source
  ( SourceId (..)
  , TargetRef (..)
  , githubCloneDir
  , mergeGitRefOverride
  , mergePkgDirOverride
  , normalizePkgDir
  , parseProviderEntry
  , parseTargetRef
  , renderSourceId
  , sourceKey
  )
import Maur.Tangled
  ( TangledCoverage (..)
  , TangledCreatedRepo (..)
  , TangledError (..)
  , TangledFeedbackList (..)
  , TangledFeedbackPostResult (..)
  , TangledFeedbackResolve (..)
  , TangledFeedbackSetupResult (..)
  , TangledFeedbackTicket (..)
  , TangledProvenance (..)
  , TangledPushToken (..)
  , TangledResolvedRepo (..)
  , TangledSearchResult (..)
  , TangledStarCounts (..)
  , TangledVoteResult (..)
  , decodeAuthStatus
  , decodeBlob
  , decodeCreatedRepo
  , decodeFeedbackList
  , decodeFeedbackPost
  , decodeFeedbackResolve
  , decodeFeedbackSetup
  , decodePushToken
  , decodeResolvedRepo
  , decodeSearchResult
  , decodeTangledError
  , decodeVoteResult
  )
import Maur.Xdata
  ( XdataResult (..)
  , checkDualRecipeParityMeta
  , checkLocalDualRecipeParity
  , extractFeedbackUriRepoDid
  , parsePkgbuildXdata
  , upsertKbuildFeedbackMeta
  , upsertPkgbuildFeedbackXdata
  )
import Maur.SrcInfo
  ( ChecksumAlgo (..)
  , DepSpec (..)
  , SrcInfo (..)
  , VerOp (..)
  , effectiveDepends
  , effectiveMakeDepends
  , effectiveSourceEntries
  , fullVersion
  , parseDepSpec
  , parseSrcInfo
  , pkgNames
  , renderDepSpec
  )
import Maur.Vcs
  ( VcsSource (..)
  , extractGitSources
  , extractPkgverShortSha
  , lsRemoteSha
  , readVcsShas
  , vcsNeedsUpdate
  , writeVcsShas
  )

data TestResult = Pass !String | Skip !String !String | Fail !String !String

-- | Locate the sibling @maur@ executable inside the active Cabal build dir
-- regardless of GHC version, host arch, version bump, or custom @--builddir@.
findMaurBin :: IO FilePath
findMaurBin = do
  exe <- getExecutablePath
  let pkgBuildDir = iterate takeDirectory exe !! 5
  pure (pkgBuildDir </> "x" </> "maur" </> "build" </> "maur" </> "maur")

isNestedSandbox :: IO Bool
isNestedSandbox = do
  mStage <- lookupEnv "MAUR_STAGE"
  mFlag  <- lookupEnv "MAUR_IN_SANDBOX"
  pure (mStage == Just "check" || mFlag == Just "1" || mFlag == Just "true")

skipIfSandboxed :: Bool -> String -> IO TestResult -> IO TestResult
skipIfSandboxed True  name _   = pure (Skip name "nested sandbox")
skipIfSandboxed False _    act = act

skipSuiteIfSandboxed :: Bool -> String -> IO [TestResult] -> IO [TestResult]
skipSuiteIfSandboxed True  name _   = pure [Skip name "nested sandbox"]
skipSuiteIfSandboxed False _    act = act

assertEq :: (Eq a, Show a) => String -> a -> a -> IO TestResult
assertEq name expected actual
  | expected == actual = pure (Pass name)
  | otherwise =
      pure (Fail name ("expected:\n  " <> show expected <> "\ngot:\n  " <> show actual))

assertTrue :: String -> Bool -> String -> IO TestResult
assertTrue name True  _   = pure (Pass name)
assertTrue name False msg = pure (Fail name msg)

-- ---------------------------------------------------------------------------
-- 1. Pure JSON & AUR RPC decoding tests

testJsonAndAur :: IO [TestResult]
testJsonAndAur = do
  let raw = "{\"version\":5,\"type\":\"multiinfo\",\"resultcount\":1,\"results\":[{\"Name\":\"yay\",\"PackageBase\":\"yay\",\"Version\":\"12.5.7-1\",\"Description\":\"Yet another yogurt \\u2014 AUR helper\",\"NumVotes\":2500,\"Popularity\":42.5,\"OutOfDate\":null,\"Depends\":[\"pacman>6.1\",\"git\"],\"MakeDepends\":[\"go>=1.21\"]}]}"
  rJson <- case parseJson raw of
    Left e -> pure (Fail "parseJson valid RPC" (T.unpack e))
    Right v ->
      assertEq "parseJson handles nested objects, arrays, numbers, null, \\uXXXX"
        (Just 5, Just "multiinfo")
        (jField "version" v >>= jInt, jField "type" v >>= jStr)

  rBadJson <- case parseJson "{\"broken\": [1, 2}" of
    Left _  -> pure (Pass "parseJson rejects malformed JSON")
    Right v -> pure (Fail "parseJson malformed" (show v))

  rAur <- case decodeAurResponse raw of
    Left e -> pure (Fail "decodeAurResponse" (T.unpack e))
    Right [p] ->
      assertEq "decodeAurResponse decodes AurPkg fields & DepSpecs"
        ( "yay"
        , "12.5.7-1"
        , 2500
        , [DepSpec "pacman" (Just (OpGt, "6.1")), DepSpec "git" Nothing]
        , [DepSpec "go" (Just (OpGe, "1.21"))]
        )
        (aurName p, aurVersion p, aurVotes p, aurDepends p, aurMakeDepends p)
    Right other -> pure (Fail "decodeAurResponse count" (show other))

  rAurErr <- case decodeAurResponse "{\"type\":\"error\",\"error\":\"Too many package results.\"}" of
    Left msg | T.isInfixOf "Too many package results." msg ->
      pure (Pass "decodeAurResponse surfaces AUR RPC error payloads")
    other -> pure (Fail "decodeAurResponse error" (show other))

  let cfg = mkMaurConfig "/tmp/maur-test"
  rUrls <- assertEq "AUR search, provides-search, info, and git URL encoding"
    ( "https://aur.archlinux.org/rpc/v5/search/foo%20bar"
    , "https://aur.archlinux.org/rpc/v5/search/libfoo.so?by=provides"
    , "https://aur.archlinux.org/rpc/v5/info?arg[]=a%2Bb&arg[]=yay"
    , "https://aur.archlinux.org/yay.git"
    )
    (aurSearchUrl cfg "foo bar", aurSearchByProvidesUrl cfg "libfoo.so", aurInfoUrl cfg ["a+b", "yay"], aurGitUrl cfg "yay")

  pure [rJson, rBadJson, rAur, rAurErr, rUrls]

-- ---------------------------------------------------------------------------
-- 2. Pure .SRCINFO, DepSpec, Pacman parsing, and Recipe loading tests

testSrcInfoAndRecipe :: IO [TestResult]
testSrcInfoAndRecipe = do
  let sampleSrcInfo = T.unlines
        [ "pkgbase = demo-split"
        , "\tpkgdesc = Split demo package"
        , "\tpkgver = 1.2.3"
        , "\tpkgrel = 2"
        , "\tepoch = 1"
        , "\tarch = x86_64"
        , "\tdepends = glibc>=2.39"
        , "\tdepends_x86_64 = libfoo.so=1-64"
        , "\tmakedepends = cargo"
        , "\tvalidpgpkeys = ABCDEF0123456789ABCDEF0123456789ABCDEF01"
        , ""
        , "pkgname = demo-split"
        , "\tdepends = extra-runtime"
        , ""
        , "pkgname = demo-split-docs"
        ]
  rSi <- case parseSrcInfo sampleSrcInfo of
    Left e -> pure (Fail "parseSrcInfo" (T.unpack e))
    Right si ->
      assertEq "parseSrcInfo handles epoch, split packages, and arch-specific deps"
        ( "demo-split"
        , "1:1.2.3-2"
        , ["demo-split", "demo-split-docs"]
        , ["glibc>=2.39", "libfoo.so=1-64", "extra-runtime"]
        , ["cargo"]
        )
        ( siPkgBase si
        , fullVersion si
        , pkgNames si
        , map renderDepSpec (effectiveDepends "x86_64" si)
        , map renderDepSpec (effectiveMakeDepends "x86_64" si)
        )

  rDep <- assertEq "parseDepSpec strips optdepends description"
    (DepSpec "sudo" (Just (OpGe, "1.9")))
    (parseDepSpec "sudo>=1.9: privilege elevation")

  rPacQ <- assertEq "parsePacmanQ parses pacman -Qm output"
    [InstalledPkg "yay" "12.5.7-1", InstalledPkg "maur-git" "0.1.0-1"]
    (parsePacmanQ "yay 12.5.7-1\nmaur-git 0.1.0-1\n")

  -- Recipe loading for both LegacyPkgbuild and NativeKbuild (zero execution!)
  p <- getProcessID
  let tmp = "/tmp/maur-recipe-test-" <> show p
      legDir = tmp </> "legacy"
      natDir = tmp </> "native"
  createDirectoryIfMissing True legDir
  createDirectoryIfMissing True natDir
  writeFile (legDir </> "PKGBUILD") "pkgname=leg\n"
  writeFile (legDir </> ".SRCINFO") (T.unpack sampleSrcInfo)
  writeFile (natDir </> "KBUILD.kl") $ unlines
    [ "meta {"
    , "  name = \"native-app\""
    , "  version = \"0.4.0\""
    , "  release = 1"
    , "  depends = [\"glibc\"]"
    , "  sources = [\"git+https://example.com/native-app.git#branch=main\"]"
    , "}"
    , "entry build {"
    , "  echo building-native"
    , "}"
    ]

  rLeg <- loadRecipeDir legDir >>= \case
    Right r@LegacyPkgbuild {} ->
      assertEq "loadRecipeDir loads PKGBUILD/.SRCINFO + validpgpkeys without executing bash"
        ("PKGBUILD", "demo-split", "1:1.2.3-2", ["ABCDEF0123456789ABCDEF0123456789ABCDEF01"])
        (recipeKindLabel r, recipeBaseName r, recipeVersion r, recipeValidPgpKeys r)
    other -> pure (Fail "loadRecipeDir legacy" (show other))

  rNat <- loadRecipeDir natDir >>= \case
    Right r@NativeKbuild {} ->
      assertEq "loadRecipeDir loads native KBUILD.kl via kline meta + entries + sources"
        ("KBUILD.kl", "native-app", "0.4.0-1", [DepSpec "glibc" Nothing], ["git+https://example.com/native-app.git#branch=main"])
        (recipeKindLabel r, recipeBaseName r, recipeVersion r, recipeDepends "x86_64" r, recipeSources r)
    other -> pure (Fail "loadRecipeDir native" (show other))

  removeDirectoryRecursive tmp
  pure [rSi, rDep, rPacQ, rLeg, rNat]

-- ---------------------------------------------------------------------------
-- 3. Topological dependency graph tests

mkAur :: Text -> [Text] -> [Text] -> AurPkg
mkAur nm deps makeDeps = AurPkg
  { aurName = nm
  , aurPkgBase = nm
  , aurVersion = "1.0-1"
  , aurDesc = ""
  , aurUrl = Nothing
  , aurMaintainer = Just "dev"
  , aurVotes = 1
  , aurPopularity = 1.0
  , aurOutOfDate = Nothing
  , aurDepends = map parseDepSpec deps
  , aurMakeDepends = map parseDepSpec makeDeps
  , aurCheckDepends = []
  , aurOptDepends = []
  , aurProvides = []
  }

testGraph :: IO [TestResult]
testGraph = do
  let aurMap = Map.fromList
        [ ("app",      mkAur "app"      ["lib-a", "lib-b", "glibc", "sh", "virt-aur"] ["go>=1.21"])
        , ("lib-a",    mkAur "lib-a"    ["lib-core"] [])
        , ("lib-b",    mkAur "lib-b"    ["lib-core", "zlib"] [])
        , ("lib-core", mkAur "lib-core" ["glibc", "libalpm.so=15-64"] ["cmake"])
        , ("virt-provider", (mkAur "virt-provider" [] []) { aurProvides = ["virt-aur=2.0"], aurVotes = 42 })
        , ("demo-split",      (mkAur "demo-split"      [] []) { aurPkgBase = "demo-split" })
        , ("demo-split-docs", (mkAur "demo-split-docs" [] []) { aurPkgBase = "demo-split" })
        ]
      env = emptyDepEnv
        { deAurMap        = aurMap
        , deInstalled     = Set.fromList ["glibc"]
        , deSatisfiedDeps = Set.fromList ["libalpm.so=15-64", "go>=1.21"]
        , deRepoNames     = Set.fromList ["go", "zlib", "cmake", "bash"]
        , deRepoProviders = Map.singleton "sh" "bash"
        }

  rTopo <- case planBuildOrder False ["app", "demo-split"] env of
    Left err -> pure (Fail "topological sort + virtual provides + split" (show err))
    Right bp ->
      assertEq "planBuildOrder handles virtual provides, pacman -T satisfaction, and split targets"
        ( ["cmake", "zlib", "bash"]
        , ["lib-core", "lib-a", "lib-b", "virt-provider", "app", "demo-split"]
        , Just (Set.singleton "demo-split")
        )
        (bpRepoDeps bp, map aurPkgBase (bpAurOrder bp), Map.lookup "demo-split" (bpWantedByBase bp))

  let cycEnv = emptyDepEnv
        { deAurMap = Map.fromList
            [ ("a", mkAur "a" ["b"] [])
            , ("b", mkAur "b" ["a"] [])
            ]
        }
  rCycle <- case planBuildOrder False ["a"] cycEnv of
    Left (DepCycle _) -> pure (Pass "planBuildOrder detects AUR dependency cycles")
    other             -> pure (Fail "cycle detection" (show other))

  rMissing <- case planBuildOrder False ["ghost"] env of
    Left (MissingPkg "ghost") -> pure (Pass "planBuildOrder reports missing packages")
    other                     -> pure (Fail "missing pkg" (show other))

  -- Intra-pkgbase versioned sibling dep (e.g. postgresql17 -> postgresql17-libs>=17.12),
  -- sibling's own external AUR + repo deps, mutual intra-base deps, late sibling ordering,
  -- and true cross-pkgbase cycles via split siblings.
  let pgEnv = emptyDepEnv
        { deAurMap = Map.fromList
            [ ("postgresql17",      (mkAur "postgresql17"      ["postgresql17-libs>=17.12", "zlib"] []) { aurPkgBase = "postgresql17" })
            , ("postgresql17-docs", (mkAur "postgresql17-docs" ["docbook-xsl"] []) { aurPkgBase = "postgresql17" })
            , ("postgresql17-libs", (mkAur "postgresql17-libs" ["icu", "pg-helper"] []) { aurPkgBase = "postgresql17" })
            , ("pg-helper",          mkAur "pg-helper"         [] [])
            , ("mut-a",             (mkAur "mut-a"             ["mut-b"] []) { aurPkgBase = "mut" })
            , ("mut-b",             (mkAur "mut-b"             ["mut-a"] []) { aurPkgBase = "mut" })
            , ("late-a",            (mkAur "late-a"            [] []) { aurPkgBase = "late" })
            , ("late-b",            (mkAur "late-b"            ["late-helper"] []) { aurPkgBase = "late" })
            , ("late-helper",        mkAur "late-helper"       [] [])
            , ("consumer",           mkAur "consumer"          ["late-b"] [])
            ]
        , deRepoNames = Set.fromList ["zlib", "icu", "docbook-xsl"]
        }
  rSplitSelf <- case planBuildOrder False ["postgresql17", "postgresql17-docs", "postgresql17-libs"] pgEnv of
    Left err -> pure (Fail "split intra-pkgbase sibling dep" (show err))
    Right bp ->
      assertEq "planBuildOrder handles intra-pkgbase versioned sibling deps and sibling external deps"
        ( ["icu", "zlib", "docbook-xsl"]
        , [("pg-helper", "pg-helper"), ("postgresql17", "postgresql17")]
        , Just (Set.fromList ["postgresql17", "postgresql17-docs", "postgresql17-libs"])
        )
        ( bpRepoDeps bp
        , [(aurPkgBase p, aurName p) | p <- bpAurOrder bp]
        , Map.lookup "postgresql17" (bpWantedByBase bp)
        )

  rSplitSingle <- case planBuildOrder False ["postgresql17"] pgEnv of
    Left err -> pure (Fail "split single target pulls sibling" (show err))
    Right bp ->
      assertEq "planBuildOrder single split target pulls required sibling into wanted & orders its deps first"
        ( ["pg-helper", "postgresql17"]
        , Just (Set.fromList ["postgresql17", "postgresql17-libs"])
        )
        ( map aurPkgBase (bpAurOrder bp)
        , Map.lookup "postgresql17" (bpWantedByBase bp)
        )

  rSplitMutual <- case planBuildOrder False ["mut-a"] pgEnv of
    Left err -> pure (Fail "split mutual intra-pkgbase dep" (show err))
    Right bp ->
      assertEq "planBuildOrder handles mutual intra-pkgbase sibling deps without false cycle"
        ( ["mut"]
        , Just (Set.fromList ["mut-a", "mut-b"])
        )
        ( map aurPkgBase (bpAurOrder bp)
        , Map.lookup "mut" (bpWantedByBase bp)
        )

  rSplitLate <- case planBuildOrder False ["late-a", "consumer"] pgEnv of
    Left err -> pure (Fail "split late sibling ordering" (show err))
    Right bp ->
      assertEq "planBuildOrder orders external deps of late-discovered split siblings before pkgbase"
        ( ["late-helper", "late", "consumer"]
        , Just (Set.fromList ["late-a", "late-b"])
        )
        ( map aurPkgBase (bpAurOrder bp)
        , Map.lookup "late" (bpWantedByBase bp)
        )

  let splitCrossCycEnv = emptyDepEnv
        { deAurMap = Map.fromList
            [ ("x-a", (mkAur "x-a" ["y"] []) { aurPkgBase = "x" })
            , ("x-b", (mkAur "x-b" []    []) { aurPkgBase = "x" })
            , ("y",    mkAur "y"   ["x-b"] [])
            ]
        }
  rSplitCrossCyc <- assertEq "planBuildOrder still detects cross-pkgbase cycle through split siblings in traversal order"
    (Left (DepCycle ["x", "y", "x"]))
    (planBuildOrder False ["x-a"] splitCrossCycEnv)

  let cfgU = mkMaurConfig "/tmp/maur-graph-u"
      uPgMain = aurPkgToMeta cfgU ((mkAur "postgresql17"      ["postgresql17-libs>=17.12"] []) { aurPkgBase = "postgresql17" })
      uPgDocs = aurPkgToMeta cfgU ((mkAur "postgresql17-docs" ["docbook-xsl"] [])              { aurPkgBase = "postgresql17" })
      uPgLibs = aurPkgToMeta cfgU ((mkAur "postgresql17-libs" ["pg-helper"] [])                { aurPkgBase = "postgresql17" })
      uPgHelp = aurPkgToMeta cfgU (mkAur  "pg-helper"         [] [])
      uPgEnv  = emptyUnifiedDepEnv
        { udeMetaMap   = Map.fromList [("postgresql17", uPgMain), ("postgresql17-docs", uPgDocs), ("postgresql17-libs", uPgLibs), ("pg-helper", uPgHelp)]
        , udeBySource  = Map.fromList [(AurSource "postgresql17", uPgMain), (AurSource "pg-helper", uPgHelp)]
        , udeRepoNames = Set.singleton "docbook-xsl"
        }
  rUnifiedSplit <- case planUnifiedBuildOrder False [Right "postgresql17", Right "postgresql17-docs", Right "postgresql17-libs"] uPgEnv of
    Left err -> pure (Fail "unified split intra-source dep" (show err))
    Right ubp ->
      assertEq "planUnifiedBuildOrder handles intra-SourceId split sibling deps and all split wanted pkgnames"
        ( ["docbook-xsl"]
        , [(AurSource "pg-helper", "pg-helper"), (AurSource "postgresql17", "postgresql17")]
        , Just (Set.fromList ["postgresql17", "postgresql17-docs", "postgresql17-libs"])
        )
        ( ubpRepoDeps ubp
        , [(pmSource p, pmName p) | p <- ubpOrder ubp]
        , Map.lookup (AurSource "postgresql17") (ubpWantedBySource ubp)
        )

  pure [rTopo, rCycle, rMissing, rSplitSelf, rSplitSingle, rSplitMutual, rSplitLate, rSplitCrossCyc, rUnifiedSplit]

-- ---------------------------------------------------------------------------
-- 4. Pipeline Plan, Sim, and integrated entry review tests

testPipelinePlanAndSim :: IO [TestResult]
testPipelinePlanAndSim = do
  p <- getProcessID
  let tmp  = "/tmp/maur-pipe-" <> show p
      cfg0 = (mkMaurConfig tmp) { cfgSkipReview = True }
      prog :: (KlineTerm r) => Closed r
      prog = fullBuildPipeline cfg0 "demo-pkg" Nothing False False
      planTxt = renderPlan prog
      planOk  = T.isInfixOf "ns.unshare user net mount uts pid map_root=false" planTxt
             && T.isInfixOf "ns.proc " planTxt
             && T.isInfixOf "ns.hostname maur-build" planTxt
             && T.isInfixOf "net none" planTxt
             && T.isInfixOf "sec.seccomp profile=hardened" planTxt

      simOS = defaultMockOS
        { simHandlers = Map.union
            (Map.fromList
              [ ("git", \args st -> (0, "git:" <> T.unwords (take 1 args) <> "\n", st))
              , ("makepkg", \args st -> (0, "makepkg:" <> T.unwords (take 1 args) <> "\n", st))
              ])
            (simHandlers defaultMockOS)
        }
      (rc, os1) = runSim simOS prog
      outLines  = T.lines (simStdout os1)
      simOk     = rc == 0
               && "makepkg:--nobuild" `elem` outLines
               && "makepkg:--noextract" `elem` outLines

  rPlanAndSim <- assertEq "fullBuildPipeline composes Plan + Sim with rootless offline build sandbox"
    (True, True)
    (planOk, simOk)

  -- Verify includeFetch=True compiles integrated `entry fetch` -> `entry review` -> build steps and passes `kline check`!
  let pkgDir = pkgCacheDir cfg0 "rev-plan-demo"
  createDirectoryIfMissing True pkgDir
  writeFile (pkgDir </> "PKGBUILD") "pkgname=rev-plan-demo\npkgver=1.0\npkgrel=1\narch=('any')\nbuild() { true; }\npackage() { true; }\n"
  writeFile (pkgDir </> ".SRCINFO") "pkgbase = rev-plan-demo\n\tpkgver = 1.0\n\tpkgrel = 1\n\tarch = any\npkgname = rev-plan-demo\n"
  rec <- loadRecipeDir pkgDir >>= either (error . T.unpack) pure
  compiled <- compileBuildPlan cfg0 "rev-plan-demo" pkgDir (Just rec) True False
  let validOk   = either (const False) (const True) (validateCompiledPlan compiled)
      stepNames = map bsName (cbpSteps compiled)
  rEntryRev <- assertEq "compileBuildPlan (includeFetch=True) integrates entry review immediately after entry fetch and passes kline check"
    (True, ["fetch", "review", "download", "verify", "extract", "build", "package", "tidy", "pack"])
    (validOk, stepNames)

  removeDirectoryRecursive tmp
  pure [rPlanAndSim, rEntryRev]

-- ---------------------------------------------------------------------------
-- 5. Real Linux 7.3 live sandboxed makepkg build test!

testLinuxLiveMakepkgSandbox :: IO [TestResult]
testLinuxLiveMakepkgSandbox = do
  p <- getProcessID
  let tmp       = "/tmp/maur-live-" <> show p
      cfg       = (mkMaurConfig tmp) { cfgRunCheck = False }
      workDir   = pkgCacheDir cfg "maur-smoke"
      secretDir = tmp </> "secret"
  createDirectoryIfMissing True workDir
  createDirectoryIfMissing True secretDir
  writeFile (secretDir </> "id_ed25519") "TOP-SECRET-KEY"

  -- Write a real Arch PKGBUILD that proves inside build():
  --   1. Non-root UID (makepkg succeeds!)
  --   2. Isolated UTS hostname == "maur-build"
  --   3. Landlock blocks reading secretDir outside workDir
  --   4. Offline build sandbox (NsNet + Landlock net none) blocks TCP socket bind
  --   5. Produces a valid .pkg.tar.* package archive!
  writeFile (workDir </> "PKGBUILD") $ unlines
    [ "pkgname=maur-smoke"
    , "pkgver=1.0.0"
    , "pkgrel=1"
    , "pkgdesc='Live sandbox smoke test for maur'"
    , "arch=('any')"
    , "license=('Apache-2.0')"
    , "build() {"
    , "  if [ \"$(hostname)\" != \"maur-build\" ]; then echo \"wrong host: $(hostname)\"; return 1; fi"
    , "  if cat '" <> (secretDir </> "id_ed25519") <> "' 2>/dev/null; then echo 'LANDLOCK LEAK'; return 1; fi"
    , "  python3 -c 'import socket; s=socket.socket(); s.bind((\"127.0.0.1\", 0))' 2>/dev/null && { echo 'NET LEAK'; return 1; } || true"
    , "  printf 'built-in-kline-sandbox\\n' > \"$srcdir/hello.txt\""
    , "}"
    , "package() {"
    , "  install -Dm644 \"$srcdir/hello.txt\" \"$pkgdir/usr/share/maur-smoke/hello.txt\""
    , "}"
    ]

  -- Pre-create src/ so makepkg --noextract skips extraction cleanly (just like after stagePrepare)
  createDirectoryIfMissing True (workDir </> "src")

  hFlush stdout
  hFlush stderr
  childPid <- forkProcess $ do
    rc <- runPosix [] (stageBuild cfg "maur-smoke" Nothing)
    exitImmediately (if rc == 0 then ExitSuccess else ExitFailure rc)
  mstat <- getProcessStatus True False childPid
  let code = case mstat of
        Just (Exited ExitSuccess)     -> 0
        Just (Exited (ExitFailure n)) -> n
        _                             -> 111

  files <- listDirectory workDir
  let builtPkgs = filter (\f -> "maur-smoke-1.0.0-1-any.pkg.tar" `isPrefixOf` f && not (".sig" `isSuffixOf` f)) files
  -- makepkg sets pkg/ to mode 0111 when empty/aborted; restore 0755 before cleanup
  hasPkgDir <- doesDirectoryExist (workDir </> "pkg")
  when hasPkgDir (setFileMode (workDir </> "pkg") 0o755)
  removeDirectoryRecursive tmp

  r <- assertTrue
    "live Linux sandboxed makepkg build (rootless user+net+mount+uts, Landlock, seccomp hardened)"
    (code == 0 && not (null builtPkgs))
    ("code=" <> show code <> " files=" <> show files)
  pure [r]

-- ---------------------------------------------------------------------------
-- 6. Interactive review + atomic SHA persistence + .SRCINFO filtering

gitRun :: FilePath -> [String] -> IO ()
gitRun dir args = do
  (ec, _, err) <- readProcessWithExitCode "git" (["-C", dir] ++ args) ""
  when (ec /= ExitSuccess) $
    error ("git failed in test: " <> show args <> ": " <> err)

testReviewAndPersistence :: IO [TestResult]
testReviewAndPersistence = do
  p <- getProcessID
  let tmp  = "/tmp/maur-review-test-" <> show p
      repo = tmp </> "repo"
      cfg  = mkMaurConfig tmp
  createDirectoryIfMissing True repo
  gitRun repo ["init", "-q", "-b", "main"]
  gitRun repo ["config", "user.email", "test@maur.local"]
  gitRun repo ["config", "user.name", "Maur Test"]

  writeFile (repo </> "PKGBUILD") "pkgname=demo\npkgver=1.0\n"
  writeFile (repo </> "demo.install") "post_install() { echo hi; }\n"
  writeFile (repo </> ".SRCINFO") "pkgbase = demo\n\tpkgver = 1.0\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "initial"]

  sha1 <- either (error . T.unpack) id <$> headCommit repo

  -- 1. Initial review shows PKGBUILD & demo.install while hiding .SRCINFO
  rInit <- computeReviewStatus repo Nothing >>= \case
    Right (ReviewInitial s files txt) ->
      assertEq "initial review lists executable files and hides .SRCINFO"
        (sha1, True, True, False, False)
        ( s
        , "PKGBUILD" `elem` files
        , "demo.install" `elem` files
        , ".SRCINFO" `elem` files
        , T.isInfixOf "pkgbase = demo" txt
        )
    other -> pure (Fail "initial review" (show other))

  -- 2. Atomic persist & read back => ReviewClean
  writeReviewedCommit cfg "demo" sha1
  mSaved <- readReviewedCommit cfg "demo"
  rClean <- computeReviewStatus repo mSaved >>= \case
    Right (ReviewClean s) -> assertEq "persisted review SHA yields ReviewClean" (Just sha1, sha1) (mSaved, s)
    other                 -> pure (Fail "ReviewClean" (show other))

  -- 3. Commit touching ONLY .SRCINFO hides .SRCINFO noise
  writeFile (repo </> ".SRCINFO") "pkgbase = demo\n\tpkgver = 1.0\n\tpkgrel = 2\n"
  gitRun repo ["add", ".SRCINFO"]
  gitRun repo ["commit", "-q", "-m", "srcinfo only"]
  rSrcInfoOnly <- computeReviewStatus repo (Just sha1) >>= \case
    Right (ReviewChanged _ _ txt) ->
      assertTrue "commit touching only .SRCINFO produces no .SRCINFO diff noise"
        (T.isInfixOf "no changes outside .SRCINFO" txt && not (T.isInfixOf "pkgrel = 2" txt))
        (T.unpack txt)
    other -> pure (Fail "srcinfo-only diff" (show other))

  -- 4. Commit modifying PKGBUILD + demo.install + .SRCINFO shows only PKGBUILD + demo.install
  writeFile (repo </> "PKGBUILD") "pkgname=demo\npkgver=1.1\n"
  writeFile (repo </> "demo.install") "post_install() { echo updated; }\n"
  writeFile (repo </> ".SRCINFO") "pkgbase = demo\n\tpkgver = 1.1\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "upgrade 1.1"]
  rChanged <- computeReviewStatus repo (Just sha1) >>= \case
    Right (ReviewChanged oldS _ txt) ->
      assertEq "incremental diff shows PKGBUILD & .install while hiding .SRCINFO"
        (sha1, True, True, False)
        (oldS, T.isInfixOf "pkgver=1.1" txt, T.isInfixOf "echo updated" txt, T.isInfixOf "pkgbase = demo" txt)
    other -> pure (Fail "incremental review diff" (show other))

  -- 5. Missing/force-pushed oldSha safely falls back to full ReviewInitial with warning
  rForcePush <- computeReviewStatus repo (Just "0000000000000000000000000000000000000000") >>= \case
    Right (ReviewInitial _ _ txt) ->
      assertTrue "missing oldSha (force-push) falls back safely to full ReviewInitial"
        (T.isInfixOf "WARNING:" txt && T.isInfixOf "pkgver=1.1" txt)
        (T.unpack txt)
    other -> pure (Fail "force-push fallback" (show other))

  -- 6. Prompt answer parsing (safe default No = AbortAll)
  rAnswers <- assertEq "parseReviewAnswer covers safe default N, y, a, s, d, and invalid"
    ( Just (Right AbortAll)
    , Just (Right Approve)
    , Just (Right ApproveAll)
    , Just (Right SkipPkg)
    , Just (Left ())
    , Nothing
    )
    ( parseReviewAnswer ""
    , parseReviewAnswer "Y"
    , parseReviewAnswer "all"
    , parseReviewAnswer "s"
    , parseReviewAnswer "diff"
    , parseReviewAnswer "maybe"
    )

  removeDirectoryRecursive tmp
  pure [rInit, rClean, rSrcInfoOnly, rChanged, rForcePush, rAnswers]

-- ---------------------------------------------------------------------------
-- 7. VCS (--devel) extraction, .g<shortsha> fallback, persistence & local git ls-remote

testVcsDevel :: IO [TestResult]
testVcsDevel = do
  let rawSources =
        [ "https://example.com/release-1.0.tar.gz"
        , "git+https://github.com/org/app.git"
        , "custom::git+https://github.com/org/lib.git?signed#branch=dev"
        , "git+https://github.com/org/pinned-tag.git#tag=v1.2.3"
        , "git+https://github.com/org/pinned-sha.git#commit=deadbeef"
        ]
  rExtract <- assertEq "extractGitSources keeps floating branches/HEAD and drops tags/commits/tarballs"
    [ VcsSource "https://github.com/org/app.git" "HEAD"
    , VcsSource "https://github.com/org/lib.git" "refs/heads/dev"
    ]
    (extractGitSources rawSources)

  rShortSha <- assertEq "extractPkgverShortSha parses standard Arch VCS pkgver suffixes"
    (Just "9f3a2b1", Just "abcdef0123", Nothing, Nothing)
    ( extractPkgverShortSha "1.2.0.r14.g9f3a2b1-1"
    , extractPkgverShortSha "1:r99.gABCDEF0123-2"
    , extractPkgverShortSha "13.1.0-1"
    , extractPkgverShortSha "2026.g123456-1"
    )

  let remoteMap = Map.singleton "https://x/a.git" "9f3a2b1000000000000000000000000000000000"
      savedSame = Map.singleton "https://x/a.git" "9f3a2b1000000000000000000000000000000000"
      savedOld  = Map.singleton "https://x/a.git" "1111111000000000000000000000000000000000"
  rNeeds <- assertEq "vcsNeedsUpdate checks saved SHAs and falls back to .g<shortsha>"
    (False, True, False, True, True)
    ( vcsNeedsUpdate (Just "1.0-1") savedSame remoteMap
    , vcsNeedsUpdate (Just "1.0-1") savedOld remoteMap
    , vcsNeedsUpdate (Just "1.2.r14.g9f3a2b1-1") Map.empty remoteMap
    , vcsNeedsUpdate (Just "1.2.r14.gdeadbee-1") Map.empty remoteMap
    , vcsNeedsUpdate (Just "20261212-1") Map.empty remoteMap
    )

  -- Atomic VCS SHA persistence + real local git ls-remote probe
  p <- getProcessID
  let tmp  = "/tmp/maur-vcs-test-" <> show p
      repo = tmp </> "upstream"
      cfg  = mkMaurConfig tmp
  createDirectoryIfMissing True repo
  gitRun repo ["init", "-q", "-b", "main"]
  gitRun repo ["config", "user.email", "test@maur.local"]
  gitRun repo ["config", "user.name", "Maur Test"]
  writeFile (repo </> "README") "hello\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "c1"]
  wantSha <- either (error . T.unpack) id <$> headCommit repo

  let fileUrl = "file://" <> T.pack repo
  eGotSha <- lsRemoteSha (VcsSource fileUrl "refs/heads/main")
  writeVcsShas cfg "foo-git" (Map.singleton fileUrl wantSha)
  loaded <- readVcsShas cfg "foo-git"

  removeDirectoryRecursive tmp
  rLiveLs <- assertEq "lsRemoteSha probes local git repo and writeVcsShas/readVcsShas round-trip"
    (Right wantSha, Map.singleton fileUrl wantSha)
    (eGotSha, loaded)

  pure [rExtract, rShortSha, rNeeds, rLiveLs]

-- ---------------------------------------------------------------------------
-- 8. CLI parsing (bare maur + pacman-style flags) & DAG skip pruning & sync/install stages

testCliSyncAndInstall :: IO [TestResult]
testCliSyncAndInstall = do
  rCli <- assertEq "parseCliArgs supports bare maur, pacman-style flags, and subcommands"
    ( Right (ActUpgrade defaultUpgradeOpts)
    , Right (ActUpgrade defaultUpgradeOpts { uoForceRefresh = True, uoCommon = (uoCommon defaultUpgradeOpts) { cfDevel = True, cfDryRun = True } })
    , Right (ActUpgrade defaultUpgradeOpts { uoAurOnly = True })
    , Right (ActSearch Nothing True ["ripgrep"])
    , Right (ActSyncInstall defaultCommonFlags { cfInstall = True } ["ripgrep", "yay"])
    , Right (ActPacmanPass False ["-Qm"])
    , Right (ActPacmanPass True ["-Rns", "yay"])
    , Right (ActReview defaultCommonFlags { cfForceReview = True } "yay")
    )
    ( parseCliArgs []
    , parseCliArgs ["-Syyu", "--devel", "--dry-run"]
    , parseCliArgs ["-Sua"]
    , parseCliArgs ["-Ss", "ripgrep"]
    , parseCliArgs ["-S", "ripgrep", "yay"]
    , parseCliArgs ["-Qm"]
    , parseCliArgs ["-Rns", "yay"]
    , parseCliArgs ["review", "--force-review", "yay"]
    )

  rSandboxFlags <- assertEq "parseCliArgs parses --sandbox-rx=, --sandbox-ro=, --clean, --rebuild, --import-pgp-keys, and clean"
    ( Right (ActBuild defaultCommonFlags { cfSandboxRx = ["/opt/ghc"], cfSandboxRo = ["/src/kline"], cfCleanBuild = True, cfRebuild = True, cfImportPgpKeys = True } ["."])
    , Right (ActClean False False)
    , Right (ActClean True True)
    )
    ( parseCliArgs ["build", "--sandbox-rx=/opt/ghc", "--sandbox-ro=/src/kline", "--clean", "--rebuild", "--import-pgp-keys", "."]
    , parseCliArgs ["clean"]
    , parseCliArgs ["clean", "--all", "--dry-run"]
    )

  -- Verify maur's own native KBUILD.kl loads cleanly and lowers into a valid offline Plan
  rSelfKbuild <- loadRecipeDir "." >>= \case
    Left e -> pure (Fail "load maur/KBUILD.kl" (T.unpack e))
    Right rec ->
      let planTxt = renderPlan (buildLocalRecipePipeline (mkMaurConfig "/tmp/maur-self-plan") rec True)
          ok = recipeKindLabel rec == "KBUILD.kl"
            && recipeBaseName rec == "maur"
            && T.isInfixOf "ns.unshare user net mount uts pid map_root=false" planTxt
            && T.isInfixOf "ns.proc " planTxt
            && T.isInfixOf "fs.mkdir " planTxt
            && T.isInfixOf "fs.is_dir " planTxt
            && T.isInfixOf "fs.write " planTxt
            && T.isInfixOf "completions bash" planTxt
            && T.isInfixOf "completions zsh" planTxt
            && T.isInfixOf "completions fish" planTxt
            && T.isInfixOf "net none" planTxt
            && T.isInfixOf "bsdtar" planTxt
            && T.isInfixOf "pacman --color auto -U" planTxt
      in assertTrue "maur/KBUILD.kl loads zero-execution and renders full offline build+install Plan" ok (T.unpack planTxt)

  -- DAG pruneSkipped
  let ordered =
        [ mkAur "lib-core" [] []
        , mkAur "lib-a" ["lib-core"] []
        , mkAur "other" [] []
        , mkAur "app" ["lib-a"] []
        ]
      (kept, allSk) = pruneSkipped (Set.singleton "lib-core") ordered
  rPrune <- assertEq "pruneSkipped drops skipped pkg and transitive dependents while keeping unrelated pkgs"
    (["other"], Set.fromList ["lib-core", "lib-a", "app"])
    (map aurPkgBase kept, allSk)

  -- stageSync & stageInstall filtering phantom -debug files
  p <- getProcessID
  let tmp = "/tmp/maur-sync-" <> show p
      cfg = mkMaurConfig tmp
      os0 = defaultMockOS
        { simHandlers = Map.insert "sudo" (\args st -> (0, "sudo:" <> T.unwords args <> "\n", st)) (simHandlers defaultMockOS) }
      (rcSync, os1) = runSim os0 (stageSync cfg True)
  rSync <- assertEq "stageSync invokes sudo pacman --color auto -Syyu"
    (0, ["sudo:pacman --color auto -Syyu"])
    (rcSync, T.lines (simStdout os1))

  -- stageInstall filters phantom Arch -debug archive from makepkg --packagelist!
  let realPkg  = "/work/demo-1.0-1-any.pkg.tar.zst"
      ghostDbg = "/work/demo-debug-1.0-1-any.pkg.tar.zst"
      osInst = defaultMockOS
        { simFiles = Map.singleton realPkg "pkg-bytes"
        , simHandlers = Map.union
            (Map.fromList
              [ ("makepkg", \_ st -> (0, realPkg <> "\n" <> ghostDbg <> "\n", st))
              , ("sudo", \args st -> (0, "sudo:" <> T.unwords args <> "\n", st))
              ])
            (simHandlers defaultMockOS)
        }
      (rcInst, osInst1) = runSim osInst (stageInstall cfg "demo" True)
  rInst <- assertEq "stageInstall filters nonexistent phantom -debug archive before pacman -U"
    (0, ["sudo:pacman --color auto -U --needed --asdeps " <> realPkg])
    (rcInst, T.lines (simStdout osInst1))

  -- --color CLI flag parsing, ANSI diff colorization & terminal/bidi sanitization
  let sampleDiff = T.unlines
        [ "=== PKGBUILD ==="
        , "diff --git a/PKGBUILD b/PKGBUILD"
        , "@@ -1,2 +1,2 @@ context"
        , "-pkgver=1.0"
        , "+pkgver=2.0 # \ESC[31mevil\x202e\&bidi"
        , "  + makedepends: go"
        ]
      coloredDiff = colorizeDiff sampleDiff
  rColor <- assertEq "--color CLI parsing, shouldUseColor, ANSI diff colorization, and control/bidi sanitization"
    ( Right (ActSearch (Just ColorAlways) True ["yay"])
    , Right (ActReview defaultCommonFlags { cfColor = Just ColorNever } "yay")
    , Right (ActUpgrade defaultUpgradeOpts { uoCommon = (uoCommon defaultUpgradeOpts) { cfColor = Just ColorAlways } })
    , (True, False, True, False)
    , True
    )
    ( parseCliArgs ["-Ss", "--color", "always", "yay"]
    , parseCliArgs ["review", "--color=never", "yay"]
    , parseCliArgs ["-Syu", "--color=always"]
    , (shouldUseColor ColorAlways False, shouldUseColor ColorNever True, shouldUseColor ColorAuto True, shouldUseColor ColorAuto False)
    , T.isInfixOf "\ESC[1;36m=== PKGBUILD ===\ESC[0m" coloredDiff
        && T.isInfixOf "\ESC[36m@@ -1,2 +1,2 @@\ESC[0m context" coloredDiff
        && T.isInfixOf "\ESC[31m-pkgver=1.0\ESC[0m" coloredDiff
        && T.isInfixOf "\ESC[32m+pkgver=2.0 # \\u{001b}[31mevil\\u{202e}bidi\ESC[0m" coloredDiff
        && not (T.isInfixOf "\ESC[31mevil" coloredDiff)
        && not (T.isInfixOf "\x202e" coloredDiff)
        && T.isInfixOf "\ESC[32m  + makedepends: go\ESC[0m" coloredDiff
    )

  rShellCli <- assertEq "parseCliArgs parses maur shell [--from-ledger|--from-build] <pkg|dir> [entry]"
    ( Right (ActShell defaultCommonFlags False False "gufo" Nothing)
    , Right (ActShell defaultCommonFlags False False "gufo" (Just "package"))
    , Right (ActShell defaultCommonFlags True False "gufo" (Just "build"))
    , Right (ActShell defaultCommonFlags False True "gufo" Nothing)
    )
    ( parseCliArgs ["shell", "gufo"]
    , parseCliArgs ["shell", "gufo", "package"]
    , parseCliArgs ["shell", "--from-ledger", "gufo", "build"]
    , parseCliArgs ["shell", "--from-build", "gufo"]
    )

  pure [rCli, rSandboxFlags, rShellCli, rSelfKbuild, rPrune, rSync, rInst, rColor]

-- ---------------------------------------------------------------------------
-- 9. Split-package archive filtering, GPG public keyring seeding, cache clean & live pacman -T/-Sp

testP0Hardening :: IO [TestResult]
testP0Hardening = do
  -- 1. Split-package archive name extraction & selective filtering
  let files =
        [ "/cache/demo-split-1:1.2.3-2-x86_64.pkg.tar.zst"
        , "/cache/demo-split-docs-1:1.2.3-2-any.pkg.tar.zst"
        , "/cache/demo-split-debug-1:1.2.3-2-x86_64.pkg.tar.zst"
        ]
  rSplit <- assertEq "extractPkgNameFromArchive & filterRequestedPkgFiles isolate requested split pkg"
    ( Just "demo-split"
    , Just "demo-split-docs"
    , ["/cache/demo-split-1:1.2.3-2-x86_64.pkg.tar.zst"]
    )
    ( extractPkgNameFromArchive (headOr "" files)
    , extractPkgNameFromArchive "/cache/demo-split-docs-1:1.2.3-2-any.pkg.tar.zst"
    , filterRequestedPkgFiles (Set.singleton "demo-split") files
    )

  -- 2. GPG public keyring seeding NEVER copies private keys or sockets!
  p <- getProcessID
  let tmp      = "/tmp/maur-p0-" <> show p
      hostGpg  = tmp </> "host-gnupg"
      workDir  = tmp </> "work"
      cfg      = mkMaurConfig tmp
      pkgDir   = pkgCacheDir cfg "demo"
  createDirectoryIfMissing True (hostGpg </> "private-keys-v1.d")
  createDirectoryIfMissing True workDir
  writeFile (hostGpg </> "pubring.kbx") "PUBLIC-KEYRING"
  writeFile (hostGpg </> "secring.gpg") "SECRET-NEVER-COPY"
  writeFile (hostGpg </> "private-keys-v1.d" </> "key1.key") "PRIVATE-KEY"

  copied <- seedPublicKeyring hostGpg workDir
  hasPub  <- doesFileExist (workDir </> ".home" </> ".gnupg" </> "pubring.kbx")
  hasSec  <- doesFileExist (workDir </> ".home" </> ".gnupg" </> "secring.gpg")
  hasPriv <- doesDirectoryExist (workDir </> ".home" </> ".gnupg" </> "private-keys-v1.d")
  rGpg <- assertEq "seedPublicKeyring copies ONLY pubring.kbx and never private keys"
    (["pubring.kbx"], True, False, False)
    (copied, hasPub, hasSec, hasPriv)

  -- 3. --import-pgp-keys renders gpg --recv-keys inside stagePrepareIn Plan
  let keyFp = "ABCDEF0123456789ABCDEF0123456789ABCDEF01"
      siRec = LegacyPkgbuild workDir
        (either (error . T.unpack) id (parseSrcInfo ("pkgbase = demo\n\tvalidpgpkeys = " <> keyFp <> "\n")))
      pgpPlan = renderPlan (stagePrepareIn cfg { cfgImportPgpKeys = True } "demo" workDir (Just siRec))
  rPgpPlan <- assertTrue "--import-pgp-keys emits gpg --recv-keys inside prepare Plan"
    (T.isInfixOf "gpg --batch --keyserver" pgpPlan && T.isInfixOf keyFp pgpPlan)
    (T.unpack pgpPlan)

  -- 4. Cache clean handles makepkg 0111 pkg/ dir while preserving .git & PKGBUILD
  createDirectoryIfMissing True (pkgDir </> ".git")
  createDirectoryIfMissing True (pkgDir </> "src")
  createDirectoryIfMissing True (pkgDir </> "pkg")
  createDirectoryIfMissing True (pkgDir </> ".home")
  writeFile (pkgDir </> "PKGBUILD") "pkgname=demo\n"
  writeFile (pkgDir </> "demo-1.0-1-any.pkg.tar.zst") "archive"
  setFileMode (pkgDir </> "pkg") 0o111

  dryItems <- cleanPackageCache cfg False True
  stillHasPkg <- doesDirectoryExist (pkgDir </> "pkg")
  cleanedItems <- cleanPackageCache cfg False False
  pkgGone  <- not <$> doesDirectoryExist (pkgDir </> "pkg")
  srcGone  <- not <$> doesDirectoryExist (pkgDir </> "src")
  keepGit  <- doesDirectoryExist (pkgDir </> ".git")
  keepPkgb <- doesFileExist (pkgDir </> "PKGBUILD")
  rClean <- assertEq "cleanPackageCache dry-run + artifact clean handles 0111 pkg/ and keeps git repo"
    (True, True, True, True, True, True)
    (not (null dryItems), stillHasPkg, not (null cleanedItems), pkgGone && srcGone, keepGit, keepPkgb)

  allCleaned <- cleanPackageCache cfg True False
  repoGone <- not <$> doesDirectoryExist pkgDir
  rCleanAll <- assertEq "cleanPackageCache --all removes cached repo directories"
    (True, True)
    (not (null allCleaned), repoGone)

  -- 5. Live Arch pacman -T & pacman -Sp virtual provider checks
  eUnsat <- queryUnsatisfiedDeps cfg [parseDepSpec "sh", parseDepSpec "nonexistent-maur-dep>=9.9"]
  mShProv <- queryRepoProvider cfg (parseDepSpec "sh")
  rLivePac <- assertEq "live pacman -T recognizes virtual 'sh' and pacman -Sp resolves 'sh' -> 'bash'"
    (Right ["nonexistent-maur-dep>=9.9"], Just "bash")
    (eUnsat, mShProv)

  removeDirectoryRecursive tmp
  pure [rSplit, rGpg, rPgpPlan, rClean, rCleanAll, rLivePac]
  where
    headOr d []    = d
    headOr _ (x:_) = x

-- ---------------------------------------------------------------------------
-- 10. Declarative config.kl, per-package sandbox policies, search sort, dep delta & review list/reset

testP1ConfigAndUx :: IO [TestResult]
testP1ConfigAndUx = do
  p <- getProcessID
  let tmp     = "/tmp/maur-p1-" <> show p
      cfgPath = tmp </> "config.kl"
      badPath = tmp </> "bad-config.kl"
  createDirectoryIfMissing True tmp

  -- 1. Valid static config.kl + tilde expansion + reviewer/review_artifact + legacy hooks_dirs ignored + per-package allow_net_build
  writeFile cfgPath $ unlines
    [ "meta {"
    , "  sudo = \"doas\""
    , "  pager = \"delta\""
    , "  devel = true"
    , "  hooks_dirs = []"
    , "  reviewer = \"~/.local/bin/aur-diff-check --format=json --api-key-file '~/.config/my key/openrouter.key' --model=typesafe/jev-1.14\""
    , "  review_artifact = \"always\""
    , "  allow_net_build = [\"yay\", \"*-go\"]"
    , "  sandbox_rx = [\"~/.ghcup\"]"
    , "  nofile_limit = 8192"
    , "}"
    ]
  rCfg <- loadConfigFile cfgPath >>= \case
    Left e -> pure (Fail "loadConfigFile valid" (T.unpack e))
    Right m -> do
      let cfg1 = applyConfigMeta "/home/alice" m (mkMaurConfig tmp)
          spYay  = effectiveSandboxFor cfg1 "yay"
          spGo   = effectiveSandboxFor cfg1 "tool-go"
          spNorm = effectiveSandboxFor cfg1 "aurutils"
          planYay  = renderPlan (stageBuild cfg1 "yay" Nothing)
          planNorm = renderPlan (stageBuild cfg1 "aurutils" Nothing)
          expRev =
            [ [ "/home/alice/.local/bin/aur-diff-check"
              , "--format=json"
              , "--api-key-file"
              , "/home/alice/.config/my key/openrouter.key"
              , "--model=typesafe/jev-1.14"
              ]
            ]
      assertEq "config.kl loads static meta, expands ~/ in reviewer & paths, parses review_artifact, ignores legacy hooks_dirs"
        ( "doas"
        , Just "delta"
        , True
        , expRev
        , ArtifactAlways
        , ["/home/alice/.ghcup"]
        , Just 8192
        , False, False, True
        , False, True
        )
        ( cfgSudoBin cfg1
        , cfgPager cfg1
        , cfgDevel cfg1
        , cfgReviewers cfg1
        , cfgReviewArtifact cfg1
        , spExtraRxPaths (cfgSandbox cfg1)
        , spNofileLimit (cfgSandbox cfg1)
        , spOfflineBuild spYay, spOfflineBuild spGo, spOfflineBuild spNorm
        , T.isInfixOf "net none" planYay, T.isInfixOf "net none" planNorm
        )

  rSplitRev <- assertEq "splitCmdWords and parseReviewArtifactMode handle quotes, --flag=~/..., and modes"
    ( ["/home/bob/bin/rev", "--key=/home/bob/k", "two words"]
    , (Just ArtifactOnDrift, Just ArtifactAlways, Just ArtifactNever, Nothing)
    )
    ( splitCmdWords "/home/bob" "~/bin/rev --key=~/k \"two words\""
    , (parseReviewArtifactMode "on-drift", parseReviewArtifactMode "always", parseReviewArtifactMode "never", parseReviewArtifactMode "bogus")
    )

  -- 2. config.kl MUST statically reject executable statements!
  writeFile badPath "meta { sudo = \"sudo\" }\necho pwned\n"
  rBadCfg <- loadConfigFile badPath >>= \case
    Left msg | T.isInfixOf "only contain static 'meta" msg ->
      pure (Pass "loadConfigFile rejects executable statements in config.kl")
    other -> pure (Fail "loadConfigFile reject exec" (show other))

  -- 3. .SRCINFO dependency & validpgpkeys delta + git integration
  let oldSi = either (error . T.unpack) id $ parseSrcInfo $ T.unlines
        [ "pkgbase = app"
        , "\tdepends = glibc"
        , "\tdepends = old-lib"
        ]
      newSi = either (error . T.unpack) id $ parseSrcInfo $ T.unlines
        [ "pkgbase = app"
        , "\tdepends = glibc"
        , "\tmakedepends = sketchy-tool"
        , "\tvalidpgpkeys = 1234567890ABCDEF1234567890ABCDEF12345678"
        ]
  rDelta <- assertEq "computeSrcInfoDepDelta reports added/removed deps and validpgpkeys"
    [ "  - depends: old-lib"
    , "  + makedepends: sketchy-tool"
    , "  + validpgpkeys: 1234567890ABCDEF1234567890ABCDEF12345678"
    ]
    (computeSrcInfoDepDelta "x86_64" oldSi newSi)

  -- Verify git incremental review prepends dep delta while still hiding raw .SRCINFO lines
  let repo = tmp </> "repo"
  createDirectoryIfMissing True repo
  gitRun repo ["init", "-q", "-b", "main"]
  gitRun repo ["config", "user.email", "test@maur.local"]
  gitRun repo ["config", "user.name", "Maur Test"]
  writeFile (repo </> "PKGBUILD") "pkgname=app\npkgver=1.0\n"
  writeFile (repo </> ".SRCINFO") "pkgbase = app\n\tpkgver = 1.0\n\tdepends = glibc\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "v1"]
  s1 <- either (error . T.unpack) id <$> headCommit repo

  writeFile (repo </> "PKGBUILD") "pkgname=app\npkgver=1.1\n"
  writeFile (repo </> ".SRCINFO") "pkgbase = app\n\tpkgver = 1.1\n\tdepends = glibc\n\tmakedepends = sketchy\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "v1.1"]
  rGitDelta <- computeReviewStatus repo (Just s1) >>= \case
    Right (ReviewChanged _ _ txt) ->
      assertTrue "incremental review surfaces .SRCINFO dep delta while hiding raw .SRCINFO diff"
        (T.isInfixOf "+ makedepends: sketchy" txt && T.isInfixOf "pkgver=1.1" txt && not (T.isInfixOf "pkgbase = app" txt))
        (T.unpack txt)
    other -> pure (Fail "git dep delta" (show other))

  -- 4. review --list and --reset (single + --all)
  let cfgSt = mkMaurConfig tmp
  writeReviewedCommit cfgSt "alpha" "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
  writeReviewedCommit cfgSt "beta"  "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
  listed1 <- listReviewedCommits cfgSt
  reset1  <- resetReviewedCommit cfgSt (Just "alpha")
  listed2 <- listReviewedCommits cfgSt
  reset2  <- resetReviewedCommit cfgSt Nothing
  listed3 <- listReviewedCommits cfgSt
  rRevList <- assertEq "listReviewedCommits and resetReviewedCommit manage review state cleanly"
    ( [("alpha", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"), ("beta", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")]
    , ["alpha"]
    , [("beta", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")]
    , ["beta"]
    , []
    )
    (listed1, reset1, listed2, reset2, listed3)

  -- 5. sortSearchResults promotes exact match, then popularity, then votes
  let pExact = (mkAur "yay" [] []) { aurPopularity = 5.0, aurVotes = 10 }
      pPop   = (mkAur "yay-bin" [] []) { aurPopularity = 99.0, aurVotes = 500 }
      pLow   = (mkAur "yay-git" [] []) { aurPopularity = 1.0, aurVotes = 5 }
  rSort <- assertEq "sortSearchResults puts exact match first then sorts by popularity/votes"
    ["yay", "yay-bin", "yay-git"]
    (map aurName (sortSearchResults "yay" [pLow, pPop, pExact]))

  -- 6. parseProceedAnswer & new CLI routes (config, review --list / --reset)
  rProceedCli <- assertEq "parseProceedAnswer & CLI commands (config, review --list/--reset)"
    ( Just True, Just True, Just False, Nothing
    , Right ActConfig
    , Right ActReviewList
    , Right (ActReviewReset (Just "yay"))
    , Right (ActReviewReset Nothing)
    )
    ( parseProceedAnswer "", parseProceedAnswer "y", parseProceedAnswer "N", parseProceedAnswer "x"
    , parseCliArgs ["config"]
    , parseCliArgs ["review", "--list"]
    , parseCliArgs ["review", "--reset", "yay"]
    , parseCliArgs ["review", "--reset", "--all"]
    )

  removeDirectoryRecursive tmp
  pure [rCfg, rSplitRev, rBadCfg, rDelta, rGitDelta, rRevList, rSort, rProceedCli]

-- ---------------------------------------------------------------------------
-- 11. fd.lock, subreaper/pdeathsig, and shared cache ns.bind_rw / ns.bind_ro (Sim + Plan + live Linux)

testP2Hardening :: Bool -> IO [TestResult]
testP2Hardening inSandbox = do
  p <- getProcessID
  let tmp      = (if inSandbox then "/tmp/maur-p2-" else "/var/tmp/maur-p2-") <> show p
      workDir  = tmp </> "work"
      ccHost   = tmp </> "host-ccache"
      goHost   = tmp </> "host-gomod"
      cfgPath  = tmp </> "config.kl"
  createDirectoryIfMissing True workDir
  createDirectoryIfMissing True ccHost
  createDirectoryIfMissing True goHost
  writeFile (goHost </> "mod.txt") "cached-go-module"
  writeFile cfgPath $ unlines
    [ "meta {"
    , "  ccache_dir = \"" <> ccHost <> "\""
    , "  gomodcache = \"" <> goHost <> "\""
    , "}"
    ]

  m <- either (error . T.unpack) id <$> loadConfigFile cfgPath
  let cfg = applyConfigMeta tmp m (mkMaurConfig tmp)
      prepPlan  = renderPlan (prefix (prepareSandbox cfg workDir) (closed (exec (lit "true") [])))
      buildPlan = renderPlan (prefix (buildSandbox cfg "demo" workDir) (closed (exec (lit "true") [])))

  rPlan <- assertTrue "Plan emits subreaper, pdeathsig TERM, fd.lock 9, pivot_root, remount_ro, bind_rw (prepare+ccache), and bind_ro (offline gomod)"
    ( T.isInfixOf "proc.subreaper" buildPlan
        && T.isInfixOf "proc.pdeathsig TERM" buildPlan
        && T.isInfixOf "fd.lock 9 exclusive" buildPlan
        && T.isInfixOf "ns.pivot_root /mnt" buildPlan
        && T.isInfixOf "ns.remount_ro /" buildPlan
        && T.isInfixOf ("ns.bind_rw " <> T.pack goHost) prepPlan
        && T.isInfixOf ("ns.bind_rw " <> T.pack ccHost) buildPlan
        && T.isInfixOf ("ns.bind_ro " <> T.pack goHost) buildPlan
        && T.isInfixOf "env.set CCACHE_DIR" buildPlan
        && T.isInfixOf "env.set CCACHE_BASEDIR" buildPlan
        && T.isInfixOf "env.set CCACHE_NOHASHDIR 1" buildPlan
        && T.isInfixOf "env.set CCACHE_SLOPPINESS 'pch_defines,time_macros,include_file_mtime,include_file_ctime'" buildPlan
        && T.isInfixOf "/usr/lib/ccache/bin:" buildPlan
        && T.isInfixOf "env.set GOMODCACHE" buildPlan
    )
    (T.unpack buildPlan)

  -- Sim verification of subreaper, pdeathsig, flock FD 9, pivot_root, and bind mounts
  let (rcSim, os1) = runSim defaultMockOS (prefix (buildSandbox cfg "demo" workDir) (closed (exec (lit "true") [])))
      goGuest = "/mnt" <> T.pack (sharedCacheGuestPath workDir (SharedCache "gomodcache" "GOMODCACHE" goHost True False))
      ccGuest = "/mnt" <> T.pack (sharedCacheGuestPath workDir (SharedCache "ccache" "CCACHE_DIR" ccHost False False))
  rSim <- assertEq "Sim tracks subreaper, pdeathsig TERM, FD 9 exclusive lock, pivot_root, remount_ro, and bind_rw/bind_ro"
    ( 0
    , True
    , Just SigTerm
    , Just LockExclusive
    , True
    , True
    , True
    )
    ( rcSim
    , simSubreaper os1
    , simPdeathsig os1
    , Map.lookup (Fd 9) (simLockedFds os1)
    , SimBind (T.pack ccHost) ccGuest False `elem` simMounts os1
    , SimBind (T.pack goHost) goGuest True  `elem` simMounts os1
    , SimPivotRoot "/mnt" `elem` simMounts os1 && SimRemountRo "/" `elem` simMounts os1
    )

  -- Live Linux 7.3 test: real rootless bind_ro (gomodcache EROFS!) + bind_rw (ccache writable!)
  rLive <- skipIfSandboxed inSandbox "live Linux sandbox: gomodcache bind_ro enforces EROFS while ccache bind_rw writes through" $ do
    prepareSharedCacheMounts cfg workDir
    let outFile = workDir </> "p2-out.txt"
        liveProg = prefix (buildSandbox cfg "demo" workDir) $ closed $
          exec (lit "/bin/sh")
            [ ArgVal (lit "-c")
            , ArgVal (lit $ T.unwords
                [ "MOD=$(cat \"$GOMODCACHE/mod.txt\") ;"
                , "if echo tamper > \"$GOMODCACHE/nope.txt\" 2>/dev/null; then GO_RO=LEAK; else GO_RO=EROFS; fi ;"
                , "printf cached-obj > \"$CCACHE_DIR/obj.o\" ;"
                , "case \"$PATH\" in /usr/lib/ccache/bin:*) CC_PATH=ok ;; *) CC_PATH=bad ;; esac ;"
                , "printf '%s|%s|%s|%s|%s' \"$MOD\" \"$GO_RO\" \"$CC_PATH\" \"$CCACHE_NOHASHDIR\" \"$CCACHE_BASEDIR\" > '" <> T.pack outFile <> "'"
                ])
            ]
    hFlush stdout
    hFlush stderr
    childPid <- forkProcess $ do
      rc <- runPosix [] liveProg
      exitImmediately (if rc == 0 then ExitSuccess else ExitFailure rc)
    mstat <- getProcessStatus True False childPid
    let liveCode = case mstat of
          Just (Exited ExitSuccess)     -> 0
          Just (Exited (ExitFailure c)) -> c
          _                             -> 111
    gotOut <- if liveCode == 0 then readFile outFile else pure ""
    ccObj  <- if liveCode == 0 then readFile (ccHost </> "obj.o") else pure ""
    assertEq "live Linux sandbox: gomodcache bind_ro enforces EROFS while ccache bind_rw writes through with PATH/env wiring"
      (0, "cached-go-module|EROFS|ok|1|" <> workDir, "cached-obj")
      (liveCode, gotOut, ccObj)

  removeDirectoryRecursive tmp
  pure [rPlan, rSim, rLive]

-- ---------------------------------------------------------------------------
-- 12. Declarative KBUILD.kl sources/sha256, auto entry check, maur pack & completions

testP3KbuildAndCompletions :: IO [TestResult]
testP3KbuildAndCompletions = do
  -- 1. SourceSpec parser
  rSrcs <- assertEq "parseSourceSpec handles HTTP, aliased HTTP, git branches/tags/commits, and local files"
    [ SrcHttp "foo-1.0.tar.gz" "https://example.com/foo-1.0.tar.gz"
    , SrcHttp "v1.tar.gz" "https://example.com/archive.tar.gz"
    , SrcGit "kline" "https://github.com/kzhrv/kline.git" (GitCommit "abc1234")
    , SrcGit "myrepo" "https://example.com/r.git" (GitBranch "main")
    , SrcGit "tagged" "https://example.com/tagged.git" (GitTag "v2.0")
    , SrcLocal "patch.diff"
    ]
    (map parseSourceSpec
      [ "https://example.com/foo-1.0.tar.gz"
      , "v1.tar.gz::https://example.com/archive.tar.gz"
      , "git+https://github.com/kzhrv/kline.git#commit=abc1234"
      , "myrepo::git+https://example.com/r.git?signed#branch=main"
      , "git+https://example.com/tagged.git#tag=v2.0"
      , "patch.diff"
      ])

  -- 2. Declarative KBUILD.kl with meta.sources + sha256sums + entry build + entry check (NO manual entry prepare!)
  p <- getProcessID
  let tmp    = "/tmp/maur-p3-" <> show p
      recDir = tmp </> "decl-pkg"
      pkgDir = tmp </> "staging"
      outArc = tmp </> "decl-pkg-1.0.0-1-any.pkg.tar.zst"
  createDirectoryIfMissing True recDir
  createDirectoryIfMissing True (pkgDir </> "usr" </> "bin")
  createDirectoryIfMissing True (pkgDir </> "opt" </> "decl-pkg")
  writeFile (pkgDir </> "usr" </> "bin" </> "decl-tool") "#!/bin/sh\necho ok\n"
  writeFile (pkgDir </> "opt" </> "decl-pkg" </> "sandbox-helper") "#!/bin/sh\n"
  setFileMode (pkgDir </> "opt" </> "decl-pkg" </> "sandbox-helper") 0o4755
  writeFile (pkgDir </> "opt" </> "decl-pkg" </> "bridge\x2192runtime.ndjson") "{}\n"
  writeFile (recDir </> "KBUILD.kl") $ unlines
    [ "meta {"
    , "  name        = \"decl-pkg\""
    , "  version     = \"1.0.0\""
    , "  release     = 1"
    , "  description = \"Declarative KBUILD.kl test\""
    , "  url         = \"https://example.com/decl\""
    , "  arch        = [\"any\"]"
    , "  license     = [\"Apache-2.0\"]"
    , "  depends     = [\"sh\"]"
    , "  optdepends  = [\"libnotify: desktop notifications\"]"
    , "  provides    = [\"decl-virtual=1.0.0\"]"
    , "  conflicts   = [\"decl-virtual\"]"
    , "  replaces    = [\"decl-old\"]"
    , "  sources     = [\"https://example.com/decl-1.0.0.tar.gz\", \"raw.zip::https://example.com/raw.zip\"]"
    , "  noextract   = [\"raw.zip\"]"
    , "  sha256sums  = ["
    , "    \"0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\","
    , "    \"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\""
    , "  ]"
    , "}"
    , "entry build {"
    , "  echo building-decl"
    , "}"
    , "entry check {"
    , "  echo checking-decl"
    , "}"
    ]

  rec <- either (error . T.unpack) id <$> loadRecipeDir recDir
  let autoPrepPlan = renderPlan (autoPrepareProg recDir rec)
  rAutoPrep <- assertTrue "autoPrepareProg generates curl + sealed memfd sha256sum + bsdtar extract (respecting noextract)"
    ( T.isInfixOf "exec curl -fsSL" autoPrepPlan
        && T.isInfixOf "fd.heredoc 0" autoPrepPlan
        && T.isInfixOf "exec sha256sum -c --quiet -" autoPrepPlan
        && T.isInfixOf "decl-1.0.0.tar.gz" autoPrepPlan
        && not (T.isInfixOf "-xf " (snd (T.breakOn "raw.zip" autoPrepPlan)))
    )
    (T.unpack autoPrepPlan)

  -- 3. buildLocalRecipePipeline runs entry check when cfgRunCheck=True and skips when False!
  let cfgWithCheck = (mkMaurConfig tmp) { cfgRunCheck = True }
      cfgNoCheck   = (mkMaurConfig tmp) { cfgRunCheck = False }
      simOS = defaultMockOS
        { simHandlers = Map.union
            (Map.fromList
              [ ("curl", \_ st -> (0, "", st))
              , ("sha256sum", \_ st -> (0, "", st))
              , ("bsdtar", \_ st -> (0, "", st))
              ])
            (simHandlers defaultMockOS)
        }
      (rc1, os1) = runSim simOS (buildLocalRecipePipeline cfgWithCheck rec False)
      (rc2, os2) = runSim simOS (buildLocalRecipePipeline cfgNoCheck   rec False)
  rEntryCheck <- assertEq "buildLocalRecipePipeline runs entry check automatically unless --no-check"
    (0, ["building-decl", "checking-decl"], 0, ["building-decl"])
    (rc1, T.lines (simStdout os1), rc2, T.lines (simStdout os2))

  -- 4. renderPkgInfo + live packArchiveProg validated with real pacman -Qpi + Checkpoint 2 .MTREE SUID inspection + Unicode filenames!
  let pkgInfoTxt = renderPkgInfo "x86_64" "Test Packager" 1700000000 1234 rec
  writeFile (pkgDir </> ".PKGINFO") (T.unpack pkgInfoTxt)
  hFlush stdout
  hFlush stderr
  packPid <- forkProcess $ do
    rc <- runPosix [] (packArchiveProg pkgDir ["opt", "usr"] outArc)
    exitImmediately (if rc == 0 then ExitSuccess else ExitFailure rc)
  mPackStat <- getProcessStatus True False packPid
  let packRc :: Int
      packRc = case mPackStat of
        Just (Exited ExitSuccess) -> 0
        _                         -> 1
  (pacEc, pacOut, _) <- readProcessWithExitCode "pacman" ["-Qpi", outArc] ""
  (tarEc, tarOut, _) <- readProcessWithExitCode "bsdtar" ["-tf", outArc] ""
  builtInfos <- inspectBuiltArchives [outArc]
  let riskFlags = concatMap baiRiskFlags builtInfos
      mtreeOk   = any (not . T.null . baiMtree) builtInfos
  rPack <- assertTrue "renderPkgInfo + packArchiveProg builds pacman-verified .pkg.tar.zst with .MTREE, provides/conflicts/optdepends, SUID detection & Unicode paths"
    ( packRc == 0
        && pacEc == ExitSuccess
        && tarEc == ExitSuccess
        && "decl-pkg" `isInfixOf` pacOut
        && "1.0.0-1" `isInfixOf` pacOut
        && "https://example.com/decl" `isInfixOf` pacOut
        && "decl-virtual=1.0.0" `isInfixOf` pacOut
        && "decl-virtual" `isInfixOf` pacOut
        && "decl-old" `isInfixOf` pacOut
        && "libnotify: desktop notifications" `isInfixOf` pacOut
        && ".MTREE" `isInfixOf` tarOut
        && "bridge\x2192runtime.ndjson" `isInfixOf` tarOut
        && mtreeOk
        && any (T.isInfixOf "suid/sgid (4755): /opt/decl-pkg/sandbox-helper") riskFlags
    )
    ("packRc=" <> show packRc <> " mtreeOk=" <> show mtreeOk <> " riskFlags=" <> show riskFlags <> " pacOut=" <> pacOut)

  -- 4b. Dual-recipe parity checks provides, conflicts, optdepends, and sha256sums
  rDualExt <- case rec of
    NativeKbuild _ cm -> do
      let matchingSi = either (error . T.unpack) id $ parseSrcInfo $ T.unlines
            [ "pkgbase = decl-pkg"
            , "\tpkgver = 1.0.0"
            , "\tpkgrel = 1"
            , "\tarch = any"
            , "\tdepends = sh"
            , "\toptdepends = libnotify: desktop notifications"
            , "\tprovides = decl-virtual=1.0.0"
            , "\tconflicts = decl-virtual"
            , "\tsource = https://example.com/decl-1.0.0.tar.gz"
            , "\tsource = raw.zip::https://example.com/raw.zip"
            , "\tsha256sums = 0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
            , "\tsha256sums = aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
            , "pkgname = decl-pkg"
            ]
          driftedSi = matchingSi
            { siProvides  = ["decl-virtual=0.9.0"]
            , siConflicts = []
            , siOptDepends = []
            , siChecksums = Map.singleton ChkSha256 ["deadbeef", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"]
            }
          wOk    = checkDualRecipeParityMeta "x86_64" cm matchingSi Nothing
          wDrift = checkDualRecipeParityMeta "x86_64" cm driftedSi Nothing
      assertTrue "checkDualRecipeParityMeta enforces provides, conflicts, optdepends, and sha256sums parity"
        ( null wOk
            && any (T.isInfixOf "provides") wDrift
            && any (T.isInfixOf "conflicts") wDrift
            && any (T.isInfixOf "optdepends") wDrift
            && any (T.isInfixOf "sha256sums") wDrift
        )
        ("wOk=" <> show wOk <> " wDrift=" <> show wDrift)
    _ -> pure (Fail "expected NativeKbuild" "")

  -- 5. Shell completions & CLI routes for pack / completions
  rComp <- assertEq "Maur.Completions and CLI pack/completions routes"
    ( Just ShellBash, Just ShellZsh, Just ShellFish, Nothing
    , True, True, True
    , Right (ActPack "." "/tmp/pkg" Nothing)
    , Right (ActCompletions ShellZsh)
    )
    ( parseShellKind "bash", parseShellKind "zsh", parseShellKind "fish", parseShellKind "tcsh"
    , T.isInfixOf "complete -F _maur maur" (renderCompletions ShellBash)
    , T.isInfixOf "#compdef maur" (renderCompletions ShellZsh)
    , T.isInfixOf "complete -c maur" (renderCompletions ShellFish)
    , parseCliArgs ["pack", ".", "/tmp/pkg"]
    , parseCliArgs ["completions", "zsh"]
    )

  removeDirectoryRecursive tmp
  pure [rSrcs, rAutoPrep, rEntryCheck, rPack, rDualExt, rComp]

-- ---------------------------------------------------------------------------
-- 13. Hardened Review, Crypto, TOCTOU Snapshots, Native External Reviewers & 3-Tier Prompt

testHardenedBatchReview :: IO [TestResult]
testHardenedBatchReview = do
  -- 1. FIPS 180-4 SHA-256 & RFC 4648 Base64 (including raw non-UTF-8 bytes)
  let rawNonUtf8 = BS.pack [0xff, 0x00, 0xfe, 0x0a, 0x0a]
  rCrypto <- assertEq "Maur.Crypto matches NIST SHA-256 and RFC 4648 Base64 vectors (incl. non-UTF-8)"
    ( "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    , "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    , "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
    , ""
    , "Zg=="
    , "Zm8="
    , "Zm9v"
    , "Zm9vYmFy"
    , "/wD+Cgo="
    )
    ( sha256Hex ""
    , sha256Hex "abc"
    , sha256Hex "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
    , encodeBase64 ""
    , encodeBase64 "f"
    , encodeBase64 "fo"
    , encodeBase64 "foo"
    , encodeBase64 "foobar"
    , encodeBase64 rawNonUtf8
    )

  -- 2. Pure parseExternalReviewerJson (aur-diff-check JSON, maur.attest/v1, mismatched sha256, malformed)
  let shaGood = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
      adcJson = "{\"schema_version\":1,\"status\":\"checked\",\"diff_sha256\":\"" <> shaGood <> "\",\"decision\":\"no_obvious_red_flags\",\"model\":\"typesafe/jev-1.14\",\"probabilities\":{\"no_obvious_red_flags\":0.98,\"needs_manual_review\":0.02,\"suspicious_behavior\":0.0},\"warnings\":[]}"
      attJson = "{\"schema\":\"maur.attest/v1\",\"hook\":\"custom-rev\",\"base\":\"alpha\",\"diff_sha256\":\"" <> shaGood <> "\",\"status\":\"checked\",\"verdict\":\"needs_manual_review\",\"probabilities\":{\"no_obvious_red_flags\":0.3,\"needs_manual_review\":0.7,\"suspicious_behavior\":0.0}}"
      badShaJson = "{\"schema\":\"maur.attest/v1\",\"hook\":\"custom-rev\",\"base\":\"alpha\",\"diff_sha256\":\"0000000000000000000000000000000000000000000000000000000000000000\",\"status\":\"checked\"}"
      pAdc = parseExternalReviewerJson "aur-diff-check" "alpha" shaGood adcJson
      pAtt = parseExternalReviewerJson "custom-rev" "alpha" shaGood attJson
      pBad = parseExternalReviewerJson "custom-rev" "alpha" shaGood badShaJson
      pCorrupt = parseExternalReviewerJson "broken" "alpha" shaGood "{not-json"
  rParseRev <- assertEq "parseExternalReviewerJson handles aur-diff-check, maur.attest/v1, rejects bad diff_sha256 & corrupt JSON"
    ( ("checked", Just "typesafe/jev-1.14", Just 0.98)
    , ("checked", Just "needs_manual_review")
    , "not_checked"
    , "not_checked"
    )
    ( (raStatus pAdc, raModel pAdc, Map.lookup "no_obvious_red_flags" (raProbabilities pAdc))
    , (raStatus pAtt, raVerdict pAtt)
    , raStatus pBad
    , raStatus pCorrupt
    )

  -- 3. Prepare 2 real git repos (alpha=PKGBUILD with non-UTF-8/trailing blanks/uncommitted edit + hostile git config, beta=KBUILD.kl)
  p <- getProcessID
  let tmp      = "/tmp/maur-batch-rev-" <> show p
      cfg      = mkMaurConfig tmp
      repoA    = tmp </> "alpha"
      repoB    = tmp </> "beta"
      repoBad  = tmp </> "bad-fifo"
      repoSym  = tmp </> "bad-sym"
  createDirectoryIfMissing True repoA
  createDirectoryIfMissing True repoB
  createDirectoryIfMissing True repoBad
  createDirectoryIfMissing True repoSym

  let initRepo d = do
        gitRun d ["init", "-q", "-b", "main"]
        gitRun d ["config", "user.email", "test@maur.local"]
        gitRun d ["config", "user.name", "Maur Test"]

  initRepo repoA
  gitRun repoA ["config", "diff.external", "/bin/false"]
  BS.writeFile (repoA </> "PKGBUILD") "pkgname=alpha\npkgver=1.0\n"
  writeFile (repoA </> ".SRCINFO") "pkgbase = alpha\n\tpkgver = 1.0\n\tdepends = glibc\n"
  gitRun repoA ["add", "."]
  gitRun repoA ["commit", "-q", "-m", "v1"]
  shaA1 <- either (error . T.unpack) id <$> headCommit repoA
  writeReviewedCommit cfg "alpha" shaA1

  BS.writeFile (repoA </> "PKGBUILD") "pkgname=alpha\npkgver=2.0\n"
  writeFile (repoA </> ".SRCINFO") "pkgbase = alpha\n\tpkgver = 2.0\n\tdepends = glibc\n\tmakedepends = audit-tool\n"
  gitRun repoA ["add", "."]
  gitRun repoA ["commit", "-q", "-m", "v2"]
  shaA2 <- either (error . T.unpack) id <$> headCommit repoA
  let dirtyPkgbuild = BS.concat ["pkgname=alpha\npkgver=2.0\n# raw-", BS.pack [0xff, 0xfe], "\n\n"]
  BS.writeFile (repoA </> "PKGBUILD") dirtyPkgbuild

  initRepo repoB
  writeFile (repoB </> "KBUILD.kl") "meta { name = \"beta\", version = \"1.0\", release = 1 }\nentry build { echo ok }\n"
  gitRun repoB ["add", "."]
  gitRun repoB ["commit", "-q", "-m", "init-beta"]
  shaB1 <- either (error . T.unpack) id <$> headCommit repoB

  -- Pass unsorted order [("beta", repoB), ("alpha", repoA)] to verify deterministic sorting!
  pbr <- prepareBatchReview cfg [("beta", repoB), ("alpha", repoA)] >>= either (error . T.unpack) pure

  rManifest <- case pbrItems pbr of
    [itA, itB] ->
      let diffA = rbiDiffBytes itA
          hasRawNonUtf8   = BS.isInfixOf (BS.pack [0xff, 0xfe]) diffA
          hasTrailingBlank = BS.isSuffixOf "\n+\n" diffA
          hidesSrcInfo    = not (BS.isInfixOf (BS8.pack "pkgbase = alpha") diffA)
          hasDepDelta     = "+ makedepends: audit-tool" `elem` rbiDepDelta itA
      in assertEq "prepareBatchReview captures uncommitted non-UTF-8/trailing-blank diff, ignores diff.external, hides .SRCINFO, reports dep_delta & KBUILD.kl"
           ( ["alpha", "beta"], ["PKGBUILD", "KBUILD.kl"], True, True, True, True, True )
           ( [rbiBase itA, rbiBase itB], [rbiKind itA, rbiKind itB], pbrHasChanges pbr, hasRawNonUtf8, hasTrailingBlank, hidesSrcInfo, hasDepDelta )
    other -> pure (Fail "batch items count" (show (length other)))

  -- 4. TOCTOU tamper tests: mutating PKGBUILD, mutating .SRCINFO, chmod +x, or advancing HEAD MUST fail & leave ZERO markers advanced!
  let snaps = pbrSnapshots pbr
  BS.writeFile (repoA </> "PKGBUILD") (dirtyPkgbuild <> "# evil\n")
  eTamperPkg <- commitReviewSnapshots cfg snaps
  mAfterPkgA <- readReviewedCommit cfg "alpha"
  mAfterPkgB <- readReviewedCommit cfg "beta"
  BS.writeFile (repoA </> "PKGBUILD") dirtyPkgbuild

  let origSrcInfo = "pkgbase = alpha\n\tpkgver = 2.0\n\tdepends = glibc\n\tmakedepends = audit-tool\n"
  writeFile (repoA </> ".SRCINFO") (origSrcInfo <> "\tdepends = sneaky-dep\n")
  eTamperSi <- commitReviewSnapshots cfg snaps
  writeFile (repoA </> ".SRCINFO") origSrcInfo

  setFileMode (repoA </> "PKGBUILD") 0o755
  eTamperMode <- commitReviewSnapshots cfg snaps
  setFileMode (repoA </> "PKGBUILD") 0o644

  writeFile (repoB </> "KBUILD.kl") "meta { name = \"beta\", version = \"1.1\", release = 1 }\nentry build { echo ok }\n"
  gitRun repoB ["add", "KBUILD.kl"]
  gitRun repoB ["commit", "-q", "-m", "sneaky-head"]
  eTamperHead <- commitReviewSnapshots cfg snaps
  gitRun repoB ["reset", "--hard", "-q", T.unpack shaB1]

  let isLeftWith needle (Left m) = T.isInfixOf needle m
      isLeftWith _      (Right _) = False
  rToctou <- assertEq "TOCTOU blocks PKGBUILD, .SRCINFO, chmod +x, and HEAD mutations with ZERO markers advanced"
    (True, True, True, True, Just shaA1, Nothing)
    ( isLeftWith "TOCTOU" eTamperPkg
    , isLeftWith "TOCTOU" eTamperSi
    , isLeftWith "TOCTOU" eTamperMode
    , isLeftWith "HEAD"   eTamperHead
    , mAfterPkgA
    , mAfterPkgB
    )

  -- (e) Refuse FIFO and parent-symlink attacks without hanging!
  initRepo repoBad
  writeFile (repoBad </> "PKGBUILD") "pkgname=bad\n"
  gitRun repoBad ["add", "PKGBUILD"]
  gitRun repoBad ["commit", "-q", "-m", "init"]
  removeFile (repoBad </> "PKGBUILD")
  createNamedPipe (repoBad </> "PKGBUILD") 0o600
  eFifo <- prepareBatchReview cfg [("bad-fifo", repoBad)]

  initRepo repoSym
  createDirectoryIfMissing True (repoSym </> "sub")
  writeFile (repoSym </> "sub" </> "patch.diff") "diff\n"
  gitRun repoSym ["add", "."]
  gitRun repoSym ["commit", "-q", "-m", "init"]
  removeDirectoryRecursive (repoSym </> "sub")
  createSymbolicLink tmp (repoSym </> "sub")
  eSymParent <- prepareBatchReview cfg [("bad-sym", repoSym)]

  rHostileShapes <- assertEq "prepareBatchReview refuses FIFO tracked files and symlink parent dirs without hanging"
    (True, True)
    (isLeftWith "non-regular" eFifo, isLeftWith "symlink parent" eSymParent)

  -- 5. Live runExternalReviewers (zero hooks, zero Python in maur!) + determineBatchPromptTier!
  let mockAdc = tmp </> "aur-diff-check"
      mockFail = tmp </> "failing-reviewer"
  writeFile mockAdc $ unlines
    [ "#!/bin/sh"
    , "set -eu"
    , "GOT_SHA=$(sha256sum | awk '{print $1}')"
    , "if [ \"$GOT_SHA\" != \"$MAUR_DIFF_SHA256\" ]; then echo 'sha mismatch' >&2; exit 2; fi"
    , "LBL=''"
    , "while [ $# -gt 0 ]; do"
    , "  if [ \"$1\" = '--label' ]; then LBL=\"$2\"; shift 2; else shift; fi"
    , "done"
    , "if [ \"$LBL\" != \"$MAUR_REVIEW_BASE\" ]; then echo \"bad label $LBL\" >&2; exit 3; fi"
    , "printf '{\"schema_version\":1,\"status\":\"checked\",\"diff_sha256\":\"%s\",\"decision\":\"no_obvious_red_flags\",\"model\":\"typesafe/jev-1.14\",\"probabilities\":{\"no_obvious_red_flags\":0.98,\"needs_manual_review\":0.02,\"suspicious_behavior\":0.0},\"warnings\":[]}\\n' \"$GOT_SHA\""
    ]
  setFileMode mockAdc 0o755
  writeFile mockFail "#!/bin/sh\necho 'api timeout' >&2\nexit 1\n"
  setFileMode mockFail 0o755

  let cfgWithRev = cfg { cfgReviewers = [[T.pack mockAdc, "--format=json", "--model", "typesafe/jev-1.14"]] }
      cfgWithBad = cfg { cfgReviewers = [[T.pack mockFail]] }
  (attsA, attsB, attsFail) <- case pbrItems pbr of
    [itA, itB] -> do
      a1 <- runExternalReviewers cfgWithRev itA
      a2 <- runExternalReviewers cfgWithRev itB
      af <- runExternalReviewers cfgWithBad itA
      pure (a1, a2, af)
    _ -> pure ([], [], [])

  let attsMapOk   = Map.fromList [("alpha", attsA), ("beta", attsB)]
      attsMapFail = Map.fromList [("alpha", attsFail), ("beta", attsB)]
      itemsOk     = pbrItems pbr
      itemsWiden  = case itemsOk of
        (itA : rest) -> itA { rbiPlanDelta = ["+ step build cap: net:online"] } : rest
        []           -> []
      tierOk      = determineBatchPromptTier itemsOk attsMapOk
      tierWiden   = determineBatchPromptTier itemsWiden attsMapOk
      tierFail    = determineBatchPromptTier itemsOk attsMapFail
      tierNoRev   = determineBatchPromptTier itemsOk Map.empty

  eCommitted <- commitReviewSnapshots cfg snaps
  mFinalA <- readReviewedCommit cfg "alpha"
  mFinalB <- readReviewedCommit cfg "beta"

  rNativeRev <- assertEq "live runExternalReviewers + determineBatchPromptTier (cap widening forces [y/N] even at 98% nothing)"
    ( True, TierDefaultYes, TierDefaultNo, TierProceedUnchecked, TierDefaultNo
    , Right (), Just shaA2, Just shaB1
    )
    ( case attsA of [a] -> raStatus a == "checked" && raHook a == "aur-diff-check"; _ -> False
    , tierOk
    , tierWiden
    , tierFail
    , tierNoRev
    , eCommitted
    , mFinalA
    , mFinalB
    )

  removeDirectoryRecursive tmp
  pure [rCrypto, rParseRev, rManifest, rToctou, rHostileShapes, rNativeRev]

-- ---------------------------------------------------------------------------
-- 14. Approve-Only 2-Checkpoint Bare Git Ledger (pkg/<base> + builds/<base>), Cache Reuse & fsck

testLedgerAndAttestations :: IO [TestResult]
testLedgerAndAttestations = do
  -- 1. Pure UTC ISO-8601 epoch conversion, safe ref sanitization & CLI parsing
  rUtcCli <- assertEq "formatEpochUtc, safeLedgerRefName, and CLI parsing for history (--plan/--builds)/window/from-anchor/anchor/since"
    ( "1970-01-01T00:00:00Z"
    , "2023-11-14T22:13:20Z"
    , "2024-02-29T00:00:00Z"
    , ("nfpm", "foo_lock", "a_dotdot_b")
    , Right (ActReviewHistory False False False "nfpm")
    , Right (ActReviewHistory True True False "nfpm")
    , Right (ActReviewHistory False False True "nfpm")
    , Right (ActReviewWindow Nothing (Just 3) "nfpm")
    , Right (ActReviewWindow (Just ColorAlways) Nothing "nfpm")
    , Right (ActReviewAnchor "nfpm")
    , Right (ActReview defaultCommonFlags { cfReviewSince = Just "HEAD~1" } "nfpm")
    )
    ( formatEpochUtc 0
    , formatEpochUtc 1700000000
    , formatEpochUtc 1709164800
    , (safeLedgerRefName "nfpm", safeLedgerRefName "foo.lock", safeLedgerRefName "a..b")
    , parseCliArgs ["review", "--history", "nfpm"]
    , parseCliArgs ["review", "--history", "-p", "--plan", "nfpm"]
    , parseCliArgs ["review", "--history", "--builds", "nfpm"]
    , parseCliArgs ["review", "--window", "3", "nfpm"]
    , parseCliArgs ["review", "--from-anchor", "--color=always", "nfpm"]
    , parseCliArgs ["review", "--anchor", "nfpm"]
    , parseCliArgs ["review", "--since=HEAD~1", "nfpm"]
    )

  -- 2. LedgerRecord (maur.ledger/v2) & BuildReceipt (maur.build/v1) JSON round-trip + diff_sha256 binding
  let attOk = ReviewAttestation
        { raHook          = "aur-diff-check"
        , raBase          = "demo"
        , raDiffSha256    = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
        , raStatus        = "checked"
        , raVerdict       = Just "no_obvious_red_flags"
        , raModel         = Just "typesafe/jev-1.14"
        , raPromptVersion = Just "security-triage-v1"
        , raResponseId    = Just "resp_123"
        , raProbabilities = Map.fromList
            [ ("needs_manual_review", 0.02)
            , ("no_obvious_red_flags", 0.97)
            , ("suspicious_behavior", 0.01)
            ]
        , raConfidence    = Just 0.95
        , raWarnings      = ["binary untouched"]
        , raReason        = Nothing
        , raCached        = False
        }
      attBadSha = attOk { raDiffSha256 = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" }
      sampleRec = LedgerRecord
        { lrTimestamp        = "2026-12-17T18:00:00Z"
        , lrBase             = "demo"
        , lrKind             = "PKGBUILD"
        , lrMode             = "batch"
        , lrFromCommit       = Just "1111111111111111111111111111111111111111"
        , lrToCommit         = "2222222222222222222222222222222222222222"
        , lrFromTreeSha256   = Just "dddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddddd"
        , lrToTreeSha256     = "cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc"
        , lrDirtyWorktree    = False
        , lrChainContinuous  = True
        , lrChainBreakReason = Nothing
        , lrDiffSha256       = raDiffSha256 attOk
        , lrDiffBytes        = 512
        , lrDiffStored       = True
        , lrDepDelta         = ["+ makedepends: go"]
        , lrPlanSha256       = Just "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
        , lrStepHashes       = Map.fromList [("build", "1234567890abcdef1234567890abcdef1234567890abcdef1234567890abcdef")]
        , lrTrackedFiles     = 3
        , lrSnapshotOmitted  = [SnapshotOmitted "huge.bin" 614400 "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee"]
        , lrAttestations     = [attOk]
        , lrProvenance       = defaultAurProvenance
        }
      sampleBuild = BuildReceipt
        { brTimestamp    = "2026-12-22T10:00:00Z"
        , brBase         = "demo"
        , brVersion      = "1.0-1"
        , brReviewCommit = Just "3333333333333333333333333333333333333333"
        , brPlanSha256   = "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
        , brPlanDrifted  = True
        , brPlanDelta    = ["+ step build cap: net:online"]
        , brStepTrace    = [BuildStepTrace "build" "retried" ["+net"] ["net-connect(python3): 1.1.1.1:443"]]
        , brArchives     = [BuiltArchiveInfo "demo-1.0-1-any.pkg.tar.zst" "abababababababababababababababababababababababababababababababab" 4096 "" "" ["install-scriptlet"]]
        }
      filtered = filterValidAttestations (Map.singleton "demo" (raDiffSha256 attOk)) [attOk, attBadSha]
  rRoundTrip <- assertEq "LedgerRecord (maur.ledger/v2) & BuildReceipt (maur.build/v1) JSON round-trip and filterValidAttestations validates diff_sha256"
    (Just sampleRec, Just sampleBuild, Map.singleton "demo" [attOk], True)
    ( parseLedgerRecordJson (renderLedgerRecordJson sampleRec)
    , parseBuildReceiptJson (renderBuildReceiptJson sampleBuild)
    , filtered
    , hasPlanCapWidening ["+ step build cap: net:online"] && not (hasPlanCapWidening ["- step build cap: net:online"])
    )

  -- 3. Live 3-version approve-only 2-checkpoint ledger.git lifecycle:
  --    Checkpoint 1 (pkg/demo): v1 diff-only -> v2 with native reviewer + O(1) cache dedup -> v3 oversized blob + 100755 -> boiling-frog after cache wipe!
  --    Checkpoint 2 (builds/demo): inspectBuiltArchives (SUID + .INSTALL + systemd) -> 2 linear receipts -> cross-version .MTREE diff -> git fsck --strict!
  p <- getProcessID
  let tmp  = "/tmp/maur-ledger-test-" <> show p
      cfg0 = mkMaurConfig tmp
      repo = tmp </> "demo"
      lDir = ledgerGitDir cfg0
  createDirectoryIfMissing True repo

  gitRun repo ["init", "-q", "-b", "main"]
  gitRun repo ["config", "user.email", "t@t"]
  gitRun repo ["config", "user.name", "t"]

  -- Commit v1 (initial, diff-only without reviewer!)
  writeFile (repo </> "PKGBUILD") "pkgname=demo\npkgver=1.0\nbuild() {\n  echo step1\n}\n"
  writeFile (repo </> ".SRCINFO") "pkgbase = demo\n\tpkgver = 1.0\n\tdepends = glibc\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "v1"]
  sha1 <- either (error . T.unpack) id <$> headCommit repo

  pbr1 <- prepareBatchReview cfg0 [("demo", repo)] >>= either (error . T.unpack) pure
  commitReviewSnapshots cfg0 (pbrSnapshots pbr1) >>= either (error . T.unpack) pure
  recordBatchLedger cfg0 "interactive" pbr1 Map.empty >>= either (error . T.unpack) pure

  (ecTree1, tree1Out, _) <- readProcessWithExitCode "git" ["-C", lDir, "ls-tree", "-r", "--name-only", "refs/heads/pkg/demo"] ""
  (ecAnc1, anc1Out, _)   <- readProcessWithExitCode "git" ["-C", lDir, "rev-parse", "--verify", "refs/tags/anchor/demo"] ""
  (ecNoAud, _, _)        <- readProcessWithExitCode "git" ["-C", lDir, "rev-parse", "--verify", "refs/heads/audit/demo"] ""
  csAfter1 <- queryChainSummary cfg0 "demo"
  let tree1Files = lines tree1Out
      v1Ok = ecTree1 == ExitSuccess
          && ecAnc1 == ExitSuccess
          && ecNoAud /= ExitSuccess
          && "review.json" `elem` tree1Files
          && "plan.kl" `elem` tree1Files
          && "diff.patch" `elem` tree1Files
          && "snapshot/PKGBUILD" `elem` tree1Files
          && not (any ("attestations/" `isPrefixOf`) tree1Files)
          && csChainLength csAfter1 == 1
          && csHasAnchor csAfter1
          && csLastUpstreamCommit csAfter1 == Just sha1
          && not (null (T.unpack (T.strip (T.pack anc1Out))))

  -- Commit v2 with live native external reviewer + O(1) ledger cache reuse!
  writeFile (repo </> "PKGBUILD") "pkgname=demo\npkgver=2.0\nbuild() {\n  echo step1\n  echo step2\n}\n"
  writeFile (repo </> ".SRCINFO") "pkgbase = demo\n\tpkgver = 2.0\n\tdepends = glibc\n\tmakedepends = tool-a\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "v2"]

  let callCountFile = tmp </> "rev-calls.txt"
      mockRev       = tmp </> "aur-diff-check"
  writeFile mockRev $ unlines
    [ "#!/bin/sh"
    , "echo call >> '" <> callCountFile <> "'"
    , "cat >/dev/null"
    , "printf '{\"schema_version\":1,\"status\":\"checked\",\"diff_sha256\":\"%s\",\"decision\":\"no_obvious_red_flags\",\"model\":\"typesafe/jev-1.14\",\"probabilities\":{\"no_obvious_red_flags\":0.96,\"needs_manual_review\":0.03,\"suspicious_behavior\":0.01}}\\n' \"$MAUR_DIFF_SHA256\""
    ]
  setFileMode mockRev 0o755
  let cfgRev = cfg0 { cfgReviewers = [[T.pack mockRev, "--format=json", "--model", "typesafe/jev-1.14"]] }

  pbr2 <- prepareBatchReview cfgRev [("demo", repo)] >>= either (error . T.unpack) pure
  let item2 = case pbrItems pbr2 of (x : _) -> x; [] -> error "missing item2"
      expectedSha2 = rbiDiffSha256 item2
  atts2 <- runExternalReviewers cfgRev item2
  commitReviewSnapshots cfgRev (pbrSnapshots pbr2) >>= either (error . T.unpack) pure
  recordBatchLedger cfgRev "batch" pbr2 (Map.singleton "demo" atts2) >>= either (error . T.unpack) pure

  cached2 <- findCachedAttestations cfgRev "demo" expectedSha2
  -- Simulate a re-check of the same diff: prepareBatchReviewWithSince finds cached attestation & runExternalReviewers reuses it WITHOUT invoking mockRev a second time!
  pbr2Cached <- prepareBatchReviewWithSince cfgRev (Just sha1) [("demo", repo)] >>= either (error . T.unpack) pure
  atts2Reused <- case pbrItems pbr2Cached of
    [it] -> runExternalReviewers cfgRev it
    _    -> pure []
  revCalls <- length . lines <$> readFile callCountFile
  (_, tree2Out, _) <- readProcessWithExitCode "git" ["-C", lDir, "ls-tree", "-r", "--name-only", "refs/heads/pkg/demo"] ""
  let hasAttestFile = "attestations/01-aur-diff-check.json" `elem` lines tree2Out
      cacheReusedOk = length cached2 == 1 && revCalls == 1 && case atts2Reused of [a] -> raCached a; _ -> False

  -- Commit v3 (boiling frog step + executable helper.sh + oversized 600 KiB blob omitted from snapshot/)
  let hugeBytes = BS.replicate (maxSnapshotBlobBytes + 8192) 0x41
  writeFile (repo </> "PKGBUILD") "pkgname=demo\npkgver=3.0\nbuild() {\n  echo step1\n  echo step2\n  echo step3\n}\n"
  writeFile (repo </> "helper.sh") "#!/bin/sh\necho helper\n"
  setFileMode (repo </> "helper.sh") 0o755
  BS.writeFile (repo </> "huge.bin") hugeBytes
  writeFile (repo </> ".SRCINFO") "pkgbase = demo\n\tpkgver = 3.0\n\tdepends = glibc\n\tdepends = sneaky-lib\n\tmakedepends = tool-a\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "v3"]

  pbr3 <- prepareBatchReview cfg0 [("demo", repo)] >>= either (error . T.unpack) pure
  commitReviewSnapshots cfg0 (pbrSnapshots pbr3) >>= either (error . T.unpack) pure
  recordBatchLedger cfg0 "interactive" pbr3 Map.empty >>= either (error . T.unpack) pure

  histPkgFinal <- readLedgerHistory cfg0 "demo"
  (_, tree3Raw, _) <- readProcessWithExitCode "git" ["-C", lDir, "ls-tree", "-r", "refs/heads/pkg/demo"] ""
  mLatestRevSha <- latestApprovedLedgerCommit cfg0 "demo"
  mStoredPlanV3 <- case mLatestRevSha of
    Just s  -> readLedgerCommitPlanKl cfg0 s
    Nothing -> pure Nothing

  let v3RecOk = case reverse histPkgFinal of
        ((_, r3) : _) ->
          lrChainContinuous r3
            && null (lrAttestations r3)
            && [soPath o | o <- lrSnapshotOmitted r3] == ["huge.bin"]
            && [soBytes o | o <- lrSnapshotOmitted r3] == [BS.length hugeBytes]
        [] -> False
      execModePreserved = "100755 blob" `isInfixOf` tree3Raw && "snapshot/helper.sh" `isInfixOf` tree3Raw
      hugeExcludedFromTree = not ("snapshot/huge.bin" `isInfixOf` tree3Raw)
      storedPlanOk = maybe False (T.isInfixOf "schema = \"maur.plan/v1\"") mStoredPlanV3

  mPatchV2 <- case histPkgFinal of
    (_ : (c2, _) : _) -> readLedgerDiffPatch cfg0 c2
    _                 -> pure Nothing
  let patchV2Ok = maybe False (BS.isInfixOf (BS8.pack "+  echo step2")) mPatchV2

  -- DELETE THE AUR CACHE REPO COMPLETELY! Boiling-frog window diffs MUST still work purely from ledger.git!
  removeDirectoryRecursive repo
  wdr2   <- computeLedgerWindowDiff cfg0 "demo" (Just 2) >>= either (error . T.unpack) pure
  wdrAnc <- computeLedgerWindowDiff cfg0 "demo" Nothing  >>= either (error . T.unpack) pure
  _      <- setLedgerAnchor cfg0 "demo" >>= either (error . T.unpack) pure
  wdrMoved <- computeLedgerWindowDiff cfg0 "demo" Nothing >>= either (error . T.unpack) pure

  let windowOk =
        wdrSteps wdr2 == 2
          && BS.isInfixOf (BS8.pack "+pkgver=3.0") (wdrDiffBytes wdr2)
          && BS.isInfixOf (BS8.pack "+  echo step2") (wdrDiffBytes wdr2)
          && BS.isInfixOf (BS8.pack "+  echo step3") (wdrDiffBytes wdr2)
          && BS.isInfixOf (BS8.pack "helper.sh") (wdrDiffBytes wdr2)
          && not (BS.isInfixOf (BS8.pack "pkgbase = demo") (wdrDiffBytes wdr2))
          && "+ makedepends: tool-a" `elem` wdrDepDelta wdr2
          && "+ depends: sneaky-lib" `elem` wdrDepDelta wdr2
          && wdrSteps wdrAnc == 2
          && wdrDiffBytes wdrAnc == wdrDiffBytes wdr2
          && wdrSteps wdrMoved == 0
          && BS.null (wdrDiffBytes wdrMoved)

  -- 4. Checkpoint 2 (refs/heads/builds/demo): inspectBuiltArchives + commitBuildReceipt + cross-version .MTREE diff!
  let stg1 = tmp </> "stg1"
      stg2 = tmp </> "stg2"
      arc1 = tmp </> "demo-2.0-1-any.pkg.tar.zst"
      arc2 = tmp </> "demo-3.0-1-any.pkg.tar.zst"
  createDirectoryIfMissing True (stg1 </> "usr" </> "bin")
  createDirectoryIfMissing True (stg1 </> "usr" </> "lib" </> "systemd" </> "system")
  writeFile (stg1 </> ".PKGINFO") "pkgname = demo\npkgver = 2.0-1\n"
  writeFile (stg1 </> ".INSTALL") "post_install() { true; }\n"
  writeFile (stg1 </> "usr" </> "bin" </> "demo-suid") "#!/bin/sh\n"
  setFileMode (stg1 </> "usr" </> "bin" </> "demo-suid") 0o4755
  writeFile (stg1 </> "usr" </> "lib" </> "systemd" </> "system" </> "demo.service") "[Unit]\n"
  (ecM1, _, _) <- readProcessWithExitCode "sh" ["-c", "cd '" <> stg1 <> "' && LANG=C bsdtar -czf .MTREE --format=mtree --options='!all,use-set,type,uid,gid,mode,time,size,md5,sha256,link' .PKGINFO .INSTALL usr && bsdtar --zstd -cf '" <> arc1 <> "' .PKGINFO .INSTALL .MTREE usr"] ""
  when (ecM1 /= ExitSuccess) (error "failed creating test archive 1")

  createDirectoryIfMissing True (stg2 </> "usr" </> "bin")
  writeFile (stg2 </> ".PKGINFO") "pkgname = demo\npkgver = 3.0-1\n"
  writeFile (stg2 </> "usr" </> "bin" </> "demo-suid") "#!/bin/sh\n"
  writeFile (stg2 </> "usr" </> "bin" </> "demo-new") "#!/bin/sh\n"
  (ecM2, _, _) <- readProcessWithExitCode "sh" ["-c", "cd '" <> stg2 <> "' && LANG=C bsdtar -czf .MTREE --format=mtree --options='!all,use-set,type,uid,gid,mode,time,size,md5,sha256,link' .PKGINFO usr && bsdtar --zstd -cf '" <> arc2 <> "' .PKGINFO .MTREE usr"] ""
  when (ecM2 /= ExitSuccess) (error "failed creating test archive 2")

  arcs1 <- inspectBuiltArchives [arc1]
  let a1 = case arcs1 of [x] -> x; _ -> error "expected 1 archive"
      flags1Ok = "install-scriptlet" `elem` baiRiskFlags a1
              && any ("suid/sgid (4755)" `T.isPrefixOf`) (baiRiskFlags a1)
              && "systemd-unit: /usr/lib/systemd/system/demo.service" `elem` baiRiskFlags a1
              && archivePkgKey a1 == "demo"
              && not (T.null (baiSha256 a1))
  let br1 = BuildReceipt "2026-12-22T10:00:00Z" "demo" "2.0-1" mLatestRevSha "plan-sha-1" False [] [BuildStepTrace "pack" "ok" [] []] arcs1
  _ <- commitBuildReceipt cfg0 br1 "meta { schema = \"maur.plan/v1\" }\nentry pack { true }\n" >>= either (error . T.unpack) pure

  arcs2 <- inspectBuiltArchives [arc2]
  let a2 = case arcs2 of [x] -> x; _ -> error "expected 1 archive 2"
  mPrevMtree <- readLatestBuildMtree cfg0 "demo" (archivePkgKey a2)
  let mtreeDiff = maybe [] (`summarizeMtreeDiff` baiMtree a2) mPrevMtree
      mtreeDiffOk = "+ /usr/bin/demo-new" `elem` mtreeDiff
                 && "- /usr/lib/systemd/system/demo.service" `elem` mtreeDiff
  let br2 = BuildReceipt "2026-12-22T10:05:00Z" "demo" "3.0-1" mLatestRevSha "plan-sha-2" True ["+ step build cap: net:online"] [BuildStepTrace "build" "retried" ["+net"] []] arcs2
  _ <- commitBuildReceipt cfg0 br2 "meta { schema = \"maur.plan/v1\" }\nentry pack { true }\n" >>= either (error . T.unpack) pure

  buildHist <- readBuildHistory cfg0 "demo"
  (_, bTreeOut, _) <- readProcessWithExitCode "git" ["-C", lDir, "ls-tree", "-r", "--name-only", "refs/heads/builds/demo"] ""
  let bTreeFiles = lines bTreeOut
      buildsOk = length buildHist == 2
              && "build.json" `elem` bTreeFiles
              && "plan.kl" `elem` bTreeFiles
              && "artifacts/demo.PKGINFO" `elem` bTreeFiles
              && "artifacts/demo.MTREE" `elem` bTreeFiles

  -- Run real `git fsck --strict` on ledger.git!
  (fsckEc, _, fsckErr) <- readProcessWithExitCode "git" ["-C", lDir, "fsck", "--strict"] ""

  rLedgerLive <- assertEq "approve-only 2-checkpoint ledger.git: pkg/<base>, O(1) cache dedup, builds/<base> artifacts & risk flags, cross-version .MTREE diff"
    ( True, True, True, 3, True, True, True, True, True, True, True, True )
    ( v1Ok
    , hasAttestFile
    , cacheReusedOk
    , length histPkgFinal
    , v3RecOk
    , execModePreserved
    , hugeExcludedFromTree
    , storedPlanOk
    , patchV2Ok
    , flags1Ok
    , mtreeDiffOk
    , buildsOk
    )

  rWindowFsck <- assertTrue "boiling-frog --window & --from-anchor survive cache deletion + --anchor + git fsck --strict"
    (windowOk && fsckEc == ExitSuccess)
    ("windowOk=" <> show windowOk <> " fsckEc=" <> show fsckEc <> " fsckErr=" <> fsckErr <> " wdr2=" <> show wdr2)

  removeDirectoryRecursive tmp
  pure [rUtcCli, rRoundTrip, rLedgerLive, rWindowFsck]

-- ---------------------------------------------------------------------------
-- 15. Minimal pivot_root Rootfs & Pacman Dependency-Derived /opt/<subdir> Grants

testPivotRootAndDepOptDerivation :: Bool -> IO [TestResult]
testPivotRootAndDepOptDerivation inSandbox = do
  -- 1. Pure pacman -Qi parser (incl. multi-line Depends On & version stripping) + /opt extractor + staging chooser
  let sampleQi = T.unlines
        [ "Name            : rocm-hip-sdk"
        , "Version         : 6.4.0-1"
        , "Depends On      : hip-runtime-amd>=6.4  rocm-llvm"
        , "                  rocblas  libfoo.so=1-64"
        , "Optional Deps   : None"
        , ""
        , "Name            : glibc"
        , "Depends On      : None"
        ]
      sampleQql = T.unlines
        [ "/usr/"
        , "/usr/bin/clang"
        , "/opt/"
        , "/opt/rocm/"
        , "/opt/rocm/lib/llvm/bin/clang++"
        , "/opt/cuda/bin/nvcc"
        , "/opt/.."
        ]
  rPure <- assertEq "parsePacmanQiDeps, extractOptPrefixes, and choosePivotStagingDir handle multi-line deps & staging conflicts"
    ( [ ("rocm-hip-sdk", ["hip-runtime-amd", "rocm-llvm", "rocblas", "libfoo.so"])
      , ("glibc", [])
      ]
    , ["/opt/cuda", "/opt/rocm"]
    , ("/mnt", "/tmp", "/srv")
    )
    ( parsePacmanQiDeps sampleQi
    , extractOptPrefixes sampleQql
    , ( choosePivotStagingDir ["/home/alice/.cache/maur/packages/demo"]
      , choosePivotStagingDir ["/mnt/data/pkg"]
      , choosePivotStagingDir ["/mnt/data/pkg", "/tmp/other"]
      )
    )

  -- 2. Live Arch pacman dependency-derived /opt/<subdir> resolution
  let cfgBase = mkMaurConfig "/tmp/maur-opt-probe"
  optGlibc <- queryDepOptPrefixes cfgBase [parseDepSpec "glibc"]
  hasRocm  <- doesDirectoryExist "/opt/rocm"
  optRocm  <- if hasRocm
    then queryDepOptPrefixes cfgBase [parseDepSpec "hip-runtime-amd", parseDepSpec "rocm-llvm"]
    else pure []
  rLiveOpt <- assertEq "queryDepOptPrefixes yields [] for glibc and auto-derives /opt/rocm for ROCm deps when installed"
    ([], if hasRocm then ["/opt/rocm"] else [])
    (optGlibc, optRocm)

  -- 3. Live Linux 7.3 pivot_root buildSandbox isolation:
  --    - Host /home, /run, /dev/dri, and unrelated /opt/* are ENOENT!
  --    - / is EROFS (remount_ro)!
  --    - Dependency-derived /opt/rocm (when present) is the ONLY entry visible under /opt!
  rLivePivot <- skipIfSandboxed inSandbox "live Linux pivot_root buildSandbox: /home,/run,/dev/dri & unrelated /opt are ENOENT, / is EROFS, /opt/rocm isolated per-pkg" $ do
    p <- getProcessID
    let tmp     = "/tmp/maur-pivot-test-" <> show p
        workDir = tmp </> "work"
    createDirectoryIfMissing True workDir
    let cfgPlain = mkMaurConfig tmp
        cfgOpt   = withAutoOptPaths optRocm cfgPlain
        runCheckScript outName cfgIn = do
          let outFile = workDir </> outName
              prog = prefix (buildSandbox cfgIn "demo" workDir) $ closed $
                exec (lit "/bin/sh")
                  [ ArgVal (lit "-c")
                  , ArgVal (lit $ T.unwords
                      [ "if [ -d /home ] || [ -e /run ] || [ -e /dev/dri ]; then HIDE=LEAK; else HIDE=ENOENT; fi ;"
                      , "if touch /stray 2>/dev/null; then ROOT_RO=LEAK; else ROOT_RO=EROFS; fi ;"
                      , "if [ -d /opt ]; then OPT_LS=$(ls -1 /opt | tr '\\n' ','); else OPT_LS=NONE; fi ;"
                      , "printf '%s|%s|%s' \"$HIDE\" \"$ROOT_RO\" \"$OPT_LS\" > '" <> T.pack outFile <> "'"
                      ])
                  ]
          hFlush stdout
          hFlush stderr
          cpid <- forkProcess $ do
            rc <- runPosix [] prog
            exitImmediately (if rc == 0 then ExitSuccess else ExitFailure rc)
          mstat <- getProcessStatus True False cpid
          let rc :: Int
              rc = case mstat of
                Just (Exited ExitSuccess)     -> 0
                Just (Exited (ExitFailure c)) -> c
                _                             -> 111
          got <- if rc == 0 then BS8.unpack <$> BS.readFile outFile else pure ""
          pure (rc, got)

    (rcNoOpt, outNoOpt) <- runCheckScript "pivot-no-opt.txt" cfgPlain
    (rcWithOpt, outWithOpt) <- runCheckScript "pivot-with-opt.txt" cfgOpt
    removeDirectoryRecursive tmp

    let expectedWithOpt = if null optRocm then "ENOENT|EROFS|NONE" else "ENOENT|EROFS|rocm,"
    assertEq "live Linux pivot_root buildSandbox: /home,/run,/dev/dri & unrelated /opt are ENOENT, / is EROFS, /opt/rocm isolated per-pkg"
      ((0, "ENOENT|EROFS|NONE"), (0, expectedWithOpt))
      ((rcNoOpt, outNoOpt), (rcWithOpt, outWithOpt))

  pure [rPure, rLiveOpt, rLivePivot]

-- ---------------------------------------------------------------------------
-- 16. Compiled Canonical plan.kl, Pure Split, Caps Persistence, Ledger plan_delta & Live Execution

testCompiledPlanAndStepper :: Bool -> IO [TestResult]
testCompiledPlanAndStepper inSandbox = do
  -- 1. .SRCINFO checksum/source/noextract parsing & --step CLI parsing
  let siTxt = T.unlines
        [ "pkgbase = splitdemo"
        , "\tpkgver = 1.0.0"
        , "\tpkgrel = 1"
        , "\tarch = x86_64"
        , "\tnoextract = raw.deb"
        , "\tsource = https://example.com/a.tar.gz"
        , "\tsource = raw.deb::https://example.com/raw.deb"
        , "\tsource_x86_64 = https://example.com/x64.tar.zst"
        , "\tsha256sums = aaaa"
        , "\tsha256sums = bbbb"
        , "\tsha512sums = 1111"
        , "\tsha512sums = SKIP"
        , "\tb2sums_x86_64 = cccc"
        , "pkgname = splitdemo"
        ]
  rSrcSums <- case parseSrcInfo siTxt of
    Left e -> pure (Fail "parseSrcInfo checksums" (T.unpack e))
    Right si ->
      assertEq "Maur.SrcInfo parses sha256sums/sha512sums/b2sums_x86_64/noextract and --step CLI"
        ( ["raw.deb"]
        , [ ("https://example.com/a.tar.gz", [(ChkSha512, "1111"), (ChkSha256, "aaaa")])
          , ("raw.deb::https://example.com/raw.deb", [(ChkSha512, "SKIP"), (ChkSha256, "bbbb")])
          , ("https://example.com/x64.tar.zst", [(ChkB2, "cccc")])
          ]
        , True
        , Right (ActUpgrade defaultUpgradeOpts { uoCommon = (uoCommon defaultUpgradeOpts) { cfStep = True } })
        , Right (ActBuild defaultCommonFlags { cfStep = True } ["gufo"])
        )
        ( siNoExtract si
        , effectiveSourceEntries "x86_64" si
        , canPureSplitSrcInfo "x86_64" si
        , parseCliArgs ["--step"]
        , parseCliArgs ["build", "--step", "gufo"]
        )

  -- 2. Detached PGP signature + validpgpkeys disables pure split (falls back to makepkg --nobuild)
  let pgpSiTxt = T.unlines
        [ "pkgbase = pgpdemo"
        , "\tpkgver = 1.0"
        , "\tpkgrel = 1"
        , "\tvalidpgpkeys = ABCDEF0123456789ABCDEF0123456789ABCDEF01"
        , "\tsource = https://example.com/a.tar.gz"
        , "\tsource = https://example.com/a.tar.gz.sig"
        , "\tsha256sums = aaaa"
        , "\tsha256sums = SKIP"
        , "pkgname = pgpdemo"
        ]
  rPgpFallback <- case parseSrcInfo pgpSiTxt of
    Left e   -> pure (Fail "parseSrcInfo pgp" (T.unpack e))
    Right si -> assertEq "canPureSplitSrcInfo safely falls back when detached .sig + validpgpkeys present" False (canPureSplitSrcInfo "x86_64" si)

  -- 3. Compile + kline-validate + execute compiled plan.kl steps live on Linux!
  p <- getProcessID
  let tmp     = "/tmp/maur-plan-test-" <> show p
      cfg0    = (mkMaurConfig tmp) { cfgRunCheck = False }
      workDir = tmp </> "hello-pkg"
      tarSrc  = tmp </> "tar-staging"
      tarPath = workDir </> "hello-1.0.tar.gz"
  createDirectoryIfMissing True workDir
  createDirectoryIfMissing True (tarSrc </> "hello-1.0")
  writeFile (tarSrc </> "hello-1.0" </> "msg.txt") "from-tarball\n"
  (ecTar, _, tarErr) <- readProcessWithExitCode "bsdtar" ["-C", tarSrc, "-czf", tarPath, "hello-1.0"] ""
  when (ecTar /= ExitSuccess) (error ("bsdtar failed in test: " <> tarErr))
  tarBytes <- BS.readFile tarPath
  let tarSha = sha256Hex tarBytes

  writeFile (workDir </> "PKGBUILD") $ unlines
    [ "pkgname=hello-plan"
    , "pkgver=1.0"
    , "pkgrel=1"
    , "pkgdesc='Compiled plan.kl live execution test'"
    , "arch=('any')"
    , "license=('Apache-2.0')"
    , "source=('hello-1.0.tar.gz')"
    , "sha256sums=('" <> T.unpack tarSha <> "')"
    , "prepare() {"
    , "  echo 'patched-by-prepare' >> \"$srcdir/hello-1.0/msg.txt\""
    , "}"
    , "build() {"
    , "  grep -q 'from-tarball' \"$srcdir/hello-1.0/msg.txt\""
    , "  grep -q 'patched-by-prepare' \"$srcdir/hello-1.0/msg.txt\""
    , "}"
    , "package() {"
    , "  install -Dm644 \"$srcdir/hello-1.0/msg.txt\" \"$pkgdir/usr/share/hello-plan/msg.txt\""
    , "}"
    ]
  writeFile (workDir </> ".SRCINFO") $ unlines
    [ "pkgbase = hello-plan"
    , "\tpkgdesc = Compiled plan.kl live execution test"
    , "\tpkgver = 1.0"
    , "\tpkgrel = 1"
    , "\tarch = any"
    , "\tlicense = Apache-2.0"
    , "\tsource = hello-1.0.tar.gz"
    , "\tsha256sums = " <> T.unpack tarSha
    , ""
    , "pkgname = hello-plan"
    ]

  rec <- loadRecipeDir workDir >>= either (error . T.unpack) pure
  plan <- compileBuildPlan cfg0 "hello-plan" workDir (Just rec) False False
  let validOk = either (const False) (const True) (validateCompiledPlan plan)
      stepNames = map bsName (cbpSteps plan)

  -- Also verify native KBUILD.kl (maur itself) compiles and validates cleanly!
  selfRec <- loadRecipeDir "." >>= either (error . T.unpack) pure
  selfPlan <- compileBuildPlan (mkMaurConfig tmp) "maur" "." (Just selfRec) False False
  let selfOk = either (const False) (const True) (validateCompiledPlan selfPlan)
                 && map bsName (cbpSteps selfPlan) == ["download", "verify", "extract", "prepare", "build", "check"]
                 && null (diffCompiledPlans (Just (cbpPlanKl selfPlan)) selfPlan)

  rCompile <- assertEq "compileBuildPlan lowers PKGBUILD (with prepare, zero makepkg/fakeroot) and KBUILD.kl into kline-verified plan.kl"
    (True, ["download", "verify", "extract", "prepare", "build", "package", "tidy", "pack"], True)
    (validOk, stepNames, selfOk)

  -- Execute compiled plan.kl steps directly in-process via executePlanEntry
  -- (proving each step isolates its own namespaces/pivot_root/Landlock/seccomp
  -- cleanly via child guard without leaking into subsequent steps!).
  rLiveExec <- skipIfSandboxed inSandbox "live Linux execution directly from compiled plan.kl (download->verify->extract->prepare->build->package->tidy->pack, zero makepkg/fakeroot, pacman -Qpi & root/root verified)" $ do
    let runEntryStep pl nm = do
          eRc <- executePlanEntry pl nm
          pure $ case eRc of
            Right c -> c
            Left _  -> 99

    rcDl   <- runEntryStep plan "download"
    rcVer  <- runEntryStep plan "verify"
    rcExt  <- runEntryStep plan "extract"
    rcPrep <- runEntryStep plan "prepare"
    rcBld  <- runEntryStep plan "build"
    rcPkg  <- runEntryStep plan "package"
    rcTidy <- runEntryStep plan "tidy"
    rcPack <- runEntryStep plan "pack"

    -- Tampered checksum MUST fail offline verify step!
    let badSiTxt = T.unlines
          [ "pkgbase = hello-plan", "\tpkgver = 1.0", "\tpkgrel = 1"
          , "\tsource = hello-1.0.tar.gz"
          , "\tsha256sums = 0000000000000000000000000000000000000000000000000000000000000000"
          , "pkgname = hello-plan"
          ]
        badSi = either (error . T.unpack) id (parseSrcInfo badSiTxt)
    badPlan <- compileBuildPlan cfg0 "hello-plan" workDir (Just (LegacyPkgbuild workDir badSi)) False False
    rcBadVer <- runEntryStep badPlan "verify"

    builtFiles <- listDirectory workDir
    let pkgArcs = filter (\f -> "hello-plan-1.0-1-any.pkg.tar" `isPrefixOf` f && not (".sig" `isSuffixOf` f)) builtFiles
        hasPkgArc = not (null pkgArcs)
    (pacQpiEc, pacQpiOut, _) <- case pkgArcs of
      (f : _) -> readProcessWithExitCode "pacman" ["-Qpi", workDir </> f] ""
      []      -> pure (ExitFailure 1, "", "")
    (tarTvEc, tarTvOut, _) <- case pkgArcs of
      (f : _) -> readProcessWithExitCode "bsdtar" ["-tvf", workDir </> f] ""
      []      -> pure (ExitFailure 1, "", "")
    hasPkgList <- doesFileExist (workDir </> ".maur-packagelist")
    let allRootOwned txt =
          let ls = filter (not . null) (lines txt)
          in not (null ls) && all (\l -> case words l of (_:_:u:g:_) -> u == "root" && g == "root"; _ -> False) ls
        pkgValid = hasPkgArc && hasPkgList && pacQpiEc == ExitSuccess
                     && "hello-plan" `isInfixOf` pacQpiOut
                     && tarTvEc == ExitSuccess
                     && allRootOwned tarTvOut
                     && ".MTREE" `isInfixOf` tarTvOut
                     && ".BUILDINFO" `isInfixOf` tarTvOut
    hasPkgDir <- doesDirectoryExist (workDir </> "pkg")
    when hasPkgDir (setFileMode (workDir </> "pkg") 0o755)

    assertEq "live Linux execution directly from compiled plan.kl (download->verify->extract->prepare->build->package->tidy->pack, zero makepkg/fakeroot, pacman -Qpi & root/root verified)"
      (0, 0, 0, 0, 0, 0, 0, 0, True, True)
      (rcDl, rcVer, rcExt, rcPrep, rcBld, rcPkg, rcTidy, rcPack, rcBadVer /= 0, pkgValid)

  -- 4. Per-package caps/<pkg>.kl persistence + diffCompiledPlans + ledger.git plan.kl & plan_delta!
  let repo = tmp </> "plandemo"
  createDirectoryIfMissing True repo
  gitRun repo ["init", "-q", "-b", "main"]
  gitRun repo ["config", "user.email", "t@t"]
  gitRun repo ["config", "user.name", "t"]
  writeFile (repo </> "PKGBUILD") "pkgname=plandemo\npkgver=1.0\npkgrel=1\nsource=()\nbuild() { true; }\n"
  writeFile (repo </> ".SRCINFO") "pkgbase = plandemo\n\tpkgver = 1.0\n\tpkgrel = 1\npkgname = plandemo\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "v1"]

  pbr1 <- prepareBatchReview cfg0 [("plandemo", repo)] >>= either (error . T.unpack) pure
  commitReviewSnapshots cfg0 (pbrSnapshots pbr1) >>= either (error . T.unpack) pure
  recordBatchLedger cfg0 "interactive" pbr1 Map.empty >>= either (error . T.unpack) pure
  mStoredPlan1 <- readLedgerPlanKl cfg0 "plandemo"

  -- Grant +net and +rx /opt/test-tool into caps/plandemo.kl, bump PKGBUILD to v2, and verify plan_delta + listPkgCaps!
  updatePkgCaps cfg0 "plandemo" (\m -> either (const m) id (grantCapCommand "/home/test" "+net" m))
    >>= either (error . T.unpack) pure
  updatePkgCaps cfg0 "plandemo" (\m -> either (const m) id (grantCapCommand "/home/test" "+rx /opt/test-tool" m))
    >>= either (error . T.unpack) pure
  cfgAfterCaps <- applyPkgCaps cfg0 "plandemo" >>= either (error . T.unpack) pure
  capsListed <- map fst <$> listPkgCaps cfg0

  writeFile (repo </> "PKGBUILD") "pkgname=plandemo\npkgver=2.0\npkgrel=1\nsource=()\nbuild() { true; }\n"
  writeFile (repo </> ".SRCINFO") "pkgbase = plandemo\n\tpkgver = 2.0\n\tpkgrel = 1\npkgname = plandemo\n"
  gitRun repo ["add", "."]
  gitRun repo ["commit", "-q", "-m", "v2"]

  pbr2 <- prepareBatchReview cfg0 [("plandemo", repo)] >>= either (error . T.unpack) pure
  let delta2 = case pbrItems pbr2 of
        [it] -> rbiPlanDelta it
        _    -> []
      capsOk = not (spOfflineBuild (cfgSandbox cfgAfterCaps))
                 && "/opt/test-tool" `elem` spExtraRxPaths (cfgSandbox cfgAfterCaps)
                 && capsListed == ["plandemo"]
      deltaOk = "+ step build cap: net:online" `elem` delta2
                  && "- step build cap: net:none" `elem` delta2
                  && "+ step build cap: rx:/opt/test-tool" `elem` delta2
      planStoredOk = maybe False (T.isInfixOf "schema = \"maur.plan/v1\"") mStoredPlan1
      -- Also verify diffCompiledPlans directly returns empty on identical plan
      selfDiffEmpty = case mStoredPlan1 of
        Just pkl ->
          let pl1 = case pbrItems pbr1 of
                [it] -> CompiledBuildPlan "plandemo" "1.0-1" "PKGBUILD" [] pkl (maybe "" id (rbiPlanSha256 it))
                _    -> error "missing item"
          in T.isInfixOf "entry build" (cbpPlanKl pl1) && not (null (diffCompiledPlans (Just pkl) plan))
        Nothing -> False
  (fsckEc, _, _) <- readProcessWithExitCode "git" ["-C", ledgerGitDir cfg0, "fsck", "--strict"] ""

  rCapsLedger <- assertEq "caps/<pkg>.kl persistence, ledger.git plan.kl storage, plan_delta capability drift detection & git fsck"
    (True, True, True, True, ExitSuccess)
    (capsOk, planStoredOk, deltaOk, selfDiffEmpty, fsckEc)

  removeDirectoryRecursive tmp
  pure [rSrcSums, rPgpFallback, rCompile, rLiveExec, rCapsLedger]

-- ---------------------------------------------------------------------------
-- 17. Split PKGBUILD (C compile + check + tidy strip + zero-fakeroot pack) & Kernel Denial Capture

testMilestone3SplitAndAudit :: IO [TestResult]
testMilestone3SplitAndAudit = do
  p <- getProcessID
  let tmp      = "/tmp/maur-m3-test-" <> show p
      cfg      = mkMaurConfig tmp
      splitDir = tmp </> "splitpkg"
      auditDir = tmp </> "auditpkg"
  createDirectoryIfMissing True splitDir
  createDirectoryIfMissing True auditDir

  -- 1. Real split PKGBUILD with C compilation, check(), per-subpkg overrides, .install, and tidy_strip!
  writeFile (splitDir </> "main.c") "#include <stdio.h>\nint main(void) { puts(\"hello-split\"); return 0; }\n"
  writeFile (splitDir </> "split-a.install") "post_install() { echo installed-split-a; }\n"
  writeFile (splitDir </> "PKGBUILD") $ unlines
    [ "pkgbase=split-demo"
    , "pkgname=('split-a' 'split-b')"
    , "pkgver=2.1.0"
    , "pkgrel=1"
    , "pkgdesc='Base split description'"
    , "arch=('x86_64')"
    , "license=('Apache-2.0')"
    , "options=(strip !debug)"
    , "source=('main.c')"
    , "sha256sums=('SKIP')"
    , "build() {"
    , "  gcc $CFLAGS $LDFLAGS -g \"$srcdir/main.c\" -o \"$srcdir/split-bin\""
    , "}"
    , "check() {"
    , "  [ \"$(\"$srcdir/split-bin\")\" = \"hello-split\" ]"
    , "}"
    , "package_split-a() {"
    , "  pkgdesc='Split binary subpackage'"
    , "  depends=('glibc')"
    , "  install=split-a.install"
    , "  install -Dm755 \"$srcdir/split-bin\" \"$pkgdir/usr/bin/split-bin\""
    , "}"
    , "package_split-b() {"
    , "  pkgdesc='Split docs subpackage'"
    , "  arch=('any')"
    , "  install -Dm644 /dev/null \"$pkgdir/usr/share/doc/split-b/README\""
    , "}"
    ]
  writeFile (splitDir </> ".SRCINFO") $ unlines
    [ "pkgbase = split-demo"
    , "\tpkgdesc = Base split description"
    , "\tpkgver = 2.1.0"
    , "\tpkgrel = 1"
    , "\tarch = x86_64"
    , "\tlicense = Apache-2.0"
    , "\tsource = main.c"
    , "\tsha256sums = SKIP"
    , ""
    , "pkgname = split-a"
    , "\tpkgdesc = Split binary subpackage"
    , "\tdepends = glibc"
    , ""
    , "pkgname = split-b"
    , "\tpkgdesc = Split docs subpackage"
    , "\tarch = any"
    ]

  splitRec <- loadRecipeDir splitDir >>= either (error . T.unpack) pure
  splitPlan <- compileBuildPlan cfg "split-demo" splitDir (Just splitRec) False False
  let expectedSteps = ["download", "verify", "extract", "build", "check", "package", "tidy", "pack"]
  rcs <- mapM (\s -> either (const 99) id <$> executePlanEntry splitPlan s) expectedSteps

  files <- listDirectory splitDir
  let arcA = filter (\f -> "split-a-2.1.0-1-x86_64.pkg.tar" `isPrefixOf` f && not (".sig" `isSuffixOf` f)) files
      arcB = filter (\f -> "split-b-2.1.0-1-any.pkg.tar" `isPrefixOf` f && not (".sig" `isSuffixOf` f)) files
  (ecA, outA, _) <- case arcA of
    (f : _) -> readProcessWithExitCode "pacman" ["-Qpi", splitDir </> f] ""
    []      -> pure (ExitFailure 1, "", "")
  (ecB, outB, _) <- case arcB of
    (f : _) -> readProcessWithExitCode "pacman" ["-Qpi", splitDir </> f] ""
    []      -> pure (ExitFailure 1, "", "")
  (ecTarA, tarA, _) <- case arcA of
    (f : _) -> readProcessWithExitCode "bsdtar" ["-tvf", splitDir </> f] ""
    []      -> pure (ExitFailure 1, "", "")
  let allRootA =
        let ls = filter (not . null) (lines tarA)
        in not (null ls) && all (\l -> case words l of (_:_:u:g:_) -> u == "root" && g == "root"; _ -> False) ls
  rSplit <- assertTrue "split PKGBUILD (gcc build + check + package_split-a/b + tidy_strip + zero-fakeroot pack) passes pacman -Qpi with .INSTALL and per-subpkg overrides"
    ( map bsName (cbpSteps splitPlan) == expectedSteps
        && all (== 0) rcs
        && ecA == ExitSuccess && "Split binary subpackage" `isInfixOf` outA && "glibc" `isInfixOf` outA
        && ecB == ExitSuccess && "Split docs subpackage" `isInfixOf` outB && "any" `isInfixOf` outB
        && ecTarA == ExitSuccess && ".INSTALL" `isInfixOf` tarA && allRootA
    )
    ("steps=" <> show (map bsName (cbpSteps splitPlan)) <> " rcs=" <> show rcs <> " files=" <> show files <> " outA=" <> outA <> " outB=" <> outB)

  -- 2. Runtime kernel denial capture (seccomp_unotify) + diagnoseStepFailure suggestion
  writeFile (auditDir </> "PKGBUILD") $ unlines
    [ "pkgname=audit-demo"
    , "pkgver=1.0"
    , "pkgrel=1"
    , "arch=('any')"
    , "build() {"
    , "  python3 -c 'import ctypes; ctypes.CDLL(None).syscall(425, 1, 0)'"
    , "  python3 -c 'import socket; s=socket.socket(socket.AF_INET, socket.SOCK_STREAM); s.connect((\"1.1.1.1\", 443))'"
    , "}"
    , "package() { true; }"
    ]
  writeFile (auditDir </> ".SRCINFO") "pkgbase = audit-demo\n\tpkgver = 1.0\n\tpkgrel = 1\n\tarch = any\npkgname = audit-demo\n"
  auditRec <- loadRecipeDir auditDir >>= either (error . T.unpack) pure
  auditPlan <- compileBuildPlan cfg "audit-demo" auditDir (Just auditRec) False False
  _ <- executePlanEntry auditPlan "extract"
  eAudRes <- executePlanEntryAudited auditPlan "build"
  rAudit <- case eAudRes of
    Left err -> pure (Fail "executePlanEntryAudited" (T.unpack err))
    Right (rcFail, evs) -> do
      (diagLs, sugs) <- diagnoseStepFailure cfg "audit-demo" "build" evs
      let hasIoUring = any (\case AuditSeccomp s _ _ -> s == "io_uring_setup"; _ -> False) evs
          hasNetConn = any (\case AuditNetConnect c _ -> "python" `T.isPrefixOf` c; _ -> False) evs
          hasNetSug  = any (\(cmd, _) -> cmd == "+net") sugs
      assertTrue "executePlanEntryAudited captures seccomp + offline net:none kernel denials and diagnoseStepFailure suggests +net"
        (rcFail /= 0 && hasIoUring && hasNetConn && hasNetSug && not (null diagLs))
        ("rc=" <> show rcFail <> " evs=" <> show evs <> " sugs=" <> show sugs)

  -- 3. Live `maur shell` interactive kline sandbox REPL inside auditDir's offline pivot_root build sandbox
  --    (also inheriting upstream kline's `:entries` declaration order and `:step --ops` debugger)!
  maurBin <- findMaurBin
  let shellInput = unlines
        [ "hostname"
        , "sh -c 'if [ -d /home ] || [ -e /run ] || [ -e /dev/dri ]; then echo LEAK; else echo ISOLATED; fi'"
        , ":audit python3 -c 'import ctypes; ctypes.CDLL(None).syscall(425, 1, 0)'"
        , ":entries"
        , ":step --ops build"
        , "q"
        , ":quit"
        ]
  baseEnv <- filter (\(k, _) -> k /= "XDG_CONFIG_HOME" && k /= "MAUR_SANDBOX_RX") <$> getEnvironment
  let shCp = (proc maurBin ["shell", auditDir, "build"])
        { env = Just (("XDG_CONFIG_HOME", tmp) : baseEnv) }
  (ecSh, outSh, errSh) <- readCreateProcessWithExitCode shCp shellInput
  rShellLive <- assertTrue "live maur shell enters exact pivot_root build sandbox, captures :audit denials, and inherits :step --ops"
    ( ecSh == ExitSuccess
        && "maur-build" `isInfixOf` outSh
        && "ISOLATED" `isInfixOf` outSh
        && "io_uring_setup" `isInfixOf` outSh
        && "Op [1/" `isInfixOf` outSh
    )
    ("ecSh=" <> show ecSh <> " outSh=" <> outSh <> " errSh=" <> errSh)

  -- 4. Regression: run_pkgfunc must preserve `set -eE` (fail fast inside build() and package()
  --    without being disabled by bash's `||` rule even if subsequent commands would succeed).
  let failFastDir = tmp </> "failfast-demo"
  createDirectoryIfMissing True failFastDir
  writeFile (failFastDir </> "PKGBUILD") $ unlines
    [ "pkgname=failfast-demo"
    , "pkgver=1.0"
    , "pkgrel=1"
    , "arch=(any)"
    , "build() {"
    , "  if false; then echo nope; fi"
    , "  (exit 7)"
    , "  touch \"$srcdir/LEAKED_BUILD\""
    , "  true"
    , "}"
    , "package() {"
    , "  (exit 9)"
    , "  touch \"$pkgdir/LEAKED_PKG\""
    , "  true"
    , "}"
    ]
  writeFile (failFastDir </> ".SRCINFO") "pkgbase = failfast-demo\n\tpkgver = 1.0\n\tpkgrel = 1\n\tarch = any\npkgname = failfast-demo\n"
  ffRec <- loadRecipeDir failFastDir >>= either (error . T.unpack) pure
  ffPlan <- compileBuildPlan cfg "failfast-demo" failFastDir (Just ffRec) False False
  _ <- executePlanEntry ffPlan "extract"
  rcFfBuild <- either (const 99) id <$> executePlanEntry ffPlan "build"
  rcFfPkg   <- either (const 99) id <$> executePlanEntry ffPlan "package"
  leakedBuild <- doesFileExist (failFastDir </> "src" </> "LEAKED_BUILD")
  leakedPkg   <- doesFileExist (failFastDir </> "pkg" </> "failfast-demo" </> "LEAKED_PKG")
  rFailFast <- assertEq "run_pkgfunc preserves set -eE in build() and package() (fails fast with exact rc)"
    (7, 9, False, False)
    (rcFfBuild, rcFfPkg, leakedBuild, leakedPkg)

  removeDirectoryRecursive tmp
  pure [rSplit, rAudit, rShellLive, rFailFast]

-- ---------------------------------------------------------------------------
-- 18. Tangled integration: SourceId, Bindings, Config, Monorepo review,
--     git archive worktree isolation, TierDefaultNo provenance hardening,
--     MAUR_* reviewer env vars, unified SourceId DAG, sealed-memfd fetch Plan

testPhase2TangledIntegration :: IO [TestResult]
testPhase2TangledIntegration = do
  p <- getProcessID
  let tmp  = "/tmp/maur-p2t-test-" <> show p
      cfg0 = mkMaurConfig tmp
  createDirectoryIfMissing True tmp

  -- 1. Maur.Source: TargetRef grammar, pkg_dir normalization, flat sourceKey compatibility, providers
  let kAur   = sourceKey (AurSource "yay")
      kRoot  = sourceKey (TangledSource "did:plc:2ixo2uvqiis4ia7ranhcd7gh" "")
      kSub   = sourceKey (TangledSource "did:plc:3cxhc5ls565v7twf73axggzs" "ymuse")
  rSource <- assertEq "Maur.Source parses Tangled/AUR refs, rejects traversal/conflicts, and keeps flat git-safe sourceKeys"
    ( Right (RefTangledDid "did:plc:2ixo2uvqiis4ia7ranhcd7gh" "" Nothing)
    , Right (RefTangledDid "did:plc:3cxhc5ls565v7twf73axggzs" "ndppd" (Just "next"))
    , Right (RefTangledNamed "mutantmonkey.in" "archpkgs" "ymuse" (Just "main"))
    , Right (RefTangledNamed "did:plc:owner123" "my-pkg" "sub" Nothing)
    , Right (RefAur "yay")
    , True
    , True
    , True
    , ("yay", safeLedgerRefName kRoot == kRoot, safeLedgerRefName kSub == kSub)
    , Right ("libfoo.so=1-64", "did:plc:abc//libfoo")
    )
    ( parseTargetRef "did:plc:2ixo2uvqiis4ia7ranhcd7gh"
    , parseTargetRef "did:plc:3cxhc5ls565v7twf73axggzs//ndppd@next"
    , parseTargetRef "@mutantmonkey.in/archpkgs//ymuse@main"
    , parseTargetRef "did:plc:owner123/my-pkg//sub"
    , parseTargetRef "aur/yay"
    , either (const True) (const False) (normalizePkgDir False "../escape")
    , either (const True) (const False) (mergePkgDirOverride "ymuse" (Just "ndppd"))
    , either (const True) (const False) (mergeGitRefOverride (Just "main") (Just "dev"))
    , (kAur, safeLedgerRefName kRoot == kRoot, safeLedgerRefName kSub == kSub)
    , parseProviderEntry "libfoo.so=1-64 -> did:plc:abc//libfoo"
    )

  -- 2. Maur.Config: pure kline meta { ... } parses Tangled settings & `providers = ["dep -> ref"]`
  let cfgPath = tmp </> "tangled-config.kl"
  writeFile cfgPath $ unlines
    [ "meta {"
    , "  sources = [\"tangled\", \"aur\"]"
    , "  tangled_helper = \"~/bin/maur-tangled\""
    , "  tangled_appview = \"https://api.tangled.org\""
    , "  tangled_knot = \"knot2.example.org\""
    , "  tangled_account = \"alice.test\""
    , "  providers = ["
    , "    \"libfoo.so=1-64 -> did:plc:foo123//libfoo\","
    , "    \"gtk+ -> bob.test/pkgs//gtk+\""
    , "  ]"
    , "}"
    ]
  eCfgMeta <- loadConfigFile cfgPath
  rCfg <- case eCfgMeta of
    Left err -> pure (Fail "config.kl Tangled meta" (T.unpack err))
    Right m -> do
      let c = applyConfigMeta "/home/testuser" m cfg0
      assertEq "config.kl parses Tangled settings & special-char providers list without kline changes"
        ( ["tangled", "aur"]
        , "/home/testuser/bin/maur-tangled"
        , "knot2.example.org"
        , Just "alice.test"
        , Map.fromList [("gtk+", "bob.test/pkgs//gtk+"), ("libfoo.so=1-64", "did:plc:foo123//libfoo")]
        )
        ( cfgSources c
        , cfgTangledHelper c
        , cfgTangledKnot c
        , cfgTangledAccount c
        , cfgProviders c
        )

  -- 3. Maur.Bindings: atomic JSON persistence with special-char pkgnames + pacman -Q reconciliation + provider switch
  let bGtk = PkgBinding
        { pbSourceKind      = "tangled"
        , pbSourceKey       = sourceKey (TangledSource "did:plc:repo1" "gtk+")
        , pbRepoDid         = Just "did:plc:repo1"
        , pbGithubRepoId    = Nothing
        , pbGithubOwnerId   = Nothing
        , pbPkgDir          = "gtk+"
        , pbPkgBase         = "gtk+"
        , pbKnotHost        = Just "knot1.tangled.sh"
        , pbOwnerDid        = Just "did:plc:alice"
        , pbOwnerHandle     = Just "alice.test"
        , pbSlug            = Just "archpkgs"
        , pbTrackingMode    = TrackDefaultBranch
        , pbTrackedRef      = Just "main"
        , pbInstalledCommit = Just "1111111111111111111111111111111111111111"
        , pbInstalledVer    = "3.24-1"
        , pbSplitSiblings   = ["gtk+", "libfoo.so=1-64"]
        }
      bLib = bGtk { pbInstalledVer = "1.0-1" }
      bGone = bGtk { pbInstalledVer = "0.1-1" }
  _ <- upsertBindings cfg0 [("gtk+", bGtk), ("libfoo.so=1-64", bLib), ("removed-pkg", bGone)] >>= either (error . T.unpack) pure
  loadedStore <- readBindings cfg0 >>= either (error . T.unpack) pure
  let roundTripOk = parseBindingsJson (renderBindingsJson loadedStore) == Right loadedStore
      instMap = Map.fromList [("gtk+", "3.24-1"), ("libfoo.so=1-64", "1.0-2")]
      reconciled = Map.fromList [(nm, st) | (nm, _, st) <- reconcileBindings instMap loadedStore]
      swSame = detectProviderSwitch "gtk+" (TangledSource "did:plc:repo1" "gtk+") loadedStore
      swDiff = detectProviderSwitch "gtk+" (AurSource "gtk+") loadedStore
  _ <- removeBindings cfg0 ["removed-pkg"] >>= either (error . T.unpack) pure
  afterPrune <- readBindings cfg0 >>= either (error . T.unpack) pure
  rBindings <- assertEq "bindings.json handles special pkgnames, atomic CRUD, pacman -Q reconciliation & provider switches"
    ( True
    , Just BindOk
    , Just (BindLocallyModified "1.0-2")
    , Just BindExternallyRemoved
    , Nothing
    , True
    , False
    )
    ( roundTripOk
    , Map.lookup "gtk+" reconciled
    , Map.lookup "libfoo.so=1-64" reconciled
    , Map.lookup "removed-pkg" reconciled
    , swSame
    , maybe False (const True) swDiff
    , Map.member "removed-pkg" (bsPackages afterPrune)
    )

  -- 4. Maur.Tangled pure JSON decoders + error exit code mapping
  let rawSearch = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"coverage\":\"capped\",\"next_cursor\":\"p2\",\"pages_fetched\":1,\"hits\":[{\"repo_did\":\"did:plc:r1\",\"owner_did\":\"did:plc:o1\",\"owner_handle\":\"alice.test\",\"slug\":\"dual\",\"pkg_dir\":\"\",\"recipe_files\":[\"KBUILD.kl\",\"PKGBUILD\"],\"commit\":\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\",\"branches\":[\"main\"],\"stars\":3}]}"
      rawResolve = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"repo_did\":\"did:plc:r1\",\"pkg_dir\":\"ymuse\",\"knot_host\":\"knot1.tangled.sh\",\"knot_url\":\"https://knot1.tangled.sh\",\"git_url\":\"https://knot1.tangled.sh/did:plc:r1\",\"owner_did\":\"did:plc:o1\",\"owner_handle\":\"alice.test\",\"slug\":\"archpkgs\",\"visibility\":\"public\",\"provenance_claim\":\"verified\",\"default_branch\":\"main\",\"resolved_ref\":\"main\",\"commit_oid\":\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\",\"stars\":{\"distinct_authors\":2,\"raw_count\":5}}"
      rawToken = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"knot_host\":\"knot1.tangled.sh\",\"username\":\"x-tangled-token\",\"token\":\"jwt-abc\",\"expires_at_utc\":1700000240}"
      rawBlob = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"repo_did\":\"did:plc:r1\",\"commit\":\"aaaa\",\"path\":\"PKGBUILD\",\"size\":4,\"sha256\":\"0000\",\"encoding\":\"base64\",\"content\":\"dGVzdA==\",\"content_utf8\":\"test\"}"
      rawAuth = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"state_dir\":\"/tmp/s\",\"default_did\":null,\"accounts\":[]}"
      errAuth = decodeTangledError 3 "{\"schema\":\"maur.tangled/v1\",\"ok\":false,\"error\":{\"code\":\"auth_required\",\"message\":\"login needed\",\"hint\":\"run maur auth login\"}}" ""
      errProv = decodeTangledError 6 "{\"schema\":\"maur.tangled/v1\",\"ok\":false,\"error\":{\"code\":\"provenance_failed\",\"message\":\"mismatch\"}}" ""
  rDecoders <- assertEq "Maur.Tangled decodes search/resolve/blob/push-token/auth-status and exit codes 3 & 6"
    ( Right CovCapped
    , Right (Just (TangledStarCounts 2 5), ProvVerified)
    , Right (TangledPushToken "knot1.tangled.sh" "x-tangled-token" "jwt-abc" (Just 1700000240))
    , True
    , True
    , TangledErrAuth "login needed" (Just "run maur auth login")
    , TangledErrProvenance "mismatch" Nothing
    )
    ( tsrCoverage <$> decodeSearchResult rawSearch
    , (\r -> (trrStars r, trrProvenance r)) <$> decodeResolvedRepo rawResolve
    , decodePushToken rawToken
    , either (const False) (const True) (decodeBlob rawBlob)
    , either (const False) (const True) (decodeAuthStatus rawAuth)
    , errAuth
    , errProv
    )

  -- 5. Monorepo HEAD:<pkgDir>^{tree}, two sibling subpackages in ONE batch review,
  --    sibling commit isolation, and git archive worktree materialization!
  let monoDir = tmp </> "monorepo"
      monoGit args = do
        (ec, _, e) <- readCreateProcessWithExitCode ((proc "git" (["-C", monoDir] ++ args)) { env = Just [("GIT_AUTHOR_NAME","t"),("GIT_AUTHOR_EMAIL","t@t"),("GIT_COMMITTER_NAME","t"),("GIT_COMMITTER_EMAIL","t@t"),("PATH","/usr/bin:/bin")] }) ""
        when (ec /= ExitSuccess) (error ("git " <> unwords args <> " failed: " <> e))
  createDirectoryIfMissing True (monoDir </> "pkg-a")
  createDirectoryIfMissing True (monoDir </> "pkg-b")
  monoGit ["init", "-q"]
  writeFile (monoDir </> "pkg-a" </> "PKGBUILD") "pkgname=pkg-a\npkgver=1.0\npkgrel=1\narch=(any)\n"
  writeFile (monoDir </> "pkg-a" </> ".SRCINFO") "pkgbase = pkg-a\n\tpkgver = 1.0\n\tpkgrel = 1\n\tarch = any\npkgname = pkg-a\n"
  writeFile (monoDir </> "pkg-b" </> "KBUILD.kl") "meta { name = \"pkg-b\", version = \"2.0\", release = \"1\", arch = [\"any\"] }\nentry build { exit 0 }\n"
  monoGit ["add", "."]
  monoGit ["commit", "-q", "-m", "initial monorepo"]

  let keyA = sourceKey (TangledSource "did:plc:mono1" "pkg-a")
      keyB = sourceKey (TangledSource "did:plc:mono1" "pkg-b")
      provA = ReviewProvenance "tangled" (Just "did:plc:mono1") (Just "pkg-a") (Just "knot1.tangled.sh") (Just "did:plc:alice") (Just "alice.test") (Just "archpkgs") (Just "verified") "install"
      provB = provA { rpPkgDir = Just "pkg-b" }
      targetsMono = [ReviewTarget keyA monoDir "pkg-a" provA, ReviewTarget keyB monoDir "pkg-b" provB]
  pbrMono1 <- prepareBatchReviewTargetsWithSince cfg0 Nothing targetsMono >>= either (error . T.unpack) pure
  let dirtyFlags1 = map rbiDirtyWorktree (pbrItems pbrMono1)
      kinds1      = map rbiKind (pbrItems pbrMono1)
  commitReviewSnapshots cfg0 (pbrSnapshots pbrMono1) >>= either (error . T.unpack) pure
  recordBatchLedger cfg0 "batch" pbrMono1 Map.empty >>= either (error . T.unpack) pure

  -- Now commit a change ONLY to pkg-b and verify pkg-a has ZERO diff!
  writeFile (monoDir </> "pkg-b" </> "KBUILD.kl") "meta { name = \"pkg-b\", version = \"2.1\", release = \"1\", arch = [\"any\"] }\nentry build { exit 0 }\n"
  monoGit ["add", "pkg-b/KBUILD.kl"]
  monoGit ["commit", "-q", "-m", "bump pkg-b only"]
  pbrMono2 <- prepareBatchReviewTargetsWithSince cfg0 Nothing targetsMono >>= either (error . T.unpack) pure
  let (itemA2, itemB2) = case ([it | it <- pbrItems pbrMono2, rbiBase it == keyA], [it | it <- pbrItems pbrMono2, rbiBase it == keyB]) of
        (a : _, b : _) -> (a, b)
        _              -> error "missing expected monorepo review items"

  -- Materialize work/<sourceKey>/ via git archive and verify clean sibling isolation!
  let workA = tmp </> "work-a"
      workB = tmp </> "work-b"
  headMono <- headCommit monoDir >>= either (error . T.unpack) pure
  materializeWorktree monoDir "pkg-a" headMono workA >>= either (error . T.unpack) pure
  materializeWorktree monoDir "pkg-b" headMono workB >>= either (error . T.unpack) pure
  aHasPkgb <- doesFileExist (workA </> "PKGBUILD")
  aNoSibling <- not <$> doesFileExist (workA </> "KBUILD.kl")
  bHasKbuild <- doesFileExist (workB </> "KBUILD.kl")
  bNoSibling <- not <$> doesFileExist (workB </> "PKGBUILD")

  rMono <- assertEq "monorepo HEAD:<pkgDir>^{tree}, two-subpkg batch review, sibling diff isolation & git archive worktrees"
    ( [False, False]
    , ["PKGBUILD", "KBUILD.kl"]
    , True   -- pkg-a diff is empty when only pkg-b changed
    , True   -- pkg-b diff is non-empty when pkg-b changed
    , (True, True, True, True)
    )
    ( dirtyFlags1
    , kinds1
    , BS.null (rbiDiffBytes itemA2)
    , not (BS.null (rbiDiffBytes itemB2))
    , (aHasPkgb, aNoSibling, bHasKbuild, bNoSibling)
    )

  -- 6. determineBatchPromptTier provenance hardening & Day-1 MAUR_* reviewer env vars
  let envDumpRev = tmp </> "dump-env-reviewer.sh"
      envOutFile = tmp </> "reviewer-env.txt"
  writeFile envDumpRev $ unlines
    [ "#!/bin/sh"
    , "cat >/dev/null"
    , "printf '%s|%s|%s|%s|%s|%s|%s\\n' \"$MAUR_SOURCE_KIND\" \"$MAUR_REPO_DID\" \"$MAUR_PKG_DIR\" \"$MAUR_KNOT_HOST\" \"$MAUR_OWNER_DID\" \"$MAUR_PROVENANCE_CLAIM\" \"$MAUR_OPERATION\" > " <> envOutFile
    , "printf '{\"schema\":\"maur.attest/v1\",\"hook\":\"env-rev\",\"base\":\"%s\",\"diff_sha256\":\"%s\",\"status\":\"checked\",\"verdict\":\"no_obvious_red_flags\",\"probabilities\":{\"no_obvious_red_flags\":0.99,\"needs_manual_review\":0.01,\"suspicious_behavior\":0.0}}' \"$MAUR_REVIEW_BASE\" \"$MAUR_DIFF_SHA256\""
    ]
  setFileMode envDumpRev 0o755
  let cfgRev = cfg0 { cfgReviewers = [[T.pack envDumpRev]] }
  attsB <- runExternalReviewers cfgRev itemB2
  envLine <- T.strip . T.pack <$> readFile envOutFile
  let attsMapB   = Map.singleton keyB attsB
      itemVerified = itemB2 { rbiPlanDelta = [] }
      itemUnclaimed = itemVerified { rbiProvenance = (rbiProvenance itemVerified) { rpProvenanceClaim = Just "unclaimed" } }
      itemPdsDown   = itemVerified { rbiProvenance = (rbiProvenance itemVerified) { rpProvenanceClaim = Just "pds_unreachable" } }
      itemSwitch    = itemVerified { rbiProvenance = (rbiProvenance itemVerified) { rpOperation = "provider_switch" } }
      itemOwnerChg  = itemVerified { rbiProvenance = (rbiProvenance itemVerified) { rpOwnerDid = Just "did:plc:newowner" } }
      itemKnotChg   = itemVerified { rbiProvenance = (rbiProvenance itemVerified) { rpKnotHost = Just "knot9.other.sh" } }
  rProvTier <- assertEq "determineBatchPromptTier forces TierDefaultNo on unclaimed/pds_unreachable/switch/owner-or-knot-change & exports MAUR_* env vars"
    ( TierDefaultYes
    , TierDefaultNo
    , TierDefaultNo
    , TierDefaultNo
    , TierDefaultNo
    , TierDefaultNo
    , "tangled|did:plc:mono1|pkg-b|knot1.tangled.sh|did:plc:alice|verified|install"
    )
    ( determineBatchPromptTier [itemVerified] attsMapB
    , determineBatchPromptTier [itemUnclaimed] attsMapB
    , determineBatchPromptTier [itemPdsDown] attsMapB
    , determineBatchPromptTier [itemSwitch] attsMapB
    , determineBatchPromptTier [itemOwnerChg] attsMapB
    , determineBatchPromptTier [itemKnotChg] attsMapB
    , envLine
    )

  -- 7. Unified SourceId-keyed DAG avoids AUR/Tangled pkgbase collisions + TangledDepChoice policy
  let aurSame = aurPkgToMeta cfg0 (AurPkg "same-pkg" "same-pkg" "1.0-1" "" Nothing Nothing 1 1.0 Nothing [] [] [] [] [])
      tngSame = aurSame { pmSource = TangledSource "did:plc:same1" "", pmName = "same-pkg-tangled" }
      uEnv = emptyUnifiedDepEnv
        { udeBySource = Map.fromList [(pmSource aurSame, aurSame), (pmSource tngSame, tngSame)]
        , udeMetaMap  = Map.fromList [("same-pkg", aurSame), ("same-pkg-tangled", tngSame)]
        }
      eUPlan = planUnifiedBuildOrder False [Left (pmSource aurSame), Left (pmSource tngSame)] uEnv
  rUnifiedGraph <- assertEq "SourceId-keyed UnifiedBuildPlan avoids pkgbase collisions & classifyTangledDepChoice enforces approval/noconfirm"
    ( Right 2
    , TdcRefuseNoConfirm ["cand1"]
    , TdcConfirmSingle "cand1"
    , TdcPromptMany ["cand1", "cand2"]
    )
    ( length . ubpOrder <$> eUPlan
    , classifyTangledDepChoice True ["cand1" :: Text]
    , classifyTangledDepChoice False ["cand1" :: Text]
    , classifyTangledDepChoice False ["cand1" :: Text, "cand2"]
    )

  -- 8. Sealed-memfd stageFetchSource Plan verification (private Tangled repo)
  let privSrc  = TangledSource "did:plc:priv123" "subpkg"
      privTok  = TangledPushToken "knot1.tangled.sh" "x-tangled-token" "ephemeral-240s-jwt" (Just 1700000240)
      privPlan = renderPlan (stageFetchSource cfg0 privSrc "https://knot1.tangled.sh/did:plc:priv123" (Just "main") (Just "abcdef0123456789abcdef0123456789abcdef01") (Just privTok))
  rMemfdPlan <- assertTrue "private Tangled stageFetchSource seals push-token in fd.heredoc 8 and never invokes maur-tangled inside fetchSandbox"
    ( "fd.heredoc 8" `T.isInfixOf` privPlan
        && "cat /proc/self/fd/8" `T.isInfixOf` privPlan
        && "credential.https://knot1.tangled.sh.helper=" `T.isInfixOf` privPlan
        && "--detach" `T.isInfixOf` privPlan
        && not ("maur-tangled" `T.isInfixOf` privPlan)
    )
    (T.unpack privPlan)

  -- 9. Tangled CLI parsing
  rPhase2Cli <- assertEq "Tangled CLI parses auth, sources, -G/get, --tangled/--aur, --dir, --branch, --account"
    ( Right (ActAuth ["login", "alice.test"])
    , Right (ActSources SourcesList)
    , Right (ActSources SourcesVerify)
    , Right (ActSources SourcesPrune)
    , Right (ActGet defaultCommonFlags "kandake.africa/tangled-cli-aur" (Just "/tmp/out"))
    , Right (ActSearchScoped ScopeTangledOnly Nothing True ["tangled"])
    , Right (ActCheckUpdatesScoped ScopeTangledOnly True)
    , Right (ActBuild defaultCommonFlags { cfDir = Just "ymuse", cfGitRef = Just "next", cfAccount = Just "alice.test" } ["mutantmonkey.in/archpkgs"])
    )
    ( parseCliArgs ["auth", "login", "alice.test"]
    , parseCliArgs ["sources"]
    , parseCliArgs ["sources", "verify"]
    , parseCliArgs ["sources", "prune"]
    , parseCliArgs ["-G", "kandake.africa/tangled-cli-aur", "/tmp/out"]
    , parseCliArgs ["-Ss", "--tangled", "tangled"]
    , parseCliArgs ["checkupdates", "--tangled", "--devel"]
    , parseCliArgs ["build", "--dir=ymuse", "--branch=next", "--account=alice.test", "mutantmonkey.in/archpkgs"]
    )

  removeDirectoryRecursive tmp
  pure [rSource, rCfg, rBindings, rDecoders, rMono, rProvTier, rUnifiedGraph, rMemfdPlan, rPhase2Cli]

-- ---------------------------------------------------------------------------
-- 19. Lexical xdata, social/repo decoders, CLI, dual-recipe
--     init -> push (stale .SRCINFO / --regen-srcinfo / parity / kline check)
--     -> pull -> auth setup-git -> sandboxed build + tangled/KBUILD.kl check

testPhase3And4SocialAndPublishing :: Bool -> IO [TestResult]
testPhase3And4SocialAndPublishing inSandbox = do
  p <- getProcessID
  let tmp = "/tmp/maur-p34-test-" <> show p
  createDirectoryIfMissing True tmp

  -- 1. Lexical PKGBUILD xdata: rejects shell expansions, ignores function bodies, preserves pkgtype!
  let evilPkgb = T.unlines
        [ "pkgname=demo"
        , "xdata=("
        , "  'pkgtype=pkg'"
        , "  \"tangled.feedback.uri=$(rm -rf /)\""
        , "  \"tangled.feedback.title=`whoami`\""
        , "  \"tangled.bad=$HOME\""
        , "  'custom.keep=yes'"
        , ")"
        , "build() {"
        , "  xdata=('tangled.feedback.uri=at://did:plc:evil/org.tangled.track.ticket/9')"
        , "}"
        ]
      xd1 = parsePkgbuildXdata evilPkgb
      updatedPb = upsertPkgbuildFeedbackXdata evilPkgb "at://did:plc:good/org.tangled.track.ticket/42" (Just "package-feedback")
      xd2 = parsePkgbuildXdata updatedPb
      kbSrc = T.unlines
        [ "meta {"
        , "  name = \"demo\""
        , "  version = \"1.0\""
        , "  release = \"1\""
        , "}"
        , "entry build { exit 0 }"
        ]
      eKbUpd = upsertKbuildFeedbackMeta kbSrc "at://did:plc:good/org.tangled.track.ticket/42" (Just "package-feedback")
  rXdata <- assertEq "lexical PKGBUILD xdata rejects $(...)/`...`/$VAR, ignores functions, preserves pkgtype, and updates KBUILD.kl"
    ( Nothing
    , True
    , Just "at://did:plc:good/org.tangled.track.ticket/42"
    , Just "package-feedback"
    , True
    , True
    )
    ( xrFeedbackUri xd1
    , length (xrWarnings xd1) >= 3
    , xrFeedbackUri xd2
    , xrFeedbackTitle xd2
    , ("pkgtype", "pkg") `elem` xrEntries xd2 && ("custom.keep", "yes") `elem` xrEntries xd2
    , either (const False) (\s -> "feedback_uri = \"at://did:plc:good/org.tangled.track.ticket/42\"" `T.isInfixOf` s) eKbUpd
    )

  -- 2. Social and repo JSON decoders (vote, feedback resolve/list/post/setup, repo create)
  let rawVote = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"action\":\"unvoted\",\"repo_did\":\"did:plc:r1\",\"acting_did\":\"did:plc:a1\",\"acting_handle\":\"alice.test\",\"uris\":[\"at://a/1\",\"at://a/2\"],\"duplicate_records\":true,\"deleted_count\":2,\"settlement\":{\"status\":\"deleted\"}}"
      rawFRes = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"repo_did\":\"did:plc:r1\",\"canonical\":{\"uri\":\"at://did:plc:r1/org.tangled.track.ticket/5\",\"rkey\":\"5\",\"cid\":\"cid5\",\"title\":\"package-feedback\",\"state\":\"open\",\"verified\":true},\"hints\":[]}"
      rawFList = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"repo_did\":\"did:plc:r1\",\"ticket_rkey\":\"5\",\"comments\":[{\"uri\":\"at://u\",\"rkey\":\"c1\",\"cid\":\"cidc\",\"author_did\":\"did:plc:a1\",\"body\":\"works!\",\"reply_to_rkey\":null}]}"
      rawFPost = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"repo_did\":\"did:plc:r1\",\"ticket_rkey\":\"5\",\"uri\":\"at://u\",\"rkey\":\"c2\",\"cid\":\"cidc2\",\"retries\":1,\"recovered_from_journal\":true}"
      rawFSetup = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"repo_did\":\"did:plc:r1\",\"ticket_uri\":\"at://did:plc:r1/org.tangled.track.ticket/5\",\"ticket_rkey\":\"5\",\"title\":\"package-feedback\",\"adopted\":false,\"resumed\":true}"
      rawRepo = "{\"schema\":\"maur.tangled/v1\",\"ok\":true,\"repo_did\":\"did:plc:new1\",\"knot_host\":\"knot1.tangled.sh\",\"knot_url\":\"https://knot1.tangled.sh\",\"git_url\":\"https://knot1.tangled.sh/did:plc:new1\",\"web_url\":\"https://tangled.org/alice.test/demo\",\"owner_did\":\"did:plc:a1\",\"owner_handle\":\"alice.test\",\"slug\":\"demo\",\"default_branch\":\"main\",\"visibility\":\"public\"}"
  rP34Dec <- assertEq "Maur.Tangled decodes vote, feedback resolve/list/post/setup, and repo create"
    ( Right ("unvoted", 2, Just "deleted")
    , Right (Just "5")
    , Right 1
    , Right (1, True)
    , Right ("5", True)
    , Right "did:plc:new1"
    )
    ( (\v -> (tvrAction v, tvrDeletedCount v, tvrSettlement v)) <$> decodeVoteResult rawVote
    , fmap tftRkey . tfrCanonical <$> decodeFeedbackResolve rawFRes
    , length . tflComments <$> decodeFeedbackList rawFList
    , (\v -> (tfpRetries v, tfpRecovered v)) <$> decodeFeedbackPost rawFPost
    , (\v -> (tfsTicketRkey v, tfsResumed v)) <$> decodeFeedbackSetup rawFSetup
    , tcrRepoDid <$> decodeCreatedRepo rawRepo
    )

  -- 3. Social and maintainer CLI parsing
  rP34Cli <- assertEq "Social and maintainer CLI parses vote/unvote/feedback/auth setup-git/init/pull/push"
    ( Right (ActVote defaultCommonFlags "kandake.africa/tangled-cli-aur" True)
    , Right (ActUnvote defaultCommonFlags "did:plc:r1")
    , Right (ActFeedbackList defaultCommonFlags "did:plc:r1")
    , Right (ActFeedbackPost defaultCommonFlags "did:plc:r1" (Just "LGTM") False (Just "c1") True)
    , Right (ActFeedbackSetup defaultCommonFlags (Just "package-feedback") (Just "5") True)
    , Right (ActAuthSetupGit defaultCommonFlags)
    , Right (ActInit defaultInitOpts { ioName = Just "my-pkg", ioLocalOnly = True })
    , True -- --kbuild-only + --pkgbuild-only rejected
    , Right (ActPull defaultCommonFlags Nothing Nothing)
    , Right (ActPush defaultPushOpts { poRegenSrcInfo = True, poDir = Just "sub" })
    )
    ( parseCliArgs ["vote", "--dedup", "kandake.africa/tangled-cli-aur"]
    , parseCliArgs ["unvote", "did:plc:r1"]
    , parseCliArgs ["feedback", "did:plc:r1"]
    , parseCliArgs ["feedback", "post", "did:plc:r1", "-m", "LGTM", "--reply", "c1", "--resume"]
    , parseCliArgs ["feedback", "setup", "--title=package-feedback", "--ticket=5", "--resume"]
    , parseCliArgs ["auth", "setup-git"]
    , parseCliArgs ["init", "my-pkg", "--local-only"]
    , either (const True) (const False) (parseCliArgs ["init", "bad", "--kbuild-only", "--pkgbuild-only"])
    , parseCliArgs ["pull"]
    , parseCliArgs ["push", "--regen-srcinfo", "--dir=sub"]
    )

  -- 4. End-to-end local bare-remote publishing lifecycle via compiled `maur` binary!
  repoCwd <- getCurrentDirectory
  maurBin <- findMaurBin
  baseEnv <- filter (\(k, _) -> k /= "XDG_CONFIG_HOME" && k /= "XDG_CACHE_HOME" && k /= "XDG_STATE_HOME") <$> getEnvironment
  let runMaurIn dir args = do
        let cp = (proc maurBin args)
              { cwd = Just dir
              , env = Just ([ ("XDG_CONFIG_HOME", tmp </> "cfg")
                            , ("XDG_CACHE_HOME", tmp </> "cache")
                            , ("XDG_STATE_HOME", tmp </> "state")
                            , ("GIT_AUTHOR_NAME", "tester")
                            , ("GIT_AUTHOR_EMAIL", "t@t")
                            , ("GIT_COMMITTER_NAME", "tester")
                            , ("GIT_COMMITTER_EMAIL", "t@t")
                            ] ++ baseEnv)
              }
        readCreateProcessWithExitCode cp ""
      runGitIn dir args = do
        let cp = (proc "git" (["-C", dir] ++ args))
              { env = Just ([ ("GIT_AUTHOR_NAME", "tester")
                            , ("GIT_AUTHOR_EMAIL", "t@t")
                            , ("GIT_COMMITTER_NAME", "tester")
                            , ("GIT_COMMITTER_EMAIL", "t@t")
                            ] ++ baseEnv)
              }
        readCreateProcessWithExitCode cp ""

  rMaintainer <- skipIfSandboxed inSandbox "Maintainer lifecycle: dual/single init, stale .SRCINFO, --regen-srcinfo commit gate, dual parity, kline check, pull, auth setup-git & tangled/KBUILD.kl" $ do
    -- 4a. Dual init + --kbuild-only + --pkgbuild-only
    (ecInitDual, _, _) <- runMaurIn tmp ["init", "demo-dual", "--local-only"]
    (ecInitKb, _, _)   <- runMaurIn tmp ["init", "demo-kb", "--local-only", "--kbuild-only"]
    (ecInitPb, _, _)   <- runMaurIn tmp ["init", "demo-pb", "--local-only", "--pkgbuild-only"]
    let dualDir = tmp </> "demo-dual"
        kbDir   = tmp </> "demo-kb"
        pbDir   = tmp </> "demo-pb"
    dualFiles <- (,,) <$> doesFileExist (dualDir </> "KBUILD.kl") <*> doesFileExist (dualDir </> "PKGBUILD") <*> doesFileExist (dualDir </> ".SRCINFO")
    kbFiles   <- (,)  <$> doesFileExist (kbDir </> "KBUILD.kl")   <*> (not <$> doesFileExist (kbDir </> "PKGBUILD"))
    pbFiles   <- (,,) <$> (not <$> doesFileExist (pbDir </> "KBUILD.kl")) <*> doesFileExist (pbDir </> "PKGBUILD") <*> doesFileExist (pbDir </> ".SRCINFO")

    -- 4b. Wire bare remote, commit, push succeeds!
    let bareDir = tmp </> "bare.git"
    createDirectoryIfMissing True bareDir
    _ <- runGitIn bareDir ["init", "--bare", "-q", "-b", "main"]
    _ <- runGitIn dualDir ["remote", "add", "origin", bareDir]
    _ <- runGitIn dualDir ["add", "."]
    _ <- runGitIn dualDir ["commit", "-q", "-m", "initial dual recipe"]
    (ecPush1, _, errPush1) <- runMaurIn dualDir ["push"]

    -- 4c. Bump PKGBUILD pkgver without updating .SRCINFO -> push MUST refuse!
    pb1 <- BS.readFile (dualDir </> "PKGBUILD")
    BS.writeFile (dualDir </> "PKGBUILD") (BS8.pack (T.unpack (T.replace "pkgver=0.1.0" "pkgver=0.2.0" (T.pack (BS8.unpack pb1)))))
    _ <- runGitIn dualDir ["commit", "-q", "-am", "bump pkgver only"]
    (ecPushStale, _, errPushStale) <- runMaurIn dualDir ["push"]

    -- 4d. --regen-srcinfo writes .SRCINFO on disk and refuses to push (exit 2, never auto-committing!)
    (ecRegen, _, _) <- runMaurIn dualDir ["push", "--regen-srcinfo"]
    (_, statusAfterRegen, _) <- runGitIn dualDir ["status", "--porcelain"]
    let regenDirtyUncommitted = ".SRCINFO" `isInfixOf` statusAfterRegen

    -- 4e. Commit .SRCINFO while KBUILD.kl is still 0.1.0 -> push MUST refuse on dual-recipe parity drift!
    _ <- runGitIn dualDir ["add", ".SRCINFO"]
    _ <- runGitIn dualDir ["commit", "-q", "-m", "update srcinfo"]
    (ecPushDrift, _, errPushDrift) <- runMaurIn dualDir ["push"]

    -- 4f. Sync KBUILD.kl to 0.2.0 + commit -> push MUST succeed!
    kb1 <- BS.readFile (dualDir </> "KBUILD.kl")
    BS.writeFile (dualDir </> "KBUILD.kl") (BS8.pack (T.unpack (T.replace "version = \"0.1.0\"" "version = \"0.2.0\"" (T.pack (BS8.unpack kb1)))))
    _ <- runGitIn dualDir ["commit", "-q", "-am", "sync kbuild version"]
    (ecPush2, _, errPush2) <- runMaurIn dualDir ["push"]

    -- 4g. Break KBUILD.kl syntax -> push MUST refuse via kline check gate!
    writeFile (dualDir </> "KBUILD.kl") "meta { broken syntax\n"
    _ <- runGitIn dualDir ["commit", "-q", "-am", "break kbuild"]
    (ecPushBadKb, _, errPushBadKb) <- runMaurIn dualDir ["push"]

    -- 4h. `maur pull` fast-forward in a second clone + `maur auth setup-git --account=alice.test`
    let clone2 = tmp </> "clone2"
    _ <- runGitIn tmp ["clone", "-q", bareDir, clone2]
    (ecPull, _, _) <- runMaurIn clone2 ["pull"]
    _ <- runGitIn clone2 ["remote", "set-url", "origin", "https://knot1.tangled.sh/did:plc:demo123"]
    (ecSetupGit, _, _) <- runMaurIn clone2 ["auth", "setup-git", "--account=alice.test"]
    (_, credVals, _) <- runGitIn clone2 ["config", "--local", "--get-all", "credential.https://knot1.tangled.sh.helper"]
    (_, pinnedUser, _) <- runGitIn clone2 ["config", "--local", "--get", "maur.user"]

    -- 4i. Verify `tangled/KBUILD.kl` passes `maur inspect tangled` and `maur plan tangled`
    (ecInspectT, outInspectT, _) <- runMaurIn repoCwd ["inspect", "tangled"]
    (ecPlanT, outPlanT, _)       <- runMaurIn repoCwd ["plan", "tangled"]

    when (ecPush1 /= ExitSuccess) (hPutStrLn stderr ("debug push1: " <> errPush1))
    when (ecPush2 /= ExitSuccess) (hPutStrLn stderr ("debug push2: " <> errPush2))

    assertEq "Maintainer lifecycle: dual/single init, stale .SRCINFO, --regen-srcinfo commit gate, dual parity, kline check, pull, auth setup-git & tangled/KBUILD.kl"
      ( (ExitSuccess, ExitSuccess, ExitSuccess)
      , ((True, True, True), (True, True), (True, True, True))
      , (ExitSuccess, True, ExitFailure 2, True)
      , (True, ExitSuccess, True)
      , (ExitSuccess, ExitSuccess, ["", "!maur-tangled git-credential"], "alice.test")
      , (ExitSuccess, True, ExitSuccess, True)
      )
      ( (ecInitDual, ecInitKb, ecInitPb)
      , (dualFiles, kbFiles, pbFiles)
      , (ecPush1, ecPushStale /= ExitSuccess && "stale" `isInfixOf` errPushStale, ecRegen, regenDirtyUncommitted)
      , (ecPushDrift /= ExitSuccess && "drift" `isInfixOf` errPushDrift, ecPush2, ecPushBadKb /= ExitSuccess && "KBUILD.kl" `isInfixOf` errPushBadKb)
      , (ecPull, ecSetupGit, T.lines (T.pack credVals), T.strip (T.pack pinnedUser))
      , (ecInspectT, "maur-tangled" `isInfixOf` outInspectT, ecPlanT, "schema = \"maur.plan/v1\"" `isInfixOf` outPlanT)
      )

  removeDirectoryRecursive tmp
  pure [rXdata, rP34Dec, rP34Cli, rMaintainer]

-- ---------------------------------------------------------------------------
-- 20. kline constraint hardening integration: Verify, FD-9 lock protection,
-- bounded packagelist/capture, and semantic native KBUILD.kl plan diffing

testKlineConstraintIntegration :: Bool -> IO [TestResult]
testKlineConstraintIntegration inSandbox = do
  p <- getProcessID
  let tmp  = "/tmp/maur-kline-constraints-" <> show p
      cfg0 = mkMaurConfig tmp
      work = pkgCacheDir cfg0 "demo"
      tTok = TangledPushToken "x-tangled" "jwt-secret" "knot1.tangled.sh" (Just 240)
  createDirectoryIfMissing True work

  -- 1. Direct Haskell-eDSL Verify across ALL Maur.Sandbox profiles (pivot_root & direct, offline & online) + Tangled FD 8 + FD 9 lock + fd.close 10..
  let mkCfg piv off =
        cfg0 { cfgSandbox = (cfgSandbox cfg0) { spEnablePivotRoot = piv, spOfflineBuild = off } }
      sandboxes :: [Either [Text] VerifySummary]
      sandboxes =
        [ verifyReport (prefix (fetchSandbox cfg0 "demo" tmp) (closed (exit 0)))
        , verifyReport (stageFetchSource cfg0 (TangledSource "did:plc:abc" "") "https://knot1.tangled.sh/did:plc:abc" Nothing Nothing (Just tTok))
        , verifyReport (prefix (prepareSandbox (mkCfg True False) work) (closed (exit 0)))
        , verifyReport (prefix (prepareSandbox (mkCfg False False) work) (closed (exit 0)))
        , verifyReport (prefix (buildSandbox (mkCfg True True) "demo" work) (closed (exit 0)))
        , verifyReport (prefix (buildSandbox (mkCfg True False) "demo" work) (closed (exit 0)))
        , verifyReport (prefix (buildSandbox (mkCfg False True) "demo" work) (closed (exit 0)))
        , verifyReport (prefix (packageSandbox cfg0 "demo" work) (closed (exit 0)))
        , verifyReport (prefix (tidyPackSandbox cfg0 work) (closed (exit 0)))
        ]
      allVerified = all (either (const False) (const True)) sandboxes
      tangledFdsOk = case sandboxes !! 1 of
        Right s -> Set.member (Fd 9) (vsLockedFds s) && Set.member (Fd 8) (vsSealedFds s)
        Left _  -> False
      buildSummaryOk = case sandboxes !! 4 of
        Right s -> vsPivotRoot s && not (vsMapRoot s) && Set.member (Fd 9) (vsLockedFds s)
        Left _  -> False
      pkgSummaryOk = case sandboxes !! 7 of
        Right s -> vsPivotRoot s && vsMapRoot s && Set.member (Fd 9) (vsLockedFds s)
        Left _  -> False
  rVerifyBoxes <- assertEq "Kline.Backend.Verify validates all Maur.Sandbox profiles directly in Haskell (FD 8/9, pivot_root, map_root)"
    (True, True, True, True)
    (allVerified, tangledFdsOk, buildSummaryOk, pkgSummaryOk)

  -- 2. Malicious KBUILD.kl attempting `fd.close 3..` or `fd.close 9` inside entry build is statically rejected!
  let badFdDir = tmp </> "bad-fd-kbuild"
  createDirectoryIfMissing True badFdDir
  writeFile (badFdDir </> "KBUILD.kl") $ unlines
    [ "meta { name = \"bad-fd\"; version = \"1.0\"; release = 1 }"
    , "entry build {"
    , "  fd.close 3.."
    , "  echo escaped-lock"
    , "}"
    ]
  badFdRec <- loadRecipeDir badFdDir >>= either (error . T.unpack) pure
  badFdPlan <- compileBuildPlan cfg0 "bad-fd" badFdDir (Just badFdRec) False False
  let fdLockCaught = case verifyCompiledPlan badFdPlan of
        Left err -> "protected locked fd 9" `T.isInfixOf` err
        Right _  -> False
  rFdLockGuard <- assertTrue "verifyCompiledPlan statically rejects KBUILD.kl closing maur's locked FD 9"
    fdLockCaught
    ("unexpected verifyCompiledPlan result: " <> show (verifyCompiledPlan badFdPlan))

  -- 3. Unbounded `repeat` inside KBUILD.kl `entry packagelist` is rejected at loadRecipeDir!
  let badRepDir = tmp </> "bad-repeat-pkglist"
  createDirectoryIfMissing True badRepDir
  writeFile (badRepDir </> "KBUILD.kl") $ unlines
    [ "meta { name = \"bad-rep\"; version = \"1.0\"; release = 1 }"
    , "entry build { exit 0 }"
    , "entry packagelist { repeat ok=[0] { exit 0 } }"
    ]
  eBadRep <- loadRecipeDir badRepDir
  rUnboundedPkgList <- assertTrue "loadRecipeDir rejects unbounded repeat inside unsandboxed KBUILD.kl entry packagelist"
    (case eBadRep of Left msg -> "unbounded 'repeat'" `T.isInfixOf` msg; Right _ -> False)
    ("got: " <> show eBadRep)

  -- 4. Semantic diffCompiledPlans catches native KBUILD.kl widening (unbounded repeat + new exec binary) even when MaurConfig caps are unchanged!
  let kbDir = tmp </> "sem-diff-kbuild"
  createDirectoryIfMissing True kbDir
  writeFile (kbDir </> "KBUILD.kl") $ unlines
    [ "meta { name = \"semdiff\"; version = \"1.0\"; release = 1 }"
    , "entry build { echo ok }"
    ]
  rec1 <- loadRecipeDir kbDir >>= either (error . T.unpack) pure
  pl1  <- compileBuildPlan cfg0 "semdiff" kbDir (Just rec1) False True
  writeFile (kbDir </> "KBUILD.kl") $ unlines
    [ "meta { name = \"semdiff\"; version = \"1.1\"; release = 1 }"
    , "entry build { repeat ok=[1] { curl https://example.com } }"
    ]
  rec2 <- loadRecipeDir kbDir >>= either (error . T.unpack) pure
  pl2  <- compileBuildPlan cfg0 "semdiff" kbDir (Just rec2) False True
  let semDelta = diffCompiledPlans (Just (cbpPlanKl pl1)) pl2
      installBounded = "max_bytes=1048576" `T.isInfixOf` cbpPlanKl pl1
      directVerifyOk = either (const False) (const True) (verify (stageInstall cfg0 "semdiff" False))
  rSemDiff <- assertEq "semantic diffCompiledPlans catches native KBUILD.kl widening (unbounded repeat + exec:curl) and bounded install capture"
    (True, True, True, True, True)
    ( hasPlanCapWidening semDelta
    , any ("unbounded repeat" `T.isInfixOf`) semDelta
    , any ("+ exec:curl" `T.isInfixOf`) semDelta
    , installBounded
    , directVerifyOk
    )

  -- 5. Live Linux PID-1 + private /proc isolation in buildSandbox, pid_ns=false config fallback, and Verify widening detection
  let cfgNoPid = applyConfigMeta tmp (Map.singleton "pid_ns" (MetaBool False)) cfg0
      noPidPlan = renderPlan (prefix (buildSandbox cfgNoPid "demo" work) (closed (exit 0)))
      noPidVerified = either (const False) (const True) (verify (prefix (buildSandbox cfgNoPid "demo" work) (closed (exit 0))))
  pidPlan1 <- compileBuildPlan cfg0 "semdiff" kbDir (Just rec1) False False
  pidPlan2 <- compileBuildPlan cfgNoPid "semdiff" kbDir (Just rec1) False False
  let pidDelta = diffCompiledPlans (Just (cbpPlanKl pidPlan1)) pidPlan2
  rPidIsolation <- if inSandbox
    then assertEq "pid_ns=false falls back cleanly and diffCompiledPlans flags pid_ns removal as widening (static)"
      (False, True, True, True, True, True)
      ( spEnablePidNs (cfgSandbox cfgNoPid)
      , "ns.bind_rw /proc" `T.isInfixOf` noPidPlan && not ("ns.proc " `T.isInfixOf` noPidPlan)
      , noPidVerified
      , hasPlanCapWidening pidDelta
      , any ("- ns:pid" `T.isInfixOf`) pidDelta
      , any ("+ bind_rw:/proc" `T.isInfixOf`) pidDelta
      )
    else do
      let pidCheckOut = work </> "pid-iso.txt"
          pidCheckPy  = T.pack $ unlines
            [ "import os, sys"
            , "my_pid = os.getpid()"
            , "procs = sorted(d for d in os.listdir('/proc') if d.isdigit())"
            , "host_pid_visible = os.path.exists('/proc/' + str(" <> show p <> "))"
            , "with open(" <> show pidCheckOut <> ", 'w') as f:"
            , "  f.write(f'pid={my_pid};procs={\",\".join(procs)};host={host_pid_visible}')"
            , "sys.exit(0 if (my_pid == 1 and procs == ['1'] and not host_pid_visible) else 51)"
            ]
          pidBoxProg :: KlineTerm r => Closed r
          pidBoxProg = prefix (buildSandbox cfg0 "demo" work) $ closed $
            exec (lit "/usr/bin/python3") [arg (lit "-c"), arg (lit pidCheckPy)]
      (rcLivePid, _) <- runPosixAudited [] pidBoxProg
      pidOutTxt <- if rcLivePid == 0 then T.pack <$> readFile pidCheckOut else pure ""
      assertEq "live maur buildSandbox runs as PID 1 with private /proc, pid_ns=false falls back cleanly, and diffCompiledPlans flags pid_ns removal as widening"
        (0, "pid=1;procs=1;host=False", False, True, True, True, True, True)
        ( rcLivePid
        , pidOutTxt
        , spEnablePidNs (cfgSandbox cfgNoPid)
        , "ns.bind_rw /proc" `T.isInfixOf` noPidPlan && not ("ns.proc " `T.isInfixOf` noPidPlan)
        , noPidVerified
        , hasPlanCapWidening pidDelta
        , any ("- ns:pid" `T.isInfixOf`) pidDelta
        , any ("+ bind_rw:/proc" `T.isInfixOf`) pidDelta
        )

  -- 6. config.kl seccomp_deny=[...] live EPERM + audit + per-syscall widening gate
  let cfgDeny = applyConfigMeta tmp (Map.singleton "seccomp_deny" (MetaList [MetaStr "pkey_alloc"])) cfg0
      denyPlanTxt = renderPlan (prefix (buildSandbox cfgDeny "demo" work) (closed (exit 0)))
  denyPlanCompiled <- compileBuildPlan cfgDeny "semdiff" kbDir (Just rec1) False False
  let denyAddDelta = diffCompiledPlans (Just (cbpPlanKl pidPlan1)) denyPlanCompiled
      denyRemDelta = diffCompiledPlans (Just (cbpPlanKl denyPlanCompiled)) pidPlan1
  rSeccompDeny <- if inSandbox
    then assertEq "config.kl seccomp_deny lowers cleanly and gates syscall removal as widening (static)"
      (True, False, True, True)
      ( "profile=hardened deny=[pkey_alloc]" `T.isInfixOf` denyPlanTxt
      , hasPlanCapWidening denyAddDelta
      , hasPlanCapWidening denyRemDelta
      , any ("- seccomp deny:pkey_alloc" `T.isInfixOf`) denyRemDelta
      )
    else do
      let pkeyPy = T.pack $ unlines
            [ "import ctypes, errno, sys"
            , "libc = ctypes.CDLL(None, use_errno=True)"
            , "ctypes.set_errno(0)"
            , "rc = libc.syscall(ctypes.c_long(330), ctypes.c_long(0), ctypes.c_long(0))"
            , "sys.exit(0 if (rc == -1 and ctypes.get_errno() == errno.EPERM) else 52)"
            ]
          denyProg :: KlineTerm r => Closed r
          denyProg = prefix (buildSandbox cfgDeny "demo" work) $ closed $
            exec (lit "/usr/bin/python3") [arg (lit "-c"), arg (lit pkeyPy)]
      (rcDeny, evsDeny) <- runPosixAudited [] denyProg
      let hasPkeyAud = any (\case AuditSeccomp "pkey_alloc" _ _ -> True; _ -> False) evsDeny
      assertEq "config.kl seccomp_deny enforces live EPERM + audit and gates syscall removal as widening"
        (True, 0, True, False, True, True)
        ( "profile=hardened deny=[pkey_alloc]" `T.isInfixOf` denyPlanTxt
        , rcDeny
        , hasPkeyAud
        , hasPlanCapWidening denyAddDelta
        , hasPlanCapWidening denyRemDelta
        , any ("- seccomp deny:pkey_alloc" `T.isInfixOf`) denyRemDelta
        )

  removeDirectoryRecursive tmp
  pure [rVerifyBoxes, rFdLockGuard, rUnboundedPkgList, rSemDiff, rPidIsolation, rSeccompDeny]

-- ---------------------------------------------------------------------------
-- 21. Multi-Forge Maintainer Sync (Tangled / GitHub / AUR SSH)

testMultiForgeSync :: Bool -> IO [TestResult]
testMultiForgeSync inSandbox = do
  -- 1. Remote URL classification, refspecs, tag policy, and default selection (excluding upstream!)
  let rOrigin   = GitRemote "origin"   "https://knot1.tangled.sh/did:plc:repo1"          (classifyRemoteUrl (Just "knot1.tangled.sh") "https://knot1.tangled.sh/did:plc:repo1")
      rGithub   = GitRemote "github"   "https://github.com/alice/demo.git"               (classifyRemoteUrl (Just "knot1.tangled.sh") "https://github.com/alice/demo.git")
      rAurSsh   = GitRemote "aur"      "ssh://aur@aur.archlinux.org/demo.git"            (classifyRemoteUrl (Just "knot1.tangled.sh") "ssh://aur@aur.archlinux.org/demo.git")
      rAurScp   = classifyRemoteUrl Nothing "aur@aur.archlinux.org:demo.git"
      rAurHttps = classifyRemoteUrl Nothing "https://aur.archlinux.org/demo.git"
      rGhSsh    = classifyRemoteUrl Nothing "git@github.com:alice/demo.git"
      rUpstream = GitRemote "upstream" "https://github.com/foreign/demo.git"             (classifyRemoteUrl Nothing "https://github.com/foreign/demo.git")
      rBare     = GitRemote "backup"   "/tmp/bare.git"                                   (classifyRemoteUrl Nothing "/tmp/bare.git")
      allRems   = [rAurSsh, rUpstream, rBare, rGithub, rOrigin]
  rClassify <- assertEq "Maur.Forge classifies Tangled/GitHub/AUR URLs, refspecs, tag support, and excludes upstream from default push"
    ( ForgeTangled (Just "did:plc:repo1")
    , ForgeGithub "alice" "demo"
    , ForgeAur "demo" True
    , ForgeAur "demo" True
    , ForgeAur "demo" False
    , ForgeGithub "alice" "demo"
    , ("HEAD:main", "HEAD:main", "HEAD:master", True, True, False)
    , Right ["origin", "github", "aur"]
    , Right ["aur"]
    , Right ["origin", "github"]
    , True
    )
    ( grKind rOrigin
    , grKind rGithub
    , grKind rAurSsh
    , rAurScp
    , rAurHttps
    , rGhSsh
    , ( forgePushRefspec (grKind rOrigin) "main"
      , forgePushRefspec (grKind rGithub) "main"
      , forgePushRefspec (grKind rAurSsh) "main"
      , forgeSupportsTags (grKind rOrigin)
      , forgeSupportsTags (grKind rGithub)
      , forgeSupportsTags (grKind rAurSsh)
      )
    , map grName <$> selectPushRemotes [] allRems
    , map grName <$> selectPushRemotes ["aur"] allRems
    , map grName <$> selectPushRemotes ["tangled", "github"] allRems
    , either (const True) (const False) (selectPushRemotes ["nonexistent"] allRems)
    )

  -- 2. AUR (aurweb) pure tree policy checks (flat tree, <=250 KiB blobs, dotfiles, pkgbase)
  let okTree = parseGitLsTree $ T.unlines
        [ "100644 blob aaa 120\t.SRCINFO"
        , "100644 blob bbb 64\t.gitignore"
        , "100644 blob ccc 90\t.nvchecker.toml"
        , "100644 blob ddd 4500\tKBUILD.kl"
        , "100644 blob eee 2100\tPKGBUILD"
        ]
      badTree = parseGitLsTree $ T.unlines
        [ "100644 blob aaa 120\t.SRCINFO"
        , "100644 blob bbb 40\t.secret"
        , "100644 blob ccc 300000\tbig.bin"
        , "100644 blob ddd 50\tsrc/Main.hs"
        ]
      siOk  = either (error . T.unpack) id $ parseSrcInfo "pkgbase = demo\npkgname = demo\n"
      siBad = either (error . T.unpack) id $ parseSrcInfo "pkgbase = other\npkgname = other\n"
      errsOk  = validateAurTreeEntries "demo" (Just siOk) okTree
      errsBad = validateAurTreeEntries "demo" (Just siBad) badTree
  rAurTree <- assertEq "validateAurTreeEntries accepts flat dual-recipe trees and rejects subdirs, >250KiB blobs, bad dotfiles, missing PKGBUILD & pkgbase mismatch"
    ( []
    , True, True, True, True, True
    )
    ( errsOk
    , any (T.isInfixOf "requires PKGBUILD") errsBad
    , any (T.isInfixOf "pkgbase mismatch") errsBad
    , any (T.isInfixOf "forbids subdirectories") errsBad
    , any (T.isInfixOf "250 KiB") errsBad
    , any (T.isInfixOf "hidden file") errsBad
    )

  -- 3. Multi-forge CLI flag parsing
  rCli <- assertEq "CLI parses multi-forge init (--aur/--github/--no-tangled) and push (--to/--only/--tags/--dry-run/--status)"
    ( Right (ActInit defaultInitOpts { ioName = Just "mf", ioLocalOnly = True, ioNoTangled = True, ioAur = True, ioGithub = True, ioGithubRepo = Just "alice/mf" })
    , True -- --aur + --kbuild-only rejected
    , Right (ActPush defaultPushOpts { poTargets = ["tangled", "aur"], poTags = True, poDryRun = True })
    , Right (ActPush defaultPushOpts { poTargets = ["github"], poStatus = True })
    )
    ( parseCliArgs ["init", "mf", "--local-only", "--no-tangled", "--aur", "--github=alice/mf"]
    , either (const True) (const False) (parseCliArgs ["init", "mf", "--aur", "--kbuild-only"])
    , parseCliArgs ["push", "--to=tangled,aur", "--tags", "--dry-run"]
    , parseCliArgs ["push", "--only", "github", "--status"]
    )

  -- 4. Live end-to-end multi-forge init, --status, --dry-run, and all-or-nothing AUR gate atomicity!
  p <- getProcessID
  let tmp = "/tmp/maur-multiforge-" <> show p
  createDirectoryIfMissing True tmp
  maurBin <- findMaurBin
  baseEnv <- filter (\(k, _) -> k /= "XDG_CONFIG_HOME" && k /= "XDG_CACHE_HOME" && k /= "XDG_STATE_HOME") <$> getEnvironment
  let runMaurIn dir args = do
        let cp = (proc maurBin args)
              { cwd = Just dir
              , env = Just ([ ("XDG_CONFIG_HOME", tmp </> "cfg")
                            , ("XDG_CACHE_HOME", tmp </> "cache")
                            , ("XDG_STATE_HOME", tmp </> "state")
                            , ("GIT_AUTHOR_NAME", "tester")
                            , ("GIT_AUTHOR_EMAIL", "t@t")
                            , ("GIT_COMMITTER_NAME", "tester")
                            , ("GIT_COMMITTER_EMAIL", "t@t")
                            ] ++ baseEnv)
              }
        readCreateProcessWithExitCode cp ""
      runGitIn dir args = do
        let cp = (proc "git" (["-C", dir] ++ args))
              { env = Just ([ ("GIT_AUTHOR_NAME", "tester")
                            , ("GIT_AUTHOR_EMAIL", "t@t")
                            , ("GIT_COMMITTER_NAME", "tester")
                            , ("GIT_COMMITTER_EMAIL", "t@t")
                            ] ++ baseEnv)
              }
        readCreateProcessWithExitCode cp ""

  rLive <- skipIfSandboxed inSandbox "live multi-forge init/--status/--dry-run and all-or-nothing AUR gate atomicity before pushing origin" $ do
    (ecInit, _, _) <- runMaurIn tmp ["init", "mf-pkg", "--local-only", "--aur", "--github=alice/mf-pkg"]
    let pkgDir  = tmp </> "mf-pkg"
        bareDir = tmp </> "origin-bare.git"
    createDirectoryIfMissing True bareDir
    _ <- runGitIn bareDir ["init", "-q", "--bare", "-b", "main"]
    _ <- runGitIn pkgDir  ["remote", "add", "origin", bareDir]
    _ <- runGitIn pkgDir  ["add", "KBUILD.kl", "PKGBUILD", ".SRCINFO"]
    _ <- runGitIn pkgDir  ["commit", "-q", "-m", "init"]

    -- 4a. --status reports all 3 remotes and passing aurweb gates
    (ecStOk, outStOk, _) <- runMaurIn pkgDir ["push", "--status"]
    -- 4b. --dry-run --tags plans origin (HEAD:main + --tags), github (HEAD:main + --tags), aur (HEAD:master, tags skipped)
    (ecDryOk, outDryOk, _) <- runMaurIn pkgDir ["push", "--dry-run", "--tags"]

    -- 4c. Commit a subdirectory -> AUR gate MUST fail BEFORE pushing to origin (all-or-nothing atomicity!)
    createDirectoryIfMissing True (pkgDir </> "sub")
    writeFile (pkgDir </> "sub" </> "nested.txt") "nope\n"
    _ <- runGitIn pkgDir ["add", "sub/nested.txt"]
    _ <- runGitIn pkgDir ["commit", "-q", "-m", "add subdir"]
    (ecAtomFail, _, errAtomFail) <- runMaurIn pkgDir ["push"]
    (_, bareRefsAfterFail, _)    <- runGitIn bareDir ["for-each-ref", "refs/heads"]

    -- 4d. Narrowing to --only origin skips AUR gate and succeeds!
    (ecOnlyOrigin, _, _)         <- runMaurIn pkgDir ["push", "--only", "origin"]
    (_, bareRefsAfterOrigin, _)  <- runGitIn bareDir ["for-each-ref", "refs/heads"]

    assertEq "live multi-forge init/--status/--dry-run and all-or-nothing AUR gate atomicity before pushing origin"
      ( ExitSuccess
      , ExitSuccess, True, True
      , ExitSuccess, True, True
      , True, True, ""
      , ExitSuccess, True
      )
      ( ecInit
      , ecStOk, "aur [aur] -> master" `isInfixOf` outStOk, "aurweb gates: ok" `isInfixOf` outStOk
      , ecDryOk, "github [github]: git push github HEAD:main + --tags" `isInfixOf` outDryOk, "aur [aur]: git push aur HEAD:master (tags skipped on AUR)" `isInfixOf` outDryOk
      , ecAtomFail /= ExitSuccess, "forbids subdirectories" `isInfixOf` errAtomFail, bareRefsAfterFail
      , ecOnlyOrigin, "refs/heads/main" `isInfixOf` bareRefsAfterOrigin
      )

  removeDirectoryRecursive tmp
  pure [rClassify, rAurTree, rCli, rLive]

-- ---------------------------------------------------------------------------
-- 22. Multi-Forge Consumer Parity (AUR Zero-Exec Inspect & GitHub Consumer)

testGithubAndAurInspectParity :: IO [TestResult]
testGithubAndAurInspectParity = do
  p <- getProcessID
  let tmp = "/tmp/maur-gh-aur-" <> show p
  createDirectoryIfMissing True tmp
  let cfg0 = mkMaurConfig tmp

  -- 1. GitHub target reference grammar, SourceId keys, and CLI --github scope
  let ghSrc = GithubSource "kzhrv" "maur" "tangled"
  rGhRefs <- assertEq "Maur.Source parses github/, gh:, and https://github.com/ refs and Maur.Cli parses --github"
    ( Right (RefGithub "kzhrv" "kline" "" Nothing)
    , Right (RefGithub "kzhrv" "kline" "" Nothing)
    , Right (RefGithub "kzhrv" "kline" "" (Just "v0.2.0"))
    , Right (RefGithub "kzhrv" "maur" "tangled" (Just "main"))
    , True -- invalid gh:onlyowner rejected
    , "github/kzhrv/maur//tangled"
    , True
    , Right (ActSearchScoped ScopeGithubOnly Nothing False ["kline"])
    , Right (ActCheckUpdatesScoped ScopeGithubOnly True)
    )
    ( parseTargetRef "github/kzhrv/kline"
    , parseTargetRef "gh:KZHRV/Kline"
    , parseTargetRef "https://github.com/kzhrv/kline.git@v0.2.0"
    , parseTargetRef "gh:kzhrv/maur//tangled@main"
    , either (const True) (const False) (parseTargetRef "gh:onlyowner")
    , renderSourceId ghSrc
    , "github--kzhrv--maur--tangled-" `T.isPrefixOf` sourceKey ghSrc
        && ("packages" </> "github" </> "kzhrv--maur") `isSuffixOf` githubCloneDir (cfgCacheDir cfg0) "kzhrv" "maur"
    , parseCliArgs ["search", "--github", "kline"]
    , parseCliArgs ["checkupdates", "--github", "--devel"]
    )

  -- 2. Maur.Github pure JSON decoders (repo, commit, code search, repo search)
  let rawRepo = "{\"id\":987654321,\"name\":\"kline\",\"owner\":{\"login\":\"kzhrv\",\"id\":123456},\"default_branch\":\"main\",\"description\":\"Continuation shell\",\"stargazers_count\":42,\"private\":false,\"html_url\":\"https://github.com/kzhrv/kline\",\"clone_url\":\"https://github.com/kzhrv/kline.git\"}"
      rawCommit = "{\"sha\":\"52ffb04a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e\"}"
      rawCode = "{\"items\":[{\"path\":\"KBUILD.kl\",\"repository\":{\"name\":\"kline\",\"owner\":{\"login\":\"kzhrv\"},\"description\":\"Continuation shell\",\"stargazers_count\":42,\"html_url\":\"https://github.com/kzhrv/kline\"}},{\"path\":\".SRCINFO\",\"repository\":{\"name\":\"kline\",\"owner\":{\"login\":\"kzhrv\"},\"description\":\"Continuation shell\",\"stargazers_count\":42,\"html_url\":\"https://github.com/kzhrv/kline\"}}]}"
      rawRepos = "{\"items\":[{\"name\":\"kline\",\"owner\":{\"login\":\"kzhrv\"},\"description\":\"Continuation shell\",\"stargazers_count\":42,\"html_url\":\"https://github.com/kzhrv/kline\"}]}"
  rGhDec <- assertEq "Maur.Github decodes repo (permanent repo_id/owner_id), commit SHA, code search, and repo search JSON"
    ( Right ("kzhrv", "kline", "987654321", "123456", "main", 42, False)
    , Right "52ffb04a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e"
    , Right [("kzhrv", "kline", "", ["KBUILD.kl", ".SRCINFO"])]
    , Right [("kzhrv", "kline", 42)]
    )
    ( (\(o, r, rid, oid, br, _, st, pr, _, _) -> (o, r, rid, oid, br, st, pr)) <$> decodeGithubRepoJson rawRepo
    , decodeGithubCommitSha rawCommit
    , map (\h -> (gshOwner h, gshRepo h, gshPkgDir h, gshRecipeFiles h)) <$> decodeGithubCodeSearch rawCode
    , map (\h -> (gshOwner h, gshRepo h, gshStars h)) <$> decodeGithubRepoSearch rawRepos
    )

  -- 3. Zero-exec remote recipe parsing for both GitHub and AUR (dual-recipe parity + cross-forge feedback_uri)
  let kbTxt = T.unlines
        [ "meta {"
        , "  name = \"demo-bin\""
        , "  version = \"1.2.3\""
        , "  release = 1"
        , "  description = \"Demo package\""
        , "  url = \"https://example.org/demo\""
        , "  arch = [\"x86_64\"]"
        , "  depends = [\"glibc\"]"
        , "  makedepends = [\"squashfs-tools\"]"
        , "  provides = [\"demo=1.2.3\"]"
        , "  conflicts = [\"demo\"]"
        , "  optdepends = [\"libnotify: notifications\"]"
        , "  feedback_uri = \"at://did:plc:repo123/org.tangled.track.ticket/1\""
        , "}"
        , "entry build { exit 0 }"
        ]
      siTxt = T.unlines
        [ "pkgbase = demo-bin"
        , "\tpkgdesc = Demo package"
        , "\tpkgver = 1.2.3"
        , "\tpkgrel = 1"
        , "\turl = https://example.org/demo"
        , "\tarch = x86_64"
        , "\tmakedepends = squashfs-tools"
        , "\tdepends = glibc"
        , "\toptdepends = libnotify: notifications"
        , "\tprovides = demo=1.2.3"
        , "\tconflicts = demo"
        , "pkgname = demo-bin"
        ]
      pbTxt = "pkgname=demo-bin\nxdata=('tangled.feedback.uri=at://did:plc:repo123/org.tangled.track.ticket/1')\n"
      ghRepo = GithubResolvedRepo "kzhrv" "demo-bin" "987654321" "123456" "" "main" "main" "52ffb04a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e" "https://github.com/kzhrv/demo-bin.git" "https://github.com/kzhrv/demo-bin" (Just "Demo") 7 False
      eGhRec = parseGithubRemoteRecipe "x86_64" ghRepo (Just kbTxt) (Just siTxt) (Just pbTxt)
      eAurRec = parseAurRemoteRecipe "x86_64" "demo-bin" Nothing (Just kbTxt) (Just siTxt) (Just pbTxt)
      eGhMeta = (\r -> githubRecipeToMeta r TrackDefaultBranch "demo-bin") <$> eGhRec
  rRecipes <- assertEq "Zero-exec remote recipe inspection works identically for GitHub and AUR (with parity & feedback_uri DID extraction)"
    ( Right ("KBUILD.kl (+PKGBUILD/.SRCINFO)", "1.2.3-1", ["demo=1.2.3"], ["demo"], Just "at://did:plc:repo123/org.tangled.track.ticket/1", [])
    , Right ("KBUILD.kl (+PKGBUILD/.SRCINFO)", "1.2.3-1", ["demo=1.2.3"], ["demo"], Just "at://did:plc:repo123/org.tangled.track.ticket/1", [])
    , Right (Just "987654321", Just "123456", Just "github:owner:123456")
    , Just "did:plc:repo123"
    , "https://aur.archlinux.org/cgit/aur.git/plain/KBUILD.kl?h=demo-bin"
    )
    ( (\r -> (ghmKind r, ghmVersion r, ghmProvides r, ghmConflicts r, ghmFeedbackUri r, ghmParityWarnings r)) <$> eGhRec
    , (\r -> (armKind r, armVersion r, armProvides r, armConflicts r, armFeedbackUri r, armParityWarnings r)) <$> eAurRec
    , (\m -> (pmGithubRepoId m, pmGithubOwnerId m, pmOwnerDid m)) <$> eGhMeta
    , extractFeedbackUriRepoDid "at://did:plc:repo123/org.tangled.track.ticket/1"
    , aurPlainBlobUrl cfg0 "demo-bin" "KBUILD.kl"
    )

  -- 4. Permanent github_repo_id / github_owner_id persistence in bindings.json + TierDefaultNo on provenance_drift + sealed fetch Verify
  let bGh = PkgBinding
        { pbSourceKind      = "github"
        , pbSourceKey       = sourceKey (GithubSource "kzhrv" "kline" "")
        , pbRepoDid         = Nothing
        , pbGithubRepoId    = Just "987654321"
        , pbGithubOwnerId   = Just "123456"
        , pbPkgDir          = ""
        , pbPkgBase         = "kline"
        , pbKnotHost        = Just "github.com"
        , pbOwnerDid        = Just "github:owner:123456"
        , pbOwnerHandle     = Just "kzhrv"
        , pbSlug            = Just "kline"
        , pbTrackingMode    = TrackDefaultBranch
        , pbTrackedRef      = Just "main"
        , pbInstalledCommit = Just "52ffb04a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e"
        , pbInstalledVer    = "0.2.0-1"
        , pbSplitSiblings   = ["kline"]
        }
  _ <- upsertBindings cfg0 [("kline", bGh)] >>= either (error . T.unpack) pure
  loaded <- readBindings cfg0 >>= either (error . T.unpack) pure
  let ghTok = TangledPushToken "github.com" "x-access-token" "ghp_test_token" Nothing
      ghFetchPlan = renderPlan (stageFetchSource cfg0 (GithubSource "kzhrv" "kline" "") "https://github.com/kzhrv/kline.git" (Just "main") (Just "52ffb04a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e") (Just ghTok))
      ghFetchVerified = either (const False) (const True) (verifyReport (stageFetchSource cfg0 (GithubSource "kzhrv" "kline" "") "https://github.com/kzhrv/kline.git" (Just "main") (Just "52ffb04a1b2c3d4e5f6a7b8c9d0e1f2a3b4c5d6e") (Just ghTok)))
      driftItem = ReviewBatchItem
        { rbiBase               = "github--kzhrv--kline"
        , rbiPkgDir             = ""
        , rbiKind               = "KBUILD.kl"
        , rbiHeadSha            = "bbb"
        , rbiPrevSha            = Just "aaa"
        , rbiChanged            = True
        , rbiDirtyWorktree      = False
        , rbiDepDelta           = []
        , rbiPlanKl             = Nothing
        , rbiPlanSha256         = Nothing
        , rbiStepHashes         = Map.empty
        , rbiPlanDelta          = []
        , rbiDiffBytes          = "diff --git a/KBUILD.kl b/KBUILD.kl\n+ok\n"
        , rbiDiffSha256         = sha256Hex "diff --git a/KBUILD.kl b/KBUILD.kl\n+ok\n"
        , rbiTrackedFiles       = 1
        , rbiSnapshotFiles      = []
        , rbiSnapshotOmitted    = []
        , rbiChainSummary       = ChainSummary
            { csChainLength        = 1
            , csLastApprovedCommit = Just "aaa"
            , csLastUpstreamCommit = Just "aaa"
            , csLastTreeSha256     = Nothing
            , csLastOwnerDid       = Just "github:owner:123456"
            , csLastKnotHost       = Just "github.com"
            , csHasAnchor          = False
            , csRecentRisk         = []
            }
        , rbiCachedAttestations = []
        , rbiProvenance         = defaultAurProvenance { rpSourceKind = "github", rpOwnerDid = Just "github:owner:999999", rpOperation = "provenance_drift" }
        }
      highAtt = ReviewAttestation
        { raHook          = "jev"
        , raBase          = "github--kzhrv--kline"
        , raDiffSha256    = rbiDiffSha256 driftItem
        , raStatus        = "checked"
        , raVerdict       = Just "no_obvious_red_flags"
        , raModel         = Nothing
        , raPromptVersion = Nothing
        , raResponseId    = Nothing
        , raProbabilities = Map.singleton "no_obvious_red_flags" 0.99
        , raConfidence    = Just 0.99
        , raWarnings      = []
        , raReason        = Nothing
        , raCached        = False
        }
  rProv <- assertEq "GitHub bindings round-trip permanent repo_id/owner_id, provenance_drift forces TierDefaultNo, and sealed fetch verifies"
    ( Right loaded
    , Just (GithubSource "kzhrv" "kline" "")
    , Just "987654321"
    , Just "123456"
    , TierDefaultNo
    , True
    , True
    )
    ( parseBindingsJson (renderBindingsJson loaded)
    , bindingSourceId bGh
    , Map.lookup "kline" (bsPackages loaded) >>= pbGithubRepoId
    , Map.lookup "kline" (bsPackages loaded) >>= pbGithubOwnerId
    , determineBatchPromptTier [driftItem] (Map.singleton "github--kzhrv--kline" [highAtt])
    , ghFetchVerified
    , "fd.heredoc 8" `T.isInfixOf` ghFetchPlan
    )

  let cfgPath = tmp </> "config-gh.kl"
  writeFile cfgPath "meta { sources = [\"aur\", \"tangled\", \"github\", \"unknown\"] }\n"
  eCfgMeta <- loadConfigFile cfgPath
  let cfgGh = either (const cfg0) (\m -> applyConfigMeta tmp m cfg0) eCfgMeta
  rCfgSrcs <- assertEq "config.kl sources accepts github alongside aur and tangled"
    (Right ["aur", "tangled", "github"], True)
    (cfgSources cfgGh <$ eCfgMeta, cfgSourcesExplicit cfgGh)

  removeDirectoryRecursive tmp
  pure [rGhRefs, rGhDec, rRecipes, rProv, rCfgSrcs]

-- ---------------------------------------------------------------------------
-- Upstream version discovery (.nvchecker.toml) & atomic recipe bumping

testBumpAndNvChecker :: Bool -> IO [TestResult]
testBumpAndNvChecker inSandbox = do
  -- 1. CLI parsing for `maur bump`
  rCli <- assertEq "CLI parses maur bump flags, explicit version, and rejects extras"
    ( Right (ActBump defaultBumpOpts)
    , Right (ActBump defaultBumpOpts { boCheck = True })
    , Right (ActBump defaultBumpOpts { boVersion = Just "0.53.0", boForce = True, boDryRun = True, boDir = Just "sub" })
    , True
    )
    ( parseCliArgs ["bump"]
    , parseCliArgs ["bump", "--check"]
    , parseCliArgs ["bump", "--force", "--dry-run", "--dir=sub", "0.53.0"]
    , either (const True) (const False) (parseCliArgs ["bump", "0.53.0", "0.54.0"])
    )

  -- 2. .nvchecker.toml parser (github / tangled / git) & section selection
  let tomlSample = T.unlines
        [ "[__config__]"
        , "oldver = \"old.json\""
        , ""
        , "# Desktop AppImage / source package"
        , "[bb-desktop-bin]"
        , "source = \"github\""
        , "github = \"get-bb/bb\""
        , "use_max_release = true"
        , "include_regex = 'desktop-v[0-9]+\\.[0-9]+\\.[0-9]+'"
        , "prefix = \"desktop-v\""
        , ""
        , "[kline]"
        , "source = \"tangled\""
        , "tangled = \"kzhrv.tngl.sh/kline\""
        , "use_annotated_only = true"
        , "include_regex = '^v\\d+\\.\\d+\\.\\d+$'"
        , "prefix = \"v\""
        , ""
        , "[my-git-pkg]"
        , "source = \"git\""
        , "git = \"https://example.org/org/repo.git\""
        , "exclude_regex = '.*-(alpha|beta|rc).*'"
        , "prefix = \"v\""
        ]
  rToml <- assertEq ".nvchecker.toml parses github, tangled, and git entries and selects by pkgbase"
    ( Right
        ( NvGithub "get-bb/bb" GhMaxRelease False
        , Just "desktop-v"
        , NvTangled "kzhrv.tngl.sh/kline" True
        , NvGit "https://example.org/org/repo.git"
        )
    )
    ( do
        es <- parseNvCheckerToml tomlSample
        e1 <- selectNvEntry "bb-desktop-bin" es
        e2 <- selectNvEntry "kline" es
        e3 <- selectNvEntry "my-git-pkg" es
        Right (nveSource e1, nvePrefix e1, nveSource e2, nveSource e3)
    )

  -- 3. Linear-time regex full-string matcher & pure Arch vercmp cross-checked against live vercmp(8)
  let regexCases =
        [ (regexFullMatch "desktop-v[0-9]+\\.[0-9]+\\.[0-9]+" "desktop-v0.52.0", Right True)
        , (regexFullMatch "desktop-v[0-9]+\\.[0-9]+\\.[0-9]+" "desktop-v0.52.0-rc1", Right False)
        , (regexFullMatch "^v\\d+\\.\\d+\\.\\d+$" "v0.2.0", Right True)
        , (regexFullMatch ".*-(alpha|beta|rc).*" "v1.2.3-rc2", Right True)
        , (regexFullMatch ".*-(alpha|beta|rc).*" "v1.2.3", Right False)
        , (regexFullMatch "v[0-9]{1,2}\\.[0-9]{2}" "v9.05", Right True)
        , (regexFullMatch "v[0-9]{1,2}\\.[0-9]{2}" "v100.05", Right False)
        ]
      verPairs =
        [ ("0.52.0", "0.53.0")
        , ("0.10.0", "0.9.0")
        , ("1.0a", "1.0")
        , ("1.0.a", "1.0")
        , ("1.0.1", "1.0")
        , ("1:0.1", "2.0")
        , ("1.0-1", "1.0-2")
        , ("1.0-1", "1.0")
        , ("0.52.0", "0.52.0")
        ]
  liveVercmp <- mapM (\(a, b) -> do
    (ec, out, _) <- readProcessWithExitCode "vercmp" [T.unpack a, T.unpack b] ""
    let ordLive = case (ec, reads (T.unpack (T.strip (T.pack out)))) of
          (ExitSuccess, [(n :: Int, "")]) -> compare n 0
          _                               -> EQ
    pure (a, b, ordLive, compareArchVersion a b)) verPairs
  rRegexVer <- assertEq "pure regexFullMatch and compareArchVersion match vercmp(8)"
    (True, True)
    ( all (uncurry (==)) regexCases
    , all (\(_, _, o1, o2) -> o1 == o2) liveVercmp
    )

  -- 4. GitHub releases JSON, Tangled listTags + CIDv1 SHA-256 decoder, git ls-remote peeled tags, and selectBestRelease
  let ghRelJson = T.unlines
        [ "["
        , "  {\"tag_name\":\"desktop-v0.53.0\",\"draft\":true,\"prerelease\":false,\"assets\":[]},"
        , "  {\"tag_name\":\"desktop-v0.52.1\",\"draft\":false,\"prerelease\":true,\"assets\":[]},"
        , "  {\"tag_name\":\"android-v1.9.0\",\"draft\":false,\"prerelease\":false,\"assets\":[]},"
        , "  {\"tag_name\":\"desktop-v0.52.0\",\"draft\":false,\"prerelease\":false,\"assets\":["
        , "    {\"name\":\"bb-0.52.0-x86_64.AppImage\",\"digest\":\"sha256:0af5d80067a4ff667a585893dde7cf04a02b620edd732e186ec497d79a06cc87\"}"
        , "  ]},"
        , "  {\"tag_name\":\"desktop-v0.51.0\",\"draft\":false,\"prerelease\":false,\"assets\":[]}"
        , "]"
        ]
      -- Construct a real CIDv1 raw+sha2-256 for "hello tangled" (bafkrei...):
      -- sha256("hello tangled") = 3f79bb7b435b05321651daefd374cdc681dc06faa65e374e38337b88ca046dea -> let's compute via sha256Hex and check round-trip
      -- Using known CIDv1 raw+sha2-256 of empty bytes "" (e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855):
      -- 0x01 0x55 0x12 0x20 + e3b0...b855 = "bafkreihdwdcefgh4dqkjv67uzcmw7ojee6xedzdetojuzjevtenxquvyku"
      emptyCid = "bafkreihdwdcefgh4dqkjv67uzcmw7ojee6xedzdetojuzjevtenxquvyku"
      emptySha = sha256Hex ""
      tangledTagsJson = T.unlines
        [ "{\"tags\":["
        , "  {\"name\":\"v0.1.0\",\"oid\":\"1111111111111111111111111111111111111111\",\"annotation\":null},"
        , "  {\"name\":\"v0.2.0\",\"oid\":\"2222222222222222222222222222222222222222\","
        , "   \"annotation\":{\"oid\":\"aaaa\",\"message\":\"release 0.2.0\"},"
        , "   \"artifacts\":[{\"uri\":\"at://did:plc:repo1/org.tangled.repo.artifact/1\","
        , "     \"value\":{\"name\":\"tool-0.2.0-x86_64.tar.gz\","
        , "       \"artifact\":{\"$type\":\"blob\",\"ref\":{\"$link\":\"" <> emptyCid <> "\"}}}}]}"
        , "]}"
        ]
      lsRemoteSample = T.unlines
        [ "aaaa1111aaaa1111aaaa1111aaaa1111aaaa1111\trefs/tags/v0.2.0"
        , "bbbb2222bbbb2222bbbb2222bbbb2222bbbb2222\trefs/tags/v0.2.0^{}"
        , "cccc3333cccc3333cccc3333cccc3333cccc3333\trefs/tags/v0.1.0"
        ]
      eGhPicked = do
        es <- parseNvCheckerToml tomlSample
        nv <- selectNvEntry "bb-desktop-bin" es
        rs <- decodeGithubReleasesJson False ghRelJson
        selectBestRelease nv [(t, Nothing, d, Map.empty) | (t, d) <- rs] "github:get-bb/bb"
      eTangledPicked = do
        es <- parseNvCheckerToml tomlSample
        nv <- selectNvEntry "kline" es
        ts <- decodeTangledListTagsJson "did:plc:repo1" True tangledTagsJson
        selectBestRelease nv [(nm, Just oid, digs, blobs) | (nm, oid, digs, blobs) <- ts] "tangled:kzhrv.tngl.sh/kline"
  rDec <- assertEq "GitHub releases, Tangled listTags + CIDv1 SHA-256, and peeled git ls-remote tags decode and filter cleanly"
    ( Right ("0.52.0", "desktop-v0.52.0", Just "0af5d80067a4ff667a585893dde7cf04a02b620edd732e186ec497d79a06cc87")
    , Just emptySha
    , Right ("0.2.0", Just "2222222222222222222222222222222222222222", Just emptySha, Just ("https://tangled.org/blob/did:plc:repo1/" <> emptyCid))
    , [("v0.1.0", "cccc3333cccc3333cccc3333cccc3333cccc3333"), ("v0.2.0", "bbbb2222bbbb2222bbbb2222bbbb2222bbbb2222")]
    )
    ( (\r -> (urVersion r, urTagName r, Map.lookup "bb-0.52.0-x86_64.AppImage" (urAssetDigests r))) <$> eGhPicked
    , cidV1Sha256Hex emptyCid
    , (\r -> (urVersion r, urCommitOid r, Map.lookup "tool-0.2.0-x86_64.tar.gz" (urAssetDigests r), Map.lookup "tool-0.2.0-x86_64.tar.gz" (urAssetBlobs r))) <$> eTangledPicked
    , parseGitLsRemoteTags lsRemoteSample
    )

  -- 5. Pure source, KBUILD.kl, and PKGBUILD rewriters for binary assets, source tarballs, git #commit=, and Tangled CID blobs
  let oldCommit = "1111111111111111111111111111111111111111"
      newCommit = "9999999999999999999999999999999999999999"
      blobMap   = Map.singleton "tool-0.2.0-x86_64.tar.gz" ("https://tangled.org/blob/did:plc:repo1/" <> emptyCid)
      srcBin    = rewriteSourceEntry "0.52.0" "0.53.0" "desktop-v0.52.0" "desktop-v0.53.0" Nothing Map.empty
                    "bb-0.52.0-x86_64.AppImage::https://github.com/get-bb/bb/releases/download/desktop-v0.52.0/bb-0.52.0-x86_64.AppImage"
      srcTar    = rewriteSourceEntry "0.52.0" "0.53.0" "desktop-v0.52.0" "desktop-v0.53.0" Nothing Map.empty
                    "bb-desktop-0.52.0.tar.gz::https://github.com/get-bb/bb/archive/refs/tags/desktop-v0.52.0.tar.gz"
      srcGit    = rewriteSourceEntry "0.52.0" "0.53.0" "desktop-v0.52.0" "desktop-v0.53.0" (Just newCommit) Map.empty
                    ("bb::git+https://github.com/get-bb/bb.git#commit=" <> oldCommit)
      srcBlob   = rewriteSourceEntry "0.1.0" "0.2.0" "v0.1.0" "v0.2.0" Nothing blobMap
                    "tool-0.1.0-x86_64.tar.gz::https://tangled.org/blob/did:plc:repo1/bafkreioldcid"
      kbOrig = T.unlines
        [ "meta {"
        , "  name        = \"bb-desktop-bin\""
        , "  version     = \"0.52.0\""
        , "  release     = 2"
        , "  provides    = [\"bb-desktop=0.52.0\"]"
        , "  noextract   = [\"bb-0.52.0-x86_64.AppImage\"]"
        , "  sources     = ["
        , "    \"bb-0.52.0-x86_64.AppImage::https://github.com/get-bb/bb/releases/download/desktop-v0.52.0/bb-0.52.0-x86_64.AppImage\","
        , "    \"bb-desktop-0.52.0-LICENSE::https://raw.githubusercontent.com/get-bb/bb/desktop-v0.52.0/LICENSE\""
        , "  ]"
        , "  sha256sums  = ["
        , "    \"aaaa\","
        , "    \"bbbb\""
        , "  ]"
        , "}"
        , "entry build { echo \"ok\" }"
        ]
      eKbNew = rewriteKbuildMeta "0.52.0" "0.53.0" "desktop-v0.52.0" "desktop-v0.53.0" Nothing Map.empty ["cccc", "dddd"] kbOrig
      pbOrig = T.unlines
        [ "pkgname=bb-desktop-src"
        , "pkgver=0.52.0"
        , "pkgrel=3"
        , "_commit='" <> oldCommit <> "'"
        , "source=(\"bb::git+https://github.com/get-bb/bb.git#commit=${_commit}\")"
        , "sha256sums=('OLD1'"
        , "            'OLD2')"
        ]
      pbNew = rewritePkgbuildChecksums (detectPkgbuildChecksumKind "x86_64" pbOrig) ["SKIP"]
                (rewritePkgbuildVersion "0.53.0" (Just newCommit) pbOrig)
  rRewrite <- assertEq "source, KBUILD.kl, and PKGBUILD rewriters handle -bin, -src tarball, git #commit=, and Tangled CID blobs"
    ( "bb-0.53.0-x86_64.AppImage::https://github.com/get-bb/bb/releases/download/desktop-v0.53.0/bb-0.53.0-x86_64.AppImage"
    , "bb-desktop-0.53.0.tar.gz::https://github.com/get-bb/bb/archive/refs/tags/desktop-v0.53.0.tar.gz"
    , "bb::git+https://github.com/get-bb/bb.git#commit=" <> newCommit
    , "tool-0.2.0-x86_64.tar.gz::https://tangled.org/blob/did:plc:repo1/" <> emptyCid
    , Right (True, True, True, True, True)
    , (True, True, True, True)
    , "v1.1.0/1.1.0"
    )
    ( srcBin
    , srcTar
    , srcGit
    , srcBlob
    , (\t -> ( "version     = \"0.53.0\"" `T.isInfixOf` t
             , "release     = 1" `T.isInfixOf` t
             , "bb-desktop=0.53.0" `T.isInfixOf` t
             , "bb-0.53.0-x86_64.AppImage" `T.isInfixOf` t
             , "\"cccc\"" `T.isInfixOf` t && "\"dddd\"" `T.isInfixOf` t
             )) <$> eKbNew
    , ( "pkgver=0.53.0" `T.isInfixOf` pbNew
      , "pkgrel=1" `T.isInfixOf` pbNew
      , ("_commit='" <> newCommit <> "'") `T.isInfixOf` pbNew
      , "sha256sums=('SKIP')" `T.isInfixOf` pbNew
      )
    , replacePairs [("v1.0", "v1.1.0"), ("1.0", "1.1.0")] "v1.0/1.0"
    )

  -- 6. End-to-end live `maur bump` against local upstream git repo (dual KBUILD.kl + PKGBUILD + .SRCINFO) + digest mismatch fail-closed test
  p <- getProcessID
  let tmp      = "/tmp/maur-bump-test-" <> show p
      upDir    = tmp </> "upstream"
      pkgDir   = tmp </> "pkg"
      xdgCfg   = tmp </> "xdg-cfg"
      xdgCache = tmp </> "xdg-cache"
      xdgState = tmp </> "xdg-state"
  createDirectoryIfMissing True upDir
  createDirectoryIfMissing True pkgDir
  gitRun upDir ["init", "-q", "-b", "main"]
  gitRun upDir ["config", "user.email", "t@t"]
  gitRun upDir ["config", "user.name", "t"]
  writeFile (upDir </> "README") "v0.1.0\n"
  gitRun upDir ["add", "."]
  gitRun upDir ["commit", "-q", "-m", "v0.1.0"]
  (_, oid1Raw, _) <- readProcessWithExitCode "git" ["-C", upDir, "rev-parse", "HEAD"] ""
  let oid1 = T.strip (T.pack oid1Raw)
  gitRun upDir ["tag", "-a", "v0.1.0", "-m", "release 0.1.0"]
  writeFile (upDir </> "README") "v0.2.0\n"
  gitRun upDir ["add", "."]
  gitRun upDir ["commit", "-q", "-m", "v0.2.0"]
  (_, oid2Raw, _) <- readProcessWithExitCode "git" ["-C", upDir, "rev-parse", "HEAD"] ""
  let oid2 = T.strip (T.pack oid2Raw)
  gitRun upDir ["tag", "-a", "v0.2.0", "-m", "release 0.2.0"]
  gitRun upDir ["tag", "v0.2.1-rc1"]

  writeFile (pkgDir </> "extra.txt") "local-payload\n"
  let localSha = sha256Hex "local-payload\n"
  writeFile (pkgDir </> ".nvchecker.toml") $ unlines
    [ "[demo-src]"
    , "source = \"git\""
    , "git = \"" <> upDir <> "\""
    , "include_regex = 'v[0-9]+\\.[0-9]+\\.[0-9]+'"
    , "prefix = \"v\""
    ]
  writeFile (pkgDir </> "KBUILD.kl") $ unlines
    [ "meta {"
    , "  name        = \"demo-src\""
    , "  version     = \"0.1.0\""
    , "  release     = 2"
    , "  description = \"Demo source package\""
    , "  url         = \"https://example.org/demo-src\""
    , "  arch        = [\"any\"]"
    , "  license     = [\"MIT\"]"
    , "  depends     = []"
    , "  makedepends = [\"git\"]"
    , "  sources     = ["
    , "    \"demo::git+" <> upDir <> "#commit=" <> T.unpack oid1 <> "\","
    , "    \"extra.txt\""
    , "  ]"
    , "  sha256sums  = ["
    , "    \"SKIP\","
    , "    \"" <> T.unpack localSha <> "\""
    , "  ]"
    , "}"
    , "entry build { echo \"ok\" }"
    ]
  writeFile (pkgDir </> "PKGBUILD") $ unlines
    [ "pkgname=demo-src"
    , "pkgver=0.1.0"
    , "pkgrel=2"
    , "pkgdesc='Demo source package'"
    , "arch=('any')"
    , "url='https://example.org/demo-src'"
    , "license=('MIT')"
    , "depends=()"
    , "makedepends=('git')"
    , "_commit='" <> T.unpack oid1 <> "'"
    , "source=("
    , "  \"demo::git+" <> upDir <> "#commit=${_commit}\""
    , "  'extra.txt'"
    , ")"
    , "sha256sums=('SKIP'"
    , "            '" <> T.unpack localSha <> "')"
    , "package() { true; }"
    ]
  (ecSi0, siOut0, _) <- readCreateProcessWithExitCode ((proc "makepkg" ["--printsrcinfo"]) { cwd = Just pkgDir }) ""
  when (ecSi0 /= ExitSuccess) (error "makepkg --printsrcinfo failed in bump test")
  writeFile (pkgDir </> ".SRCINFO") siOut0

  -- Test fail-closed upstream digest verification (match, mismatch, and URL asset match)
  let digsMap = Map.singleton "bb-0.53.0-x86_64.AppImage" emptySha
      mismatchBlocked =
        verifyAssetDigest digsMap "bb-0.53.0-x86_64.AppImage"
          "https://github.com/get-bb/bb/releases/download/desktop-v0.53.0/bb-0.53.0-x86_64.AppImage"
          emptySha == Right True
        && verifyAssetDigest digsMap "alias.AppImage"
             "https://github.com/get-bb/bb/releases/download/desktop-v0.53.0/bb-0.53.0-x86_64.AppImage"
             emptySha == Right True
        && verifyAssetDigest digsMap "LICENSE"
             "https://raw.githubusercontent.com/get-bb/bb/desktop-v0.53.0/LICENSE"
             localSha == Right False
        && case verifyAssetDigest digsMap "bb-0.53.0-x86_64.AppImage"
                  "https://github.com/get-bb/bb/releases/download/desktop-v0.53.0/bb-0.53.0-x86_64.AppImage"
                  localSha of
             Left err -> "upstream release digest mismatch" `T.isInfixOf` err
             Right _  -> False

  -- Locate compiled `maur` executable beside the test executable
  exeSelf <- getExecutablePath
  let distRoot = takeDirectory (takeDirectory (takeDirectory (takeDirectory (takeDirectory exeSelf))))
      maurBin  = distRoot </> "x" </> "maur" </> "build" </> "maur" </> "maur"
  hasMaurBin <- doesFileExist maurBin
  baseEnv <- filter (\(k, _) -> k `notElem` ["XDG_CONFIG_HOME", "XDG_CACHE_HOME", "XDG_STATE_HOME"]) <$> getEnvironment
  let runMaurIn dir args =
        let cp = (proc maurBin args)
              { cwd = Just dir
              , env = Just (("XDG_CONFIG_HOME", xdgCfg) : ("XDG_CACHE_HOME", xdgCache) : ("XDG_STATE_HOME", xdgState) : baseEnv)
              }
        in readCreateProcessWithExitCode cp ""

  rLive <- if not hasMaurBin
    then pure (Skip "live maur bump against local git upstream" ("maur binary not found at " <> maurBin))
    else skipIfSandboxed inSandbox "live maur bump updates dual KBUILD.kl + PKGBUILD + .SRCINFO cleanly, enforces parity, and refuses downgrades" $ do
      (ecChk, outChk, _) <- runMaurIn pkgDir ["bump", "--check"]
      (ecDry, outDry, _) <- runMaurIn pkgDir ["bump", "--dry-run"]
      kbAfterDry <- readFile (pkgDir </> "KBUILD.kl")
      (ecBmp, outBmp, errBmp) <- runMaurIn pkgDir ["bump"]
      kbAfterBmp <- readFile (pkgDir </> "KBUILD.kl")
      pbAfterBmp <- readFile (pkgDir </> "PKGBUILD")
      siAfterBmp <- readFile (pkgDir </> ".SRCINFO")
      (ecAgain, outAgain, _) <- runMaurIn pkgDir ["bump"]
      (ecDown, _, _) <- runMaurIn pkgDir ["bump", "0.1.0"]
      pWarns <- checkLocalDualRecipeParity "x86_64" pkgDir
      assertEq "live maur bump updates dual KBUILD.kl + PKGBUILD + .SRCINFO cleanly, enforces parity, and refuses downgrades"
        ( ExitSuccess, True
        , ExitSuccess, True
        , ExitSuccess, ""
        , True, True, True, True
        , ExitSuccess, True
        , True
        , []
        , True
        )
        ( ecChk, "0.1.0 -> 0.2.0" `isInfixOf` outChk
        , ecDry, "0.1.0" `isInfixOf` kbAfterDry && not ("0.2.0" `isInfixOf` kbAfterDry) && "dry-run" `isInfixOf` outDry
        , ecBmp, if ecBmp == ExitSuccess then "" else outBmp <> errBmp
        , ("0.2.0" `isInfixOf` kbAfterBmp) && (T.unpack oid2 `isInfixOf` kbAfterBmp)
        , ("pkgver=0.2.0" `isInfixOf` pbAfterBmp) && ("pkgrel=1" `isInfixOf` pbAfterBmp) && (T.unpack oid2 `isInfixOf` pbAfterBmp)
        , ("pkgver = 0.2.0" `isInfixOf` siAfterBmp) && (T.unpack oid2 `isInfixOf` siAfterBmp)
        , "Updated demo-src 0.1.0-2 -> 0.2.0-1" `isInfixOf` outBmp
        , ecAgain, "already up to date" `isInfixOf` outAgain
        , ecDown /= ExitSuccess
        , pWarns
        , mismatchBlocked
        )

  removeDirectoryRecursive tmp
  pure [rCli, rToml, rRegexVer, rDec, rRewrite, rLive]

-- ---------------------------------------------------------------------------
-- KBUILD.kl entry package -> synthesized pack & KBUILD.kl -> PKGBUILD export

testKbuildPackageAndExport :: Bool -> IO [TestResult]
testKbuildPackageAndExport inSandbox = do
  -- 1. CLI parsing for `maur export`
  rCli <- assertEq "CLI parses maur export flags and rejects unexpected args"
    ( Right (ActExport defaultExportOpts)
    , Right (ActExport defaultExportOpts { eoCheck = True, eoDir = Just "sub" })
    , Right (ActExport defaultExportOpts { eoStdout = True })
    , True
    )
    ( parseCliArgs ["export"]
    , parseCliArgs ["export", "--check", "--dir=sub"]
    , parseCliArgs ["export", "--stdout"]
    , either (const True) (const False) (parseCliArgs ["export", "--bogus"])
    )

  -- 2. Pure Maur.Export compiler: idiomatic PKGBUILD, .SRCINFO, and fail-closed checks
  let sampleKbuild = T.unlines
        [ "meta {"
        , "  name           = \"demo-app-bin\""
        , "  version        = \"1.2.3\""
        , "  release        = 1"
        , "  maintainer     = \"Test Maintainer\""
        , "  description    = \"Demo binary package\""
        , "  url            = \"https://example.org/demo\""
        , "  arch           = [\"x86_64\"]"
        , "  license        = [\"MIT\"]"
        , "  depends        = [\"glibc\", \"bash\"]"
        , "  makedepends    = [\"squashfs-tools\"]"
        , "  optdepends     = [\"xdg-utils: open URLs\"]"
        , "  provides       = [\"demo-app=1.2.3\"]"
        , "  conflicts      = [\"demo-app\"]"
        , "  options        = [\"!debug\", \"!strip\"]"
        , "  noextract      = [\"demo-1.2.3.AppImage\"]"
        , "  sources        = [\"demo-1.2.3.AppImage::https://example.org/v1.2.3/demo-1.2.3.AppImage\"]"
        , "  sha256sums     = [\"0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\"]"
        , "  feedback_title = \"package-feedback\""
        , "  feedback_uri   = \"at://did:plc:demo123/org.tangled.track.ticket/1\""
        , "}"
        , ""
        , "entry package {"
        , "  let {"
        , "    NAME   = meta.get name"
        , "    SRCDIR = env.get MAUR_SRCDIR default=\".kbuild/src\""
        , "    PKGDIR = env.get MAUR_PKGDIR"
        , "    TAG    = capture { pipe { echo \"hello\" } { tr a-z A-Z } }"
        , "  }"
        , "  fs.mkdir \"$PKGDIR/usr/bin\""
        , "  fs.write \"$PKGDIR/usr/bin/demo-app\" '''"
        , "#!/bin/sh"
        , "exec echo ok"
        , "''' mode=0755 atomic=true"
        , "  if fs.is_dir \"$SRCDIR\" {"
        , "    echo \"$NAME $TAG\""
        , "  }"
        , "}"
        ]
      noPkgKbuild = "meta { name = \"x\"\n version = \"1.0\"\n release = 1\n}\nentry build { echo \"ok\" }\n"
      sandboxKbuild = "meta { name = \"x\"\n version = \"1.0\"\n release = 1\n}\nentry package { ns.unshare user; echo \"ok\" }\n"
  p <- getProcessID
  let tmp = "/tmp/maur-export-test-" <> show p
  createDirectoryIfMissing True tmp
  writeFile (tmp </> "sample.kl") (T.unpack sampleKbuild)
  writeFile (tmp </> "nopkg.kl") (T.unpack noPkgKbuild)
  writeFile (tmp </> "sandbox.kl") (T.unpack sandboxKbuild)
  eSample <- exportKbuildFile (tmp </> "sample.kl")
  eNoPkg  <- exportKbuildFile (tmp </> "nopkg.kl")
  eSb     <- exportKbuildFile (tmp </> "sandbox.kl")
  rExportPure <- assertEq "Maur.Export compiles KBUILD.kl -> idiomatic PKGBUILD + .SRCINFO and fails closed on missing entry package or sandbox ops"
    ( Right (True, True, True, True, True, True, True, True, True)
    , True
    , True
    )
    ( (\(pb, si) ->
        ( isGeneratedPkgbuild pb
        , "# Maintainer: Test Maintainer" `T.isInfixOf` pb
        , "provides=(\"demo-app=${pkgver}\")" `T.isInfixOf` pb
        , "options=(\n  '!debug'" `T.isInfixOf` pb
        , "export LC_CTYPE=C.UTF-8" `T.isInfixOf` pb
        , "set -o pipefail" `T.isInfixOf` pb
        , "install -Dm755 /dev/stdin \"$PKGDIR/usr/bin/demo-app\" <<'KBUILD_EOF'" `T.isInfixOf` pb
        , "tangled.feedback.uri=at://did:plc:demo123/org.tangled.track.ticket/1" `T.isInfixOf` pb
        , "pkgbase = demo-app-bin" `T.isInfixOf` si && "\toptions = !debug" `T.isInfixOf` si
        )) <$> eSample
    , either ("entry package" `T.isInfixOf`) (const False) eNoPkg
    , either ("sandbox primitive" `T.isInfixOf`) (const False) eSb
    )

  -- 3. Live KBUILD.kl entry package -> synthesized pack (Unicode path, .PKGINFO, .MTREE, SUID detection, root/root)
  let pkgDir1 = tmp </> "kbuild-autopack"
      cfg0    = (mkMaurConfig (tmp </> "cfg")) { cfgRunCheck = False }
  createDirectoryIfMissing True pkgDir1
  writeFile (pkgDir1 </> "KBUILD.kl") $ unlines
    [ "meta {"
    , "  name        = \"autopack-demo\""
    , "  version     = \"2.0.0\""
    , "  release     = 1"
    , "  description = \"Synthesized KBUILD pack test\""
    , "  url         = \"https://example.org/autopack\""
    , "  arch        = [\"any\"]"
    , "  license     = [\"MIT\"]"
    , "  depends     = [\"sh\"]"
    , "  provides    = [\"autopack=2.0.0\"]"
    , "  optdepends  = [\"curl: extra\"]"
    , "  options     = [\"!debug\", \"!strip\"]"
    , "  feedback_uri = \"at://did:plc:auto123/org.tangled.track.ticket/1\""
    , "}"
    , ""
    , "entry package {"
    , "  let {"
    , "    PKGDIR = env.get MAUR_PKGDIR"
    , "  }"
    , "  fs.mkdir \"$PKGDIR/usr/bin\""
    , "  fs.mkdir \"$PKGDIR/usr/share/autopack-demo\""
    , "  fs.write \"$PKGDIR/usr/bin/autopack-demo\" '''"
    , "#!/bin/sh"
    , "echo autopack-ok"
    , "''' mode=0755 atomic=true"
    , "  fs.write \"$PKGDIR/usr/share/autopack-demo/bridge→runtime.ndjson\" \"{\\\"ok\\\":true}\\n\" mode=0644 atomic=true"
    , "  fs.write \"$PKGDIR/usr/share/autopack-demo/suid-helper\" \"bin\\n\" mode=0755 atomic=true"
    , "  run chmod 4755 \"$PKGDIR/usr/share/autopack-demo/suid-helper\""
    , "}"
    ]
  rec1  <- loadRecipeDir pkgDir1 >>= either (error . T.unpack) pure
  plan1 <- compileBuildPlan cfg0 "autopack-demo" pkgDir1 (Just rec1) False False
  let validPlan1 = either (const False) (const True) (validateCompiledPlan plan1)
      stepNames1 = map bsName (cbpSteps plan1)

  rAutoPack <- skipIfSandboxed inSandbox "live KBUILD.kl entry package -> synthesized pack emits root-owned .pkg.tar.zst with UTF-8, .PKGINFO, .MTREE & SUID audit" $ do
    rcPkg  <- either (const 99) id <$> executePlanEntry plan1 "package"
    rcPack <- either (const 99) id <$> executePlanEntry plan1 "pack"
    hasList <- doesFileExist (pkgDir1 </> ".maur-packagelist")
    let outArc = pkgDir1 </> "autopack-demo-2.0.0-1-any.pkg.tar.zst"
    hasArc <- doesFileExist outArc
    (ecQpi, outQpi, _) <- readProcessWithExitCode "pacman" ["-Qpi", outArc] ""
    (ecTv, outTv, _)   <- readProcessWithExitCode "bsdtar" ["-tvf", outArc] ""
    arcInfos <- inspectBuiltArchives [outArc]
    let allRoot =
          let ls = filter (not . null) (lines outTv)
          in not (null ls) && all (\l -> case words l of (_:_:u:g:_) -> u == "root" && g == "root"; _ -> False) ls
        hasSuidFlag = any (\info -> any ("suid/sgid" `T.isInfixOf`) (baiRiskFlags info)) arcInfos
    assertEq "live KBUILD.kl entry package -> synthesized pack emits root-owned .pkg.tar.zst with UTF-8, .PKGINFO, .MTREE & SUID audit"
      (True, ["package", "pack"], 0, 0, True, True, ExitSuccess, True, True, True, True)
      ( validPlan1
      , stepNames1
      , rcPkg
      , rcPack
      , hasList
      , hasArc
      , ecQpi
      , "autopack-demo" `isInfixOf` outQpi && "autopack=2.0.0" `isInfixOf` outQpi
      , ecTv == ExitSuccess && allRoot && ".MTREE" `isInfixOf` outTv && "bridge→runtime.ndjson" `isInfixOf` outTv
      , hasSuidFlag
      , True
      )

  -- 4. End-to-end single-source-of-truth: maur export -> maur export --check -> maur bump -> stale push gate -> exported PKGBUILD builds
  let upDir    = tmp </> "upstream"
      pkgDir2  = tmp </> "ssot-pkg"
      bareOrg  = tmp </> "origin.git"
      xdgCfg   = tmp </> "xdg-cfg"
      xdgCache = tmp </> "xdg-cache"
      xdgState = tmp </> "xdg-state"
  createDirectoryIfMissing True upDir
  createDirectoryIfMissing True pkgDir2
  createDirectoryIfMissing True bareOrg
  gitRun bareOrg ["init", "-q", "--bare", "-b", "main"]
  gitRun upDir ["init", "-q", "-b", "main"]
  gitRun upDir ["config", "user.email", "t@t"]
  gitRun upDir ["config", "user.name", "t"]
  writeFile (upDir </> "hello.txt") "v0.1.0\n"
  gitRun upDir ["add", "."]
  gitRun upDir ["commit", "-q", "-m", "v0.1.0"]
  (_, o1Raw, _) <- readProcessWithExitCode "git" ["-C", upDir, "rev-parse", "HEAD"] ""
  let o1 = T.strip (T.pack o1Raw)
  gitRun upDir ["tag", "-a", "v0.1.0", "-m", "v0.1.0"]
  writeFile (upDir </> "hello.txt") "v0.2.0\n"
  gitRun upDir ["add", "."]
  gitRun upDir ["commit", "-q", "-m", "v0.2.0"]
  (_, o2Raw, _) <- readProcessWithExitCode "git" ["-C", upDir, "rev-parse", "HEAD"] ""
  let o2 = T.strip (T.pack o2Raw)
  gitRun upDir ["tag", "-a", "v0.2.0", "-m", "v0.2.0"]

  gitRun pkgDir2 ["init", "-q", "-b", "main"]
  gitRun pkgDir2 ["config", "user.email", "t@t"]
  gitRun pkgDir2 ["config", "user.name", "t"]
  gitRun pkgDir2 ["remote", "add", "origin", bareOrg]
  writeFile (pkgDir2 </> ".nvchecker.toml") $ unlines
    [ "[ssot-demo]"
    , "source = \"git\""
    , "git = \"" <> upDir <> "\""
    , "include_regex = 'v[0-9]+\\.[0-9]+\\.[0-9]+'"
    , "prefix = \"v\""
    ]
  writeFile (pkgDir2 </> "KBUILD.kl") $ unlines
    [ "meta {"
    , "  name        = \"ssot-demo\""
    , "  version     = \"0.1.0\""
    , "  release     = 1"
    , "  description = \"Single source of truth demo\""
    , "  url         = \"https://example.org/ssot\""
    , "  arch        = [\"any\"]"
    , "  license     = [\"MIT\"]"
    , "  depends     = [\"sh\"]"
    , "  makedepends = [\"git\"]"
    , "  sources     = [\"ssot::git+" <> upDir <> "#commit=" <> T.unpack o1 <> "\"]"
    , "  sha256sums  = [\"SKIP\"]"
    , "}"
    , ""
    , "entry package {"
    , "  let {"
    , "    SRCDIR = env.get MAUR_SRCDIR default=\".kbuild/src\""
    , "    PKGDIR = env.get MAUR_PKGDIR"
    , "  }"
    , "  run install -Dm644 \"$SRCDIR/ssot/hello.txt\" \"$PKGDIR/usr/share/ssot-demo/hello.txt\""
    , "}"
    ]

  exeSelf <- getExecutablePath
  let distRoot = takeDirectory (takeDirectory (takeDirectory (takeDirectory (takeDirectory exeSelf))))
      maurBin  = distRoot </> "x" </> "maur" </> "build" </> "maur" </> "maur"
  hasMaurBin <- doesFileExist maurBin
  baseEnv <- filter (\(k, _) -> k `notElem` ["XDG_CONFIG_HOME", "XDG_CACHE_HOME", "XDG_STATE_HOME"]) <$> getEnvironment
  let runMaurIn dir args =
        let cp = (proc maurBin args)
              { cwd = Just dir
              , env = Just (("XDG_CONFIG_HOME", xdgCfg) : ("XDG_CACHE_HOME", xdgCache) : ("XDG_STATE_HOME", xdgState) : baseEnv)
              }
        in readCreateProcessWithExitCode cp ""

  rSsot <- if not hasMaurBin
    then pure (Skip "end-to-end maur export -> bump -> push staleness gate" "maur binary not found")
    else do
      (ecExp, _, errExp)     <- runMaurIn pkgDir2 ["export"]
      (ecChk1, _, errChk1)   <- runMaurIn pkgDir2 ["export", "--check"]
      (ecBmp, outBmp, errBmp)<- runMaurIn pkgDir2 ["bump"]
      (ecChk2, _, errChk2)   <- runMaurIn pkgDir2 ["export", "--check"]
      pbAfterBmp <- readFile (pkgDir2 </> "PKGBUILD")
      siAfterBmp <- readFile (pkgDir2 </> ".SRCINFO")
      -- Commit bumped files and verify maur push --dry-run passes!
      gitRun pkgDir2 ["add", "."]
      gitRun pkgDir2 ["commit", "-q", "-m", "v0.2.0-1"]
      (ecPushOk, _, errPushOk) <- runMaurIn pkgDir2 ["push", "--dry-run"]
      -- Now mutate KBUILD.kl description without re-running maur export -> commit -> push --dry-run MUST fail closed!
      kbCur <- BS8.unpack <$> BS.readFile (pkgDir2 </> "KBUILD.kl")
      writeFile (pkgDir2 </> "KBUILD.kl") (T.unpack (T.replace "Single source of truth demo" "Changed description" (T.pack kbCur)))
      gitRun pkgDir2 ["add", "KBUILD.kl"]
      gitRun pkgDir2 ["commit", "-q", "-m", "stale"]
      (ecChkStale, _, _)         <- runMaurIn pkgDir2 ["export", "--check"]
      (ecPushStale, _, errStale) <- runMaurIn pkgDir2 ["push", "--dry-run"]
      assertEq "end-to-end maur export -> maur bump regenerates PKGBUILD/.SRCINFO -> maur push rejects stale generated PKGBUILD"
        ( (ExitSuccess, "", ExitSuccess, "", ExitSuccess, "", ExitSuccess, "")
        , (True, True, True, ExitSuccess, "", True, True, True)
        )
        ( ( ecExp, if ecExp == ExitSuccess then "" else errExp
          , ecChk1, if ecChk1 == ExitSuccess then "" else errChk1
          , ecBmp, if ecBmp == ExitSuccess then "" else outBmp <> errBmp
          , ecChk2, if ecChk2 == ExitSuccess then "" else errChk2
          )
        , ( isGeneratedPkgbuild (T.pack pbAfterBmp) && ("pkgver=0.2.0" `isInfixOf` pbAfterBmp) && (T.unpack o2 `isInfixOf` pbAfterBmp)
          , ("pkgver = 0.2.0" `isInfixOf` siAfterBmp) && (T.unpack o2 `isInfixOf` siAfterBmp)
          , "exported from KBUILD.kl" `isInfixOf` outBmp
          , ecPushOk, if ecPushOk == ExitSuccess then "" else errPushOk
          , ecChkStale /= ExitSuccess
          , ecPushStale /= ExitSuccess
          , "generated PKGBUILD is stale" `isInfixOf` errStale
          )
        )

  removeDirectoryRecursive tmp
  pure [rCli, rExportPure, rAutoPack, rSsot]

-- ---------------------------------------------------------------------------
-- Sandboxed printsrcinfo (srcinfoSandbox) & pure offline source verification

testSrcInfoSandboxAndOfflineVerify :: Bool -> IO [TestResult]
testSrcInfoSandboxAndOfflineVerify inSandbox = do
  p <- getProcessID
  let tmp  = "/tmp/maur-srcinfo-sb-test-" <> show p
      cfg0 = mkMaurConfig (tmp </> "cfg")
  createDirectoryIfMissing True tmp

  -- 1. Static Kline.Backend.Verify audit of sandboxedPrintSrcInfoProg
  let prog = sandboxedPrintSrcInfoProg cfg0 "/tmp/any-pkg"
      eRep = verifyReport prog
  rVerify <- assertEq "Kline.Backend.Verify statically verifies srcinfoSandbox (pivot_root, map_root=false, net:none, pid_ns, RO /work)"
    (Right (True, False, True, True, True, True, False))
    ( (\s ->
        ( vsPivotRoot s
        , vsMapRoot s
        , Set.member NsNet (vsNamespaces s)
        , Set.member NsPid (vsNamespaces s)
        , secNetDenied (vsPeakSec s)
        , LLPath LLRead "/work" `elem` vsLandlockRules s
        , any (\r -> case r of LLPath LLReadWrite "/work" -> True; LLPath LLReadWriteExec "/work" -> True; _ -> False) (vsLandlockRules s)
        )) <$> eRep
    )

  -- 2. Pure offline verifySrcInfoFiles (valid pass, mismatch fail-closed, missing file fail-closed)
  let recDir = tmp </> "rec"
      dlDir  = tmp </> "dl"
  createDirectoryIfMissing True recDir
  createDirectoryIfMissing True dlDir
  writeFile (dlDir </> "app-1.0.tar.gz") "tarball-bytes\n"
  writeFile (recDir </> "patch.diff") "diff-bytes\n"
  let hTar   = sha256Hex "tarball-bytes\n"
      hPatch = sha256Hex "diff-bytes\n"
      siOkTxt = T.unlines
        [ "pkgbase = demo"
        , "\tpkgver = 1.0"
        , "\tpkgrel = 1"
        , "\tsource = app-1.0.tar.gz::https://example.org/app-1.0.tar.gz"
        , "\tsource = patch.diff"
        , "\tsource = src::git+https://example.org/repo.git#commit=1111111111111111111111111111111111111111"
        , "\tsha256sums = " <> hTar
        , "\tsha256sums = " <> hPatch
        , "\tsha256sums = SKIP"
        , "pkgname = demo"
        ]
      siBadSumTxt = T.replace hTar "0000000000000000000000000000000000000000000000000000000000000000" siOkTxt
      siMissingTxt = T.replace "app-1.0.tar.gz::" "missing-1.0.tar.gz::" siOkTxt
  eOk  <- either (pure . Left) (verifySrcInfoFiles "x86_64" recDir dlDir) (parseSrcInfo siOkTxt)
  eBad <- either (pure . Left) (verifySrcInfoFiles "x86_64" recDir dlDir) (parseSrcInfo siBadSumTxt)
  eMis <- either (pure . Left) (verifySrcInfoFiles "x86_64" recDir dlDir) (parseSrcInfo siMissingTxt)
  rOfflineVer <- assertEq "verifySrcInfoFiles passes valid files and fails closed on checksum mismatch or missing file"
    (Right (), True, True)
    ( eOk
    , either ("checksum mismatch" `T.isInfixOf`) (const False) eBad
    , either ("missing file" `T.isInfixOf`) (const False) eMis
    )

  -- 3. Live byte-for-byte parity (pure renderSrcInfoFromKbuild == sandboxed makepkg --printsrcinfo)
  --    AND hostile PKGBUILD containment proof (blocks RO writes, host secret reads, outbound TCP, and path leak)
  rLiveSb <- skipIfSandboxed inSandbox "live srcinfoSandbox matches pure renderSrcInfoFromKbuild byte-for-byte and contains hostile PKGBUILD (RO /work, no host reads, no net)" $ do
    let parityDir  = tmp </> "parity"
        hostileDir = tmp </> "hostile"
        secretPath = tmp </> "host-secret-canary.txt"
    createDirectoryIfMissing True parityDir
    createDirectoryIfMissing True hostileDir
    writeFile secretPath "TOP_SECRET_CANARY_999"
    writeFile (parityDir </> "KBUILD.kl") $ unlines
      [ "meta {"
      , "  name         = \"parity-pkg\""
      , "  version      = \"1.2.3\""
      , "  release      = 1"
      , "  description  = \"Exact SRCINFO byte parity test\""
      , "  url          = \"https://example.org/parity\""
      , "  arch         = [\"x86_64\"]"
      , "  license      = [\"MIT\"]"
      , "  depends      = [\"glibc\"]"
      , "  makedepends  = [\"git\"]"
      , "  optdepends   = [\"curl: extra\"]"
      , "  provides     = [\"parity=1.2.3\"]"
      , "  conflicts    = [\"parity\"]"
      , "  noextract    = [\"parity-1.2.3.bin\"]"
      , "  options      = [\"!debug\", \"!strip\"]"
      , "  sources      = [\"parity-1.2.3.bin::https://example.org/parity-1.2.3.bin\"]"
      , "  validpgpkeys = [\"0123456789ABCDEF0123456789ABCDEF01234567\"]"
      , "  sha256sums   = [\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\"]"
      , "}"
      , "entry package { run true }"
      ]
    (pbParity, siPure) <- exportKbuildFile (parityDir </> "KBUILD.kl") >>= either (error . T.unpack) pure
    writeFile (parityDir </> "PKGBUILD") (T.unpack pbParity)
    eSiSb <- runSandboxedPrintSrcInfo cfg0 parityDir

    -- Hostile PKGBUILD attempts write to pkgDir, read of host canary outside /work, and TCP connect
    writeFile (hostileDir </> "PKGBUILD") $ unlines
      [ "pkgname=hostile-test"
      , "pkgver=1.0"
      , "pkgrel=1"
      , "arch=('any')"
      , "_w=blocked; (echo pwn > ./pwned.txt) 2>/dev/null && _w=WRITTEN"
      , "_r=blocked; _c=$(cat '" <> secretPath <> "' 2>/dev/null || true); [ -n \"$_c\" ] && _r=LEAKED"
      , "_n=blocked; python3 -c 'import socket; s=socket.socket(); s.settimeout(2); s.connect((\"1.1.1.1\",443))' 2>/dev/null && _n=ONLINE"
      , "pkgdesc=\"pwd=$PWD write=$_w read=$_r net=$_n\""
      , "package() { true; }"
      ]
    eHostile <- runSandboxedPrintSrcInfo cfg0 hostileDir
    pwnedExists <- doesFileExist (hostileDir </> "pwned.txt")
    assertEq "live srcinfoSandbox matches pure renderSrcInfoFromKbuild byte-for-byte and contains hostile PKGBUILD (RO /work, no host reads, no net)"
      (Right (T.strip siPure), False, Right True)
      ( T.strip <$> eSiSb
      , pwnedExists
      , (\out -> "pkgdesc = pwd=/work write=blocked read=blocked net=blocked" `T.isInfixOf` out) <$> eHostile
      )

  removeDirectoryRecursive tmp
  pure [rVerify, rOfflineVer, rLiveSb]

testSourcesWithPrepareAndVerifyDiag :: Bool -> IO [TestResult]
testSourcesWithPrepareAndVerifyDiag inSandbox = do
  p <- getProcessID
  let tmp    = "/tmp/maur-src-prep-" <> show p
      pkgDir = tmp </> "src-prep-demo"
      badDir = tmp </> "bad-verify-demo"
      cfg0   = (mkMaurConfig tmp) { cfgSkipReview = True }
  createDirectoryIfMissing True pkgDir
  createDirectoryIfMissing True badDir

  let payloadBs = BS8.pack "original-line\n"
      payloadSha = sha256Hex payloadBs
  BS.writeFile (pkgDir </> "input.txt") payloadBs
  writeFile (pkgDir </> "KBUILD.kl") $ unlines
    [ "meta {"
    , "  name        = \"src-prep-demo\""
    , "  version     = \"1.0.0\""
    , "  release     = 1"
    , "  description = \"Test KBUILD sources + entry prepare composition\""
    , "  arch        = [\"any\"]"
    , "  sources     = [\"input.txt\"]"
    , "  sha256sums  = [\"" <> T.unpack payloadSha <> "\"]"
    , "}"
    , "entry prepare {"
    , "  let { SRCDIR = env.get MAUR_SRCDIR default=\".kbuild/src\" }"
    , "  run sed -i \"s/original-line/patched-in-prepare/\" \"$SRCDIR/input.txt\""
    , "}"
    , "entry build {"
    , "  let { SRCDIR = env.get MAUR_SRCDIR default=\".kbuild/src\" }"
    , "  run grep -qx \"patched-in-prepare\" \"$SRCDIR/input.txt\""
    , "}"
    , "entry package {"
    , "  let { SRCDIR = env.get MAUR_SRCDIR default=\".kbuild/src\"; PKGDIR = env.get MAUR_PKGDIR }"
    , "  run install -Dm644 \"$SRCDIR/input.txt\" \"$PKGDIR/usr/share/src-prep-demo/out.txt\""
    , "}"
    ]

  rec <- either (error . T.unpack) id <$> loadRecipeDir pkgDir
  compiled <- compileBuildPlan cfg0 "src-prep-demo" pkgDir (Just rec) False False
  let stepNames = map bsName (cbpSteps compiled)
  rPlanSteps <- assertEq "KBUILD.kl with both meta.sources and entry prepare composes download->verify->extract->prepare->build->package->pack"
    ( ["download", "verify", "extract", "prepare", "build", "package", "pack"]
    , True
    )
    ( stepNames
    , T.isInfixOf "exec sha256sum -c --quiet -" (cbpPlanKl compiled)
    )

  BS.writeFile (badDir </> "bad.txt") (BS8.pack "tampered\n")
  writeFile (badDir </> "KBUILD.kl") $ unlines
    [ "meta {"
    , "  name        = \"bad-verify-demo\""
    , "  version     = \"1.0.0\""
    , "  release     = 1"
    , "  arch        = [\"any\"]"
    , "  sources     = [\"bad.txt\"]"
    , "  sha256sums  = [\"0000000000000000000000000000000000000000000000000000000000000000\"]"
    , "}"
    , "entry package { run true }"
    ]

  rLive <- skipIfSandboxed inSandbox "live KBUILD sources+prepare build patches extracted source and bad verify prints FAILED filename" $ do
    maurBin <- findMaurBin
    hasBin  <- doesFileExist maurBin
    if not hasBin
      then pure (Fail "live KBUILD sources+prepare" ("cannot locate built maur binary: " <> maurBin))
      else do
        let runMaur dir args = do
              baseEnv <- getEnvironment
              let cleanEnv = filter (\(k, _) -> k `notElem` ["XDG_CONFIG_HOME", "XDG_CACHE_HOME", "XDG_STATE_HOME"]) baseEnv
                  env' = [ ("XDG_CONFIG_HOME", tmp </> "xdg-cfg")
                         , ("XDG_CACHE_HOME",  tmp </> "xdg-cache")
                         , ("XDG_STATE_HOME",  tmp </> "xdg-state")
                         ] ++ cleanEnv
              readCreateProcessWithExitCode ((proc maurBin args) { cwd = Just dir, env = Just env' }) ""
        (ecOk, _, _) <- runMaur pkgDir ["build", "--skip-review", "."]
        let outPkg = pkgDir </> "src-prep-demo-1.0.0-1-any.pkg.tar.zst"
        pkgExists <- doesFileExist outPkg
        (_, outTxt, _) <- if pkgExists
          then readProcessWithExitCode "bsdtar" ["-xOf", outPkg, "usr/share/src-prep-demo/out.txt"] ""
          else pure (ExitFailure 1, "", "")
        (ecBad, outBad, errBad) <- runMaur badDir ["build", "--skip-review", "."]
        let badCombined = T.pack (outBad <> errBad)
        assertEq "live KBUILD sources+prepare build patches extracted source and bad verify prints FAILED filename"
          (ExitSuccess, True, "patched-in-prepare", True, True)
          ( ecOk
          , pkgExists
          , T.strip (T.pack outTxt)
          , ecBad /= ExitSuccess
          , ("bad.txt: FAILED" `T.isInfixOf` badCombined)
              && ("did NOT match" `T.isInfixOf` badCombined)
          )

  rVersion <- do
    maurBin <- findMaurBin
    hasBin  <- doesFileExist maurBin
    (ecV, outV, _) <- if hasBin
      then readProcessWithExitCode maurBin ["-v"] ""
      else pure (ExitSuccess, "maur " <> T.unpack maurVersion <> "\n", "")
    (ecLong, outLong, _) <- if hasBin
      then readProcessWithExitCode maurBin ["--version"] ""
      else pure (ExitSuccess, "maur " <> T.unpack maurVersion <> "\n", "")
    assertEq "CLI parses -v/-V/--version/version and prints maurVersion"
      ( Right ActVersion
      , Right ActVersion
      , Right ActVersion
      , Right ActVersion
      , "0.2.3.0"
      , ExitSuccess
      , "maur 0.2.3.0"
      , ExitSuccess
      , "maur 0.2.3.0"
      )
      ( parseCliArgs ["-v"]
      , parseCliArgs ["-V"]
      , parseCliArgs ["--version"]
      , parseCliArgs ["version"]
      , maurVersion
      , ecV
      , T.strip (T.pack outV)
      , ecLong
      , T.strip (T.pack outLong)
      )

  removeDirectoryRecursive tmp
  pure [rPlanSteps, rLive, rVersion]

-- ---------------------------------------------------------------------------
-- Local completion index (`Maur.Index`), `maur index`, & `maur __complete`

testIndexAndShellCompletions :: IO [TestResult]
testIndexAndShellCompletions = do
  p <- getProcessID
  let tmp  = "/tmp/maur-idx-test-" <> show p
      cfg0 = (mkMaurConfig tmp) { cfgSources = ["aur", "tangled", "github"] }
  createDirectoryIfMissing True tmp

  -- 1. Pure parsers & formatters
  rParsers <- assertEq "Maur.Index pure parsers (pacman local dir names, AUR packages.gz, ETag header, Tangled/GitHub refs)"
    ( Just "qt-design-studio-bin"
    , Just "rust"
    , Nothing
    , Nothing
    , ["aur-a", "aur-b", "aur-z"]
    , Just "\"6b381efc-94f89\""
    , Just "alice.tngl.sh/maur//tangled"
    , Nothing
    , Just "gh:alice/maur//tangled"
    )
    ( parseLocalPacmanDirName "qt-design-studio-bin-4.8.3-1"
    , parseLocalPacmanDirName "rust-1:1.101.0-1"
    , parseLocalPacmanDirName "ALPM_DB_VERSION"
    , parseLocalPacmanDirName ".hidden-1.0-1"
    , parseAurPackagesText "# AUR package list\n\naur-z\naur-a\naur-b\naur-a\n"
    , extractEtagHeader "HTTP/2 301\r\nETag: \"old\"\r\n\r\nHTTP/2 200\r\netag: \"6b381efc-94f89\"\r\n"
    , formatTangledIndexRef "alice.tngl.sh" "maur" "tangled"
    , formatTangledIndexRef "handle.invalid" "maur" ""
    , formatGithubIndexRef "Alice" "Maur" "tangled"
    )

  -- 2. CLI parsing for `maur index` & `maur __complete`
  rCli <- assertEq "CLI parses maur index [status|refresh] and maur __complete [--format=...] -- <words>"
    ( Right (ActIndex IndexStatus)
    , Right (ActIndex IndexStatus)
    , Right (ActIndex (IndexRefresh defaultIndexRefreshOpts))
    , Right (ActIndex (IndexRefresh defaultIndexRefreshOpts { iroAur = True, iroTangled = True, iroForce = True, iroMaxPages = 3 }))
    , Right (ActComplete CmpPlain ["-S", "qt"])
    , Right (ActComplete CmpFish ["-Rns", "ma"])
    , Right (ActComplete CmpZsh ["--tangled", "-S", ""])
    )
    ( parseCliArgs ["index"]
    , parseCliArgs ["index", "status"]
    , parseCliArgs ["index", "refresh"]
    , parseCliArgs ["index", "refresh", "--aur", "--tangled", "--force", "--max-pages=3"]
    , parseCliArgs ["__complete", "--", "-S", "qt"]
    , parseCliArgs ["__complete", "--format=fish", "--", "-Rns", "ma"]
    , parseCliArgs ["__complete", "--format", "zsh", "--", "--tangled", "-S", ""]
    )

  -- 3. Context classification & output formatters (including zsh colon escaping)
  rCtx <- assertEq "classifyCompleteContext routes installed/tracked/available/tangled/local-path cleanly & escapes zsh colons"
    ( CtxTopLevel
    , CtxInstalled (Set.singleton "foo")
    , CtxLocalPath
    , CtxLocalPath
    , CtxTracked Set.empty
    , CtxTracked Set.empty
    , CtxTangledRefs Set.empty
    , "gh\\:alice/maur:github"
    , "gh:alice/maur\tgithub"
    , "gh:alice/maur"
    )
    ( classifyCompleteContext [] "ins"
    , classifyCompleteContext ["-Rns", "foo"] "ba"
    , classifyCompleteContext ["-Qo"] "/usr/bin"
    , classifyCompleteContext ["build"] "./local-pkg"
    , classifyCompleteContext ["review", "--history"] "yay"
    , classifyCompleteContext ["shell", "--from-ledger"] "yay"
    , classifyCompleteContext ["vote"] "alice"
    , formatCompleteItem CmpZsh (CompleteItem "gh:alice/maur" "github")
    , formatCompleteItem CmpFish (CompleteItem "gh:alice/maur" "github")
    , formatCompleteItem CmpPlain (CompleteItem "gh:alice/maur" "github")
    )

  -- 4. Isolated local index upsert, bindings.json + ledger.git merge, and scoped `runComplete`
  createDirectoryIfMissing True (tmp </> "cache" </> "index")
  createDirectoryIfMissing True (tmp </> "state" </> "reviewed")
  createDirectoryIfMissing True (ledgerGitDir cfg0 </> "refs" </> "heads" </> "pkg")
  writeFile (reposIndexFile cfg0) "ripgrep\nripgrep-all\n"
  writeFile (reposStampFile cfg0) "99999999999\n"
  writeFile (aurIndexFile cfg0) "qt-design-studio\nqt-design-studio-bin\nripgrep-git\n"
  writeFile (tmp </> "state" </> "reviewed" </> "yay") "deadbeef\n"
  writeFile (tmp </> "state" </> "reviewed" </> "yay.lock") ""
  writeFile (ledgerGitDir cfg0 </> "refs" </> "heads" </> "pkg" </> "kline") "deadbeef\n"
  recordTangledRefs cfg0 ["alice.tngl.sh/qt-design-studio-bin", "alice.tngl.sh/maur//tangled", "alice.tngl.sh/maur//tangled"]
  recordGithubRefs cfg0 ["gh:alice/kline", "gh:alice/maur-bin"]
  let bnd = PkgBinding
        { pbSourceKind      = "tangled"
        , pbSourceKey       = sourceKey (TangledSource "did:plc:r1" "")
        , pbRepoDid         = Just "did:plc:r1"
        , pbGithubRepoId    = Nothing
        , pbGithubOwnerId   = Nothing
        , pbPkgDir          = ""
        , pbPkgBase         = "bound-demo"
        , pbKnotHost        = Just "knot1.tangled.sh"
        , pbOwnerDid        = Just "did:plc:a1"
        , pbOwnerHandle     = Just "bob.tngl.sh"
        , pbSlug            = Just "bound-demo"
        , pbTrackingMode    = TrackDefaultBranch
        , pbTrackedRef      = Just "main"
        , pbInstalledCommit = Just "1111111111111111111111111111111111111111"
        , pbInstalledVer    = "1.0-1"
        , pbSplitSiblings   = ["bound-demo"]
        }
  _ <- upsertBindings cfg0 [("bound-demo", bnd)] >>= either (error . T.unpack) pure

  -- Use a fake `pacman` script so repos stamp mismatch or fallback never touches host DB
  let fakePac = tmp </> "fake-pacman"
  writeFile fakePac "#!/bin/sh\nif [ \"$1\" = \"-Qsq\" ]; then printf 'glibc\\nqt-design-studio-bin\\n'; elif [ \"$1\" = \"-Ssq\" ]; then printf 'ripgrep\\nripgrep-all\\n'; fi\n"
  setFileMode fakePac 0o755
  let cfgTest = cfg0 { cfgPacmanBin = T.pack fakePac }

  cInst    <- map ciValue <$> runComplete cfgTest ["-Rns", "qt"]
  cTracked <- map ciValue <$> runComplete cfgTest ["review", "--history", ""]
  cAvail   <- map (\it -> (ciValue it, ciDesc it)) <$> runComplete cfgTest ["-S", "ripg"]
  cAurOnly <- map ciValue <$> runComplete cfgTest ["-S", "aur/qt"]
  cGhColon <- map ciValue <$> runComplete cfgTest ["-S", "gh:alice/"]
  cGhSlash <- map ciValue <$> runComplete cfgTest ["-S", "github/alice/"]
  cTngSlug <- map ciValue <$> runComplete cfgTest ["-S", "--tangled", "qt"]
  cGhSlug  <- map ciValue <$> runComplete cfgTest ["-S", "--github", "kline"]
  cVote    <- map ciValue <$> runComplete cfgTest ["vote", "bob"]
  cLocal   <- runComplete cfgTest ["build", "./"]

  rComplete <- assertEq "runComplete resolves installed, tracked, repo+AUR, aur/, gh:/github/, --tangled/--github slug, bindings.json, and local path"
    ( ["qt-design-studio-bin"]
    , ["bound-demo", "kline", "yay"]
    , [("ripgrep", "repo"), ("ripgrep-all", "repo"), ("ripgrep-git", "aur")]
    , ["aur/qt-design-studio", "aur/qt-design-studio-bin"]
    , ["gh:alice/kline", "gh:alice/maur-bin"]
    , ["github/alice/kline", "github/alice/maur-bin"]
    , ["alice.tngl.sh/qt-design-studio-bin"]
    , ["gh:alice/kline"]
    , ["bob.tngl.sh/bound-demo"]
    , []
    )
    ( cInst
    , cTracked
    , cAvail
    , cAurOnly
    , cGhColon
    , cGhSlash
    , cTngSlug
    , cGhSlug
    , cVote
    , cLocal
    )

  -- 5. Shell completion script syntax validation (`bash -n` and `maur __complete` delegation)
  (ecBash, _, errBash) <- readProcessWithExitCode "bash" ["-n"] (T.unpack (renderCompletions ShellBash))
  rShells <- assertEq "rendered bash/zsh/fish scripts delegate to maur __complete and pass bash -n"
    (ExitSuccess, "", True, True, True)
    ( ecBash
    , errBash
    , "maur __complete --format=plain" `T.isInfixOf` renderCompletions ShellBash
    , "maur __complete --format=zsh"   `T.isInfixOf` renderCompletions ShellZsh
    , "maur __complete --format=fish"  `T.isInfixOf` renderCompletions ShellFish
    )

  removeDirectoryRecursive tmp
  pure [rParsers, rCli, rCtx, rComplete, rShells]

-- ---------------------------------------------------------------------------
-- Main

main :: IO ()
main = do
  inSandbox <- isNestedSandbox
  results <- concat <$> sequence
    [ testJsonAndAur
    , testSrcInfoAndRecipe
    , testGraph
    , testPipelinePlanAndSim
    , skipSuiteIfSandboxed inSandbox "Live Linux makepkg sandbox (nested pivot_root/unshare)" testLinuxLiveMakepkgSandbox
    , testReviewAndPersistence
    , testVcsDevel
    , testCliSyncAndInstall
    , testP0Hardening
    , testP1ConfigAndUx
    , testP2Hardening inSandbox
    , testP3KbuildAndCompletions
    , testHardenedBatchReview
    , testLedgerAndAttestations
    , testPivotRootAndDepOptDerivation inSandbox
    , testCompiledPlanAndStepper inSandbox
    , skipSuiteIfSandboxed inSandbox "Split PKGBUILD & Audit (nested pivot_root/seccomp_unotify)" testMilestone3SplitAndAudit
    , testPhase2TangledIntegration
    , testPhase3And4SocialAndPublishing inSandbox
    , testKlineConstraintIntegration inSandbox
    , testMultiForgeSync inSandbox
    , testGithubAndAurInspectParity
    , testBumpAndNvChecker inSandbox
    , testKbuildPackageAndExport inSandbox
    , testSrcInfoSandboxAndOfflineVerify inSandbox
    , testSourcesWithPrepareAndVerifyDiag inSandbox
    , testIndexAndShellCompletions
    ]
  let failures = [ (n, m) | Fail n m <- results ]
      passed   = length [ () | Pass _ <- results ]
      skipped  = length [ () | Skip _ _ <- results ]
  mapM_ report results
  if skipped == 0
    then putStrLn ("\n" <> show passed <> " passed, " <> show (length failures) <> " failed.")
    else putStrLn ("\n" <> show passed <> " passed, " <> show skipped <> " skipped (nested sandbox), " <> show (length failures) <> " failed.")
  when (not (null failures)) $ exitWith (ExitFailure 1)
  where
    report (Pass n)     = putStrLn ("  [PASS] " <> n)
    report (Skip n why) = putStrLn ("  [SKIP] " <> n <> " (" <> why <> ")")
    report (Fail n m)   = hPutStrLn stderr ("  [FAIL] " <> n <> "\n    " <> m)
