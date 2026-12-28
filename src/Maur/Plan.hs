-- | Canonical executable @plan.kl@ compiler, zero-@makepkg@/zero-@fakeroot@
-- @PKGBUILD@ step splitter, runtime @seccomp_unotify@ capability denial capture,
-- per-package capability persistence, built-archive security inspection,
-- ledger @plan_delta@ differ, and interactive @--step@ build stepper.
module Maur.Plan
  ( BuildStep (..)
  , CompiledBuildPlan (..)
  , canPureSplitSrcInfo
  , hasPkgbuildFunc
  , hasPkgbuildPrepare
  , applyPkgCaps
  , updatePkgCaps
  , grantCapCommand
  , compileBuildPlan
  , diffCompiledPlans
  , hasPlanCapWidening
  , validateCompiledPlan
  , verifyCompiledPlan
  , executePlanEntry
  , executePlanEntryAudited
  , enterPlanStepRepl
  , enterRawPlanKlRepl
  , stepPlanEntryOps
  , diagnoseStepFailure
  , runCompiledSteps
  , inspectBuiltArchives
  , summarizeMtreeDiff
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM_, when)
import Data.ByteString qualified as BS
import Data.List (find, isPrefixOf, isSuffixOf, nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getHomeDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose, hFlush, hIsEOF, hIsTerminalDevice, hSetBinaryMode, stderr, stdin, stdout)
import System.Posix.Types (Fd (..))
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, waitForProcess)

import Kline
import Kline.Backend.Plan (Plan, renderMetaBlock, renderModulePlan, renderPlan)
import Kline.Backend.Posix (AuditEvent (..), runPosixAudited)
import Kline.Backend.Verify
  ( CapDelta (..)
  , CapDiffKind (..)
  , VerifySummary (..)
  , diffVerifySummaries
  , verifyReport
  )
import Kline.Frontend.Check (CheckedClosed (..), CheckedModule (..), CheckedOpen (..), CheckedVal (..), SecState (..), checkModule, selectEntry)
import Kline.Frontend.Lower (lowerScript)
import Kline.Frontend.Meta (Meta, MetaVal (..), metaTextList)
import Kline.Frontend.Parser (parseScript)
import Kline.Frontend.Span (formatDiag)
import Kline.Repl (ReplConfig (..), StepConfig (..), defaultReplConfig, defaultStepConfig, extractSetupPrefix, runRepl, runStep)

import Maur.Config
  ( MaurConfig (..)
  , SandboxPolicy (..)
  , SharedCache (..)
  , applyConfigMeta
  , effectiveSandboxFor
  , expandHomePrefix
  , loadConfigFile
  , maurVersion
  , pkgCapsFile
  )
import Maur.Crypto (sha256Hex)
import Maur.Kbuild (GitRef (..), SourceSpec (..), parseSourceSpec)
import Maur.Ledger (BuildStepTrace (..), BuiltArchiveInfo (..))
import Maur.Pipeline
  ( stageBuildIn
  , stageCheckIn
  , stageFetch
  , stageInstallIn
  , stagePackIn
  , stagePackageIn
  , stagePrepareIn
  , stageReview
  )
import Maur.Recipe
  ( Recipe (..)
  , recipeKindLabel
  , recipeNoExtract
  , recipeSha256Sums
  , recipeSources
  , recipeVersion
  )
import Maur.Sandbox (buildSandbox, packageSandbox, prepareSandbox, stageEnvPrefix, tidyPackSandbox)
import Maur.SrcInfo (ChecksumAlgo (..), SrcInfo (..), checksumCmd, effectiveSourceEntries)

-- | One self-contained, capability-bounded step inside a compiled @plan.kl@.
data BuildStep = BuildStep
  { bsName    :: !Text   -- ^ Entry name (e.g. @"fetch"@, @"review"@, @"download"@, @"verify"@, @"extract"@, @"build"@, @"package"@, @"tidy"@, @"pack"@)
  , bsSummary :: !Text   -- ^ Short human-readable summary
  , bsCaps    :: ![Text] -- ^ Compact capability badges (e.g. @["pivot_root", "net:none", "rx:/opt/rocm"]@)
  , bsSha256  :: !Text   -- ^ FIPS 180-4 SHA-256 of this step's canonical @.kl@ assembly
  , bsSource  :: !Text   -- ^ Canonical @.kl@ assembly of this step alone
  }
  deriving (Eq, Show)

-- | Full canonical multi-entry @plan.kl@ compiled for one package build.
data CompiledBuildPlan = CompiledBuildPlan
  { cbpBase       :: !Text
  , cbpVersion    :: !Text
  , cbpKind       :: !Text
  , cbpSteps      :: ![BuildStep]
  , cbpPlanKl     :: !Text -- ^ Full parseable multi-entry @plan.kl@
  , cbpPlanSha256 :: !Text -- ^ SHA-256 of 'cbpPlanKl'
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Per-package persisted capability overrides ($XDG_STATE_HOME/maur/caps/<base>.kl)

applyPkgCaps :: MaurConfig -> Text -> IO (Either Text MaurConfig)
applyPkgCaps cfg pkgBase = do
  let path = pkgCapsFile cfg pkgBase
  exists <- doesFileExist path
  if not exists
    then pure (Right cfg)
    else do
      home <- getHomeDirectory
      eMeta <- loadConfigFile path
      pure ((\m -> applyConfigMeta home m cfg) <$> eMeta)

updatePkgCaps :: MaurConfig -> Text -> (Meta -> Meta) -> IO (Either Text ())
updatePkgCaps cfg pkgBase f = do
  let path = pkgCapsFile cfg pkgBase
  eCur <- loadConfigFile path
  case eCur of
    Left err -> pure (Left err)
    Right curMeta -> do
      let nextMeta = f curMeta
      createDirectoryIfMissing True (takeDirectory path)
      TIO.writeFile path (renderMetaBlock nextMeta)
      pure (Right ())

grantCapCommand :: FilePath -> Text -> Meta -> Either Text Meta
grantCapCommand home rawCmd m =
  case T.words (T.strip rawCmd) of
    ["+net"] ->
      Right (Map.insert "offline_build" (MetaBool False) m)
    ["+rustup"] ->
      Right (Map.insert "rustup_home" (MetaStr "~/.rustup") m)
    ["+cargo"] ->
      Right (Map.insert "cargo_home" (MetaStr "~/.cargo") m)
    ["+ccache"] ->
      Right (Map.insert "ccache_dir" (MetaStr "~/.cache/ccache") m)
    ["+gomod"] ->
      Right (Map.insert "gomodcache" (MetaStr "~/go/pkg/mod") m)
    ["+rx", p] ->
      let expanded = T.pack (expandHomePrefix home p)
          cur      = fromMaybe [] (metaTextList "sandbox_rx" m)
      in Right (Map.insert "sandbox_rx" (MetaList (map MetaStr (nub (cur ++ [expanded])))) m)
    ["+ro", p] ->
      let expanded = T.pack (expandHomePrefix home p)
          cur      = fromMaybe [] (metaTextList "sandbox_ro" m)
      in Right (Map.insert "sandbox_ro" (MetaList (map MetaStr (nub (cur ++ [expanded])))) m)
    _ ->
      Left "unknown grant (use: +net, +rustup, +cargo, +ccache, +gomod, +rx <path>, +ro <path>)"

-- ---------------------------------------------------------------------------
-- Pure .SRCINFO / PKGBUILD inspection helpers

canPureSplitSrcInfo :: Text -> SrcInfo -> Bool
canPureSplitSrcInfo arch si =
  let entries = effectiveSourceEntries arch si
      rawUrls = map fst entries
      hasSig  = any isSigUrl rawUrls
      allOk   = all isSupportedUrl rawUrls
  in allOk && not (not (null (siValidPgpKeys si)) && hasSig)
  where
    isSigUrl raw =
      let clean = fst (T.breakOn "?" (fst (T.breakOn "#" raw)))
      in any (`T.isSuffixOf` clean) [".sig", ".asc", ".sign"]

    isSupportedUrl raw =
      let body = case T.breakOn "::" (T.strip raw) of
            (a, rest) | not (T.null rest) && not ("://" `T.isInfixOf` a) -> T.drop 2 rest
            _ -> T.strip raw
      in "http://" `T.isPrefixOf` body
           || "https://" `T.isPrefixOf` body
           || "git+http://" `T.isPrefixOf` body
           || "git+https://" `T.isPrefixOf` body
           || "git+ssh://" `T.isPrefixOf` body
           || not ("://" `T.isInfixOf` body)

hasPkgbuildFunc :: FilePath -> Text -> IO Bool
hasPkgbuildFunc workDir fnName = do
  let pb = workDir </> "PKGBUILD"
  ex <- doesFileExist pb
  if not ex
    then pure False
    else do
      txt <- TE.decodeUtf8Lenient <$> BS.readFile pb
      pure (any isFnLine (T.lines txt))
  where
    isFnLine raw =
      let l = T.stripStart raw
      in (fnName <> "()") `T.isPrefixOf` l
           || (fnName <> " ()") `T.isPrefixOf` l
           || ("function " <> fnName) `T.isPrefixOf` l

hasPkgbuildPrepare :: FilePath -> IO Bool
hasPkgbuildPrepare workDir = hasPkgbuildFunc workDir "prepare"

-- ---------------------------------------------------------------------------
-- Pure zero-bash kline source steps: download, verify, extract

sourceOnlySandbox :: KlineOpen r => MaurConfig -> Text -> FilePath -> Bool -> Prefix r
sourceOnlySandbox cfg pkgBase workDir allowNet =
  let sp0 = cfgSandbox cfg
      sp1 = sp0
        { spOfflineBuild       = not allowNet
        , spAllowNetBuildGlobs = []
        , spAutoOptPaths       = []
        , spExtraRxPaths       = []
        , spExtraRoPaths       = []
        , spSharedCaches       = []
        , spTmpfsBuild         = Nothing
        }
      cfg1 = cfg { cfgSandbox = sp1 }
  in if allowNet
       then prepareSandbox cfg1 workDir
       else buildSandbox cfg1 pkgBase workDir

pureDownloadStep
  :: KlineTerm r
  => MaurConfig
  -> Text
  -> FilePath
  -> [(Text, [(ChecksumAlgo, Text)])]
  -> Closed r
pureDownloadStep cfg pkgBase workDir entries =
  let specs = map (parseSourceSpec . fst) entries
      body = closed $ do
        cd (lit (T.pack workDir))
        mapM_ dlOne specs
        exit 0
  in prefix (stageEnvPrefix cfg "download" pkgBase workDir) $
       prefix (sourceOnlySandbox cfg pkgBase workDir True) body
  where
    dlOne = \case
      SrcHttp fname url -> do
        let dest = lit (T.pack (workDir </> T.unpack fname))
            part = lit (T.pack (workDir </> (T.unpack fname <> ".part")))
        guard $ closed $
          branchTail
            (CondIsFile dest)
            (closed (exit 0))
            (closed $ do
              guard (closed (exec (lit "curl") [ArgVal (lit "-fsSL"), ArgVal (lit "-o"), ArgVal part, ArgVal (lit url)]))
              exec (lit "mv") [ArgVal (lit "-f"), ArgVal part, ArgVal dest])
      SrcGit dirName url _ref -> do
        let mirrorDir = lit (T.pack (workDir </> T.unpack dirName))
        guard $ closed $
          branchTail
            (CondIsDir mirrorDir)
            (closed $ do
              cd mirrorDir
              exec (lit "git") [ArgVal (lit "fetch"), ArgVal (lit "--all"), ArgVal (lit "-p"), ArgVal (lit "--quiet")])
            (closed (exec (lit "git") [ArgVal (lit "clone"), ArgVal (lit "--mirror"), ArgVal (lit "--quiet"), ArgVal (lit url), ArgVal mirrorDir]))
      SrcLocal _ ->
        pure ()

pureVerifyStep
  :: KlineTerm r
  => MaurConfig
  -> Text
  -> FilePath
  -> [(Text, [(ChecksumAlgo, Text)])]
  -> Closed r
pureVerifyStep cfg pkgBase workDir entries =
  let checks =
        [ (algo, h, workDir </> T.unpack fname)
        | (rawSrc, sums) <- entries
        , Just fname <- [sourceLocalFile (parseSourceSpec rawSrc)]
        , (algo, h) <- sums
        , not (T.null h)
        , T.toUpper h /= "SKIP"
        ]
      body = closed $ do
        cd (lit (T.pack workDir))
        mapM_ verifyOne checks
        exit 0
  in prefix (stageEnvPrefix cfg "verify" pkgBase workDir) $
       prefix (sourceOnlySandbox cfg pkgBase workDir False) body
  where
    sourceLocalFile = \case
      SrcHttp fn _  -> Just fn
      SrcLocal fn   -> Just fn
      SrcGit {}     -> Nothing

    verifyOne (algo, h, fpath) =
      guard $ closed $ do
        fdHeredoc (Fd 0) (lit (h <> "  " <> T.pack fpath <> "\n"))
        exec (lit (checksumCmd algo)) [ArgVal (lit "-c"), ArgVal (lit "--quiet"), ArgVal (lit "-")]

pureExtractStep
  :: KlineTerm r
  => MaurConfig
  -> Text
  -> FilePath
  -> FilePath
  -> [Text]
  -> [(Text, [(ChecksumAlgo, Text)])]
  -> Closed r
pureExtractStep cfg pkgBase workDir srcDir noExtracts entries =
  let noExSet = Set.fromList noExtracts
      specs   = map (parseSourceSpec . fst) entries
      body = closed $ do
        guard (closed (exec (lit "rm") [ArgVal (lit "-rf"), ArgVal (lit (T.pack srcDir))]))
        fsMkdir (lit (T.pack srcDir))
        mapM_ (extractOne noExSet) specs
        exit 0
  in prefix (stageEnvPrefix cfg "extract" pkgBase workDir) $
       prefix (sourceOnlySandbox cfg pkgBase workDir False) body
  where
    extractOne noExSet = \case
      SrcHttp fname _ -> linkAndMaybeUntar noExSet fname
      SrcLocal fname  -> linkAndMaybeUntar noExSet fname
      SrcGit dirName _ ref -> do
        let mirrorDir = lit (T.pack (workDir </> T.unpack dirName))
            checkoutD = lit (T.pack (srcDir </> T.unpack dirName))
        guard $ closed $
          branchTail
            (CondIsDir checkoutD)
            (closed (exit 0))
            (closed $ do
              guard (closed (exec (lit "git") [ArgVal (lit "clone"), ArgVal (lit "--quiet"), ArgVal mirrorDir, ArgVal checkoutD]))
              cd checkoutD
              checkoutRef ref)

    linkAndMaybeUntar noExSet fname = do
      let srcFile = lit (T.pack (workDir </> T.unpack fname))
          dstLink = lit (T.pack (srcDir </> T.unpack fname))
      guard (closed (exec (lit "ln") [ArgVal (lit "-sf"), ArgVal srcFile, ArgVal dstLink]))
      when (not (Set.member fname noExSet) && isExtractable (T.unpack fname)) $
        guard (closed (exec (lit "bsdtar") [ArgVal (lit "-C"), ArgVal (lit (T.pack srcDir)), ArgVal (lit "-xf"), ArgVal srcFile]))

    checkoutRef GitHead       = exit 0
    checkoutRef (GitCommit c) = exec (lit "git") [ArgVal (lit "checkout"), ArgVal (lit "--quiet"), ArgVal (lit c)]
    checkoutRef (GitTag t)    = exec (lit "git") [ArgVal (lit "checkout"), ArgVal (lit "--quiet"), ArgVal (lit ("tags/" <> t))]
    checkoutRef (GitBranch b) = exec (lit "git") [ArgVal (lit "checkout"), ArgVal (lit "--quiet"), ArgVal (lit ("origin/" <> b))]

    isExtractable fn =
      any (`isSuffixOf` fn)
        [ ".tar.gz", ".tgz", ".tar.xz", ".txz", ".tar.zst", ".tzst"
        , ".tar.bz2", ".tbz2", ".tar.lz", ".tar", ".zip", ".deb", ".rpm", ".7z"
        ]

-- ---------------------------------------------------------------------------
-- Modular split PKGBUILD steps reusing /usr/share/makepkg (zero makepkg, zero fakeroot!)

pkgbuildLibPrelude :: Text
pkgbuildLibPrelude = T.intercalate "; "
  [ "shopt -s extglob"
  , "export MAKEPKG_LIBRARY=/usr/share/makepkg"
  , "export startdir=\"$MAUR_WORKDIR\" srcdir=\"$MAUR_WORKDIR/src\" pkgdirbase=\"$MAUR_WORKDIR/pkg\" PKGDEST=\"$MAUR_WORKDIR\" BUILDDIR=\"${BUILDDIR:-$MAUR_WORKDIR}\" BUILDFILE=\"$MAUR_WORKDIR/PKGBUILD\""
  , "export NPROC=\"$(nproc 2>/dev/null || echo 1)\""
  , "type gettext >/dev/null 2>&1 || gettext() { printf \"%s\" \"$1\"; }"
  , "source \"$MAKEPKG_LIBRARY/util.sh\" || exit $?"
  , "load_makepkg_config || exit $?"
  , "cd \"$startdir\" || exit $?"
  , "source ./PKGBUILD || exit $?"
  , "pkgbase=\"${pkgbase:-${pkgname[0]}}\""
  , "if [ -r \"$startdir/.maur-pkgver\" ]; then pkgver=\"$(cat \"$startdir/.maur-pkgver\")\"; fi"
  , "run_pkgfunc() { local _fn=\"$1\" _bs=\"$BASH_SUBSHELL\"; local -; set -eE; trap '_rc=$?; trap - ERR; (( BASH_SUBSHELL == _bs )) && error \"A failure occurred in %s().\" \"$_fn\"; exit \"$_rc\"' ERR; cd \"$srcdir\"; \"$_fn\"; trap - ERR; }"
  ]

prepHomeDir :: KlineOpen r => FilePath -> Bool -> Kline p r ()
prepHomeDir workDir withGnupg =
  let isoHome = workDir </> ".home"
      dirs =
        [ isoHome </> ".cache"
        , isoHome </> ".config"
        ] ++ [isoHome </> ".gnupg" | withGnupg]
  in mapM_ (fsMkdir . lit . T.pack) dirs

pkgbuildPrepareOnlyStep :: KlineTerm r => MaurConfig -> Text -> FilePath -> Closed r
pkgbuildPrepareOnlyStep cfg pkgBase workDir =
  let script = pkgbuildLibPrelude <> "; "
        <> "if declare -F prepare >/dev/null; then msg \"Starting prepare()...\"; run_pkgfunc prepare; fi"
      body = closed $ do
        prepHomeDir workDir True
        cd (lit (T.pack workDir))
        exec (lit "/bin/bash") [ArgVal (lit "-c"), ArgVal (lit script)]
  in prefix (stageEnvPrefix cfg "prepare" pkgBase workDir) $
       prefix (prepareSandbox cfg workDir) body

pkgbuildBuildStep :: KlineTerm r => MaurConfig -> Text -> FilePath -> Closed r
pkgbuildBuildStep cfg pkgBase workDir =
  let script = pkgbuildLibPrelude <> "; " <> T.intercalate "; "
        [ "source \"$MAKEPKG_LIBRARY/buildenv.sh\" || exit $?"
        , "if declare -F pkgver >/dev/null; then _nv=\"$(run_pkgfunc pkgver)\"; _rc=$?; [ \"$_rc\" -eq 0 ] || exit \"$_rc\"; if [ -n \"$_nv\" ]; then printf \"%s\\n\" \"$_nv\" > \"$startdir/.maur-pkgver\"; pkgver=\"$_nv\"; fi; fi"
        , "prepare_buildenv"
        , "if declare -F build >/dev/null; then msg \"Starting build()...\"; run_pkgfunc build; fi"
        ]
      body = closed $ do
        prepHomeDir workDir False
        cd (lit (T.pack workDir))
        exec (lit "/bin/bash") [ArgVal (lit "-c"), ArgVal (lit script)]
  in prefix (stageEnvPrefix cfg "build" pkgBase workDir) $
       prefix (buildSandbox cfg pkgBase workDir) body

pkgbuildCheckStep :: KlineTerm r => MaurConfig -> Text -> FilePath -> Closed r
pkgbuildCheckStep cfg pkgBase workDir =
  let script = pkgbuildLibPrelude <> "; " <> T.intercalate "; "
        [ "source \"$MAKEPKG_LIBRARY/buildenv.sh\" || exit $?"
        , "prepare_buildenv"
        , "if declare -F check >/dev/null; then msg \"Starting check()...\"; run_pkgfunc check; fi"
        ]
      body = closed $ do
        prepHomeDir workDir False
        cd (lit (T.pack workDir))
        exec (lit "/bin/bash") [ArgVal (lit "-c"), ArgVal (lit script)]
  in prefix (stageEnvPrefix cfg "check" pkgBase workDir) $
       prefix (buildSandbox cfg pkgBase workDir) body

pkgbuildPackageStep :: KlineTerm r => MaurConfig -> Text -> FilePath -> Closed r
pkgbuildPackageStep cfg pkgBase workDir =
  let script = pkgbuildLibPrelude <> "; " <> T.intercalate "; "
        [ "if declare -F pkgver >/dev/null && [ ! -r \"$startdir/.maur-pkgver\" ]; then _nv=\"$(run_pkgfunc pkgver)\"; _rc=$?; [ \"$_rc\" -eq 0 ] || exit \"$_rc\"; if [ -n \"$_nv\" ]; then printf \"%s\\n\" \"$_nv\" > \"$startdir/.maur-pkgver\"; pkgver=\"$_nv\"; fi; fi"
        , "rm -rf \"$pkgdirbase\" \"$startdir/.maur-meta\" && mkdir -p \"$pkgdirbase\" \"$startdir/.maur-meta\" || exit $?"
        , "pkgname_all=(\"${pkgname[@]}\")"
        , "pkgtype=pkg; (( ${#pkgname_all[@]} > 1 )) && pkgtype=split"
        , "save_meta() { local _out=\"$1\"; pkgarch=\"$(get_pkg_arch)\" || pkgarch=\"$CARCH\"; : > \"$_out\"; printf \"pkgarch=%q\\npkgtype=%q\\n\" \"$pkgarch\" \"$pkgtype\" >> \"$_out\"; for _v in \"${pkgbuild_schema_package_overrides[@]}\" pkgver pkgrel epoch xdata; do declare -p \"$_v\" 2>/dev/null >> \"$_out\" || true; done; }"
        , "for _p in \"${pkgname_all[@]}\"; do ( pkgname=\"$_p\"; pkgarch=\"$(get_pkg_arch \"$_p\")\" || exit 0; export pkgdir=\"$pkgdirbase/$_p\"; mkdir -p \"$pkgdir\" || exit $?; if declare -F \"package_$_p\" >/dev/null; then msg \"Starting package_$_p()...\"; run_pkgfunc \"package_$_p\"; elif declare -F package >/dev/null; then msg \"Starting package()...\"; run_pkgfunc package; fi; save_meta \"$startdir/.maur-meta/$_p.sh\" ); _rc=$?; [ \"$_rc\" -eq 0 ] || exit \"$_rc\"; done"
        ]
      body = closed $ do
        prepHomeDir workDir False
        cd (lit (T.pack workDir))
        exec (lit "/bin/bash") [ArgVal (lit "-c"), ArgVal (lit script)]
  in prefix (stageEnvPrefix cfg "package" pkgBase workDir) $
       prefix (packageSandbox cfg pkgBase workDir) body

pkgbuildTidyStep :: KlineTerm r => MaurConfig -> Text -> FilePath -> Closed r
pkgbuildTidyStep cfg pkgBase workDir =
  let script = pkgbuildLibPrelude <> "; " <> T.intercalate "; "
        [ "source \"$MAKEPKG_LIBRARY/tidy.sh\" || exit $?"
        , "source \"$MAKEPKG_LIBRARY/lint_package.sh\" || exit $?"
        , "pkgname_all=(\"${pkgname[@]}\")"
        , "for _p in \"${pkgname_all[@]}\"; do [ -d \"$pkgdirbase/$_p\" ] || continue; ( pkgname=\"$_p\"; [ -r \"$startdir/.maur-meta/$_p.sh\" ] && source \"$startdir/.maur-meta/$_p.sh\"; export pkgdir=\"$pkgdirbase/$_p\"; tidy_install; lint_package || exit $? ) || exit $?; done"
        ]
      body = closed $ do
        cd (lit (T.pack workDir))
        exec (lit "/bin/bash") [ArgVal (lit "-c"), ArgVal (lit script)]
  in prefix (stageEnvPrefix cfg "tidy" pkgBase workDir) $
       prefix (tidyPackSandbox cfg workDir) body

pkgbuildPackStep :: KlineTerm r => MaurConfig -> Text -> FilePath -> Closed r
pkgbuildPackStep cfg pkgBase workDir =
  let script = pkgbuildLibPrelude <> "; " <> T.intercalate "; "
        [ "source \"$MAKEPKG_LIBRARY/autodep.sh\" || exit $?"
        , "export SOURCE_DATE_EPOCH=\"${SOURCE_DATE_EPOCH:-$(date +%s)}\""
        , "run_pacman() { " <> cfgPacmanBin cfg <> " \"$@\"; }"
        , "merge_arch_attrs() { local _a _s=(provides conflicts depends replaces optdepends makedepends checkdepends); for _a in \"${_s[@]}\"; do eval \"$_a+=(\\\"\\${${_a}_$CARCH[@]}\\\")\"; done; unset -v \"${_s[@]/%/_$CARCH}\"; }"
        , "write_kv_pair() { local _k=\"$1\"; shift; local _v; for _v in \"$@\"; do [ -n \"$_v\" ] && printf \"%s = %s\\n\" \"$_k\" \"$_v\"; done; }"
        , "list_pkg_files() { ( export LC_COLLATE=C; shopt -s dotglob globstar; printf \"%s\\0\" **/* ); }"
        , "emit_one_pkg() { cd \"$pkgdir\" || return $?; msg \"Creating package \\\"$pkgname\\\"...\"; local _sz=\"$(dirsize)\"; merge_arch_attrs; generate_autodeps; local _fv=\"$(get_full_version)\"; local _spd=\"${pkgdesc//+([[:space:]])/ }\"; _spd=\"${_spd#[[:space:]]}\"; _spd=\"${_spd%[[:space:]]}\"; { printf \"# Generated by maur (kline assembly)\\n\"; write_kv_pair pkgname \"$pkgname\"; write_kv_pair pkgbase \"$pkgbase\"; write_kv_pair xdata \"pkgtype=${pkgtype:-pkg}\" \"${xdata[@]}\"; write_kv_pair pkgver \"$_fv\"; write_kv_pair pkgdesc \"$_spd\"; write_kv_pair url \"$url\"; write_kv_pair builddate \"$SOURCE_DATE_EPOCH\"; write_kv_pair packager \"${PACKAGER:-Unknown Packager}\"; write_kv_pair size \"$_sz\"; write_kv_pair arch \"$pkgarch\"; write_kv_pair license \"${license[@]}\"; write_kv_pair replaces \"${replaces[@]}\"; write_kv_pair group \"${groups[@]}\"; write_kv_pair conflict \"${conflicts[@]}\"; write_kv_pair provides \"${provides[@]}\"; write_kv_pair backup \"${backup[@]}\"; write_kv_pair depend \"${depends[@]}\"; write_kv_pair optdepend \"${optdepends[@]//+([[:space:]])/ }\"; write_kv_pair makedepend \"${makedepends[@]}\"; write_kv_pair checkdepend \"${checkdepends[@]}\"; } > .PKGINFO || return $?; local _pbsum=\"$(sha256sum \"$BUILDFILE\")\"; _pbsum=\"${_pbsum%% *}\"; { write_kv_pair format 2; write_kv_pair pkgname \"$pkgname\"; write_kv_pair pkgbase \"$pkgbase\"; write_kv_pair pkgver \"$_fv\"; write_kv_pair pkgarch \"$pkgarch\"; write_kv_pair pkgbuild_sha256sum \"$_pbsum\"; write_kv_pair packager \"${PACKAGER:-Unknown Packager}\"; write_kv_pair builddate \"$SOURCE_DATE_EPOCH\"; write_kv_pair builddir \"$BUILDDIR\"; write_kv_pair startdir \"$startdir\"; write_kv_pair buildtool maur; write_kv_pair buildtoolver " <> maurVersion <> "; write_kv_pair buildenv \"${BUILDENV[@]}\"; write_kv_pair options \"${OPTIONS[@]}\"; local _inst; mapfile -t _inst < <(LC_ALL=C run_pacman -Qi 2>/dev/null | sed -n \"/^Name /{s/^[^:]*: //;h}; /^Version /{s/^[^:]*: //;H}; /^Architecture /{s/^[^:]*: //;H;g;s/\\n/-/g;p}\"); write_kv_pair installed \"${_inst[@]}\"; } > .BUILDINFO || return $?; if [ -n \"$changelog\" ]; then cp \"$startdir/$changelog\" .CHANGELOG && chmod 644 .CHANGELOG || return $?; fi; if [ -n \"$install\" ]; then cp \"$startdir/$install\" .INSTALL && chmod 644 .INSTALL || return $?; fi; find . -exec touch -h -d \"@$SOURCE_DATE_EPOCH\" {} +; local _pf=\"$PKGDEST/${pkgname}-${_fv}-${pkgarch}${PKGEXT}\"; rm -f \"$_pf\" \"$_pf.sig\"; set -o pipefail; list_pkg_files | LANG=C bsdtar --uid 0 --gid 0 --uname root --gname root -cnf - --format=mtree --options=\"!all,use-set,type,uid,gid,mode,time,size,sha256,link\" --null --files-from - --exclude .MTREE | gzip -c -f -n > .MTREE || return $?; touch -d \"@$SOURCE_DATE_EPOCH\" .MTREE; list_pkg_files | LANG=C bsdtar --uid 0 --gid 0 --uname root --gname root --no-fflags -cnf - --null --files-from - | compress_as \"$PKGEXT\" > \"$_pf\" || return $?; set +o pipefail; printf \"%s\\n\" \"$_pf\" >> \"$startdir/.maur-packagelist\"; }"
        , "rm -f \"$startdir/.maur-packagelist\""
        , "pkgname_all=(\"${pkgname[@]}\")"
        , "for _p in \"${pkgname_all[@]}\"; do [ -d \"$pkgdirbase/$_p\" ] || continue; ( pkgname=\"$_p\"; [ -r \"$startdir/.maur-meta/$_p.sh\" ] && source \"$startdir/.maur-meta/$_p.sh\"; pkgarch=\"${pkgarch:-$(get_pkg_arch \"$_p\")}\"; export pkgdir=\"$pkgdirbase/$_p\"; emit_one_pkg ) || exit $?; done"
        , "if check_option debug y && check_option strip y && [ -d \"$pkgdirbase/$pkgbase-debug/usr/lib/debug\" ] && [ -n \"$(ls -A \"$pkgdirbase/$pkgbase-debug/usr/lib/debug\" 2>/dev/null)\" ]; then ( unset groups depends optdepends provides conflicts replaces backup install changelog; for _p in \"${pkgname_all[@]}\"; do [ \"$_p\" != \"$pkgbase\" ] && provides+=(\"$_p-debug\"); done; pkgdesc=\"Detached debugging symbols for $pkgbase\"; pkgname=\"$pkgbase-debug\"; pkgtype=debug; pkgarch=\"$(get_pkg_arch)\"; export pkgdir=\"$pkgdirbase/$pkgbase-debug\"; emit_one_pkg ) || exit $?; fi"
        ]
      body = closed $ do
        cd (lit (T.pack workDir))
        exec (lit "/bin/bash") [ArgVal (lit "-c"), ArgVal (lit script)]
  in prefix (stageEnvPrefix cfg "pack" pkgBase workDir) $
       prefix (tidyPackSandbox cfg workDir) body

-- ---------------------------------------------------------------------------
-- Plan compilation into canonical multi-entry plan.kl

compileBuildPlan
  :: MaurConfig
  -> Text           -- ^ Package base name
  -> FilePath       -- ^ Package workDir
  -> Maybe Recipe   -- ^ Loaded recipe (if present on disk)
  -> Bool           -- ^ Include @fetch@ + @review@ entries?
  -> Bool           -- ^ Include @install@ entry?
  -> IO CompiledBuildPlan
compileBuildPlan cfg pkgBase workDir mRecipe includeFetch includeInstall = do
  let spEff = effectiveSandboxFor cfg pkgBase
      ver   = maybe "unknown" recipeVersion mRecipe
      kind  = maybe "PKGBUILD" recipeKindLabel mRecipe

  let fetchAndReviewSteps =
        if includeFetch
          then
            [ mkStep "fetch" "Clone/update AUR repository" (stageFetch cfg pkgBase)
            , mkStep "review" "Review diff, plan_delta & optional external reviewer -> ledger.git" (stageReview cfg pkgBase)
            ]
          else []

  prepSteps <- case mRecipe of
    Just (LegacyPkgbuild _ si)
      | canPureSplitSrcInfo (cfgArch cfg) si -> do
          let entries = effectiveSourceEntries (cfgArch cfg) si
              nSrc    = length entries
          hasPrep <- hasPkgbuildPrepare workDir
          let dlStep  = mkStep "download"
                          ("Download " <> T.pack (show nSrc) <> " source(s) via curl/git")
                          (pureDownloadStep cfg pkgBase workDir entries)
              verStep = mkStep "verify"
                          "Verify source checksums via sealed memfd (offline)"
                          (pureVerifyStep cfg pkgBase workDir entries)
              extStep = mkStep "extract"
                          "Link and extract verified sources into src/ (offline)"
                          (pureExtractStep cfg pkgBase workDir (workDir </> "src") (siNoExtract si) entries)
              pSteps  =
                if hasPrep
                  then [mkStep "prepare" "Run PKGBUILD prepare() inside isolated sandbox"
                          (pkgbuildPrepareOnlyStep cfg pkgBase workDir)]
                  else []
          pure ([dlStep, verStep, extStep] ++ pSteps)
    Just r@(NativeKbuild _ cm) ->
      let srcSteps =
            if not (null (recipeSources r))
              then
                let entriesSha256 =
                      [ (s, [(ChkSha256, h)])
                      | (s, h) <- zip (recipeSources r) (recipeSha256Sums r ++ repeat "SKIP")
                      ]
                    nSrc = length entriesSha256
                in [ mkStep "download"
                       ("Download " <> T.pack (show nSrc) <> " KBUILD.kl source(s)")
                       (pureDownloadStep cfg pkgBase workDir entriesSha256)
                   , mkStep "verify"
                       "Verify KBUILD.kl sha256sums via sealed memfd (offline)"
                       (pureVerifyStep cfg pkgBase workDir entriesSha256)
                   , mkStep "extract"
                       "Extract verified sources into .kbuild/src (offline)"
                       (pureExtractStep cfg pkgBase workDir (workDir </> ".kbuild" </> "src") (recipeNoExtract r) entriesSha256)
                   ]
              else []
          prepSteps =
            case selectEntry (Just "prepare") cm of
              Right _ ->
                [ mkStep "prepare" "Run KBUILD.kl entry prepare"
                    (stagePrepareIn cfg pkgBase workDir mRecipe)
                ]
              Left _ -> []
      in pure (srcSteps ++ prepSteps)
    _ ->
      pure [mkStep "prepare" "Prepare sources via makepkg --nobuild"
              (stagePrepareIn cfg pkgBase workDir mRecipe)]

  buildAndPkgSteps <- case mRecipe of
    Just r@(NativeKbuild _ cm) ->
      let hasBuild = either (const False) (const True) (selectEntry (Just "build") cm)
          hasPkg   = either (const False) (const True) (selectEntry (Just "package") cm)
          bSteps   =
            [ mkStep "build" "Run KBUILD.kl entry build"
                (stageBuildIn cfg pkgBase workDir mRecipe)
            | hasBuild || not hasPkg
            ]
          cSteps =
            [ mkStep "check" "Run KBUILD.kl entry check"
                (stageCheckIn cfg pkgBase workDir mRecipe)
            | cfgRunCheck cfg
            , Right _ <- [selectEntry (Just "check") cm]
            ]
          pSteps =
            if hasPkg
              then
                [ mkStep "package" "Run KBUILD.kl entry package into .kbuild/pkg/ (offline, map_root=true)"
                    (stagePackageIn cfg pkgBase workDir r)
                , mkStep "pack" "Synthesize .PKGINFO/.MTREE and pack root-owned .pkg.tar.zst (offline, map_root=true)"
                    (stagePackIn cfg pkgBase workDir r)
                ]
              else []
      in pure (bSteps ++ cSteps ++ pSteps)
    Just (LegacyPkgbuild _ _) -> do
      hasBuild  <- hasPkgbuildFunc workDir "build"
      hasPkgver <- hasPkgbuildFunc workDir "pkgver"
      hasCheck  <- hasPkgbuildFunc workDir "check"
      let netLbl = if spOfflineBuild spEff then "offline" else "online"
          bSteps =
            [ mkStep "build" ("Run PKGBUILD build() via libmakepkg/buildenv (" <> netLbl <> ", map_root=false)")
                (pkgbuildBuildStep cfg pkgBase workDir)
            | hasBuild || hasPkgver
            ]
          cSteps =
            [ mkStep "check" ("Run PKGBUILD check() via libmakepkg/buildenv (" <> netLbl <> ", map_root=false)")
                (pkgbuildCheckStep cfg pkgBase workDir)
            | cfgRunCheck cfg && hasCheck
            ]
          pkgStep = mkStep "package" "Run PKGBUILD package() into pkg/ (offline, map_root=true)"
                      (pkgbuildPackageStep cfg pkgBase workDir)
          tidyStep = mkStep "tidy" "Run libmakepkg tidy_install + lint_package (offline, map_root=true)"
                      (pkgbuildTidyStep cfg pkgBase workDir)
          packStep = mkStep "pack" "Generate .PKGINFO/.BUILDINFO/.MTREE and pack root-owned archive (offline)"
                      (pkgbuildPackStep cfg pkgBase workDir)
      pure (bSteps ++ cSteps ++ [pkgStep, tidyStep, packStep])
    Nothing ->
      pure
        [ mkStep "build" "Compile & package via makepkg --noextract"
            (stageBuildIn cfg pkgBase workDir mRecipe)
        ]

  let instSteps =
        [ mkStep "install" "Install built archive(s) via sudo pacman -U"
            (stageInstallIn cfg pkgBase workDir mRecipe False)
        | includeInstall
        ]

      allPairs = fetchAndReviewSteps ++ prepSteps ++ buildAndPkgSteps ++ instSteps
      steps    = map fst allPairs
      modMeta  = Map.fromList
        [ ("schema",      MetaStr "maur.plan/v1")
        , ("base",        MetaStr pkgBase)
        , ("version",     MetaStr ver)
        , ("recipe_kind", MetaStr kind)
        , ("steps",       MetaList (map (MetaStr . bsName) steps))
        , ("step_caps",   MetaObj (Map.fromList [(bsName s, MetaList (map MetaStr (bsCaps s))) | s <- steps]))
        , ("step_sha256", MetaObj (Map.fromList [(bsName s, MetaStr (bsSha256 s)) | s <- steps]))
        ]
      fullKl = renderModulePlan modMeta [(bsName s, prog) | (s, prog) <- allPairs]
  pure CompiledBuildPlan
    { cbpBase       = pkgBase
    , cbpVersion    = ver
    , cbpKind       = kind
    , cbpSteps      = steps
    , cbpPlanKl     = fullKl
    , cbpPlanSha256 = sha256Hex (TE.encodeUtf8 fullKl)
    }
  where
    mkStep :: Text -> Text -> (forall r. KlineTerm r => Closed r) -> (BuildStep, Closed Plan)
    mkStep nm summary prog =
      let src  = renderPlan prog
          dig  = sha256Hex (TE.encodeUtf8 src)
          caps = either (const []) (summaryToCapTags nm workDir) (verifyReport prog)
      in (BuildStep nm summary caps dig src, prog)

    summaryToCapTags :: Text -> FilePath -> VerifySummary -> [Text]
    summaryToCapTags stepName wDir s
      | stepName == "review"  = ["host:review", "rw:$LEDGER"]
      | stepName == "install" = ["host:pacman-U"]
      | stepName == "fetch"   = ["net:aur", "rw:$CACHE"]
      | otherwise =
          let sec          = vsPeakSec s
              workTxt      = T.pack wDir
              sharedPrefix = T.pack (wDir </> ".home" </> ".shared") <> "/"
              hasPid       = Set.member NsPid (vsNamespaces s)
              isOff        = secNetDenied sec || Set.member NsNet (vsNamespaces s)
              llPaths      = [(acc, p) | LLPath acc p <- vsLandlockRules s]
              extraPaths   =
                [ formatLlTag sharedPrefix acc p
                | (acc, p) <- llPaths
                , p `notElem` ["/usr", "/etc", "/proc", "/sys", "/dev", "/var/lib/pacman", "/tmp", "/run", "/opt", workTxt]
                , not ("/dev/" `T.isPrefixOf` p)
                , not ("/run/" `T.isPrefixOf` p)
                ]
          in nub $
               [ "pivot_root" | vsPivotRoot s ]
                 ++ [ "host_proc" | vsPivotRoot s && not hasPid ]
                 ++ [ "map_root" | vsMapRoot s ]
                 ++ [ if isOff then "net:none" else "net:online" ]
                 ++ [ "rx:/usr" | any (\(_, p) -> p == "/usr") llPaths ]
                 ++ extraPaths
                 ++ [ "rw:$WORKDIR" | any (\(_, p) -> p == workTxt) llPaths ]

    formatLlTag :: Text -> LandlockAccess -> Text -> Text
    formatLlTag sharedPrefix acc p =
      let mode = case acc of
            LLRead          -> "ro:"
            LLReadExec      -> "rx:"
            LLReadWrite     -> "rw:"
            LLReadWriteExec -> "rwx:"
      in case T.stripPrefix sharedPrefix p of
           Just cacheName -> mode <> cacheName
           Nothing        -> mode <> p

-- ---------------------------------------------------------------------------
-- Plan delta & capability widening detection

diffCompiledPlans :: Maybe Text -> CompiledBuildPlan -> [Text]
diffCompiledPlans Nothing _ = []
diffCompiledPlans (Just oldPlanKl) newPlan =
  case parseScript "<prev-plan.kl>" oldPlanKl >>= checkModule of
    Left _ -> ["~ plan.kl (previous plan unparseable; full plan refresh)"]
    Right oldMod ->
      let mNewMod  = either (const Nothing) Just (validateCompiledPlan newPlan)
          oldMeta  = cmMeta oldMod
          oldSteps = fromMaybe (cmEntryOrder oldMod) (metaTextList "steps" oldMeta)
          newSteps = map bsName (cbpSteps newPlan)
          oldCaps  = extractMetaObjLists "step_caps" oldMeta
          oldShas  = extractMetaObjTexts "step_sha256" oldMeta
          oldSet   = Set.fromList oldSteps
          newSet   = Set.fromList newSteps
          addedSteps   = ["+ step " <> s | s <- newSteps, not (Set.member s oldSet)]
          removedSteps = ["- step " <> s | s <- oldSteps, not (Set.member s newSet)]
          perStepDiffs = concatMap (diffOne oldMod mNewMod oldCaps oldShas) (cbpSteps newPlan)
      in addedSteps ++ removedSteps ++ perStepDiffs
  where
    diffOne oldMod mNewMod oldCaps oldShas step =
      let nm = bsName step
      in case (Map.lookup nm oldCaps, Map.lookup nm oldShas) of
           (Nothing, Nothing) -> []
           (mOldC, mOldH) ->
             let oldC = Set.fromList (fromMaybe [] mOldC)
                 newC = Set.fromList (bsCaps step)
                 addC = ["+ step " <> nm <> " cap: " <> c | c <- Set.toAscList (Set.difference newC oldC)]
                 remC = ["- step " <> nm <> " cap: " <> c | c <- Set.toAscList (Set.difference oldC newC)]
                 semDeltas =
                   case (selectEntry (Just nm) oldMod, mNewMod >>= either (const Nothing) Just . selectEntry (Just nm)) of
                     (Right oldEntry, Just newEntry) ->
                       case (verifyReport (lowerScript oldEntry), verifyReport (lowerScript newEntry)) of
                         (Right oSum, Right nSum) -> diffVerifySummaries oSum nSum
                         _                        -> []
                     _ -> []
                 semWide = ["+ step " <> nm <> " cap: " <> cdDesc d | d <- semDeltas, cdKind d == CapWidened]
                 semNarr = ["- step " <> nm <> " cap: " <> cdDesc d | d <- semDeltas, cdKind d == CapNarrowed]
                 semChg  = ["~ step " <> nm <> " (" <> cdDesc d <> ")" | d <- semDeltas, cdKind d == CapChanged]
                 asmChg = case mOldH of
                   Just oh | oh /= bsSha256 step && null addC && null remC && null semDeltas ->
                     ["~ step " <> nm <> " (assembly changed)"]
                   _ -> []
             in nub (addC ++ semWide ++ remC ++ semNarr ++ semChg ++ asmChg)

    extractMetaObjLists key m = case Map.lookup key m of
      Just (MetaObj o) ->
        Map.fromList
          [ (k, xs)
          | (k, MetaList vs) <- Map.toList o
          , Just xs <- [traverse (\case MetaStr s -> Just s; _ -> Nothing) vs]
          ]
      _ -> Map.empty

    extractMetaObjTexts key m = case Map.lookup key m of
      Just (MetaObj o) ->
        Map.fromList [(k, s) | (k, MetaStr s) <- Map.toList o]
      _ -> Map.empty

-- | True when a @plan_delta@ adds a new step or widens capabilities on any
-- existing step (used to force manual @[y/N]@ confirmation even if an external
-- reviewer scored high).
hasPlanCapWidening :: [Text] -> Bool
hasPlanCapWidening = any ("+ step " `T.isPrefixOf`)

-- ---------------------------------------------------------------------------
-- Static validation, audited execution, runtime diagnosis & build stepper

validateCompiledPlan :: CompiledBuildPlan -> Either Text CheckedModule
validateCompiledPlan plan =
  case parseScript ("plan:" <> T.unpack (cbpBase plan) <> ".kl") (cbpPlanKl plan) >>= checkModule of
    Left diag -> Left (formatDiag diag)
    Right cm  -> Right cm

-- | Statically check and run @Kline.Backend.Verify@ across every entry of a
-- compiled @plan.kl@, returning the parsed 'CheckedModule' and per-entry
-- 'VerifySummary' map.
verifyCompiledPlan :: CompiledBuildPlan -> Either Text (CheckedModule, Map.Map Text VerifySummary)
verifyCompiledPlan plan = do
  cm <- validateCompiledPlan plan
  summaries <- traverse verifyOne (Map.toAscList (cmEntries cm))
  Right (cm, Map.fromList summaries)
  where
    verifyOne (nm, entry) =
      case verifyReport (lowerScript entry) of
        Left errs -> Left ("step '" <> nm <> "' failed kline Verify: " <> T.intercalate "; " errs)
        Right s   -> Right (nm, s)

-- | Drop into an interactive @kline@ sandbox REPL pre-loaded with the exact
-- setup prefix of a compiled @plan.kl@ entry (e.g. from @maur build --step@
-- @[d]ebug@ or @maur shell@).
enterPlanStepRepl :: CompiledBuildPlan -> Text -> IO (Either Text Int)
enterPlanStepRepl plan = enterRawPlanKlRepl (cbpBase plan) (cbpPlanKl plan)

-- | Drop into an interactive @kline@ sandbox REPL pre-loaded with the setup
-- prefix of a named entry from any raw @plan.kl@ text (live or from @ledger.git@).
enterRawPlanKlRepl :: Text -> Text -> Text -> IO (Either Text Int)
enterRawPlanKlRepl baseLabel planKl entryName =
  case parseScript "<plan.kl>" planKl >>= checkModule of
    Left d -> pure (Left (formatDiag d))
    Right cm ->
      case selectEntry (Just entryName) cm of
        Left err -> pure (Left err)
        Right (CheckedClosed ops _) -> do
          let (setupOps0, _) = extractSetupPrefix ops
              hasPivot  = any (\case OPivotRoot _ -> True; _ -> False) setupOps0
              hasCdPost = any (\case OCd _ -> True; _ -> False) (dropWhile (\case OPivotRoot _ -> False; _ -> True) setupOps0)
              mWorkDir  = foldr (\op acc -> case op of OEnvSet "MAUR_WORKDIR" (CValLit d) -> Just d; _ -> acc) Nothing setupOps0
              setupOps  = case (hasPivot && not hasCdPost, mWorkDir) of
                (True, Just wd) -> setupOps0 ++ [OCd (CValLit wd)]
                _               -> setupOps0
          case mWorkDir of
            Just wd -> do
              exists <- doesDirectoryExist (T.unpack wd)
              when (not exists) $
                TIO.hPutStrLn stderr
                  ("maur: warning: plan.kl references missing workdir '" <> wd
                    <> "' (inspect with :plan / scope show / :export, or run 'maur fetch " <> baseLabel <> "' to recreate)")
            Nothing -> pure ()
          let cfg = defaultReplConfig
                { rcInitialModule = Just ("<plan.kl:" <> T.unpack baseLabel <> ">", cm)
                , rcInitialScope  = Just (baseLabel <> ":" <> entryName, setupOps)
                , rcBanner        = Just
                    ("==> Interactive kline sandbox shell for " <> baseLabel <> " [entry " <> entryName <> "]"
                      <> " (:step [--ops], :plan, :audit <cmd>, :export, scope show, :quit to return)")
                }
          Right <$> runRepl cfg

-- | Delegate op-level continuation stepping for a compiled @plan.kl@ entry
-- directly to upstream @kline@'s 'runStep' (@--ops@ mode).
stepPlanEntryOps :: CompiledBuildPlan -> Text -> IO (Either Text Int)
stepPlanEntryOps plan entryName =
  case validateCompiledPlan plan of
    Left err -> pure (Left err)
    Right cm ->
      let sc = (defaultStepConfig ("<plan.kl:" <> T.unpack (cbpBase plan) <> ">", cm))
            { scEntries = [entryName]
            , scOpMode  = True
            }
      in Right <$> runStep sc

executeCheckedEntryAudited :: CheckedModule -> Text -> IO (Either Text (Int, [AuditEvent]))
executeCheckedEntryAudited cm stepName =
  case selectEntry (Just stepName) cm of
    Left err      -> pure (Left err)
    Right checked -> Right <$> runPosixAudited [] (lowerScript checked)

executePlanEntryAudited :: CompiledBuildPlan -> Text -> IO (Either Text (Int, [AuditEvent]))
executePlanEntryAudited plan stepName =
  case validateCompiledPlan plan of
    Left err -> pure (Left err)
    Right cm -> executeCheckedEntryAudited cm stepName

executePlanEntry :: CompiledBuildPlan -> Text -> IO (Either Text Int)
executePlanEntry plan stepName = fmap fst <$> executePlanEntryAudited plan stepName

formatAuditEvent :: AuditEvent -> Text
formatAuditEvent (AuditSeccomp sname nr comm) =
  "[kernel] seccomp blocked syscall '" <> sname <> "' (nr=" <> T.pack (show nr) <> ", comm=" <> comm <> ")"
formatAuditEvent (AuditNetConnect comm mAddr) = case mAddr of
  Just a | Just rest <- T.stripPrefix "bind:" a ->
    "[kernel] net:none blocked bind " <> rest <> " (comm=" <> comm <> ")"
  Just a | Just rest <- T.stripPrefix "sendto:" a ->
    "[kernel] net:none blocked sendto " <> rest <> " (comm=" <> comm <> ")"
  _ ->
    "[kernel] net:none blocked connect " <> fromMaybe "(ip)" mAddr <> " (comm=" <> comm <> ")"

diagnoseStepFailure
  :: MaurConfig
  -> Text
  -> Text
  -> [AuditEvent]
  -> IO ([Text], [(Text, Text)])
diagnoseStepFailure cfg pkgBase _stepName events = do
  home <- getHomeDirectory
  let spEff      = effectiveSandboxFor cfg pkgBase
      activeCach = Set.fromList (map scName (spSharedCaches spEff))
      hasCache k = Set.member k activeCach
      evLines    = map formatAuditEvent events
      netComms   = [comm | AuditNetConnect comm _ <- events]

  hasHostRustup <- doesDirectoryExist (home </> ".rustup")
  hasHostCargo  <- doesDirectoryExist (home </> ".cargo")
  hasHostGoMod  <- doesDirectoryExist (home </> "go" </> "pkg" </> "mod")

  let sugRustup =
        [ ("+rustup", "host ~/.rustup exists; bind read+exec Rust toolchains into sandbox")
        | any (\c -> "rustup" `T.isPrefixOf` c || "rustc" `T.isPrefixOf` c || "cargo" `T.isPrefixOf` c) netComms
        , hasHostRustup
        , not (hasCache "rustup")
        ]
      sugCargo =
        [ ("+cargo", "host ~/.cargo exists; bind read-only Cargo crate cache into sandbox")
        | any (\c -> "cargo" `T.isPrefixOf` c) netComms
        , hasHostCargo
        , not (hasCache "cargo")
        ]
      sugGo =
        [ ("+gomod", "host ~/go/pkg/mod exists; bind read-only Go module cache into sandbox")
        | any (\c -> c == "go" || "go" `T.isPrefixOf` c) netComms
        , hasHostGoMod
        , not (hasCache "gomodcache")
        ]
      sugNet =
        [ ("+net", "allow network during build if this package fetches dependencies during build()")
        | not (null netComms)
        , spOfflineBuild spEff
        ]
      suggestions = dedupSugs (sugRustup ++ sugCargo ++ sugGo ++ sugNet)
  pure (evLines, suggestions)
  where
    dedupSugs = go Set.empty
      where
        go _ [] = []
        go seen (x@(cmd, _) : xs)
          | Set.member cmd seen = go seen xs
          | otherwise           = x : go (Set.insert cmd seen) xs

-- | Execute all compiled steps (excluding @install@), returning the final
-- 'MaurConfig', final executed 'CompiledBuildPlan', and per-step execution
-- trace for the single atomic @builds/\<pkg\>@ ledger receipt.
runCompiledSteps
  :: Bool
  -> (MaurConfig -> IO CompiledBuildPlan)
  -> (MaurConfig -> IO ())
  -> MaurConfig
  -> Text
  -> IO (Either Int (MaurConfig, CompiledBuildPlan, [BuildStepTrace]))
runCompiledSteps stepMode recompile prepCaches cfg0 pkgBase = do
  plan0 <- recompile cfg0
  case verifyCompiledPlan plan0 of
    Left err -> do
      TIO.hPutStrLn stderr ("maur: compiled plan.kl failed kline verification: " <> err)
      pure (Left 1)
    Right (cm0, _) -> do
      isTty <- hIsTerminalDevice stdin
      let interactive = stepMode && isTty
          total = length (cbpSteps plan0)
      go interactive cfg0 plan0 cm0 [] (1 :: Int) total (map bsName (cbpSteps plan0))
  where
    go _ cfg plan _ traceAcc _ _ [] = pure (Right (cfg, plan, reverse traceAcc))
    go interactive cfg plan cm traceAcc idx total (stepNm : rest) =
      case lookupStep stepNm (cbpSteps plan) of
        Nothing -> go interactive cfg plan cm traceAcc (idx + 1) total rest
        Just step ->
          if not interactive
            then do
              TIO.putStrLn ("  -> [" <> T.pack (show idx) <> "/" <> T.pack (show total) <> "] " <> bsName step <> " (" <> T.intercalate ", " (bsCaps step) <> ")")
              eRes <- executeCheckedEntryAudited cm stepNm
              case eRes of
                Left err -> do
                  TIO.hPutStrLn stderr ("maur: step '" <> stepNm <> "' error: " <> err)
                  pure (Left 1)
                Right (0, evs) ->
                  let tr = BuildStepTrace stepNm "ok" [] (map formatAuditEvent evs)
                  in go interactive cfg plan cm (tr : traceAcc) (idx + 1) total rest
                Right (rc, evs) -> do
                  (diagLines, sugs) <- diagnoseStepFailure cfg pkgBase stepNm evs
                  when (not (null diagLines) || not (null sugs)) $ do
                    TIO.hPutStrLn stderr ("==> Capability denial report for step '" <> stepNm <> "':")
                    forM_ diagLines (\l -> TIO.hPutStrLn stderr ("  " <> l))
                    forM_ sugs (\(cmd, why) -> TIO.hPutStrLn stderr ("  -> Suggested grant: " <> cmd <> "  (" <> why <> ")"))
                    TIO.hPutStrLn stderr "  -> Re-run with --step to inspect/apply capability grants interactively."
                  pure (Left rc)
            else promptBeforeStep cfg plan cm traceAcc idx total step rest

    promptBeforeStep cfg plan cm traceAcc idx total step rest = do
      printStepBanner idx total step
      TIO.putStr ("  Step [" <> bsName step <> "]: [R]un / [v]iew / [d]ebug / [o]ps / [s]kip / [q]uit? ")
      hFlush stdout
      eof <- hIsEOF stdin
      if eof
        then pure (Left 1)
        else do
          ans <- T.toLower . T.strip <$> TIO.getLine
          case ans of
            ""  -> runInteractiveStep cfg plan cm traceAcc [] [] idx total step rest
            "r" -> runInteractiveStep cfg plan cm traceAcc [] [] idx total step rest
            "v" -> do
              TIO.putStrLn ("--- entry " <> bsName step <> " (sha256=" <> T.take 12 (bsSha256 step) <> ") ---")
              TIO.putStr (bsSource step)
              TIO.putStrLn "---"
              promptBeforeStep cfg plan cm traceAcc idx total step rest
            "d" -> openDebugShell plan (bsName step) >> promptBeforeStep cfg plan cm traceAcc idx total step rest
            "o" -> openOpStepper  plan (bsName step) >> promptBeforeStep cfg plan cm traceAcc idx total step rest
            "s" -> do
              TIO.putStrLn ("  -> Skipped step " <> bsName step)
              let tr = BuildStepTrace (bsName step) "skipped" [] []
              go True cfg plan cm (tr : traceAcc) (idx + 1) total rest
            "q" -> pure (Left 1)
            _ -> do
              TIO.putStrLn "  Please enter r (run), v (view kline assembly), d (debug shell), o (op-level stepper), s (skip), or q (quit)."
              promptBeforeStep cfg plan cm traceAcc idx total step rest

    runInteractiveStep cfg plan cm traceAcc grantsAcc evAcc idx total step rest = do
      eRes <- executeCheckedEntryAudited cm (bsName step)
      case eRes of
        Left err -> do
          TIO.hPutStrLn stderr ("maur: step '" <> bsName step <> "' error: " <> err)
          pure (Left 1)
        Right (0, evs) -> do
          TIO.putStrLn ("  -> Step " <> bsName step <> " succeeded.")
          let st = if null grantsAcc then "ok" else "retried"
              tr = BuildStepTrace (bsName step) st (reverse grantsAcc) (nub (evAcc ++ map formatAuditEvent evs))
          go True cfg plan cm (tr : traceAcc) (idx + 1) total rest
        Right (rc, evs) -> do
          TIO.hPutStrLn stderr ("  !! Step '" <> bsName step <> "' failed (exit " <> T.pack (show rc) <> ").")
          (diagLines, sugs) <- diagnoseStepFailure cfg pkgBase (bsName step) evs
          when (not (null diagLines) || not (null sugs)) $ do
            TIO.hPutStrLn stderr ("  ==> Capability denial report for step '" <> bsName step <> "':")
            forM_ diagLines (\l -> TIO.hPutStrLn stderr ("    " <> l))
            forM_ sugs (\(cmd, why) -> TIO.hPutStrLn stderr ("    -> Suggested grant: " <> cmd <> "  (" <> why <> ")"))
          let evAcc' = nub (evAcc ++ diagLines)
          handleStepFailure cfg plan cm traceAcc grantsAcc evAcc' idx total step rc sugs rest

    applyGrantAndRetry cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest rawGrant = do
      home <- getHomeDirectory
      case grantCapCommand home rawGrant Map.empty of
        Left msg -> do
          TIO.hPutStrLn stderr ("  maur: " <> msg)
          handleStepFailure cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest
        Right _ -> do
          eUpd <- updatePkgCaps cfg pkgBase (\m -> either (const m) id (grantCapCommand home rawGrant m))
          case eUpd of
            Left err -> do
              TIO.hPutStrLn stderr ("  maur: failed saving capability grant: " <> err)
              handleStepFailure cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest
            Right () -> do
              eCfg' <- applyPkgCaps cfg pkgBase
              case eCfg' of
                Left err -> do
                  TIO.hPutStrLn stderr ("  maur: failed reloading caps: " <> err)
                  handleStepFailure cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest
                Right cfg' -> do
                  prepCaches cfg'
                  plan' <- recompile cfg'
                  case verifyCompiledPlan plan' of
                    Left err -> do
                      TIO.hPutStrLn stderr ("  maur: recompiled plan failed kline Verify: " <> err)
                      handleStepFailure cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest
                    Right (cm', _) -> do
                      let deltas = diffCompiledPlans (Just (cbpPlanKl plan)) plan'
                      TIO.putStrLn ("  -> Persisted grant in " <> T.pack (pkgCapsFile cfg' pkgBase))
                      forM_ deltas (\d -> TIO.putStrLn ("     " <> d))
                      let step' = fromMaybe step (lookupStep (bsName step) (cbpSteps plan'))
                      runInteractiveStep cfg' plan' cm' traceAcc (rawGrant : grantsAcc) evAcc idx total step' rest

    handleStepFailure cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest = do
      let applyHint = case sugs of
            ((topCmd, _) : _) -> "[a]pply '" <> topCmd <> "' | "
            []                -> ""
      TIO.putStrLn ("  Recovery: " <> applyHint <> "[r]etry | [d]ebug | [o]ps | [v]iew | [s]kip | [q]uit | grant: +net +rustup +cargo +ccache +gomod '+rx <path>' '+ro <path>'")
      TIO.putStr ("  Action for failed step [" <> bsName step <> "]: ")
      hFlush stdout
      eof <- hIsEOF stdin
      if eof
        then pure (Left rc)
        else do
          rawAns <- T.strip <$> TIO.getLine
          let low = T.toLower rawAns
          case low of
            "a" | ((topCmd, _) : _) <- sugs ->
              applyGrantAndRetry cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest topCmd
            "r" -> runInteractiveStep cfg plan cm traceAcc grantsAcc evAcc idx total step rest
            "d" -> openDebugShell plan (bsName step) >> handleStepFailure cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest
            "o" -> openOpStepper  plan (bsName step) >> handleStepFailure cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest
            "v" -> do
              TIO.putStr (bsSource step)
              handleStepFailure cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest
            "s" ->
              let tr = BuildStepTrace (bsName step) "skipped" (reverse grantsAcc) evAcc
              in go True cfg plan cm (tr : traceAcc) (idx + 1) total rest
            "q" -> pure (Left rc)
            ""  -> pure (Left rc)
            _ | "+" `T.isPrefixOf` rawAns ->
                applyGrantAndRetry cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest rawAns
            _ -> do
              TIO.putStrLn "  Unrecognized action."
              handleStepFailure cfg plan cm traceAcc grantsAcc evAcc idx total step rc sugs rest

    openDebugShell plan stepNm =
      enterPlanStepRepl plan stepNm >>= either (\e -> TIO.hPutStrLn stderr ("  maur: debug shell failed: " <> e)) (const (pure ()))

    openOpStepper plan stepNm =
      stepPlanEntryOps plan stepNm >>= either (\e -> TIO.hPutStrLn stderr ("  maur: op-stepper failed: " <> e)) (const (pure ()))

    printStepBanner idx total step = do
      TIO.putStrLn $
        "==> [" <> T.pack (show idx) <> "/" <> T.pack (show total) <> "] "
          <> bsName step <> " — " <> bsSummary step
      TIO.putStrLn ("    caps   : [" <> T.intercalate ", " (bsCaps step) <> "]")
      TIO.putStrLn ("    sha256 : " <> T.take 12 (bsSha256 step))

    lookupStep nm = find (\s -> bsName s == nm)

-- ---------------------------------------------------------------------------
-- Built archive inspection & .MTREE risk / diff analysis (Checkpoint 2)

runBytesProc :: FilePath -> [String] -> BS.ByteString -> IO (Maybe BS.ByteString)
runBytesProc exe args inputBs = do
  let cp = (proc exe args) { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe }
  eCreated <- try @IOException (createProcess cp)
  case eCreated of
    Right (Just hIn, Just hOut, Just hErr, ph) -> do
      hSetBinaryMode hIn True
      hSetBinaryMode hOut True
      hSetBinaryMode hErr True
      inDone <- newEmptyMVar
      outVar <- newEmptyMVar
      errVar <- newEmptyMVar
      _ <- forkIO $ do
        _ <- try @IOException (BS.hPut hIn inputBs >> hClose hIn)
        putMVar inDone ()
      _ <- forkIO $ do
        eOut <- try @IOException (BS.hGetContents hOut)
        _ <- try @IOException (hClose hOut)
        putMVar outVar eOut
      _ <- forkIO $ do
        eErr <- try @IOException (BS.hGetContents hErr)
        _ <- try @IOException (hClose hErr)
        putMVar errVar eErr
      takeMVar inDone
      eOut <- takeMVar outVar
      _    <- takeMVar errVar
      ec   <- waitForProcess ph
      pure $ case (ec, eOut) of
        (ExitSuccess, Right bs) -> Just bs
        _                       -> Nothing
    _ -> pure Nothing

-- | Inspect built @.pkg.tar.*@ archives: compute SHA-256 + byte size, extract
-- @.PKGINFO@ and decompressed @.MTREE@, and detect notable security risk flags
-- (SUID/SGID modes, @.INSTALL@ scriptlets, privileged @/etc/*@, systemd units).
inspectBuiltArchives :: [FilePath] -> IO [BuiltArchiveInfo]
inspectBuiltArchives = mapM inspectOne
  where
    inspectOne fp = do
      eBs <- try @IOException (BS.readFile fp)
      let (dig, sz) = case eBs of
            Right bs -> (sha256Hex bs, BS.length bs)
            Left _   -> ("", 0)
      mPkgInfo <- runBytesProc "bsdtar" ["-xOf", fp, ".PKGINFO"] BS.empty
      mMtreeGz <- runBytesProc "bsdtar" ["-xOf", fp, ".MTREE"] BS.empty
      mMtree   <- case mMtreeGz of
        Just gz -> runBytesProc "gzip" ["-dc"] gz
        Nothing -> pure Nothing
      let pkgInfoTxt = maybe "" TE.decodeUtf8Lenient mPkgInfo
          mtreeTxt   = maybe "" TE.decodeUtf8Lenient mMtree
          flags      = extractMtreeRiskFlags mtreeTxt
      pure BuiltArchiveInfo
        { baiName      = T.pack (takeFileName fp)
        , baiSha256    = dig
        , baiBytes     = sz
        , baiPkgInfo   = pkgInfoTxt
        , baiMtree     = mtreeTxt
        , baiRiskFlags = flags
        }

extractMtreeRiskFlags :: Text -> [Text]
extractMtreeRiskFlags mtree = nub (concatMap checkLine (T.lines mtree))
  where
    checkLine raw =
      case T.words (T.strip raw) of
        [] -> []
        (p : attrs)
          | "#" `T.isPrefixOf` p || "/" `T.isPrefixOf` p -> []
          | p == "./.INSTALL" -> ["install-scriptlet"]
          | otherwise ->
              let cleanPath = fromMaybe p (T.stripPrefix "." p)
                  suidFlags =
                    [ "suid/sgid (" <> m <> "): " <> cleanPath
                    | a <- attrs
                    , Just m <- [T.stripPrefix "mode=" a]
                    , T.length m == 4
                    , any (`T.isPrefixOf` m) ["2", "4", "6"]
                    ]
                  etcFlags =
                    [ "privileged-etc: " <> cleanPath
                    | any (`isPrefixOf` T.unpack cleanPath) ["/etc/sudoers", "/etc/pam.d/", "/etc/polkit-1/", "/etc/cron"]
                    ]
                  sysdFlags =
                    [ "systemd-unit: " <> cleanPath
                    | "/usr/lib/systemd/system/" `T.isPrefixOf` cleanPath
                    , any (`T.isSuffixOf` cleanPath) [".service", ".timer", ".socket", ".path"]
                    ]
              in suidFlags ++ etcFlags ++ sysdFlags

-- | Summarize added/removed file paths between an older stored @.MTREE@ and a
-- newly built @.MTREE@.
summarizeMtreeDiff :: Text -> Text -> [Text]
summarizeMtreeDiff oldMtree newMtree =
  let oldSet = mtreePaths oldMtree
      newSet = mtreePaths newMtree
      added   = ["+ " <> p | p <- Set.toAscList (Set.difference newSet oldSet)]
      removed = ["- " <> p | p <- Set.toAscList (Set.difference oldSet newSet)]
  in added ++ removed
  where
    mtreePaths txt = Set.fromList
      [ fromMaybe p (T.stripPrefix "." p)
      | ln <- T.lines txt
      , (p : _) <- [T.words (T.strip ln)]
      , "./" `T.isPrefixOf` p
      , not ("./." `T.isPrefixOf` p)
      ]
