-- | End-to-end @maur@ stage pipeline built polymorphically over @kline@
-- ('KlineTerm').
--
-- Every stage (@sync@, @fetch@, @review@, @prepare@, @build@, @check@,
-- @install@) composes its Linux sandbox prefix and payload into a single
-- delimited continuation — runnable on @Posix@, unit-testable on @Sim@, and
-- rendered into canonical executable @plan.kl@ assembly via @Plan@.
module Maur.Pipeline
  ( stageSync
  , stageFetch
  , stageFetchSource
  , stageReview
  , stagePrepare
  , stagePrepareIn
  , stageBuild
  , stageBuildIn
  , stageCheckIn
  , stagePackageIn
  , stagePackIn
  , sandboxedMakepkgReadProg
  , sandboxedPrintSrcInfoProg
  , stageInstall
  , stageInstallIn
  , stageInstallFiles
  , buildLocalRecipePipeline
  , buildAfterReviewPipeline
  , buildAfterFetchPipeline
  , fullBuildPipeline
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath ((</>))
import System.Posix.Types (Fd (..))

import Kline
import Kline.Frontend.Check (selectEntry)
import Kline.Frontend.Lower (lowerScript)

import Maur.Aur (aurGitUrl)
import Maur.Config (MaurConfig (..), SandboxPolicy (..), pkgCacheDir, renderColorMode)
import Maur.Kbuild (autoPrepareProg, kbuildAutoPackProg, kbuildStagingPkgDir)
import Maur.Pacman (pacmanInstallPkgFilesProg, pacmanSyncUpgradeProg)
import Maur.Recipe (Recipe (..), recipeBaseName, recipeDir, recipeHasEntry, recipeSources, recipeValidPgpKeys)
import Maur.Sandbox (buildSandbox, fetchSandbox, packageSandbox, prepareSandbox, srcinfoGuestDir, srcinfoSandbox, stageEnvPrefix, tidyPackSandbox)
import Maur.Source (SourceId (..), githubCloneDir, sanitizeDid, sourceKey, tangledCloneDir)
import Maur.Tangled (TangledPushToken (..))

-- | Stage 0: @sync@ — official Arch repo upgrade via @sudo pacman -Syu@ (or
-- @-Syyu@).
stageSync :: KlineTerm r => MaurConfig -> Bool -> Closed r
stageSync cfg forceRefresh =
  prefix (stageEnvPrefix cfg "sync" "system" (cfgCacheDir cfg)) $
    pacmanSyncUpgradeProg cfg forceRefresh

-- | Stage 1: @fetch@ — clone or fast-forward update the AUR git repository
-- inside 'fetchSandbox' with timeout enforcement.
stageFetch :: KlineTerm r => MaurConfig -> Text -> Closed r
stageFetch cfg pkgBase =
  let cacheRoot = cfgCacheDir cfg </> "packages"
      workDir   = pkgCacheDir cfg pkgBase
      gitUrl    = aurGitUrl cfg pkgBase
      body      = closed $
        timeoutTail (spFetchTimeoutMs (cfgSandbox cfg)) SigTerm $ closed $
          branchTail
            (CondIsDir (lit (T.pack (workDir </> ".git"))))
            (closed $ do
              cd (lit (T.pack workDir))
              guard (closed (exec (lit "git") [ArgVal (lit "fetch"), ArgVal (lit "--quiet"), ArgVal (lit "origin")]))
              exec (lit "git") [ArgVal (lit "reset"), ArgVal (lit "--hard"), ArgVal (lit "FETCH_HEAD")])
            (closed $ do
              fsMkdir (lit (T.pack cacheRoot))
              exec (lit "git") [ArgVal (lit "clone"), ArgVal (lit "--quiet"), ArgVal (lit gitUrl), ArgVal (lit (T.pack workDir))])
  in prefix (stageEnvPrefix cfg "fetch" pkgBase workDir) $
       prefix (fetchSandbox cfg pkgBase cacheRoot) body

-- | Generalized Stage 1: @fetch@ for classic AUR or Tangled repositories.
--
-- For private Tangled repositories, @mPushToken@ is minted **outside**
-- @fetchSandbox@ via @maur-tangled push-token@ and sealed into a kernel-immutable
-- @memfd@ on FD 8 (@fd.heredoc 8@). @fetchSandbox@ never touches
-- @$XDG_STATE_HOME/maur/tangled@, the OS keyring, or the user's PDS.
stageFetchSource
  :: KlineTerm r
  => MaurConfig
  -> SourceId
  -> Text                     -- ^ Verified git URL (AUR or https://<knot>/<repo_did>)
  -> Maybe Text               -- ^ Optional target branch/ref to fetch
  -> Maybe Text               -- ^ Optional exact resolved commit OID to check out
  -> Maybe TangledPushToken   -- ^ Short-lived 240s knot JWT for private repos (never written to disk/env)
  -> Closed r
stageFetchSource cfg (AurSource base) _ _ _ _ = stageFetch cfg base
stageFetchSource _ (LocalSource _) _ _ _ _    = closed (exit 0)
stageFetchSource cfg src@(TangledSource repoDid _) gitUrl mRef mOid mPushToken =
  stageFetchGitRepo cfg src
    (cfgCacheDir cfg </> "packages" </> "tangled")
    (tangledCloneDir (cfgCacheDir cfg) repoDid)
    (sanitizeDid repoDid)
    gitUrl mRef mOid mPushToken
stageFetchSource cfg src@(GithubSource owner repo _) gitUrl mRef mOid mPushToken =
  stageFetchGitRepo cfg src
    (cfgCacheDir cfg </> "packages" </> "github")
    (githubCloneDir (cfgCacheDir cfg) owner repo)
    ("github--" <> sanitizeDid (owner <> "--" <> repo))
    gitUrl mRef mOid mPushToken

stageFetchGitRepo
  :: KlineTerm r
  => MaurConfig
  -> SourceId
  -> FilePath
  -> FilePath
  -> Text
  -> Text
  -> Maybe Text
  -> Maybe Text
  -> Maybe TangledPushToken
  -> Closed r
stageFetchGitRepo cfg src cloneRoot repoDir lockKey gitUrl mRef mOid mPushToken =
  let sKey      = sourceKey src
      credArgs  = case mPushToken of
        Nothing -> []
        Just tok ->
          let kh     = tptKnotHost tok
              scheme = if "127.0.0.1" `T.isPrefixOf` kh || "localhost" `T.isPrefixOf` kh then "http" else "https"
              cKey   = "credential." <> scheme <> "://" <> kh <> ".helper"
          in [ ArgVal (lit "-c")
             , ArgVal (lit (cKey <> "="))
             , ArgVal (lit "-c")
             , ArgVal (lit (cKey <> "=!sh -c '[ \"$1\" = get ] && cat /proc/self/fd/8 || cat >/dev/null' _"))
             ]
      memfdPrefix = case mPushToken of
        Nothing -> pure ()
        Just tok ->
          fdHeredoc (Fd 8) (lit ("username=" <> tptUsername tok <> "\npassword=" <> tptToken tok <> "\n"))
      fetchArgs =
        credArgs
          ++ [ArgVal (lit "fetch"), ArgVal (lit "--quiet"), ArgVal (lit "origin")]
          ++ maybe [] (\r -> [ArgVal (lit r)]) mRef
      checkoutCmd = case mOid of
        Just oid ->
          exec (lit "git") [ArgVal (lit "checkout"), ArgVal (lit "--quiet"), ArgVal (lit "--detach"), ArgVal (lit oid)]
        Nothing ->
          exec (lit "git") [ArgVal (lit "reset"), ArgVal (lit "--hard"), ArgVal (lit "FETCH_HEAD")]
      cloneBody = case mOid of
        Just oid -> closed $ do
          fsMkdir (lit (T.pack cloneRoot))
          guard (closed (exec (lit "git") (credArgs ++ [ArgVal (lit "clone"), ArgVal (lit "--quiet"), ArgVal (lit gitUrl), ArgVal (lit (T.pack repoDir))])))
          cd (lit (T.pack repoDir))
          case mRef of
            Just r -> guard (closed (exec (lit "git") (credArgs ++ [ArgVal (lit "fetch"), ArgVal (lit "--quiet"), ArgVal (lit "origin"), ArgVal (lit r)])))
            Nothing -> pure ()
          exec (lit "git") [ArgVal (lit "checkout"), ArgVal (lit "--quiet"), ArgVal (lit "--detach"), ArgVal (lit oid)]
        Nothing -> closed $ do
          fsMkdir (lit (T.pack cloneRoot))
          exec (lit "git") (credArgs ++ [ArgVal (lit "clone"), ArgVal (lit "--quiet"), ArgVal (lit gitUrl), ArgVal (lit (T.pack repoDir))])
      body = closed $
        timeoutTail (spFetchTimeoutMs (cfgSandbox cfg)) SigTerm $ closed $
          branchTail
            (CondIsDir (lit (T.pack (repoDir </> ".git"))))
            (closed $ do
              cd (lit (T.pack repoDir))
              guard (closed (exec (lit "git") fetchArgs))
              checkoutCmd)
            cloneBody
  in prefix (stageEnvPrefix cfg "fetch" sKey repoDir) $
       prefix (fetchSandbox cfg lockKey cloneRoot >> memfdPrefix) body

-- | Stage 2: @review@ — standalone executable review entry inside @plan.kl@
-- invoking @maur review \<pkgBase\>@ (TOCTOU snapshot, optional external
-- reviewer/Jev, @plan_delta@, and @ledger.git@ commit on approval).
stageReview :: KlineTerm r => MaurConfig -> Text -> Closed r
stageReview cfg pkgBase =
  let workDir = pkgCacheDir cfg pkgBase
      body = closed $
        if cfgSkipReview cfg
          then exit 0
          else exec (lit "maur") [ArgVal (lit "review"), ArgVal (lit pkgBase)]
  in prefix (stageEnvPrefix cfg "review" pkgBase workDir) body

-- | Stage 3: @prepare@ — download upstream sources, verify checksums, and run
-- @prepare()@ (@makepkg --nobuild --nodeps@ fallback for exotic VCS/PGP) or
-- @entry prepare@ of a @KBUILD.kl@.
stagePrepare :: KlineTerm r => MaurConfig -> Text -> Maybe Recipe -> Closed r
stagePrepare cfg pkgBase mRecipe =
  stagePrepareIn cfg pkgBase (pkgCacheDir cfg pkgBase) mRecipe

-- | Like 'stagePrepare', targeting an explicit @workDir@ (supports local
-- @KBUILD.kl@ or @PKGBUILD@ directories outside @$XDG_CACHE_HOME/maur@).
stagePrepareIn :: KlineTerm r => MaurConfig -> Text -> FilePath -> Maybe Recipe -> Closed r
stagePrepareIn cfg pkgBase workDir mRecipe =
  let isoHome = workDir </> ".home"
      prepHome = do
        fsMkdir (lit (T.pack (isoHome </> ".cache")))
        fsMkdir (lit (T.pack (isoHome </> ".config")))
        fsMkdir (lit (T.pack (isoHome </> ".gnupg")))
      pgpKeys  = maybe [] recipeValidPgpKeys mRecipe
      recvPgp  =
        if cfgImportPgpKeys cfg && not (null pgpKeys)
          then guard (closed (exec (lit "gpg") (map (ArgVal . lit) (["--batch", "--keyserver", "hkps://keyserver.ubuntu.com", "--recv-keys"] ++ pgpKeys))))
          else pure ()
      body    = case mRecipe of
        Just r@(NativeKbuild _ m) ->
          case selectEntry (Just "prepare") m of
            Right c -> closed (prepHome >> envSet "MAUR_SRCDIR" (lit (T.pack (workDir </> ".kbuild" </> "src"))) >> recvPgp >> cd (lit (T.pack workDir)) >> liftAbort (lowerScript c))
            Left _
              | not (null (recipeSources r)) ->
                  closed (prepHome >> envSet "MAUR_SRCDIR" (lit (T.pack (workDir </> ".kbuild" </> "src"))) >> recvPgp >> cd (lit (T.pack workDir)) >> liftAbort (autoPrepareProg workDir r))
              | otherwise -> closed (exit 0)
        _ -> closed $ do
          prepHome
          recvPgp
          cd (lit (T.pack workDir))
          exec (lit (cfgMakepkgBin cfg))
            [ ArgVal (lit "--nobuild")
            , ArgVal (lit "--nodeps")
            , ArgVal (lit "--force")
            ]
  in prefix (stageEnvPrefix cfg "prepare" pkgBase workDir) $
       prefix (prepareSandbox cfg workDir) body

-- | Stage 4: @build@ — compile inside 'buildSandbox' (offline rootless
-- namespace + @pivot_root@ + Landlock + hardened seccomp by default).
stageBuild :: KlineTerm r => MaurConfig -> Text -> Maybe Recipe -> Closed r
stageBuild cfg pkgBase mRecipe =
  stageBuildIn cfg pkgBase (pkgCacheDir cfg pkgBase) mRecipe

-- | Like 'stageBuild', targeting an explicit @workDir@.
stageBuildIn :: KlineTerm r => MaurConfig -> Text -> FilePath -> Maybe Recipe -> Closed r
stageBuildIn cfg pkgBase workDir mRecipe =
  let isoHome   = workDir </> ".home"
      prepHome  = do
        fsMkdir (lit (T.pack (isoHome </> ".cache")))
        fsMkdir (lit (T.pack (isoHome </> ".config")))
      checkFlag = if cfgRunCheck cfg then [] else [ArgVal (lit "--nocheck")]
      body      = case mRecipe of
        Just (NativeKbuild _ m) ->
          case selectEntry (Just "build") m of
            Right c -> closed (prepHome >> envSet "MAUR_SRCDIR" (lit (T.pack (workDir </> ".kbuild" </> "src"))) >> cd (lit (T.pack workDir)) >> liftAbort (lowerScript c))
            Left _  -> closed (exit 0)
        _ -> closed $ do
          prepHome
          cd (lit (T.pack workDir))
          exec (lit (cfgMakepkgBin cfg)) $
            [ ArgVal (lit "--noextract")
            , ArgVal (lit "--nodeps")
            , ArgVal (lit "--force")
            ] ++ checkFlag
  in prefix (stageEnvPrefix cfg "build" pkgBase workDir) $
       prefix (buildSandbox cfg pkgBase workDir) body

-- | Stage 4b: @check@ — automatically invokes @entry check@ on native
-- @KBUILD.kl@ recipes when 'cfgRunCheck' is enabled (wrapped in 'buildSandbox').
stageCheckIn :: KlineTerm r => MaurConfig -> Text -> FilePath -> Maybe Recipe -> Closed r
stageCheckIn cfg pkgBase workDir mRecipe
  | not (cfgRunCheck cfg) = closed (exit 0)
  | Just (NativeKbuild _ m) <- mRecipe
  , Right c <- selectEntry (Just "check") m =
      let body = closed (envSet "MAUR_SRCDIR" (lit (T.pack (workDir </> ".kbuild" </> "src"))) >> cd (lit (T.pack workDir)) >> liftAbort (lowerScript c))
      in prefix (stageEnvPrefix cfg "check" pkgBase workDir) $
           prefix (buildSandbox cfg pkgBase workDir) body
  | otherwise = closed (exit 0)

-- | Stage 4c: @package@ — runs @KBUILD.kl@ @entry package@ inside strictly
-- offline @packageSandbox@ (@map_root=true@), exposing @MAUR_SRCDIR@ and a
-- freshly cleaned @MAUR_PKGDIR@.
stagePackageIn :: KlineTerm r => MaurConfig -> Text -> FilePath -> Recipe -> Closed r
stagePackageIn cfg pkgBase workDir recipe@(NativeKbuild _ m)
  | Right c <- selectEntry (Just "package") m =
      let isoHome = workDir </> ".home"
          srcDir  = workDir </> ".kbuild" </> "src"
          pkgDir  = kbuildStagingPkgDir workDir recipe
          body = closed $ do
            fsMkdir (lit (T.pack (isoHome </> ".cache")))
            fsMkdir (lit (T.pack (isoHome </> ".config")))
            guard (closed (exec (lit "rm") [ArgVal (lit "-rf"), ArgVal (lit (T.pack pkgDir))]))
            fsMkdir (lit (T.pack pkgDir))
            envSet "MAUR_SRCDIR" (lit (T.pack srcDir))
            envSet "MAUR_PKGDIR" (lit (T.pack pkgDir))
            cd (lit (T.pack workDir))
            liftAbort (lowerScript c)
      in prefix (stageEnvPrefix cfg "package" pkgBase workDir) $
           prefix (packageSandbox cfg pkgBase workDir) body
stagePackageIn _ _ _ _ = closed (exit 0)

-- | Stage 4d: synthesized @pack@ — runs 'kbuildAutoPackProg' inside minimal
-- @tidyPackSandbox@ (@net:none@, @map_root=true@) after @entry package@.
stagePackIn :: KlineTerm r => MaurConfig -> Text -> FilePath -> Recipe -> Closed r
stagePackIn cfg pkgBase workDir recipe@(NativeKbuild _ _) =
  prefix (stageEnvPrefix cfg "pack" pkgBase workDir) $
    prefix (tidyPackSandbox cfg workDir) $
      kbuildAutoPackProg (cfgArch cfg) workDir recipe
stagePackIn _ _ _ _ = closed (exit 0)

-- | Read-only offline sandboxed execution of a metadata-only @makepkg@ query
-- (e.g. @--printsrcinfo@ or @--packagelist@) with a 15 s wall-clock kill cap.
sandboxedMakepkgReadProg :: KlineTerm r => MaurConfig -> FilePath -> [Text] -> Closed r
sandboxedMakepkgReadProg cfg pkgDir mkArgs =
  let guestDir = srcinfoGuestDir cfg pkgDir
  in prefix (srcinfoSandbox cfg pkgDir) $
       closed $
         timeoutTail 15000 SigKill $ closed $ do
           cd (lit (T.pack guestDir))
           exec (lit (cfgMakepkgBin cfg)) (map (ArgVal . lit) mkArgs)

-- | Strictly offline, read-only sandboxed @makepkg --printsrcinfo@.
sandboxedPrintSrcInfoProg :: KlineTerm r => MaurConfig -> FilePath -> Closed r
sandboxedPrintSrcInfoProg cfg pkgDir =
  sandboxedMakepkgReadProg cfg pkgDir ["--printsrcinfo"]

-- | Stage 5: @install@ — delegate package installation cleanly to @pacman -U@
-- using @.maur-packagelist@ (or @KBUILD.kl@'s @entry packagelist@ / @makepkg --packagelist@)
-- filtered strictly to archive files that exist on disk.
stageInstall :: KlineTerm r => MaurConfig -> Text -> Bool -> Closed r
stageInstall cfg pkgBase asDeps =
  stageInstallIn cfg pkgBase (pkgCacheDir cfg pkgBase) Nothing asDeps

-- | Like 'stageInstall', targeting an explicit @workDir@ and optional @Recipe@.
stageInstallIn :: KlineTerm r => MaurConfig -> Text -> FilePath -> Maybe Recipe -> Bool -> Closed r
stageInstallIn cfg pkgBase workDir mRecipe asDeps =
  let depFlags = ["--asdeps" | asDeps]
      ncFlags  = ["--noconfirm" | cfgNoConfirm cfg]
      listProducer = case mRecipe of
        Just (NativeKbuild _ m) ->
          case selectEntry (Just "packagelist") m of
            Right c -> closed $
              branchTail
                (CondIsFile (lit ".maur-packagelist"))
                (closed (exec (lit "cat") [ArgVal (lit ".maur-packagelist")]))
                (lowerScript c)
            Left _  -> closed $
              branchTail
                (CondIsFile (lit ".maur-packagelist"))
                (closed (exec (lit "cat") [ArgVal (lit ".maur-packagelist")]))
                (closed (exec (lit "ls") [ArgVal (lit "-1")]))
        _ -> closed $
          branchTail
            (CondIsFile (lit ".maur-packagelist"))
            (closed (exec (lit "cat") [ArgVal (lit ".maur-packagelist")]))
            (closed (exec (lit (cfgMakepkgBin cfg)) [ArgVal (lit "--packagelist")]))
      body     = closed $ do
        cd (lit (T.pack workDir))
        pkgListRaw <- captureWith defaultCaptureOpts { capMaxBytes = Just (1024 * 1024) } $ closed $ do
          _ <- pipe listProducer
          p <- eachLine (lit "\n")
          branchTail
            (CondIsFile p)
            (closed (exec (lit "echo") [ArgVal p]))
            (closed (exit 0))
        branchTail
          (CondEq pkgListRaw (lit ""))
          (closed (exit 1))
          (closed $ do
            pkgFiles <- split (lit "\n") pkgListRaw
            exec (lit (cfgSudoBin cfg)) $
              map (ArgVal . lit) ([cfgPacmanBin cfg, "--color", renderColorMode (cfgColor cfg), "-U", "--needed"] ++ depFlags ++ ncFlags)
                ++ [ArgSplice pkgFiles])
  in prefix (stageEnvPrefix cfg "install" pkgBase workDir) body

-- | Stage 5 (explicit archive list): @sudo pacman -U@ with an exact,
-- split-package-filtered list of verified archive files on disk.
stageInstallFiles
  :: KlineTerm r
  => MaurConfig
  -> Text       -- ^ pkgBase
  -> FilePath   -- ^ workDir
  -> [FilePath] -- ^ Verified existing archive files to install
  -> Bool       -- ^ Pass --asdeps?
  -> Closed r
stageInstallFiles cfg pkgBase workDir pkgFiles asDeps =
  prefix (stageEnvPrefix cfg "install" pkgBase workDir) $
    pacmanInstallPkgFilesProg cfg pkgFiles asDeps

-- | Pipeline for building a local recipe directory (@KBUILD.kl@ or @PKGBUILD@).
buildLocalRecipePipeline
  :: KlineTerm r
  => MaurConfig
  -> Recipe
  -> Bool         -- ^ Install via pacman -U after building?
  -> Closed r
buildLocalRecipePipeline cfg recipe doInstall =
  let pkgBase = recipeBaseName recipe
      workDir = recipeDir recipe
      mRec    = Just recipe
      hasPrep = case recipe of
        LegacyPkgbuild {} -> True
        NativeKbuild _ m  ->
          either (const False) (const True) (selectEntry (Just "prepare") m)
            || not (null (recipeSources recipe))
      hasBuild = case recipe of
        NativeKbuild _ _ -> recipeHasEntry "build" recipe
        _                -> True
      hasCheck = cfgRunCheck cfg && case recipe of
        NativeKbuild _ _ -> recipeHasEntry "check" recipe
        _                -> False
      hasPkg = case recipe of
        NativeKbuild _ _ -> recipeHasEntry "package" recipe
        _                -> False
      srcPrepStages = case recipe of
        NativeKbuild _ m
          | not (null (recipeSources recipe))
          , Right _ <- selectEntry (Just "prepare") m ->
              let isoHome = workDir </> ".home"
              in [ prefix (stageEnvPrefix cfg "prepare" pkgBase workDir) $
                     prefix (prepareSandbox cfg workDir) $
                       closed $ do
                         fsMkdir (lit (T.pack (isoHome </> ".cache")))
                         fsMkdir (lit (T.pack (isoHome </> ".config")))
                         envSet "MAUR_SRCDIR" (lit (T.pack (workDir </> ".kbuild" </> "src")))
                         cd (lit (T.pack workDir))
                         liftAbort (autoPrepareProg workDir recipe)
                 ]
        _ -> []
      stages =
        srcPrepStages
        ++ [stagePrepareIn cfg pkgBase workDir mRec | hasPrep]
        ++ [stageBuildIn cfg pkgBase workDir mRec | hasBuild]
        ++ [stageCheckIn cfg pkgBase workDir mRec | hasCheck]
        ++ [stagePackageIn cfg pkgBase workDir recipe | hasPkg]
        ++ [stagePackIn cfg pkgBase workDir recipe | hasPkg]
        ++ [stageInstallIn cfg pkgBase workDir mRec False | doInstall]
  in runSeq stages
  where
    runSeq []       = closed (exit 0)
    runSeq [lastS]  = lastS
    runSeq (s : ss) = closed (guard s >> liftAbort (runSeq ss))

-- | Pipeline stages after @fetch@ and @review@: @prepare -> build [-> install]@.
buildAfterReviewPipeline
  :: KlineTerm r
  => MaurConfig
  -> Text         -- ^ Package base name
  -> Maybe Recipe -- ^ Optional loaded recipe
  -> Bool         -- ^ Install via pacman -U after building?
  -> Bool         -- ^ Pass --asdeps to pacman -U?
  -> Closed r
buildAfterReviewPipeline cfg pkgBase mRecipe doInstall asDeps = closed $ do
  guard (stagePrepare cfg pkgBase mRecipe)
  if doInstall
    then do
      guard (stageBuild cfg pkgBase mRecipe)
      liftAbort (stageInstallIn cfg pkgBase (pkgCacheDir cfg pkgBase) mRecipe asDeps)
    else
      liftAbort (stageBuild cfg pkgBase mRecipe)

-- | Pipeline stages after @fetch@: @review -> prepare -> build [-> install]@.
buildAfterFetchPipeline
  :: KlineTerm r
  => MaurConfig
  -> Text
  -> Maybe Recipe
  -> Bool
  -> Bool
  -> Closed r
buildAfterFetchPipeline cfg pkgBase mRecipe doInstall asDeps = closed $ do
  guard (stageReview cfg pkgBase)
  liftAbort (buildAfterReviewPipeline cfg pkgBase mRecipe doInstall asDeps)

-- | Full multi-stage pipeline for one AUR @pkgbase@:
-- @fetch -> review -> prepare -> build [-> install]@.
fullBuildPipeline
  :: KlineTerm r
  => MaurConfig
  -> Text
  -> Maybe Recipe
  -> Bool
  -> Bool
  -> Closed r
fullBuildPipeline cfg pkgBase mRecipe doInstall asDeps = closed $ do
  guard (stageFetch cfg pkgBase)
  liftAbort (buildAfterFetchPipeline cfg pkgBase mRecipe doInstall asDeps)
