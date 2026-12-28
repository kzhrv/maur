-- | Per-stage Linux sandbox prefixes built directly in the @kline@ 'KlineOpen'
-- algebra (polymorphic over @Posix@, @Sim@, and @Plan@!).
--
-- Uses @kline@'s full modern Linux isolation & supervision stack:
--
-- * Advisory per-package locking ('fdOpen' + 'fdLock' on FD 9)
-- * Process-tree supervision ('subreaper' + 'pdeathsig' @SIGTERM@)
-- * Rootless namespaces ('unshare' with @map_root=false@) + 'setHostname'
-- * Minimal @pivot_root@ rootfs skeleton (@tmpfs@ @/@ + explicit read-only
--   binds for @/usr@, @/etc@, @/var/lib/pacman@, dependency-derived
--   @/opt/\<subdir\>@ toolchains, minimal @/dev@, private @/tmp@, writable
--   @workDir@, and opt-in shared build caches, followed by @ns.remount_ro /@)
-- * Defense-in-depth capability drop ('capDrop'), resource limits ('rlimit'),
--   'noNewPrivs', kernel Landlock FS/net/scopes ('landlock'), and hardened
--   cBPF 'seccomp'.
module Maur.Sandbox
  ( stageEnvPrefix
  , pkgLockPrefix
  , fetchSandbox
  , prepareSandbox
  , buildSandbox
  , packageSandbox
  , tidyPackSandbox
  , srcinfoSandbox
  , srcinfoGuestDir
  , sharedCacheGuestPath
  , choosePivotStagingDir
  ) where

import Data.List (isPrefixOf, nub)
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath ((</>))
import System.Posix.Types (Fd (..))

import Kline
import Maur.Config (MaurConfig (..), SandboxPolicy (..), SharedCache (..), effectiveSandboxFor)

-- | Export standard @MAUR_*@ context variables so @plan.kl@ build steps and
-- recipes can inspect the active stage, package, and work directory.
stageEnvPrefix :: KlineOpen r => MaurConfig -> Text -> Text -> FilePath -> Prefix r
stageEnvPrefix cfg stage pkgBase workDir = do
  envSet "MAUR_STAGE"     (lit stage)
  envSet "MAUR_PKGBASE"   (lit pkgBase)
  envSet "MAUR_WORKDIR"   (lit (T.pack workDir))
  envSet "MAUR_CACHE_DIR" (lit (T.pack (cfgCacheDir cfg)))

-- | Acquire an exclusive advisory @flock(2)@ on FD 9 to serialize concurrent
-- @maur@ operations targeting the same package build directory.
pkgLockPrefix :: KlineOpen r => FilePath -> Prefix r
pkgLockPrefix lockPath = do
  fdOpen (Fd 9) OpenRW defaultOpenOpts (lit (T.pack lockPath))
  fdLock (Fd 9) LockExclusive False

-- | In-sandbox mountpoint path for an opt-in 'SharedCache'.
sharedCacheGuestPath :: FilePath -> SharedCache -> FilePath
sharedCacheGuestPath workDir sc =
  workDir </> ".home" </> ".shared" </> T.unpack (scName sc)

-- | Pick an existing host directory inside the private mount namespace to stage
-- the fresh @tmpfs@ rootfs without conflicting (ancestor or descendant) with
-- @workDir@ or any bound host path.
choosePivotStagingDir :: [FilePath] -> FilePath
choosePivotStagingDir boundPaths =
  case filter (not . conflictsAny) candidates of
    (d : _) -> d
    []      -> "/mnt"
  where
    candidates = ["/mnt", "/tmp", "/srv", "/media", "/var/tmp"]
    conflictsAny cand = any (pathsOverlap cand) boundPaths

pathsOverlap :: FilePath -> FilePath -> Bool
pathsOverlap a b =
  isSameOrUnder a b || isSameOrUnder b a

isSameOrUnder :: FilePath -> FilePath -> Bool
isSameOrUnder base child =
  let a' = stripTrailing base
      b' = stripTrailing child
  in a' == b' || (a' <> "/") `isPrefixOf` b'

stripTrailing :: FilePath -> FilePath
stripTrailing "/" = "/"
stripTrailing p   = reverse (dropWhile (== '/') (reverse p))

underSystemTree :: FilePath -> Bool
underSystemTree p =
  let p' = stripTrailing p
  in p' == "/usr" || "/usr/" `isPrefixOf` p'
       || p' == "/etc" || "/etc/" `isPrefixOf` p'
       || p' == "/var/lib/pacman" || "/var/lib/pacman/" `isPrefixOf` p'

guestMount :: FilePath -> FilePath -> FilePath
guestMount newRoot absPath =
  newRoot </> dropWhile (== '/') absPath

-- | Sandbox prefix for @fetch@ (git clone/pull from AUR):
-- serializes via @flock@, attaches @subreaper@ + @pdeathsig TERM@, allows
-- HTTPS/HTTP/SSH + DNS (TCP/UDP 53), and restricts writes strictly to
-- @cacheRoot@ and @/tmp@.
fetchSandbox :: KlineOpen r => MaurConfig -> Text -> FilePath -> Prefix r
fetchSandbox cfg pkgBase cacheRoot = do
  let sp = cfgSandbox cfg
  subreaper
  pdeathsig SigTerm
  pkgLockPrefix (cacheRoot </> (T.unpack pkgBase <> ".lock"))
  fdCloseFrom (Fd 10)
  envSet "HOME"                (lit (T.pack cacheRoot))
  envSet "GIT_CONFIG_GLOBAL"   (lit "/dev/null")
  envSet "GIT_CONFIG_NOSYSTEM" (lit "1")
  maybe (pure ()) (\nf -> rlimit [(RlimNofile, nf), (RlimCore, 0)]) (spNofileLimit sp)
  whenPrefix (spEnableLandlock sp) $ do
    noNewPrivs
    landlock
      [ LLPath LLReadExec (lit "/usr")
      , LLPath LLRead (lit "/etc")
      , LLPath LLRead (lit "/proc")
      , LLPath LLRead (lit "/run")
      , LLPath LLRead (lit "/dev")
      , LLPath LLReadWrite (lit "/dev/null")
      , LLPath LLReadWrite (lit "/tmp")
      , LLPath LLReadWrite (lit (T.pack cacheRoot))
      , LLNet LLConnectTcp 443
      , LLNet LLConnectTcp 80
      , LLNet LLConnectTcp 22
      , LLNet LLConnectTcp 53
      , LLNet LLConnectUdp 53
      , LLScope LLScopeSignals
      ]

-- | Assemble an isolated minimal rootfs via @tmpfs@ + read-only bind-mounts +
-- @ns.pivot_root@ + @ns.remount_ro /@, hiding host @$HOME@, unrelated
-- @/opt/*@ applications, @/run/user/*@ sockets, host @/dev/*@ hardware nodes,
-- and host @/var/*@ cleanly (@ENOENT@).
assemblePivotRootfs
  :: KlineOpen r
  => SandboxPolicy
  -> FilePath      -- ^ Package workDir (bound rw at identical guest path)
  -> Bool          -- ^ Is this an offline build (no /run resolv bind, ro caches)?
  -> Bool          -- ^ Apply optional spTmpfsBuild scratch on workDir/.build?
  -> Prefix r
assemblePivotRootfs sp workDir isOffline withTmpfsBuild = do
  let extraBinds = nub $ filter (\p -> not (underSystemTree p) && not (isSameOrUnder workDir p)) $
        spAutoOptPaths sp ++ spExtraRxPaths sp ++ spExtraRoPaths sp
      allHostPaths = workDir : extraBinds ++ map scHostPath (spSharedCaches sp)
      newRoot      = choosePivotStagingDir allHostPaths
      g p          = lit (T.pack (guestMount newRoot p))

  -- 1. Fresh empty tmpfs root skeleton
  mountTmpfs (lit (T.pack newRoot)) (Just (64 * 1024 * 1024))

  -- 2. Arch merged-/usr system runtime & read-only /etc + pacman DB
  mountBindRo (lit "/usr") (g "/usr")
  mountSymlink (lit "usr/bin") (g "/bin")
  mountSymlink (lit "usr/bin") (g "/sbin")
  mountSymlink (lit "usr/lib") (g "/lib")
  mountSymlink (lit "usr/lib") (g "/lib64")
  mountBindRo (lit "/etc") (g "/etc")
  mountBindRo (lit "/var/lib/pacman") (g "/var/lib/pacman")

  -- 3. Private /proc (when PID namespace active) or bind-mounted /proc, plus /sys
  if spEnablePidNs sp
    then mountProc (g "/proc")
    else mountBindRw (lit "/proc") (g "/proc")
  mountBindRw (lit "/sys") (g "/sys")

  -- 4. Online DNS resolv.conf target ONLY (never exposes /run/user/* sockets!)
  whenPrefix (not isOffline) $
    case spResolvConfTarget sp of
      Just resolvPath -> mountBindRo (lit (T.pack resolvPath)) (g resolvPath)
      Nothing         -> pure ()

  -- 5. Minimal synthetic /dev (no host GPUs, disks, USB, or input devices!)
  mountTmpfs (g "/dev") (Just (4 * 1024 * 1024))
  mountBindRw (lit "/dev/null")    (g "/dev/null")
  mountBindRw (lit "/dev/zero")    (g "/dev/zero")
  mountBindRw (lit "/dev/full")    (g "/dev/full")
  mountBindRo (lit "/dev/random")  (g "/dev/random")
  mountBindRo (lit "/dev/urandom") (g "/dev/urandom")
  mountBindRw (lit "/dev/tty")     (g "/dev/tty")
  mountTmpfs  (g "/dev/shm") Nothing
  mountSymlink (lit "/proc/self/fd")   (g "/dev/fd")
  mountSymlink (lit "/proc/self/fd/0") (g "/dev/stdin")
  mountSymlink (lit "/proc/self/fd/1") (g "/dev/stdout")
  mountSymlink (lit "/proc/self/fd/2") (g "/dev/stderr")

  -- 6. Private writable guest /tmp (mounted BEFORE workDir/extraBinds so a
  --    workDir located under /tmp in tests layers cleanly on top!)
  mountTmpfs (g "/tmp") Nothing

  -- 7. Dependency-derived /opt/<subdir> toolchains + user sandbox_rx/sandbox_ro
  mapM_ (\p -> mountBindRo (lit (T.pack p)) (g p)) extraBinds

  -- 8. Package workDir (rw at identical path so PATH/hooks/MAUR_WORKDIR match)
  mountBindRw (lit (T.pack workDir)) (g workDir)

  -- 9. Optional tmpfs BUILDDIR inside workDir/.build
  whenPrefix withTmpfsBuild $
    case spTmpfsBuild sp of
      Nothing -> pure ()
      Just sz -> do
        let buildScratch = workDir </> ".build"
        mountTmpfs (g buildScratch) (Just sz)
        envSet "BUILDDIR" (lit (T.pack buildScratch))

  -- 10. Opt-in shared caches mounted inside workDir/.home/.shared/<name>
  mapM_ (mountSharedCacheAt newRoot workDir isOffline) (spSharedCaches sp)

  -- 11. Pivot into the assembled rootfs and lock / + /dev read-only
  pivotRoot (lit (T.pack newRoot))
  mountRemountRo (lit "/")
  mountRemountRo (lit "/dev")

-- | Sandbox prefix for @prepare@ (@makepkg --nobuild@ or @KBUILD.kl@ prepare):
-- serializes via @flock@, sets @subreaper@ + @pdeathsig TERM@, enters a
-- rootless @user+mount+uts@ namespace (@map_root=false@), pivots into a minimal
-- rootfs with dependency-derived @/opt/\<subdir\>@ grants and rw shared caches,
-- drops all capabilities, and stacks Landlock + hardened seccomp while keeping
-- network open for upstream fetches.
prepareSandbox :: KlineOpen r => MaurConfig -> FilePath -> Prefix r
prepareSandbox cfg workDir = do
  let sp           = cfgSandbox cfg
      workUnderTmp = isUnderTmp workDir
      isoHome      = workDir </> ".home"
      usePivot     = spEnablePivotRoot sp
      usePid       = usePivot && spEnablePidNs sp
  subreaper
  pdeathsig SigTerm
  pkgLockPrefix (workDir </> ".maur.lock")
  fdCloseFrom (Fd 10)
  envSet "HOME"            (lit (T.pack isoHome))
  envSet "XDG_CACHE_HOME"  (lit (T.pack (isoHome </> ".cache")))
  envSet "XDG_CONFIG_HOME" (lit (T.pack (isoHome </> ".config")))
  unshare ([NsUser, NsMount, NsUts] ++ [NsPid | usePid]) False
  setHostname (lit "maur-prepare")
  if usePivot
    then assemblePivotRootfs sp workDir False False
    else do
      if workUnderTmp
        then envSet "TMPDIR" (lit (T.pack workDir))
        else mountTmpfs (lit "/tmp") Nothing
      mapM_ (mountSharedCacheDirect workDir False) (spSharedCaches sp)
  capDrop []
  maybe (pure ()) (\nf -> rlimit [(RlimNofile, nf), (RlimCore, 0)]) (spNofileLimit sp)
  noNewPrivs
  whenPrefix (spEnableLandlock sp) $
    landlock $
      [ LLPath LLReadExec (lit "/usr")
      , LLPath LLRead (lit "/etc")
      , LLPath LLRead (lit "/proc")
      , LLPath LLRead (lit "/sys")
      , LLPath LLRead (lit "/dev")
      , LLPath LLRead (lit "/var/lib/pacman")
      , LLPath LLReadWrite (lit "/dev/null")
      , LLPath LLReadWrite (lit "/dev/zero")
      , LLPath LLReadWrite (lit "/dev/full")
      , LLPath LLReadWrite (lit "/dev/tty")
      , LLPath LLReadWrite (lit "/dev/shm")
      , LLPath LLReadWriteExec (lit (T.pack workDir))
      , LLScope LLScopeSignals
      ]
      ++ [LLPath LLReadWriteExec (lit "/tmp") | usePivot || not workUnderTmp]
      ++ resolvLandlockRules sp usePivot False
      ++ optDirLandlockRules sp usePivot
      ++ [ LLPath (if scExec sc then LLReadWriteExec else LLReadWrite)
                  (lit (T.pack (sharedCacheGuestPath workDir sc)))
         | sc <- spSharedCaches sp
         ]
      ++ map (LLPath LLReadExec . lit . T.pack) (nub (spAutoOptPaths sp ++ spExtraRxPaths sp))
      ++ map (LLPath LLRead . lit . T.pack) (spExtraRoPaths sp)
  whenPrefix (spEnableSeccomp sp) $
    seccomp (sandboxSeccompSpec sp)

-- | Sandbox prefix for @build@ / @check@:
-- by default enters an **offline** rootless @user+net+mount+uts@ namespace
-- (@map_root=false@), pivots into a minimal rootfs containing only @/usr@,
-- @/etc@, @/var/lib/pacman@, dependency-derived @/opt/\<subdir\>@ toolchains,
-- minimal @/dev@, private @/tmp@, writable @workDir@, and opt-in shared caches
-- (read-only for @gomodcache@/@cargo_home@ when offline, read-write for
-- @ccache@), drops all capabilities, and stacks Landlock (@net none@) +
-- hardened seccomp.
buildSandbox :: KlineOpen r => MaurConfig -> Text -> FilePath -> Prefix r
buildSandbox cfg pkgBase workDir = do
  let sp           = effectiveSandboxFor cfg pkgBase
      workUnderTmp = isUnderTmp workDir
      isoHome      = workDir </> ".home"
      isOffline    = spOfflineBuild sp
      usePivot     = spEnablePivotRoot sp
      usePid       = usePivot && spEnablePidNs sp
      nss = (if isOffline
               then [NsUser, NsNet, NsMount, NsUts]
               else [NsUser, NsMount, NsUts])
              ++ [NsPid | usePid]
  subreaper
  pdeathsig SigTerm
  pkgLockPrefix (workDir </> ".maur.lock")
  fdCloseFrom (Fd 10)
  envSet "HOME"            (lit (T.pack isoHome))
  envSet "XDG_CACHE_HOME"  (lit (T.pack (isoHome </> ".cache")))
  envSet "XDG_CONFIG_HOME" (lit (T.pack (isoHome </> ".config")))
  unshare nss False
  setHostname (lit "maur-build")
  if usePivot
    then assemblePivotRootfs sp workDir isOffline True
    else do
      if workUnderTmp
        then envSet "TMPDIR" (lit (T.pack workDir))
        else mountTmpfs (lit "/tmp") Nothing
      case spTmpfsBuild sp of
        Nothing -> pure ()
        Just sz -> do
          let buildScratch = lit (T.pack (workDir </> ".build"))
          mountTmpfs buildScratch (Just sz)
          envSet "BUILDDIR" buildScratch
      mapM_ (mountSharedCacheDirect workDir isOffline) (spSharedCaches sp)
  capDrop []
  maybe (pure ()) (\nf -> rlimit [(RlimNofile, nf), (RlimCore, 0)]) (spNofileLimit sp)
  noNewPrivs
  whenPrefix (spEnableLandlock sp) $
    landlock $
      [ LLPath LLReadExec (lit "/usr")
      , LLPath LLRead (lit "/etc")
      , LLPath LLRead (lit "/proc")
      , LLPath LLRead (lit "/sys")
      , LLPath LLRead (lit "/dev")
      , LLPath LLRead (lit "/var/lib/pacman")
      , LLPath LLReadWrite (lit "/dev/null")
      , LLPath LLReadWrite (lit "/dev/zero")
      , LLPath LLReadWrite (lit "/dev/full")
      , LLPath LLReadWrite (lit "/dev/tty")
      , LLPath LLReadWrite (lit "/dev/shm")
      , LLPath LLReadWriteExec (lit (T.pack workDir))
      , LLScope LLScopeSignals
      ]
      ++ [LLPath LLReadWriteExec (lit "/tmp") | usePivot || not workUnderTmp]
      ++ [ LLPath (sharedCacheLandlockAccess isOffline sc)
                  (lit (T.pack (sharedCacheGuestPath workDir sc)))
         | sc <- spSharedCaches sp
         ]
      ++ [LLNetNone | isOffline]
      ++ resolvLandlockRules sp usePivot isOffline
      ++ optDirLandlockRules sp usePivot
      ++ map (LLPath LLReadExec . lit . T.pack) (nub (spAutoOptPaths sp ++ spExtraRxPaths sp))
      ++ map (LLPath LLRead . lit . T.pack) (spExtraRoPaths sp)
  whenPrefix (spEnableSeccomp sp) $
    seccomp (sandboxSeccompSpec sp)

-- | Sandbox prefix for @package@ (running @PKGBUILD@ @package()@ /
-- @package_\<subpkg\>()@ with **zero @fakeroot@**): enters a strictly offline
-- rootless @user+net+mount+uts@ namespace with @map_root=true@ (@0 -> host_uid@
-- so kernel @stat()@/@chown(0,0)@ see @root:root@ without any @LD_PRELOAD@ or
-- @faked@ daemon), pivots into the minimal read-only rootfs with @/opt/\<subdir\>@
-- and @sandbox_rx@/@sandbox_ro@ grants (no shared build caches), drops all
-- capabilities, and stacks Landlock (@net none@) + hardened seccomp.
packageSandbox :: KlineOpen r => MaurConfig -> Text -> FilePath -> Prefix r
packageSandbox cfg _pkgBase workDir =
  let sp0 = cfgSandbox cfg
      sp1 = sp0
        { spOfflineBuild       = True
        , spAllowNetBuildGlobs = []
        , spSharedCaches       = []
        , spTmpfsBuild         = Nothing
        }
  in offlineRootlessSandbox sp1 "maur-package" True workDir

-- | Minimal sandbox prefix for @tidy@ and @pack@: strictly offline rootless
-- @user+net+mount+uts@ with @map_root=true@ (zero @fakeroot@), minimal
-- @pivot_root@ rootfs containing ONLY @/usr@, @/etc@, @/var/lib/pacman@ RO,
-- minimal @/dev@, private @/tmp@, and writable @workDir@ (zero @/opt/*@, zero
-- @sandbox_rx/ro@, zero shared caches), capability drop, Landlock (@net none@),
-- and hardened seccomp.
tidyPackSandbox :: KlineOpen r => MaurConfig -> FilePath -> Prefix r
tidyPackSandbox cfg workDir =
  let sp0 = cfgSandbox cfg
      sp1 = sp0
        { spOfflineBuild       = True
        , spAllowNetBuildGlobs = []
        , spAutoOptPaths       = []
        , spExtraRxPaths       = []
        , spExtraRoPaths       = []
        , spSharedCaches       = []
        , spTmpfsBuild         = Nothing
        }
  in offlineRootlessSandbox sp1 "maur-pack" True workDir

-- | In-sandbox directory path where 'srcinfoSandbox' mounts @pkgDir@ read-only.
srcinfoGuestDir :: MaurConfig -> FilePath -> FilePath
srcinfoGuestDir cfg pkgDir
  | spEnablePivotRoot (cfgSandbox cfg) = "/work"
  | otherwise                          = pkgDir

-- | Strictly offline, read-only sandbox for evaluating hand-written @PKGBUILD@
-- metadata queries (@makepkg --printsrcinfo@ / @--packagelist@):
--
-- * Rootless @user+net+mount+uts+pid@ namespace (@map_root=false@)
-- * @pivot_root@ into minimal RO @tmpfs@ rootfs mounting @pkgDir@ read-only at
--   @/work@ (neither host paths/usernames nor host @$HOME@ exist inside)
-- * Private non-executable 16 MiB @/tmp@, zero @/var/lib/pacman@, zero @/opt@,
--   zero @/run@, zero shared caches
-- * @cap.drop@, strict @rlimit@ (4 MiB fsize, 10 s CPU, 256 FDs, 0 core),
--   @no_new_privs@, Landlock (@LLRead /work@, @LLNetNone@), and hardened seccomp.
srcinfoSandbox :: KlineOpen r => MaurConfig -> FilePath -> Prefix r
srcinfoSandbox cfg pkgDir = do
  let sp       = cfgSandbox cfg
      usePivot = spEnablePivotRoot sp
      usePid   = usePivot && spEnablePidNs sp
      guestDir = srcinfoGuestDir cfg pkgDir
      newRoot  = choosePivotStagingDir [pkgDir]
      g p      = lit (T.pack (guestMount newRoot p))
  subreaper
  pdeathsig SigTerm
  fdCloseFrom (Fd 10)
  envSet "HOME"            (lit "/tmp")
  envSet "XDG_CACHE_HOME"  (lit "/tmp")
  envSet "XDG_CONFIG_HOME" (lit "/tmp")
  envSet "BUILDDIR"        (lit "/tmp")
  envSet "PKGDEST"         (lit "/tmp")
  envSet "SRCDEST"         (lit "/tmp")
  envSet "SRCPKGDEST"      (lit "/tmp")
  envSet "LOGDEST"         (lit "/tmp")
  unshare ([NsUser, NsNet, NsMount, NsUts] ++ [NsPid | usePid]) False
  setHostname (lit "maur-srcinfo")
  if usePivot
    then do
      mountTmpfs (lit (T.pack newRoot)) (Just (32 * 1024 * 1024))
      mountBindRo (lit "/usr") (g "/usr")
      mountSymlink (lit "usr/bin") (g "/bin")
      mountSymlink (lit "usr/bin") (g "/sbin")
      mountSymlink (lit "usr/lib") (g "/lib")
      mountSymlink (lit "usr/lib") (g "/lib64")
      mountBindRo (lit "/etc") (g "/etc")
      if spEnablePidNs sp
        then mountProc (g "/proc")
        else mountBindRw (lit "/proc") (g "/proc")
      mountTmpfs (g "/dev") (Just (2 * 1024 * 1024))
      mountBindRw (lit "/dev/null")    (g "/dev/null")
      mountBindRw (lit "/dev/zero")    (g "/dev/zero")
      mountBindRw (lit "/dev/full")    (g "/dev/full")
      mountBindRo (lit "/dev/random")  (g "/dev/random")
      mountBindRo (lit "/dev/urandom") (g "/dev/urandom")
      mountSymlink (lit "/proc/self/fd")   (g "/dev/fd")
      mountSymlink (lit "/proc/self/fd/0") (g "/dev/stdin")
      mountSymlink (lit "/proc/self/fd/1") (g "/dev/stdout")
      mountSymlink (lit "/proc/self/fd/2") (g "/dev/stderr")
      mountTmpfs (g "/tmp") (Just (16 * 1024 * 1024))
      mountBindRo (lit (T.pack pkgDir)) (g "/work")
      pivotRoot (lit (T.pack newRoot))
      mountRemountRo (lit "/")
      mountRemountRo (lit "/dev")
    else do
      whenPrefix (not (isUnderTmp pkgDir)) $
        mountTmpfs (lit "/tmp") (Just (16 * 1024 * 1024))
  capDrop []
  rlimit
    [ (RlimFsize, 4 * 1024 * 1024)
    , (RlimCpu, 10)
    , (RlimNofile, 256)
    , (RlimCore, 0)
    ]
  noNewPrivs
  whenPrefix (spEnableLandlock sp) $
    landlock
      [ LLPath LLReadExec (lit "/usr")
      , LLPath LLRead (lit "/etc")
      , LLPath LLRead (lit "/proc")
      , LLPath LLRead (lit "/dev")
      , LLPath LLReadWrite (lit "/dev/null")
      , LLPath LLReadWrite (lit "/dev/zero")
      , LLPath LLReadWrite (lit "/dev/full")
      , LLPath LLReadWrite (lit "/tmp")
      , LLPath LLRead (lit (T.pack guestDir))
      , LLNetNone
      , LLScope LLScopeSignals
      ]
  whenPrefix (spEnableSeccomp sp) $
    seccomp (sandboxSeccompSpec sp)

offlineRootlessSandbox :: KlineOpen r => SandboxPolicy -> Text -> Bool -> FilePath -> Prefix r
offlineRootlessSandbox sp hostName mapRoot workDir = do
  let workUnderTmp = isUnderTmp workDir
      isoHome      = workDir </> ".home"
      usePivot     = spEnablePivotRoot sp
      usePid       = usePivot && spEnablePidNs sp
  subreaper
  pdeathsig SigTerm
  pkgLockPrefix (workDir </> ".maur.lock")
  fdCloseFrom (Fd 10)
  envSet "HOME"            (lit (T.pack isoHome))
  envSet "XDG_CACHE_HOME"  (lit (T.pack (isoHome </> ".cache")))
  envSet "XDG_CONFIG_HOME" (lit (T.pack (isoHome </> ".config")))
  unshare ([NsUser, NsNet, NsMount, NsUts] ++ [NsPid | usePid]) mapRoot
  setHostname (lit hostName)
  if usePivot
    then assemblePivotRootfs sp workDir True False
    else do
      if workUnderTmp
        then envSet "TMPDIR" (lit (T.pack workDir))
        else mountTmpfs (lit "/tmp") Nothing
  capDrop []
  maybe (pure ()) (\nf -> rlimit [(RlimNofile, nf), (RlimCore, 0)]) (spNofileLimit sp)
  noNewPrivs
  whenPrefix (spEnableLandlock sp) $
    landlock $
      [ LLPath LLReadExec (lit "/usr")
      , LLPath LLRead (lit "/etc")
      , LLPath LLRead (lit "/proc")
      , LLPath LLRead (lit "/sys")
      , LLPath LLRead (lit "/dev")
      , LLPath LLRead (lit "/var/lib/pacman")
      , LLPath LLReadWrite (lit "/dev/null")
      , LLPath LLReadWrite (lit "/dev/zero")
      , LLPath LLReadWrite (lit "/dev/full")
      , LLPath LLReadWrite (lit "/dev/tty")
      , LLPath LLReadWrite (lit "/dev/shm")
      , LLPath LLReadWriteExec (lit (T.pack workDir))
      , LLNetNone
      , LLScope LLScopeSignals
      ]
      ++ [LLPath LLReadWriteExec (lit "/tmp") | usePivot || not workUnderTmp]
      ++ optDirLandlockRules sp usePivot
      ++ map (LLPath LLReadExec . lit . T.pack) (nub (spAutoOptPaths sp ++ spExtraRxPaths sp))
      ++ map (LLPath LLRead . lit . T.pack) (spExtraRoPaths sp)
  whenPrefix (spEnableSeccomp sp) $
    seccomp (sandboxSeccompSpec sp)

resolvLandlockRules :: KlineOpen r => SandboxPolicy -> Bool -> Bool -> [LandlockRule (Val r)]
resolvLandlockRules _ _ True = []
resolvLandlockRules sp True False =
  case spResolvConfTarget sp of
    Just p  -> [LLPath LLRead (lit (T.pack p))]
    Nothing -> []
resolvLandlockRules _ False False =
  [LLPath LLRead (lit "/run")]

-- | When @pivot_root@ is active and one or more @/opt/\<subdir\>@ toolchains
-- are bound into the synthetic @/opt@, allow @readdir("/opt")@ in Landlock
-- (safe because unrelated host @/opt/*@ dirs do not exist in the namespace).
optDirLandlockRules :: KlineOpen r => SandboxPolicy -> Bool -> [LandlockRule (Val r)]
optDirLandlockRules sp usePivot
  | usePivot && any ("/opt/" `isPrefixOf`) (spAutoOptPaths sp ++ spExtraRxPaths sp ++ spExtraRoPaths sp) =
      [LLPath LLRead (lit "/opt")]
  | otherwise = []

sharedCacheLandlockAccess :: Bool -> SharedCache -> LandlockAccess
sharedCacheLandlockAccess isOffline sc =
  case (isOffline && scReadOnlyBuild sc, scExec sc) of
    (True,  True)  -> LLReadExec
    (True,  False) -> LLRead
    (False, True)  -> LLReadWriteExec
    (False, False) -> LLReadWrite

mountSharedCacheAt :: KlineOpen r => FilePath -> FilePath -> Bool -> SharedCache -> Prefix r
mountSharedCacheAt newRoot workDir isOfflineBuild sc = do
  let guest    = sharedCacheGuestPath workDir sc
      guestInR = guestMount newRoot guest
      useRo    = isOfflineBuild && scReadOnlyBuild sc
  if useRo
    then mountBindRo (lit (T.pack (scHostPath sc))) (lit (T.pack guestInR))
    else mountBindRw (lit (T.pack (scHostPath sc))) (lit (T.pack guestInR))
  envSet (scEnvVar sc) (lit (T.pack guest))
  whenPrefix (scName sc == "ccache") (ccacheEnvPrefix workDir)

mountSharedCacheDirect :: KlineOpen r => FilePath -> Bool -> SharedCache -> Prefix r
mountSharedCacheDirect workDir isOfflineBuild sc = do
  let guest = sharedCacheGuestPath workDir sc
      useRo = isOfflineBuild && scReadOnlyBuild sc
  if useRo
    then mountBindRo (lit (T.pack (scHostPath sc))) (lit (T.pack guest))
    else mountBindRw (lit (T.pack (scHostPath sc))) (lit (T.pack guest))
  envSet (scEnvVar sc) (lit (T.pack guest))
  whenPrefix (scName sc == "ccache") (ccacheEnvPrefix workDir)

ccacheEnvPrefix :: KlineOpen r => FilePath -> Prefix r
ccacheEnvPrefix workDir = do
  oldPath <- envGetOr "PATH" (lit "/usr/local/sbin:/usr/local/bin:/usr/bin")
  envSet "PATH"              (concatVals [lit "/usr/lib/ccache/bin:", oldPath])
  envSet "CCACHE_BASEDIR"    (lit (T.pack workDir))
  envSet "CCACHE_NOHASHDIR"  (lit "1")
  envSet "CCACHE_SLOPPINESS" (lit "pch_defines,time_macros,include_file_mtime,include_file_ctime")

isUnderTmp :: FilePath -> Bool
isUnderTmp p =
  let t = T.pack p
  in t == "/tmp" || "/tmp/" `T.isPrefixOf` t

whenPrefix :: Applicative m => Bool -> m () -> m ()
whenPrefix True  act = act
whenPrefix False _   = pure ()

sandboxSeccompSpec :: SandboxPolicy -> SeccompSpec a
sandboxSeccompSpec sp = case spExtraSeccompDeny sp of
  [] -> SeccompByProfile SeccompHardened
  ds -> SeccompComposed (Just SeccompHardened) ds
