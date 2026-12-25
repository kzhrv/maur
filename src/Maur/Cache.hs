-- | Build cache cleanup and safe read-only GPG public-keyring seeding for
-- isolated @maur@ sandboxes.
module Maur.Cache
  ( safeRemoveTree
  , findBuildArtifacts
  , cleanPkgArtifacts
  , cleanPackageCache
  , resolveHostGnupgDir
  , seedPublicKeyring
  , prepareSharedCacheMounts
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, when)
import Data.List (isInfixOf, sort)
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , getHomeDirectory
  , listDirectory
  , pathIsSymbolicLink
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Data.Text qualified as T
import System.Posix.Files (setFileMode)

import Maur.Config (MaurConfig (..), SandboxPolicy (..), SharedCache (..))

-- | Recursively remove a directory tree after restoring owner @rwx@ permissions
-- on subdirectories (needed because @makepkg@ sets @pkg/@ to mode @0111@).
safeRemoveTree :: FilePath -> IO ()
safeRemoveTree root = do
  exists <- doesPathExist root
  when exists $ do
    isLink <- pathIsSymbolicLink root
    if isLink
      then removeFile root
      else do
        isDir <- doesDirectoryExist root
        if not isDir
          then removeFile root
          else do
            fixPerms root
            removeDirectoryRecursive root
  where
    fixPerms d = do
      _ <- try @IOException (setFileMode d 0o755)
      eEntries <- try @IOException (listDirectory d)
      case eEntries of
        Left _ -> pure ()
        Right entries ->
          forM_ entries $ \name -> do
            let child = d </> name
            isL <- pathIsSymbolicLink child
            unless isL $ do
              isSub <- doesDirectoryExist child
              when isSub (fixPerms child)

-- | Locate build artifacts inside a single package cache directory while
-- preserving the git repository (@.git/@, @PKGBUILD@, @.SRCINFO@, @KBUILD.kl@).
findBuildArtifacts :: FilePath -> IO [FilePath]
findBuildArtifacts workDir = do
  exists <- doesDirectoryExist workDir
  if not exists
    then pure []
    else do
      entries <- sort <$> listDirectory workDir
      let isArtifact name =
            name `elem` ["src", "pkg", ".home", ".kbuild", ".build", ".maur.lock", ".maur-meta", ".maur-pkgver", ".maur-packagelist"]
              || ".pkg.tar" `isInfixOf` name
      pure [workDir </> f | f <- entries, isArtifact f]

-- | Remove build artifacts inside a single package directory (or list them
-- without deleting when @dryRun == True@).
cleanPkgArtifacts :: Bool -> FilePath -> IO [FilePath]
cleanPkgArtifacts dryRun workDir = do
  targets <- findBuildArtifacts workDir
  unless dryRun $
    forM_ targets safeRemoveTree
  pure targets

-- | Clean @$XDG_CACHE_HOME/maur/packages/@:
-- * @cleanAll == False@: removes build artifacts inside every cached package
--   while preserving git repos and @$XDG_STATE_HOME/maur/reviewed/@ history.
-- * @cleanAll == True@: removes every cached package directory under @packages/@.
cleanPackageCache :: MaurConfig -> Bool -> Bool -> IO [FilePath]
cleanPackageCache cfg cleanAll dryRun = do
  let pkgsRoot = cfgCacheDir cfg </> "packages"
  exists <- doesDirectoryExist pkgsRoot
  if not exists
    then pure []
    else do
      dirs <- sort <$> listDirectory pkgsRoot
      let fullDirs = [pkgsRoot </> d | d <- dirs]
      if cleanAll
        then do
          unless dryRun $
            forM_ fullDirs safeRemoveTree
          pure fullDirs
        else concat <$> mapM (cleanPkgArtifacts dryRun) fullDirs

-- | Resolve the host user's GPG home directory (@$GNUPGHOME@ or @~/.gnupg@).
resolveHostGnupgDir :: IO FilePath
resolveHostGnupgDir = do
  mGpg <- lookupEnv "GNUPGHOME"
  case mGpg of
    Just d | not (null d) -> pure d
    _                     -> (</> ".gnupg") <$> getHomeDirectory

-- | Seed ONLY public keyrings (@pubring.kbx@, @pubring.gpg@) from
-- @hostGnupgDir@ into @workDir/.home/.gnupg@ (mode @0700@) so @makepkg@ can
-- verify @validpgpkeys@ inside the Landlock sandbox without exposing host
-- private keys (@private-keys-v1.d/@, @secring.gpg@, or @gpg-agent@ sockets).
seedPublicKeyring :: FilePath -> FilePath -> IO [FilePath]
seedPublicKeyring hostGnupgDir workDir = do
  let dstDir = workDir </> ".home" </> ".gnupg"
  createDirectoryIfMissing True dstDir
  _ <- try @IOException (setFileMode dstDir 0o700)
  let publicFiles = ["pubring.kbx", "pubring.gpg"]
  fmap concat $ mapM (copyIfPresent dstDir) publicFiles
  where
    copyIfPresent dstDir name = do
      let src = hostGnupgDir </> name
          dst = dstDir </> name
      exists <- doesFileExist src
      if not exists
        then pure []
        else do
          res <- try @IOException $ do
            copyFile src dst
            setFileMode dst 0o600
          pure [name | Right () <- [res]]

-- | Ensure host shared cache directories and their in-sandbox mountpoint
-- targets (@workDir/.home/.shared/<name>@) exist before @ns.bind_rw@/@ns.bind_ro@.
prepareSharedCacheMounts :: MaurConfig -> FilePath -> IO ()
prepareSharedCacheMounts cfg workDir =
  forM_ (spSharedCaches (cfgSandbox cfg)) $ \sc -> do
    createDirectoryIfMissing True (scHostPath sc)
    createDirectoryIfMissing True (workDir </> ".home" </> ".shared" </> T.unpack (scName sc))
