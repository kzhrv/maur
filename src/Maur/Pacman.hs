-- | Pure CLI bridge to @pacman@ and @vercmp@ — never touches @libalpm@ directly.
--
-- Read-only DB queries use @pacman -Q/-Qm/-T/-Sql@ and @vercmp@; mutating
-- system transactions are built as @kline@ 'Closed' continuations so they
-- participate in @Plan@, @Sim@, and @Posix@ execution uniformly.
module Maur.Pacman
  ( InstalledPkg (..)
  , parsePacmanQ
  , extractPkgNameFromArchive
  , filterRequestedPkgFiles
  , queryInstalled
  , queryForeign
  , queryRepoNames
  , queryUnsatisfiedDeps
  , queryRepoProvider
  , parsePacmanQiDeps
  , extractOptPrefixes
  , queryDepOptPrefixes
  , resolveRecipeOptPrefixes
  , vercmpGt
  , pacmanSyncUpgradeProg
  , pacmanInstallRepoProg
  , pacmanInstallExplicitRepoProg
  , pacmanInstallPkgFilesProg
  , pacmanPassProg
  ) where

import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesDirectoryExist)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcessWithExitCode)

import Kline (Arg (..), Closed, KlineTerm, closed, exec, exit, lit)
import Maur.Config (MaurConfig (..), renderColorMode)
import Maur.Recipe (Recipe, recipeCheckDepends, recipeDepends, recipeMakeDepends)
import Maur.SrcInfo (DepSpec (..), parseDepSpec, renderDepSpec)

data InstalledPkg = InstalledPkg
  { ipName    :: !Text
  , ipVersion :: !Text
  }
  deriving (Eq, Show)

-- | Parse @pacman -Q@ / @pacman -Qm@ lines (@name version@).
parsePacmanQ :: Text -> [InstalledPkg]
parsePacmanQ raw =
  [ InstalledPkg nm ver
  | line <- T.lines raw
  , let ws = T.words line
  , (nm : ver : _) <- [ws]
  ]

-- | Extract the exact Arch @pkgname@ from a built package archive filename
-- (@<pkgname>-<pkgver>-<pkgrel>-<arch>.pkg.tar.<ext>@).
-- Because @pkgver@, @pkgrel@, and @arch@ never contain hyphens, dropping the
-- final 3 hyphen-delimited fields recovers @pkgname@ unambiguously.
extractPkgNameFromArchive :: FilePath -> Maybe Text
extractPkgNameFromArchive path =
  let base = T.pack (takeFileName path)
      (stem, ext) = T.breakOn ".pkg.tar" base
  in if T.null ext
       then Nothing
       else
         let parts = T.splitOn "-" stem
         in if length parts >= 4
              then Just (T.intercalate "-" (take (length parts - 3) parts))
              else Nothing

-- | Filter a list of built package archives to only the requested split
-- @pkgname@s (falling back to all archives when @wanted@ is empty or when
-- custom non-standard filenames match nothing).
filterRequestedPkgFiles :: Set Text -> [FilePath] -> [FilePath]
filterRequestedPkgFiles wanted files
  | Set.null wanted = files
  | otherwise =
      let matched =
            [ f
            | f <- files
            , Just nm <- [extractPkgNameFromArchive f]
            , Set.member nm wanted
            ]
      in if null matched then files else matched

runPacmanRead :: MaurConfig -> [String] -> IO (Either Text Text)
runPacmanRead cfg args = do
  (ec, out, err) <- readProcessWithExitCode (T.unpack (cfgPacmanBin cfg)) args ""
  case ec of
    ExitSuccess -> pure (Right (T.pack out))
    ExitFailure c
      -- pacman -Qm returns exit 1 with empty stdout/stderr when no foreign pkgs exist
      | null out && null err && c == 1 -> pure (Right "")
      | otherwise ->
          pure $ Left ("pacman " <> T.unwords (map T.pack args) <> " failed: " <> T.strip (T.pack err))

-- | Query all locally installed packages (@pacman -Q@).
queryInstalled :: MaurConfig -> IO (Either Text (Map Text Text))
queryInstalled cfg =
  fmap (Map.fromList . map (\p -> (ipName p, ipVersion p)) . parsePacmanQ)
    <$> runPacmanRead cfg ["-Q"]

-- | Query foreign (AUR / locally built) packages (@pacman -Qm@).
queryForeign :: MaurConfig -> IO (Either Text [InstalledPkg])
queryForeign cfg = fmap parsePacmanQ <$> runPacmanRead cfg ["-Qm"]

-- | Query all package names available in configured official sync repos (@pacman -Sql@).
queryRepoNames :: MaurConfig -> IO (Either Text (Set Text))
queryRepoNames cfg =
  fmap (Set.fromList . filter (not . T.null) . map T.strip . T.lines)
    <$> runPacmanRead cfg ["-Sql"]

-- | Return dependency specs not currently satisfied by the local pacman DB (@pacman -T@).
queryUnsatisfiedDeps :: MaurConfig -> [DepSpec] -> IO (Either Text [Text])
queryUnsatisfiedDeps _ [] = pure (Right [])
queryUnsatisfiedDeps cfg deps = do
  let args = "-T" : map (T.unpack . renderDepSpec) deps
  (ec, out, err) <- readProcessWithExitCode (T.unpack (cfgPacmanBin cfg)) args ""
  case ec of
    ExitSuccess -> pure (Right [])
    ExitFailure 127 ->
      -- pacman -T exits 127 when one or more dependencies are unsatisfied and prints them
      pure (Right (filter (not . T.null) (map T.strip (T.lines (T.pack out)))))
    ExitFailure c ->
      pure $ Left ("pacman -T failed (exit " <> T.pack (show c) <> "): " <> T.strip (T.pack err))

-- | Query official sync repositories for a package satisfying @dep@ (handling
-- virtual @provides@ like @sh@, @libalpm.so=15-64@, and version constraints)
-- using @pacman -Sp --noconfirm --print-format '%n'@.
queryRepoProvider :: MaurConfig -> DepSpec -> IO (Maybe Text)
queryRepoProvider cfg dep = do
  let spec = T.unpack (renderDepSpec dep)
  (ec, out, _) <- readProcessWithExitCode
    (T.unpack (cfgPacmanBin cfg))
    ["-Sp", "--noconfirm", "--print-format", "%n", spec]
    ""
  case ec of
    ExitSuccess ->
      case filter (not . T.null) (map T.strip (T.lines (T.pack out))) of
        (prov : _) -> pure (Just prov)
        []         -> pure Nothing
    ExitFailure _ -> pure Nothing

-- | Parse locale-independent (@LC_ALL=C@) @pacman -Qi@ output into
-- @(realPkgName, depNamesWithoutVersions)@ pairs, handling multi-line
-- continuation lines in @Depends On@.
parsePacmanQiDeps :: Text -> [(Text, [Text])]
parsePacmanQiDeps raw =
  finalize Nothing [] False [] (T.lines raw)
  where
    finalize mName deps _ acc [] =
      reverse (maybe acc (\n -> (n, reverse deps) : acc) mName)
    finalize mName deps inDeps acc (line : rest)
      | T.null (T.strip line) =
          let acc' = maybe acc (\n -> (n, reverse deps) : acc) mName
          in finalize Nothing [] False acc' rest
      | " " `T.isPrefixOf` line || "\t" `T.isPrefixOf` line =
          if inDeps
            then finalize mName (revParseDeps line ++ deps) True acc rest
            else finalize mName deps False acc rest
      | otherwise =
          case T.breakOn ":" line of
            (kRaw, vRaw)
              | T.null vRaw -> finalize mName deps False acc rest
              | otherwise ->
                  let key = T.strip kRaw
                      val = T.strip (T.drop 1 vRaw)
                  in case key of
                       "Name" ->
                         let acc' = maybe acc (\n -> (n, reverse deps) : acc) mName
                         in finalize (if T.null val then Nothing else Just val) [] False acc' rest
                       "Depends On" ->
                         finalize mName (revParseDeps val ++ deps) True acc rest
                       _ ->
                         finalize mName deps False acc rest

    revParseDeps txt =
      reverse
        [ depName (parseDepSpec w)
        | w <- T.words txt
        , w /= "None"
        , not (T.null w)
        ]

-- | Extract sorted unique top-level @/opt/\<subdir\>@ directory prefixes from
-- @pacman -Qql@ file listings.
extractOptPrefixes :: Text -> [FilePath]
extractOptPrefixes raw =
  Set.toAscList $ Set.fromList
    [ "/opt/" <> T.unpack sub
    | line <- T.lines raw
    , Just afterOpt <- [T.stripPrefix "/opt/" (T.strip line)]
    , let sub = T.takeWhile (/= '/') afterOpt
    , not (T.null sub)
    , sub /= "."
    , sub /= ".."
    ]

-- | Run @pacman@ with @LC_ALL=C@ and return stdout even when @pacman@ exits
-- non-zero (e.g. when a query batch mixes installed and not-yet-installed deps).
runPacmanC :: MaurConfig -> [String] -> IO Text
runPacmanC cfg args = do
  baseEnv <- filter (\(k, _) -> k /= "LC_ALL" && k /= "LANG" && k /= "LANGUAGE") <$> getEnvironment
  let cp = (proc (T.unpack (cfgPacmanBin cfg)) args)
        { env = Just (("LC_ALL", "C") : baseEnv) }
  (_, out, _) <- readCreateProcessWithExitCode cp ""
  pure (T.pack out)

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (h, t) = splitAt n xs in h : chunksOf n t

-- | Derive sorted unique existing @/opt/\<subdir\>@ directories owned by the
-- installed transitive dependency closure of @deps@ (resolving virtual
-- @provides@ and meta-packages via batched @LC_ALL=C pacman -Qi@ + @-Qql@).
queryDepOptPrefixes :: MaurConfig -> [DepSpec] -> IO [FilePath]
queryDepOptPrefixes _ [] = pure []
queryDepOptPrefixes cfg deps = do
  realPkgs <- bfs (16 :: Int) Set.empty Set.empty (Set.fromList [depName d | d <- deps, not (T.null (depName d))])
  if Set.null realPkgs
    then pure []
    else do
      rawLists <- mapM (\ch -> runPacmanC cfg ("-Qql" : map T.unpack ch)) (chunksOf 256 (Set.toAscList realPkgs))
      let candidates = extractOptPrefixes (T.unlines rawLists)
      fmap catMaybes $ mapM (\p -> do
        ex <- doesDirectoryExist p
        pure (if ex then Just p else Nothing)) candidates
  where
    bfs 0 _ realPkgs _ = pure realPkgs
    bfs depth seenQ realPkgs frontier =
      let wave = Set.toAscList (Set.difference frontier seenQ)
      in if null wave
           then pure realPkgs
           else do
             outs <- mapM (\ch -> runPacmanC cfg ("-Qi" : map T.unpack ch)) (chunksOf 128 wave)
             let parsed    = concatMap parsePacmanQiDeps outs
                 foundReal = Set.fromList (map fst parsed)
                 realPkgs' = Set.union realPkgs foundReal
                 seenQ'    = Set.unions [seenQ, Set.fromList wave, foundReal]
                 nextFront = Set.fromList
                   [ d
                   | (_, ds) <- parsed
                   , d <- ds
                   , not (Set.member d seenQ')
                   ]
             bfs (depth - 1) seenQ' realPkgs' nextFront

-- | Resolve dependency-derived @/opt/\<subdir\>@ prefixes for a loaded 'Recipe'
-- (@depends@ + @makedepends@ + optional @checkdepends@).
resolveRecipeOptPrefixes :: MaurConfig -> Maybe Recipe -> IO [FilePath]
resolveRecipeOptPrefixes _ Nothing = pure []
resolveRecipeOptPrefixes cfg (Just r) =
  let arch = cfgArch cfg
      allDeps =
        recipeDepends arch r
          ++ recipeMakeDepends arch r
          ++ [d | cfgRunCheck cfg, d <- recipeCheckDepends arch r]
  in queryDepOptPrefixes cfg allDeps

-- | Compare two Arch version strings using Arch's canonical @vercmp@ utility:
-- returns @True@ when @candidate > installed@.
vercmpGt :: Text -> Text -> IO Bool
vercmpGt candidate installed = do
  (ec, out, _) <- readProcessWithExitCode "vercmp" [T.unpack candidate, T.unpack installed] ""
  case ec of
    ExitSuccess ->
      case reads (T.unpack (T.strip (T.pack out))) of
        [(n :: Int, "")] -> pure (n > 0)
        _                -> pure False
    ExitFailure _ -> pure False

pacmanColorArgs :: MaurConfig -> [Text]
pacmanColorArgs cfg = ["--color", renderColorMode (cfgColor cfg)]

-- | Build a @kline@ continuation for official repo full sync upgrade (@pacman -Syu@ / @-Syyu@).
pacmanSyncUpgradeProg :: KlineTerm r => MaurConfig -> Bool -> Closed r
pacmanSyncUpgradeProg cfg forceRefresh = closed $
  let syncFlag = if forceRefresh then "-Syyu" else "-Syu"
      ncFlag   = ["--noconfirm" | cfgNoConfirm cfg]
  in exec (lit (cfgSudoBin cfg)) $
       map (ArgVal . lit) ([cfgPacmanBin cfg] ++ pacmanColorArgs cfg ++ [syncFlag] ++ ncFlag)

-- | Build a @kline@ continuation to install official repo dependencies via @pacman -S --asdeps@.
pacmanInstallRepoProg :: KlineTerm r => MaurConfig -> [Text] -> Closed r
pacmanInstallRepoProg _ [] = closed (exit 0)
pacmanInstallRepoProg cfg pkgs = closed $
  let ncFlag = ["--noconfirm" | cfgNoConfirm cfg]
  in exec (lit (cfgSudoBin cfg)) $
       map (ArgVal . lit) ([cfgPacmanBin cfg] ++ pacmanColorArgs cfg ++ ["-S", "--needed", "--asdeps"] ++ ncFlag ++ pkgs)

-- | Build a @kline@ continuation to explicitly install official repo packages via @pacman -S@.
pacmanInstallExplicitRepoProg :: KlineTerm r => MaurConfig -> [Text] -> Closed r
pacmanInstallExplicitRepoProg _ [] = closed (exit 0)
pacmanInstallExplicitRepoProg cfg pkgs = closed $
  let ncFlag = ["--noconfirm" | cfgNoConfirm cfg]
  in exec (lit (cfgSudoBin cfg)) $
       map (ArgVal . lit) ([cfgPacmanBin cfg] ++ pacmanColorArgs cfg ++ ["-S", "--needed"] ++ ncFlag ++ pkgs)

-- | Build a @kline@ continuation to install locally built package archives via @pacman -U@.
pacmanInstallPkgFilesProg :: KlineTerm r => MaurConfig -> [FilePath] -> Bool -> Closed r
pacmanInstallPkgFilesProg _ [] _ = closed (exit 0)
pacmanInstallPkgFilesProg cfg pkgFiles asDeps = closed $
  let extra  = ["--asdeps" | asDeps]
      ncFlag = ["--noconfirm" | cfgNoConfirm cfg]
  in exec (lit (cfgSudoBin cfg)) $
       map (ArgVal . lit) ([cfgPacmanBin cfg] ++ pacmanColorArgs cfg ++ ["-U", "--needed"] ++ extra ++ ncFlag ++ map T.pack pkgFiles)

-- | Direct @pacman@ pass-through continuation (with optional privilege elevation).
pacmanPassProg :: KlineTerm r => MaurConfig -> Bool -> [String] -> Closed r
pacmanPassProg cfg needsSudo rawArgs = closed $
  let hasColor = any (\a -> a == "--color" || "--color=" `isPrefixOf` a) rawArgs
      colArgs  = if hasColor then [] else pacmanColorArgs cfg
      pacArgs  = colArgs ++ map T.pack rawArgs
  in if needsSudo
       then exec (lit (cfgSudoBin cfg)) (map (ArgVal . lit) (cfgPacmanBin cfg : pacArgs))
       else exec (lit (cfgPacmanBin cfg)) (map (ArgVal . lit) pacArgs)
