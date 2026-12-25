-- | Multi-forge remote classification, AUR (@aurweb@) tree policy enforcement,
-- and synchronized push planning across Tangled, GitHub, and AUR (SSH).
module Maur.Forge
  ( ForgeKind (..)
  , GitRemote (..)
  , LsTreeEntry (..)
  , SyncState (..)
  , aurMaxBlobBytes
  , aurAllowedDotfiles
  , classifyRemoteUrl
  , forgeKindLabel
  , forgeTargetBranch
  , forgePushRefspec
  , forgeSupportsTags
  , remoteTangledDid
  , selectPushRemotes
  , parseGitLsTree
  , validateAurTreeEntries
  , validateAurPushRemote
  , discoverGitRemotes
  , checkRemoteSyncState
  ) where

import Data.List (nub, sortOn)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

import Maur.SrcInfo (SrcInfo (..))

-- | Maximum allowed blob size on @aurweb@ (250 KiB).
aurMaxBlobBytes :: Int
aurMaxBlobBytes = 256000

-- | Leading-dot filenames permitted by @aurweb@'s @git-update@ hook.
aurAllowedDotfiles :: [Text]
aurAllowedDotfiles = [".SRCINFO", ".gitignore", ".nvchecker.toml"]

-- | Normalized forge classification inferred from a git remote URL.
data ForgeKind
  = ForgeTangled !(Maybe Text) -- ^ Tangled knot (with optional immutable @did:...@ repo DID)
  | ForgeAur     !Text !Bool   -- ^ AUR @(pkgbase, isSshWritable)@
  | ForgeGithub  !Text !Text   -- ^ GitHub @(owner, repo)@
  | ForgeGeneric               -- ^ Generic git remote (bare path, self-hosted, GitLab, etc.)
  deriving (Eq, Show)

-- | One configured git remote in a local repository.
data GitRemote = GitRemote
  { grName :: !Text
  , grUrl  :: !Text
  , grKind :: !ForgeKind
  }
  deriving (Eq, Show)

-- | Parsed entry from @git ls-tree -r -l HEAD@.
data LsTreeEntry = LsTreeEntry
  { lteMode :: !Text
  , lteType :: !Text
  , lteOid  :: !Text
  , lteSize :: !Int
  , ltePath :: !Text
  }
  deriving (Eq, Show)

-- | Sync relation between local @HEAD@ and a remote's tracking branch.
data SyncState
  = SyncEqual
  | SyncAhead    !Int
  | SyncBehind   !Int
  | SyncDiverged !Int !Int
  | SyncUnpushed
  deriving (Eq, Show)

-- | Classify a git remote URL into Tangled, AUR, GitHub, or Generic.
-- Accepts optional configured default knot host (e.g. @"knot1.tangled.sh"@).
classifyRemoteUrl :: Maybe Text -> Text -> ForgeKind
classifyRemoteUrl mKnotHost raw0 =
  let raw = T.strip raw0
  in case parseAurUrl raw of
       Just (slug, isSsh) -> ForgeAur slug isSsh
       Nothing -> case parseGithubUrl raw of
         Just (owner, repo) -> ForgeGithub owner repo
         Nothing -> case parseTangledUrl mKnotHost raw of
           Just mDid -> ForgeTangled mDid
           Nothing   -> ForgeGeneric

parseAurUrl :: Text -> Maybe (Text, Bool)
parseAurUrl u
  | Just rest <- T.stripPrefix "ssh://aur@aur.archlinux.org/" u =
      Just (stripGit rest, True)
  | Just rest <- T.stripPrefix "aur@aur.archlinux.org:" u =
      Just (stripGit rest, True)
  | Just rest <- T.stripPrefix "https://aur.archlinux.org/" u =
      Just (stripGit rest, False)
  | Just rest <- T.stripPrefix "http://aur.archlinux.org/" u =
      Just (stripGit rest, False)
  | otherwise = Nothing
  where
    stripGit s =
      let s1 = T.dropWhileEnd (== '/') s
      in maybe s1 id (T.stripSuffix ".git" s1)

parseGithubUrl :: Text -> Maybe (Text, Text)
parseGithubUrl u
  | Just rest <- T.stripPrefix "https://github.com/" u = splitOwnerRepo rest
  | Just rest <- T.stripPrefix "http://github.com/" u  = splitOwnerRepo rest
  | Just rest <- T.stripPrefix "git@github.com:" u     = splitOwnerRepo rest
  | Just rest <- T.stripPrefix "ssh://git@github.com/" u = splitOwnerRepo rest
  | otherwise = Nothing
  where
    splitOwnerRepo rest =
      let clean = T.dropWhile (== '/') (T.dropWhileEnd (== '/') rest)
      in case T.splitOn "/" clean of
           [owner, repoRaw]
             | not (T.null owner) && not (T.null repoRaw) ->
                 let repo = maybe repoRaw id (T.stripSuffix ".git" repoRaw)
                 in if T.null repo then Nothing else Just (owner, repo)
           _ -> Nothing

parseTangledUrl :: Maybe Text -> Text -> Maybe (Maybe Text)
parseTangledUrl mKnotHost u = do
  rest <- T.stripPrefix "https://" u <|> T.stripPrefix "http://" u
  let (hostPort, path0) = T.breakOn "/" rest
      host = T.takeWhile (/= ':') hostPort
      path = T.dropWhile (== '/') path0
      mDid = case T.breakOn "/did:" ("/" <> path) of
        (_, r) | not (T.null r) ->
          let rawDid = T.takeWhile (/= '/') (T.drop 1 r)
              clean  = maybe rawDid id (T.stripSuffix ".git" rawDid)
          in Just clean
        _ -> Nothing
      isKnownKnot =
        host == "tangled.org"
          || ".tangled.sh" `T.isSuffixOf` host
          || ".tangled.org" `T.isSuffixOf` host
          || maybe False (\kh -> kh == host || kh == hostPort) mKnotHost
  if isKnownKnot || maybe False (const True) mDid
    then Just mDid
    else Nothing
  where
    Nothing <|> b = b
    a       <|> _ = a

forgeKindLabel :: ForgeKind -> Text
forgeKindLabel (ForgeTangled _) = "tangled"
forgeKindLabel (ForgeAur _ _)   = "aur"
forgeKindLabel (ForgeGithub _ _)= "github"
forgeKindLabel ForgeGeneric     = "git"

-- | Extract the Tangled repo DID from a remote if it is a DID-addressed Tangled remote.
remoteTangledDid :: GitRemote -> Maybe Text
remoteTangledDid r = case grKind r of
  ForgeTangled mDid -> mDid
  _                 -> Nothing

-- | Remote destination branch for a push: AUR ALWAYS requires @master@.
forgeTargetBranch :: ForgeKind -> Text -> Text
forgeTargetBranch (ForgeAur _ _) _   = "master"
forgeTargetBranch _ curBranch
  | T.null curBranch                 = "main"
  | otherwise                        = curBranch

-- | Git push refspec for a target forge given the current local branch name.
forgePushRefspec :: ForgeKind -> Text -> Text
forgePushRefspec (ForgeAur _ _) _ = "HEAD:master"
forgePushRefspec _ curBranch
  | T.null curBranch              = "HEAD"
  | otherwise                     = "HEAD:" <> curBranch

-- | Whether the forge accepts @git push --tags@ (@aurweb@ rejects @refs/tags/*@).
forgeSupportsTags :: ForgeKind -> Bool
forgeSupportsTags (ForgeAur _ _) = False
forgeSupportsTags _              = True

-- | Deterministic forge ordering when pushing to all configured remotes:
-- @origin@ first, then other Tangled remotes, then GitHub, then AUR.
remoteSortKey :: GitRemote -> (Int, Text)
remoteSortKey r
  | grName r == "origin" = (0, grName r)
  | otherwise = case grKind r of
      ForgeTangled _ -> (1, grName r)
      ForgeGithub _ _ -> (2, grName r)
      ForgeAur _ _   -> (3, grName r)
      ForgeGeneric   -> (4, grName r)

-- | Select which remotes @maur push@ should target.
--
-- * When @explicitTargets@ is empty (default): selects @origin@ (if present)
--   plus every other configured Tangled, GitHub, or AUR remote except any
--   remote named @"upstream"@ (so forks never accidentally push upstream).
-- * When @explicitTargets@ is non-empty (e.g. @["aur"]@ or @["origin","github"]@):
--   matches each selector by exact remote name or forge kind label
--   (@"tangled"@, @"github"@, @"aur"@). Fails closed on unknown selectors.
selectPushRemotes :: [Text] -> [GitRemote] -> Either Text [GitRemote]
selectPushRemotes [] remotes =
  let picked =
        sortOn remoteSortKey
          [ r
          | r <- remotes
          , grName r == "origin"
              || (isManagedForge (grKind r) && grName r /= "upstream")
          ]
  in if null picked
       then Left "no push remotes configured (add a remote or pass `--create`)"
       else Right picked
  where
    isManagedForge = \case
      ForgeTangled _  -> True
      ForgeGithub _ _ -> True
      ForgeAur _ _    -> True
      ForgeGeneric    -> False
selectPushRemotes selectors remotes = do
  matched <- concat <$> mapM matchOne selectors
  let deduped = dedupByName matched
  if null deduped
    then Left "no matching push remotes found"
    else Right deduped
  where
    matchOne sel0 =
      let sel = T.toLower (T.strip sel0)
          byName = filter (\r -> T.toLower (grName r) == sel) remotes
          byKind = filter (\r -> forgeKindLabel (grKind r) == sel) remotes
      in if not (null byName)
           then Right byName
           else if not (null byKind)
             then Right byKind
             else Left ("unknown push target '" <> sel0 <> "' (configured remotes: " <> T.intercalate ", " (map grName remotes) <> ")")

    dedupByName = go []
      where
        go _ [] = []
        go seen (r : rs)
          | grName r `elem` seen = go seen rs
          | otherwise            = r : go (grName r : seen) rs

-- | Parse @git ls-tree -r -l HEAD@ stdout into structured 'LsTreeEntry' values.
parseGitLsTree :: Text -> [LsTreeEntry]
parseGitLsTree = mapMaybe parseLine . T.lines
  where
    parseLine raw =
      case T.breakOn "\t" raw of
        (metaPart, tabPath) | not (T.null tabPath) ->
          let path = T.drop 1 tabPath
          in case T.words metaPart of
               [mode, typ, oid, szTxt] ->
                 let sz = case reads (T.unpack szTxt) of
                       [(n, "")] -> n
                       _         -> 0
                 in Just (LsTreeEntry mode typ oid sz path)
               _ -> Nothing
        _ -> Nothing

-- | Pure validation of a committed git tree against @aurweb@'s server-side
-- @git-update@ rules:
--
-- * Must contain @PKGBUILD@ and @.SRCINFO@ at the repository root
-- * Flat tree only (zero subdirectories)
-- * Every blob <= 250 KiB ('aurMaxBlobBytes')
-- * Dotfiles limited to 'aurAllowedDotfiles'
-- * @.SRCINFO@ @pkgbase@ must match the AUR remote slug
validateAurTreeEntries :: Text -> Maybe SrcInfo -> [LsTreeEntry] -> [Text]
validateAurTreeEntries aurSlug mSi entries =
  let paths = map ltePath entries
      missingPb = ["aurweb requires PKGBUILD at repository root" | "PKGBUILD" `notElem` paths]
      missingSi = ["aurweb requires .SRCINFO at repository root" | ".SRCINFO" `notElem` paths]
      slugErr = case mSi of
        Just si | siPkgBase si /= aurSlug ->
          ["aurweb pkgbase mismatch: .SRCINFO pkgbase (" <> siPkgBase si <> ") /= AUR remote slug (" <> aurSlug <> ")"]
        _ -> []
      subdirs = nub [T.takeWhile (/= '/') p | p <- paths, "/" `T.isInfixOf` p]
      subdirErrs =
        [ "aurweb forbids subdirectories (found: " <> T.intercalate ", " subdirs <> ")"
        | not (null subdirs)
        ]
      bigBlobs =
        [ ltePath e <> " (" <> T.pack (show (lteSize e)) <> " bytes > " <> T.pack (show aurMaxBlobBytes) <> ")"
        | e <- entries
        , lteType e == "blob"
        , lteSize e > aurMaxBlobBytes
        ]
      bigErrs =
        [ "aurweb forbids blobs > 250 KiB: " <> T.intercalate ", " bigBlobs
        | not (null bigBlobs)
        ]
      badDots =
        [ p
        | p <- paths
        , not ("/" `T.isInfixOf` p)
        , "." `T.isPrefixOf` p
        , p `notElem` aurAllowedDotfiles
        ]
      dotErrs =
        [ "aurweb forbids hidden file(s): " <> T.intercalate ", " badDots
            <> " (allowed: " <> T.intercalate ", " aurAllowedDotfiles <> ")"
        | not (null badDots)
        ]
  in missingPb ++ missingSi ++ slugErr ++ subdirErrs ++ bigErrs ++ dotErrs

-- | Validate an AUR remote (SSH transport + tree constraints on @HEAD@).
validateAurPushRemote :: FilePath -> GitRemote -> Maybe SrcInfo -> IO [Text]
validateAurPushRemote repoRoot remote mSi =
  case grKind remote of
    ForgeAur slug isSsh -> do
      let sshErrs =
            [ "AUR remote '" <> grName remote <> "' uses read-only HTTPS; switch to SSH: ssh://aur@aur.archlinux.org/" <> slug <> ".git"
            | not isSsh
            ]
      (ec, out, err) <- readProcessWithExitCode "git" ["-C", repoRoot, "ls-tree", "-r", "-l", "HEAD"] ""
      treeErrs <- case ec of
        ExitSuccess -> pure (validateAurTreeEntries slug mSi (parseGitLsTree (T.pack out)))
        ExitFailure _ -> pure ["failed inspecting HEAD tree for AUR checks: " <> T.strip (T.pack err)]
      pure (sshErrs ++ treeErrs)
    _ -> pure []

-- | Discover all configured git remotes in @repoRoot@ (reading push URLs).
discoverGitRemotes :: Maybe Text -> FilePath -> IO [GitRemote]
discoverGitRemotes mKnotHost repoRoot = do
  (ec, out, _) <- readProcessWithExitCode "git" ["-C", repoRoot, "remote"] ""
  case ec of
    ExitFailure _ -> pure []
    ExitSuccess -> do
      let names = filter (not . T.null) (map T.strip (T.lines (T.pack out)))
      mapM loadOne names
  where
    loadOne nm = do
      (ecU, urlOut, _) <- readProcessWithExitCode "git" ["-C", repoRoot, "remote", "get-url", "--push", T.unpack nm] ""
      let u = if ecU == ExitSuccess then T.strip (T.pack urlOut) else ""
      pure (GitRemote nm u (classifyRemoteUrl mKnotHost u))

-- | Compare local @HEAD@ against the local remote-tracking ref for @remote@.
checkRemoteSyncState :: FilePath -> GitRemote -> Text -> IO SyncState
checkRemoteSyncState repoRoot remote curBranch = do
  let targetBr = forgeTargetBranch (grKind remote) curBranch
      ref      = "refs/remotes/" <> grName remote <> "/" <> targetBr
  (ecRef, _, _) <- readProcessWithExitCode "git" ["-C", repoRoot, "rev-parse", "--verify", "--quiet", T.unpack ref] ""
  case ecRef of
    ExitFailure _ -> pure SyncUnpushed
    ExitSuccess -> do
      (ecCnt, out, _) <- readProcessWithExitCode "git" ["-C", repoRoot, "rev-list", "--left-right", "--count", "HEAD..." <> T.unpack ref] ""
      case ecCnt of
        ExitFailure _ -> pure SyncUnpushed
        ExitSuccess ->
          case words out of
            [aStr, bStr]
              | [(a, "")] <- reads aStr
              , [(b, "")] <- reads bStr ->
                  pure $ case (a, b) of
                    (0, 0) -> SyncEqual
                    (_, 0) -> SyncAhead a
                    (0, _) -> SyncBehind b
                    _      -> SyncDiverged a b
            _ -> pure SyncUnpushed
