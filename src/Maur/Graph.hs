-- | Pure AUR + official-repo dependency resolver and topological build planner
-- with full support for virtual @provides@, versioned constraints (via
-- @pacman -T@ and @pacman -Sp@), and split-package target tracking.
module Maur.Graph
  ( PlanError (..)
  , DepEnv (..)
  , emptyDepEnv
  , BuildPlan (..)
  , planBuildOrder
  , pruneSkipped
  , resolveDepEnv
    -- * Source-agnostic unified dependency planning (AUR + Tangled + Local)
  , PkgMeta (..)
  , aurPkgToMeta
  , tangledRecipeToMeta
  , githubRecipeToMeta
  , UnifiedDepEnv (..)
  , emptyUnifiedDepEnv
  , UnifiedBuildPlan (..)
  , planUnifiedBuildOrder
  , TangledDepChoice (..)
  , classifyTangledDepChoice
  ) where

import Data.List (nub, sortBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..), comparing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

import Maur.Aur (AurPkg (..), aurGitUrl, aurInfo, aurSearchByProvides)
import Maur.Bindings (TrackingMode (..))
import Maur.Config (MaurConfig)
import Maur.Github (GithubRemoteRecipe (..), GithubResolvedRepo (..))
import Maur.Pacman (queryRepoProvider, queryUnsatisfiedDeps)
import Maur.Source (SourceId (..), renderSourceId)
import Maur.SrcInfo (DepSpec (..), parseDepSpec, renderDepSpec)
import Maur.Tangled (TangledProvenance (..), TangledRemoteRecipe (..), TangledResolvedRepo (..), TangledStarCounts (..))

data PlanError
  = DepCycle ![Text]   -- ^ Cycle of AUR pkgbase names
  | MissingPkg !Text   -- ^ Requested or required package not found in repo or AUR
  deriving (Eq, Show)

-- | Pure snapshot of local, official-repo, and AUR dependency state used by
-- 'planBuildOrder'.
data DepEnv = DepEnv
  { deAurMap        :: !(Map Text AurPkg) -- ^ Known AUR metadata indexed by pkgname
  , deInstalled     :: !(Set Text)        -- ^ Installed local package names
  , deSatisfiedDeps :: !(Set Text)        -- ^ Dep specs satisfied locally (from pacman -T)
  , deRepoNames     :: !(Set Text)        -- ^ Exact official sync repo package names
  , deRepoProviders :: !(Map Text Text)   -- ^ Dep spec or virtual name -> official repo provider
  }
  deriving (Eq, Show)

emptyDepEnv :: DepEnv
emptyDepEnv = DepEnv
  { deAurMap        = Map.empty
  , deInstalled     = Set.empty
  , deSatisfiedDeps = Set.empty
  , deRepoNames     = Set.empty
  , deRepoProviders = Map.empty
  }

-- | Ordered build and installation plan separated cleanly into official repo
-- dependencies (for @pacman -S --needed --asdeps@), topologically sorted AUR
-- package bases, and the exact split @pkgname@s wanted from each @pkgbase@.
data BuildPlan = BuildPlan
  { bpRepoDeps     :: ![Text]
  , bpAurOrder     :: ![AurPkg]
  , bpWantedByBase :: !(Map Text (Set Text))
  }
  deriving (Eq, Show)

-- | Pure topological build planner over a 'DepEnv'.
--
-- Handles:
-- * Local satisfaction (including virtual provides & version bounds via 'deSatisfiedDeps')
-- * Official repo exact names AND virtual providers ('deRepoProviders')
-- * AUR exact names AND versioned/virtual 'aurProvides'
-- * Split-package deduplication by @pkgbase@ while tracking exact wanted @pkgname@s
-- * Cycle detection
planBuildOrder
  :: Bool     -- ^ Include checkdepends?
  -> [Text]   -- ^ Requested target package names
  -> DepEnv
  -> Either PlanError BuildPlan
planBuildOrder includeCheck targets env = do
  let aurMap = deAurMap env
      -- Index pkgbase -> representative AurPkg; also keep full aurMap for split pkgnames
      pkgByBase = Map.fromList [(aurPkgBase p, p) | p <- Map.elems aurMap]
      -- Index virtual provides (stripping any =ver suffix!) -> best AurPkg by votes
      provideMap = Map.fromList
        [ (depName (parseDepSpec pr), p)
        | p <- sortBy (comparing aurVotes) (Map.elems aurMap)
        , pr <- aurProvides p
        ]
      lookupAur nm = case Map.lookup nm aurMap of
        Just p  -> Just p
        Nothing -> Map.lookup nm provideMap

      depsOf p =
        aurDepends p
          ++ aurMakeDepends p
          ++ (if includeCheck then aurCheckDepends p else [])

      lookupRepoSpec d =
        let spec = renderDepSpec d
            nm   = depName d
        in case Map.lookup spec (deRepoProviders env) of
             Just prov -> Just prov
             Nothing -> case Map.lookup nm (deRepoProviders env) of
               Just prov -> Just prov
               Nothing
                 | Set.member nm (deRepoNames env) -> Just nm
                 | otherwise -> Nothing

      isSatisfied d =
        let spec = renderDepSpec d
            nm   = depName d
        in Set.member spec (deSatisfiedDeps env)
             || Set.member nm (deSatisfiedDeps env)
             || (depConstraint d == Nothing && Set.member nm (deInstalled env))

  -- State: (visitedBases, repoDeps, orderedBases, wantedByBase)
  let recordWanted base pkgNm wanted =
        Map.insertWith Set.union base (Set.singleton pkgNm) wanted

      visitTarget st@(vis, repos, bases, wanted) nm = case lookupAur nm of
        Just pkg ->
          let wanted' = recordWanted (aurPkgBase pkg) (aurName pkg) wanted
          in visitPkg Set.empty (vis, repos, bases, wanted') pkg
        Nothing -> case lookupRepoSpec (parseDepSpec nm) of
          Just repoPkg -> Right (vis, repos ++ [repoPkg], bases, wanted)
          Nothing
            | Set.member nm (deInstalled env) -> Right st
            | otherwise -> Left (MissingPkg nm)

      visitPkg stack (vis, repos, bases, wanted) pkg =
        let base = aurPkgBase pkg
        in if Set.member base stack
             then Left (DepCycle (Set.toList stack ++ [base]))
             else if Set.member base vis
               then Right (vis, repos, bases, wanted)
               else do
                 let stack' = Set.insert base stack
                 (vis', repos', bases', wanted') <- goDeps stack' (vis, repos, bases, wanted) (depsOf pkg)
                 Right (Set.insert base vis', repos', bases' ++ [base], wanted')

      goDeps _ st [] = Right st
      goDeps stack st@(vis, repos, bases, wanted) (d : ds)
        | isSatisfied d = goDeps stack st ds
        | Just repoPkg <- lookupRepoSpec d =
            goDeps stack (vis, repos ++ [repoPkg], bases, wanted) ds
        | otherwise = case lookupAur (depName d) of
            Just depPkg -> do
              let wanted' = recordWanted (aurPkgBase depPkg) (aurName depPkg) wanted
              st' <- visitPkg stack (vis, repos, bases, wanted') depPkg
              goDeps stack st' ds
            Nothing -> Left (MissingPkg (renderDepSpec d))

  (_, rawRepos, orderedBases, wantedByBase) <- foldM' visitTarget (Set.empty, [], [], Map.empty) targets
  let aurPkgs = [p | b <- nub orderedBases, Just p <- [Map.lookup b pkgByBase]]
  Right BuildPlan
    { bpRepoDeps     = nub rawRepos
    , bpAurOrder     = aurPkgs
    , bpWantedByBase = wantedByBase
    }

-- | Remove skipped package bases and any downstream AUR packages in a
-- topologically ordered list that depend on them. Returns @(kept, allSkippedBases)@.
pruneSkipped :: Set Text -> [AurPkg] -> ([AurPkg], Set Text)
pruneSkipped initialSkipped = go initialSkipped []
  where
    go skipped kept [] = (reverse kept, skipped)
    go skipped kept (p : ps) =
      let deps = map depName (aurDepends p ++ aurMakeDepends p ++ aurCheckDepends p)
          blocked =
            Set.member (aurPkgBase p) skipped
              || Set.member (aurName p) skipped
              || any (`Set.member` skipped) deps
      in if blocked
           then go (Set.insert (aurPkgBase p) (Set.insert (aurName p) skipped)) kept ps
           else go skipped (p : kept) ps

foldM' :: (b -> a -> Either e b) -> b -> [a] -> Either e b
foldM' _ acc []       = Right acc
foldM' f acc (x : xs) = f acc x >>= \acc' -> foldM' f acc' xs

-- | Iteratively resolve AUR metadata, local satisfaction (@pacman -T@),
-- official repo virtual providers (@pacman -Sp@), and AUR virtual @provides@
-- (@?by=provides@) for @targets@ and all transitive dependencies.
resolveDepEnv
  :: MaurConfig
  -> Bool       -- ^ Include checkdepends?
  -> [Text]     -- ^ Target package names
  -> Set Text   -- ^ Installed local package names
  -> Set Text   -- ^ Official sync repo exact package names
  -> IO (Either Text DepEnv)
resolveDepEnv cfg includeCheck targets installed repoSet =
  let env0 = emptyDepEnv { deInstalled = installed, deRepoNames = repoSet }
  in go env0 Set.empty (Set.fromList targets)
  where
    go env queried frontier
      | Set.null frontier = pure (Right env)
      | otherwise = do
          let batch = Set.toList frontier
              queried' = Set.union queried frontier
          eExact <- fetchExactAndProvides cfg batch
          case eExact of
            Left err -> pure (Left err)
            Right pkgs -> do
              let aurMap' = foldl (\m p -> Map.insert (aurName p) p m) (deAurMap env) pkgs
                  rawDeps = nub
                    [ d
                    | p <- pkgs
                    , d <- aurDepends p ++ aurMakeDepends p ++ (if includeCheck then aurCheckDepends p else [])
                    ]
                  unknownDeps =
                    [ d
                    | d <- rawDeps
                    , let spec = renderDepSpec d
                          nm   = depName d
                    , not (Set.member spec (deSatisfiedDeps env))
                    , not (Set.member nm (deSatisfiedDeps env))
                    , not (depConstraint d == Nothing && Set.member nm installed)
                    , not (Map.member spec (deRepoProviders env))
                    , not (Map.member nm (deRepoProviders env))
                    ]
              -- Step 1: Ask pacman -T which specs are ALREADY satisfied locally (handles virtual provides + version constraints!)
              eUnsat <- queryUnsatisfiedDeps cfg unknownDeps
              case eUnsat of
                Left err -> pure (Left err)
                Right unsatSpecs -> do
                  let unsatSet = Set.fromList unsatSpecs
                      newlySat = Set.fromList
                        [ renderDepSpec d
                        | d <- unknownDeps
                        , not (Set.member (renderDepSpec d) unsatSet)
                        ]
                      stillUnsat = [d | d <- unknownDeps, Set.member (renderDepSpec d) unsatSet]
                  -- Step 2: Check official sync repos via `pacman -Sp` for virtual/versioned providers
                  (newProviders, aurNeedNames) <- classifyRepoVsAur cfg repoSet stillUnsat
                  let env' = env
                        { deAurMap        = aurMap'
                        , deSatisfiedDeps = Set.union (deSatisfiedDeps env) newlySat
                        , deRepoProviders = Map.union newProviders (deRepoProviders env)
                        }
                      nextFrontier = Set.fromList
                        [ nm
                        | nm <- aurNeedNames
                        , not (Map.member nm aurMap')
                        , not (Set.member nm queried')
                        ]
                  go env' queried' nextFrontier

classifyRepoVsAur
  :: MaurConfig
  -> Set Text
  -> [DepSpec]
  -> IO (Map Text Text, [Text])
classifyRepoVsAur cfg repoSet = go Map.empty []
  where
    go provs aurs [] = pure (provs, nub (reverse aurs))
    go provs aurs (d : ds)
      | depConstraint d == Nothing && Set.member (depName d) repoSet =
          go (Map.insert (depName d) (depName d) provs) aurs ds
      | otherwise = do
          mProv <- queryRepoProvider cfg d
          case mProv of
            Just p  -> go (Map.insert (renderDepSpec d) p provs) aurs ds
            Nothing -> go provs (depName d : aurs) ds

-- | Fetch AUR metadata by exact name, falling back to @?by=provides@ for any
-- unresolved virtual dependency name.
fetchExactAndProvides :: MaurConfig -> [Text] -> IO (Either Text [AurPkg])
fetchExactAndProvides cfg names = do
  eExact <- aurInfo cfg names
  case eExact of
    Left err -> pure (Left err)
    Right exactPkgs -> do
      let foundNames = Set.fromList (map aurName exactPkgs)
          missing    = filter (not . (`Set.member` foundNames)) names
      eProv <- resolveVirtualProvides cfg missing
      pure ((exactPkgs ++) <$> eProv)

resolveVirtualProvides :: MaurConfig -> [Text] -> IO (Either Text [AurPkg])
resolveVirtualProvides _ [] = pure (Right [])
resolveVirtualProvides cfg missing = do
  candNames <- fmap nub (go [] missing)
  if null candNames
    then pure (Right [])
    else aurInfo cfg candNames
  where
    go acc [] = pure (reverse acc)
    go acc (nm : rest) = do
      eHits <- aurSearchByProvides cfg nm
      case eHits of
        Right hits@(_ : _) ->
          let sorted = sortBy (comparing (\p -> (Down (aurVotes p), Down (aurPopularity p)))) hits
          in case sorted of
               (best : _) -> go (aurName best : acc) rest
               []         -> go acc rest
        _ -> go acc rest

-- ---------------------------------------------------------------------------
-- Source-agnostic unified dependency planner (keyed by SourceId)

-- | Unified package metadata across classic AUR, Tangled, and local recipes.
data PkgMeta = PkgMeta
  { pmSource       :: !SourceId
  , pmName         :: !Text
  , pmPkgBase      :: !Text
  , pmVersion      :: !Text
  , pmDesc         :: !Text
  , pmUrl          :: !(Maybe Text)
  , pmOwnerLabel   :: !(Maybe Text)
  , pmVotes        :: !Int
  , pmDepends      :: ![DepSpec]
  , pmMakeDepends  :: ![DepSpec]
  , pmCheckDepends :: ![DepSpec]
  , pmOptDepends   :: ![Text]
  , pmProvides     :: ![Text]
  , pmGitUrl       :: !Text
  , pmGitRef       :: !(Maybe Text)
  , pmCommitOid    :: !(Maybe Text)
  , pmKnotHost     :: !(Maybe Text)
  , pmOwnerDid     :: !(Maybe Text)
  , pmOwnerHandle  :: !(Maybe Text)
  , pmSlug         :: !(Maybe Text)
  , pmGithubRepoId :: !(Maybe Text)
  , pmGithubOwnerId:: !(Maybe Text)
  , pmProvenance   :: !(Maybe TangledProvenance)
  , pmIsPrivate    :: !Bool
  , pmTrackingMode :: !TrackingMode
  , pmSplitNames   :: ![Text]
  }
  deriving (Eq, Show)

aurPkgToMeta :: MaurConfig -> AurPkg -> PkgMeta
aurPkgToMeta cfg p = PkgMeta
  { pmSource       = AurSource (aurPkgBase p)
  , pmName         = aurName p
  , pmPkgBase      = aurPkgBase p
  , pmVersion      = aurVersion p
  , pmDesc         = aurDesc p
  , pmUrl          = aurUrl p
  , pmOwnerLabel   = aurMaintainer p
  , pmVotes        = aurVotes p
  , pmDepends      = aurDepends p
  , pmMakeDepends  = aurMakeDepends p
  , pmCheckDepends = aurCheckDepends p
  , pmOptDepends   = aurOptDepends p
  , pmProvides     = aurProvides p
  , pmGitUrl       = aurGitUrl cfg (aurPkgBase p)
  , pmGitRef       = Nothing
  , pmCommitOid    = Nothing
  , pmKnotHost     = Nothing
  , pmOwnerDid     = Nothing
  , pmOwnerHandle  = Nothing
  , pmSlug         = Nothing
  , pmGithubRepoId = Nothing
  , pmGithubOwnerId= Nothing
  , pmProvenance   = Nothing
  , pmIsPrivate    = False
  , pmTrackingMode = TrackDefaultBranch
  , pmSplitNames   = [aurName p]
  }

tangledRecipeToMeta :: TangledRemoteRecipe -> TrackingMode -> Text -> PkgMeta
tangledRecipeToMeta rec tmode pkgNm =
  let repo = trmResolved rec
      src  = TangledSource (trrRepoDid repo) (trrPkgDir repo)
      ownerLbl = Just $
        maybe (trrOwnerDid repo) id (trrOwnerHandle repo) <> "/" <> trrSlug repo
          <> (if trrPkgDir repo == "" then "" else "//" <> trrPkgDir repo)
  in PkgMeta
       { pmSource       = src
       , pmName         = pkgNm
       , pmPkgBase      = trmPkgBase rec
       , pmVersion      = trmVersion rec
       , pmDesc         = trmDesc rec
       , pmUrl          = trmUrl rec
       , pmOwnerLabel   = ownerLbl
       , pmVotes        = maybe 0 tscDistinctAuthors (trrStars repo)
       , pmDepends      = trmDepends rec
       , pmMakeDepends  = trmMakeDepends rec
       , pmCheckDepends = trmCheckDepends rec
       , pmOptDepends   = trmOptDepends rec
       , pmProvides     = trmProvides rec
       , pmGitUrl       = trrGitUrl repo
       , pmGitRef       = trrResolvedRef repo
       , pmCommitOid    = trrCommitOid repo
       , pmKnotHost     = Just (trrKnotHost repo)
       , pmOwnerDid     = Just (trrOwnerDid repo)
       , pmOwnerHandle  = trrOwnerHandle repo
       , pmSlug         = Just (trrSlug repo)
       , pmGithubRepoId = Nothing
       , pmGithubOwnerId= Nothing
       , pmProvenance   = Just (trrProvenance repo)
       , pmIsPrivate    = trrVisibility repo /= "public"
       , pmTrackingMode = tmode
       , pmSplitNames   = trmPkgNames rec
       }

githubRecipeToMeta :: GithubRemoteRecipe -> TrackingMode -> Text -> PkgMeta
githubRecipeToMeta rec tmode pkgNm =
  let repo = ghmResolved rec
      src  = GithubSource (T.toLower (ghrOwner repo)) (T.toLower (ghrRepo repo)) (ghrPkgDir repo)
      ownerLbl = Just $
        "github/" <> ghrOwner repo <> "/" <> ghrRepo repo
          <> (if ghrPkgDir repo == "" then "" else "//" <> ghrPkgDir repo)
  in PkgMeta
       { pmSource       = src
       , pmName         = pkgNm
       , pmPkgBase      = ghmPkgBase rec
       , pmVersion      = ghmVersion rec
       , pmDesc         = ghmDesc rec
       , pmUrl          = ghmUrl rec
       , pmOwnerLabel   = ownerLbl
       , pmVotes        = ghrStars repo
       , pmDepends      = ghmDepends rec
       , pmMakeDepends  = ghmMakeDepends rec
       , pmCheckDepends = ghmCheckDepends rec
       , pmOptDepends   = ghmOptDepends rec
       , pmProvides     = ghmProvides rec
       , pmGitUrl       = ghrGitUrl repo
       , pmGitRef       = Just (ghrResolvedRef repo)
       , pmCommitOid    = Just (ghrCommitOid repo)
       , pmKnotHost     = Just "github.com"
       , pmOwnerDid     = Just ("github:owner:" <> ghrOwnerId repo)
       , pmOwnerHandle  = Just (T.toLower (ghrOwner repo))
       , pmSlug         = Just (T.toLower (ghrRepo repo))
       , pmGithubRepoId = Just (ghrRepoId repo)
       , pmGithubOwnerId= Just (ghrOwnerId repo)
       , pmProvenance   = Nothing
       , pmIsPrivate    = ghrPrivate repo
       , pmTrackingMode = tmode
       , pmSplitNames   = ghmPkgNames rec
       }

data UnifiedDepEnv = UnifiedDepEnv
  { udeMetaMap       :: !(Map Text PkgMeta)
  , udeBySource      :: !(Map SourceId PkgMeta)
  , udeInstalled     :: !(Set Text)
  , udeSatisfiedDeps :: !(Set Text)
  , udeRepoNames     :: !(Set Text)
  , udeRepoProviders :: !(Map Text Text)
  }
  deriving (Eq, Show)

emptyUnifiedDepEnv :: UnifiedDepEnv
emptyUnifiedDepEnv = UnifiedDepEnv
  { udeMetaMap       = Map.empty
  , udeBySource      = Map.empty
  , udeInstalled     = Set.empty
  , udeSatisfiedDeps = Set.empty
  , udeRepoNames     = Set.empty
  , udeRepoProviders = Map.empty
  }

data UnifiedBuildPlan = UnifiedBuildPlan
  { ubpRepoDeps       :: ![Text]
  , ubpOrder          :: ![PkgMeta]
  , ubpWantedBySource :: !(Map SourceId (Set Text))
  }
  deriving (Eq, Show)

-- | Pure topological build planner keyed by 'SourceId' (eliminating pkgbase
-- collisions between AUR and Tangled or across distinct Tangled repos).
planUnifiedBuildOrder
  :: Bool
  -> [Either SourceId Text]   -- ^ Explicit qualified 'SourceId's or bare package names
  -> UnifiedDepEnv
  -> Either PlanError UnifiedBuildPlan
planUnifiedBuildOrder includeCheck targets env = do
  let metaByName = udeMetaMap env
      bySource   = Map.union (udeBySource env) (Map.fromList [(pmSource p, p) | p <- Map.elems metaByName])
      provideMap = Map.fromList
        [ (depName (parseDepSpec pr), p)
        | p <- sortBy (comparing pmVotes) (Map.elems metaByName)
        , pr <- pmProvides p
        ]
      lookupMeta nm = case Map.lookup nm metaByName of
        Just p  -> Just p
        Nothing -> Map.lookup nm provideMap

      depsOf p =
        pmDepends p
          ++ pmMakeDepends p
          ++ (if includeCheck then pmCheckDepends p else [])

      lookupRepoSpec d =
        let spec = renderDepSpec d
            nm   = depName d
        in case Map.lookup spec (udeRepoProviders env) of
             Just prov -> Just prov
             Nothing -> case Map.lookup nm (udeRepoProviders env) of
               Just prov -> Just prov
               Nothing
                 | Set.member nm (udeRepoNames env) -> Just nm
                 | otherwise -> Nothing

      isSatisfied d =
        let spec = renderDepSpec d
            nm   = depName d
        in Set.member spec (udeSatisfiedDeps env)
             || Set.member nm (udeSatisfiedDeps env)
             || (depConstraint d == Nothing && Set.member nm (udeInstalled env))

      recordWanted src pkgNm wanted =
        Map.insertWith Set.union src (Set.singleton pkgNm) wanted

      visitTarget (vis, repos, srcs, wanted) (Left src) =
        case Map.lookup src bySource of
          Just pkg ->
            let wanted' = foldl' (\w n -> recordWanted src n w) wanted (if null (pmSplitNames pkg) then [pmName pkg] else pmSplitNames pkg)
            in visitPkg Set.empty (vis, repos, srcs, wanted') pkg
          Nothing -> Left (MissingPkg (renderSourceId src))
      visitTarget st@(vis, repos, srcs, wanted) (Right nm) =
        case lookupMeta nm of
          Just pkg ->
            let wanted' = recordWanted (pmSource pkg) (pmName pkg) wanted
            in visitPkg Set.empty (vis, repos, srcs, wanted') pkg
          Nothing -> case lookupRepoSpec (parseDepSpec nm) of
            Just repoPkg -> Right (vis, repos ++ [repoPkg], srcs, wanted)
            Nothing
              | Set.member nm (udeInstalled env) -> Right st
              | otherwise -> Left (MissingPkg nm)

      visitPkg stack (vis, repos, srcs, wanted) pkg =
        let src = pmSource pkg
        in if Set.member src stack
             then Left (DepCycle (map renderSourceId (Set.toList stack ++ [src])))
             else if Set.member src vis
               then Right (vis, repos, srcs, wanted)
               else do
                 let stack' = Set.insert src stack
                 (vis', repos', srcs', wanted') <- goDeps stack' (vis, repos, srcs, wanted) (depsOf pkg)
                 Right (Set.insert src vis', repos', srcs' ++ [src], wanted')

      goDeps _ st [] = Right st
      goDeps stack st@(vis, repos, srcs, wanted) (d : ds)
        | isSatisfied d = goDeps stack st ds
        | Just repoPkg <- lookupRepoSpec d =
            goDeps stack (vis, repos ++ [repoPkg], srcs, wanted) ds
        | otherwise = case lookupMeta (depName d) of
            Just depPkg -> do
              let wanted' = recordWanted (pmSource depPkg) (pmName depPkg) wanted
              st' <- visitPkg stack (vis, repos, srcs, wanted') depPkg
              goDeps stack st' ds
            Nothing -> Left (MissingPkg (renderDepSpec d))

  (_, rawRepos, orderedSrcs, wantedBySrc) <- foldM' visitTarget (Set.empty, [], [], Map.empty) targets
  let orderedPkgs = [p | s <- nub orderedSrcs, Just p <- [Map.lookup s bySource]]
  Right UnifiedBuildPlan
    { ubpRepoDeps       = nub rawRepos
    , ubpOrder          = orderedPkgs
    , ubpWantedBySource = wantedBySrc
    }

-- | Resolution policy for an unbound third-party Tangled dependency:
-- never silently resolves an unbound Tangled candidate! Even a single match
-- requires explicit provenance approval (and refuses under @--noconfirm@
-- unless already bound in @bindings.json@ or @config.kl@ @providers@).
data TangledDepChoice a
  = TdcMissing
  | TdcRefuseNoConfirm ![a]   -- ^ Unbound Tangled candidate(s) under --noconfirm (exit 5)
  | TdcConfirmSingle !a       -- ^ Single candidate: show full provenance & persist binding
  | TdcPromptMany ![a]        -- ^ Multiple candidates: interactive picker with full provenance
  deriving (Eq, Show)

classifyTangledDepChoice :: Bool -> [a] -> TangledDepChoice a
classifyTangledDepChoice _ [] = TdcMissing
classifyTangledDepChoice True xs = TdcRefuseNoConfirm xs
classifyTangledDepChoice False [x] = TdcConfirmSingle x
classifyTangledDepChoice False xs  = TdcPromptMany xs
