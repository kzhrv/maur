-- | Pure, zero-execution @.SRCINFO@ parser and dependency-spec model.
--
-- Parses @makepkg --printsrcinfo@ output directly in Haskell without ever
-- invoking @bash@ on an untrusted @PKGBUILD@.
module Maur.SrcInfo
  ( VerOp (..)
  , DepSpec (..)
  , parseDepSpec
  , renderDepSpec
  , ChecksumAlgo (..)
  , checksumCmd
  , PkgOverride (..)
  , SrcInfo (..)
  , emptySrcInfo
  , parseSrcInfo
  , fullVersion
  , pkgNames
  , effectiveDepends
  , effectiveMakeDepends
  , effectiveCheckDepends
  , effectiveProvides
  , effectiveConflicts
  , effectiveSources
  , effectiveSourceEntries
  , computeSrcInfoDepDelta
  ) where

import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Arch package version comparison operators.
data VerOp = OpLt | OpLe | OpEq | OpGe | OpGt
  deriving (Eq, Ord, Show)

-- | Parsed Arch dependency specifier (e.g. @pacman>=6.1@, @git@, @libfoo.so=1-64@).
data DepSpec = DepSpec
  { depName       :: !Text
  , depConstraint :: !(Maybe (VerOp, Text))
  }
  deriving (Eq, Ord, Show)

parseDepSpec :: Text -> DepSpec
parseDepSpec raw0 =
  -- Strip optional optdepends description after ": "
  let raw = T.strip (fst (T.breakOn ":" raw0))
  in case breakOp raw of
       Nothing            -> DepSpec raw Nothing
       Just (nm, op, ver) -> DepSpec (T.strip nm) (Just (op, T.strip ver))
  where
    breakOp t =
      let go idx
            | idx >= T.length t = Nothing
            | otherwise =
                let rest = T.drop idx t
                in if ">=" `T.isPrefixOf` rest
                     then Just (T.take idx t, OpGe, T.drop 2 rest)
                     else if "<=" `T.isPrefixOf` rest
                       then Just (T.take idx t, OpLe, T.drop 2 rest)
                       else if "=" `T.isPrefixOf` rest
                         then Just (T.take idx t, OpEq, T.drop 1 rest)
                         else if ">" `T.isPrefixOf` rest
                           then Just (T.take idx t, OpGt, T.drop 1 rest)
                           else if "<" `T.isPrefixOf` rest
                             then Just (T.take idx t, OpLt, T.drop 1 rest)
                             else go (idx + 1)
      in go 0

renderDepSpec :: DepSpec -> Text
renderDepSpec (DepSpec nm Nothing) = nm
renderDepSpec (DepSpec nm (Just (op, v))) =
  nm <> opTxt op <> v
  where
    opTxt OpLt = "<"
    opTxt OpLe = "<="
    opTxt OpEq = "="
    opTxt OpGe = ">="
    opTxt OpGt = ">"

-- | Supported @.SRCINFO@ integrity checksum algorithms (ordered strongest-first).
data ChecksumAlgo
  = ChkB2
  | ChkSha512
  | ChkSha256
  | ChkSha1
  | ChkMd5
  deriving (Eq, Ord, Show)

checksumCmd :: ChecksumAlgo -> Text
checksumCmd = \case
  ChkB2     -> "b2sum"
  ChkSha512 -> "sha512sum"
  ChkSha256 -> "sha256sum"
  ChkSha1   -> "sha1sum"
  ChkMd5    -> "md5sum"

parseChecksumKey :: Text -> Maybe (ChecksumAlgo, Maybe Text)
parseChecksumKey k =
  case matchAlgo k of
    Just a -> Just (a, Nothing)
    Nothing ->
      case T.breakOn "_" k of
        (pfx, rest)
          | not (T.null rest) ->
              let arch = T.drop 1 rest
              in if T.null arch
                   then Nothing
                   else fmap (\a -> (a, Just arch)) (matchAlgo pfx)
        _ -> Nothing
  where
    matchAlgo = \case
      "b2sums"     -> Just ChkB2
      "sha512sums" -> Just ChkSha512
      "sha256sums" -> Just ChkSha256
      "sha1sums"   -> Just ChkSha1
      "md5sums"    -> Just ChkMd5
      _            -> Nothing

-- | Per-@pkgname@ overrides inside a split-package @.SRCINFO@.
data PkgOverride = PkgOverride
  { poName      :: !Text
  , poDesc      :: !(Maybe Text)
  , poDepends   :: ![DepSpec]
  , poProvides  :: ![Text]
  , poConflicts :: ![Text]
  }
  deriving (Eq, Show)

-- | Structured representation of a @.SRCINFO@ file.
data SrcInfo = SrcInfo
  { siPkgBase       :: !Text
  , siPkgVer        :: !Text
  , siPkgRel        :: !Text
  , siEpoch         :: !(Maybe Text)
  , siPkgDesc       :: !Text
  , siUrl           :: !(Maybe Text)
  , siArch          :: ![Text]
  , siLicense       :: ![Text]
  , siDepends       :: ![DepSpec]
  , siMakeDepends   :: ![DepSpec]
  , siCheckDepends  :: ![DepSpec]
  , siOptDepends    :: ![Text]
  , siProvides      :: ![Text]
  , siConflicts     :: ![Text]
  , siReplaces      :: ![Text]
  , siSources       :: ![Text]
  , siNoExtract     :: ![Text]
  , siValidPgpKeys  :: ![Text]
  , siChecksums     :: !(Map ChecksumAlgo [Text])
  , siArchSources   :: !(Map Text [Text])                -- ^ e.g. source_x86_64
  , siArchChecksums :: !(Map (Text, ChecksumAlgo) [Text]) -- ^ e.g. sha256sums_x86_64
  , siArchDepends   :: !(Map Text [DepSpec])             -- ^ e.g. depends_x86_64
  , siArchMakeDeps  :: !(Map Text [DepSpec])             -- ^ e.g. makedepends_x86_64
  , siArchCheckDeps :: !(Map Text [DepSpec])             -- ^ e.g. checkdepends_x86_64
  , siArchProvides  :: !(Map Text [Text])                -- ^ e.g. provides_x86_64
  , siArchConflicts :: !(Map Text [Text])                -- ^ e.g. conflicts_x86_64
  , siPackages      :: ![PkgOverride]
  }
  deriving (Eq, Show)

emptySrcInfo :: Text -> SrcInfo
emptySrcInfo base = SrcInfo
  { siPkgBase       = base
  , siPkgVer        = ""
  , siPkgRel        = ""
  , siEpoch         = Nothing
  , siPkgDesc       = ""
  , siUrl           = Nothing
  , siArch          = []
  , siLicense       = []
  , siDepends       = []
  , siMakeDepends   = []
  , siCheckDepends  = []
  , siOptDepends    = []
  , siProvides      = []
  , siConflicts     = []
  , siReplaces      = []
  , siSources       = []
  , siNoExtract     = []
  , siValidPgpKeys  = []
  , siChecksums     = Map.empty
  , siArchSources   = Map.empty
  , siArchChecksums = Map.empty
  , siArchDepends   = Map.empty
  , siArchMakeDeps  = Map.empty
  , siArchCheckDeps = Map.empty
  , siArchProvides  = Map.empty
  , siArchConflicts = Map.empty
  , siPackages      = []
  }

-- | Parse @.SRCINFO@ text purely without executing any shell code.
parseSrcInfo :: Text -> Either Text SrcInfo
parseSrcInfo input = do
  let kvs =
        [ (T.strip k, T.strip (T.drop 1 v))
        | raw <- T.lines input
        , let line = T.strip raw
        , not (T.null line)
        , not ("#" `T.isPrefixOf` line)
        , let (k, v) = T.breakOn "=" line
        , not (T.null v)
        ]
  case kvs of
    (("pkgbase", base) : rest) | not (T.null base) ->
      Right (finalize (foldl step (emptySrcInfo base, Nothing) rest))
    _ ->
      Left ".SRCINFO must begin with 'pkgbase = <name>'"
  where
    finalize (si, Nothing)   = si { siPackages = reverse (siPackages si) }
    finalize (si, Just curP) =
      si { siPackages = reverse (curP { poDepends = reverse (poDepends curP), poProvides = reverse (poProvides curP), poConflicts = reverse (poConflicts curP) } : siPackages si) }

    step (si, mCur) ("pkgname", name) =
      let si' = case mCur of
            Nothing -> si
            Just p  -> si { siPackages = p { poDepends = reverse (poDepends p), poProvides = reverse (poProvides p), poConflicts = reverse (poConflicts p) } : siPackages si }
          fresh = PkgOverride name Nothing [] [] []
      in (si', Just fresh)

    -- Inside a `pkgname = ...` stanza
    step (si, Just p) (k, v) =
      let p' = case k of
            "pkgdesc"   -> p { poDesc = Just v }
            "depends"   -> p { poDepends = parseDepSpec v : poDepends p }
            "provides"  -> p { poProvides = v : poProvides p }
            "conflicts" -> p { poConflicts = v : poConflicts p }
            _           -> p
      in (si, Just p')

    -- Inside the top `pkgbase = ...` stanza
    step (si, Nothing) (k, v) =
      let si' = case k of
            "pkgver"       -> si { siPkgVer = v }
            "pkgrel"       -> si { siPkgRel = v }
            "epoch"        -> si { siEpoch = Just v }
            "pkgdesc"      -> si { siPkgDesc = v }
            "url"          -> si { siUrl = Just v }
            "arch"         -> si { siArch = siArch si ++ [v] }
            "license"      -> si { siLicense = siLicense si ++ [v] }
            "depends"      -> si { siDepends = siDepends si ++ [parseDepSpec v] }
            "makedepends"  -> si { siMakeDepends = siMakeDepends si ++ [parseDepSpec v] }
            "checkdepends" -> si { siCheckDepends = siCheckDepends si ++ [parseDepSpec v] }
            "optdepends"   -> si { siOptDepends = siOptDepends si ++ [v] }
            "provides"     -> si { siProvides = siProvides si ++ [v] }
            "conflicts"    -> si { siConflicts = siConflicts si ++ [v] }
            "replaces"     -> si { siReplaces = siReplaces si ++ [v] }
            "source"       -> si { siSources = siSources si ++ [v] }
            "noextract"    -> si { siNoExtract = siNoExtract si ++ [v] }
            "validpgpkeys" -> si { siValidPgpKeys = siValidPgpKeys si ++ [v] }
            _
              | Just arch <- T.stripPrefix "source_" k ->
                  si { siArchSources = Map.insertWith (flip (++)) arch [v] (siArchSources si) }
              | Just (algo, Nothing) <- parseChecksumKey k ->
                  si { siChecksums = Map.insertWith (flip (++)) algo [v] (siChecksums si) }
              | Just (algo, Just arch) <- parseChecksumKey k ->
                  si { siArchChecksums = Map.insertWith (flip (++)) (arch, algo) [v] (siArchChecksums si) }
              | Just arch <- T.stripPrefix "depends_" k ->
                  si { siArchDepends = Map.insertWith (flip (++)) arch [parseDepSpec v] (siArchDepends si) }
              | Just arch <- T.stripPrefix "makedepends_" k ->
                  si { siArchMakeDeps = Map.insertWith (flip (++)) arch [parseDepSpec v] (siArchMakeDeps si) }
              | Just arch <- T.stripPrefix "checkdepends_" k ->
                  si { siArchCheckDeps = Map.insertWith (flip (++)) arch [parseDepSpec v] (siArchCheckDeps si) }
              | Just arch <- T.stripPrefix "provides_" k ->
                  si { siArchProvides = Map.insertWith (flip (++)) arch [v] (siArchProvides si) }
              | Just arch <- T.stripPrefix "conflicts_" k ->
                  si { siArchConflicts = Map.insertWith (flip (++)) arch [v] (siArchConflicts si) }
              | otherwise -> si
      in (si', Nothing)

-- | Format the canonical Arch version string (@[epoch:]pkgver-pkgrel@).
fullVersion :: SrcInfo -> Text
fullVersion si =
  let base = siPkgVer si <> "-" <> siPkgRel si
  in case siEpoch si of
       Nothing -> base
       Just ep | T.null ep -> base
               | otherwise -> ep <> ":" <> base

-- | All package names produced by this @.SRCINFO@.
pkgNames :: SrcInfo -> [Text]
pkgNames si = case siPackages si of
  [] -> [siPkgBase si]
  ps -> map poName ps

effectiveDepends :: Text -> SrcInfo -> [DepSpec]
effectiveDepends arch si =
  nub $
    siDepends si
      ++ fromMaybe [] (Map.lookup arch (siArchDepends si))
      ++ concatMap poDepends (siPackages si)

effectiveMakeDepends :: Text -> SrcInfo -> [DepSpec]
effectiveMakeDepends arch si =
  nub (siMakeDepends si ++ fromMaybe [] (Map.lookup arch (siArchMakeDeps si)))

effectiveCheckDepends :: Text -> SrcInfo -> [DepSpec]
effectiveCheckDepends arch si =
  nub (siCheckDepends si ++ fromMaybe [] (Map.lookup arch (siArchCheckDeps si)))

effectiveProvides :: Text -> SrcInfo -> [Text]
effectiveProvides arch si =
  nub $
    siProvides si
      ++ fromMaybe [] (Map.lookup arch (siArchProvides si))
      ++ concatMap poProvides (siPackages si)

effectiveConflicts :: Text -> SrcInfo -> [Text]
effectiveConflicts arch si =
  nub $
    siConflicts si
      ++ fromMaybe [] (Map.lookup arch (siArchConflicts si))
      ++ concatMap poConflicts (siPackages si)

-- | All effective sources for @arch@ (base @source@ followed by @source_\<arch\>@).
effectiveSources :: Text -> SrcInfo -> [Text]
effectiveSources arch si =
  siSources si ++ fromMaybe [] (Map.lookup arch (siArchSources si))

-- | Pair every effective source entry for @arch@ with all of its aligned
-- non-empty checksums (base @*sums@ aligned to base @source@, arch @*sums_\<arch\>@
-- aligned to @source_\<arch\>@).
effectiveSourceEntries :: Text -> SrcInfo -> [(Text, [(ChecksumAlgo, Text)])]
effectiveSourceEntries arch si =
  alignGroup (siSources si) (Map.toAscList (siChecksums si))
    ++ alignGroup
         (fromMaybe [] (Map.lookup arch (siArchSources si)))
         [(algo, xs) | ((a, algo), xs) <- Map.toAscList (siArchChecksums si), a == arch]
  where
    alignGroup srcs algos =
      [ ( s
        , [ (algo, h)
          | (algo, hs) <- algos
          , Just h <- [idxAt i hs]
          , not (T.null h)
          ]
        )
      | (i, s) <- zip [0 :: Int ..] srcs
      ]

    idxAt n xs = case drop n xs of
      (y : _) -> Just y
      []      -> Nothing

-- | Compute compact added/removed lines for dependencies and @validpgpkeys@
-- between two parsed @.SRCINFO@ versions.
computeSrcInfoDepDelta :: Text -> SrcInfo -> SrcInfo -> [Text]
computeSrcInfoDepDelta arch oldSi newSi =
  concat
    [ diffField "depends"      (map renderDepSpec (effectiveDepends arch oldSi))      (map renderDepSpec (effectiveDepends arch newSi))
    , diffField "makedepends"  (map renderDepSpec (effectiveMakeDepends arch oldSi))  (map renderDepSpec (effectiveMakeDepends arch newSi))
    , diffField "checkdepends" (map renderDepSpec (effectiveCheckDepends arch oldSi)) (map renderDepSpec (effectiveCheckDepends arch newSi))
    , diffField "validpgpkeys" (siValidPgpKeys oldSi)                                 (siValidPgpKeys newSi)
    ]
  where
    diffField label oldXs newXs =
      let oldS  = Set.fromList oldXs
          newS  = Set.fromList newXs
          added = Set.toAscList (Set.difference newS oldS)
          rems  = Set.toAscList (Set.difference oldS newS)
      in map (\x -> "  + " <> label <> ": " <> x) added
           ++ map (\x -> "  - " <> label <> ": " <> x) rems
