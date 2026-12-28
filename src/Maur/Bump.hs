-- | Upstream version discovery (@.nvchecker.toml@), release digest & CIDv1
-- verification (GitHub, Tangled, Git), and preservative atomic recipe
-- bumping for @KBUILD.kl@, @PKGBUILD@, and @.SRCINFO@.
module Maur.Bump
  ( GithubCheckMode (..)
  , NvSource (..)
  , NvCheckerEntry (..)
  , UpstreamRelease (..)
  , ChecksumKind (..)
  , parseNvCheckerToml
  , selectNvEntry
  , regexFullMatch
  , compareArchVersion
  , cidV1Sha256Hex
  , decodeGithubReleasesJson
  , decodeGithubReleaseOneJson
  , decodeGithubTagsJson
  , decodeTangledListTagsJson
  , parseGitLsRemoteTags
  , selectBestRelease
  , resolveUpstreamRelease
  , resolveGithubTagCommitOid
  , replacePairs
  , rewriteSourceEntry
  , extractGithubReleaseAssetName
  , rewriteKbuildMeta
  , rewritePkgbuildVersion
  , rewritePkgbuildChecksums
  , detectPkgbuildChecksumKind
  , computeFileChecksum
  , verifyAssetDigest
  , verifySrcInfoFiles
  , runSandboxedMakepkgRead
  , runSandboxedPrintSrcInfo
  , downloadAndVerifySources
  ) where

import Control.Exception (bracket)
import Control.Monad (foldM, when)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.Char (isAlpha, isAlphaNum, isDigit, isHexDigit, isSpace, ord)
import Data.Foldable qualified as F
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List (sortBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Numeric (showHex)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Types (Fd (..))
import System.Process (readProcessWithExitCode)

import Kline (closed, exit, fdRead, fdWrite, guard, liftAbort, lit)
import Kline.Backend.Posix (runPosix)
import Kline.Frontend.Check (checkModule)
import Kline.Frontend.Parser (parseScript)
import Kline.Frontend.Span (formatDiag)

import Maur.Config (MaurConfig (..))
import Maur.Github (decodeGithubCommitSha, discoverGithubToken, githubApiBase)
import Maur.Json (JVal (..), jArr, jBool, jField, jStr, parseJson)
import Maur.Kbuild (GitRef (..), SourceSpec (..), parseSourceSpec)
import Maur.Pipeline (sandboxedMakepkgReadProg)
import Maur.SrcInfo (SrcInfo, checksumCmd, effectiveSourceEntries)
import Maur.Tangled (TangledResolvedRepo (..), renderTangledError, tangledResolve)

-- | How a @source = "github"@ entry queries GitHub for versions.
data GithubCheckMode
  = GhMaxRelease
  | GhLatestRelease
  | GhMaxTag
  deriving (Eq, Show)

-- | Upstream version source declared in @.nvchecker.toml@.
data NvSource
  = NvGithub  !Text !GithubCheckMode !Bool -- ^ @owner/repo@, check mode, @include_prereleases@
  | NvTangled !Text !Bool                  -- ^ @owner/slug@ or @did:plc:...@, @annotated_only@
  | NvGit     !Text                        -- ^ Git remote URL
  deriving (Eq, Show)

-- | One package section parsed from @.nvchecker.toml@.
data NvCheckerEntry = NvCheckerEntry
  { nveSection      :: !Text
  , nveSource       :: !NvSource
  , nvePrefix       :: !(Maybe Text)
  , nveIncludeRegex :: !(Maybe Text)
  , nveExcludeRegex :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | Resolved upstream version, tag, optional peeled commit OID, and any
-- upstream-published artifact digests / canonical blob URLs.
data UpstreamRelease = UpstreamRelease
  { urVersion      :: !Text
  , urTagName      :: !Text
  , urCommitOid    :: !(Maybe Text)
  , urAssetDigests :: !(Map Text Text) -- ^ filename -> 64-char lowercase SHA-256 hex
  , urAssetBlobs   :: !(Map Text Text) -- ^ filename -> canonical download URL (e.g. Tangled CID blob)
  , urSourceLabel  :: !Text
  }
  deriving (Eq, Show)

-- | Checksum array variant declared in a @PKGBUILD@.
data ChecksumKind
  = ChkKindSha256 !(Maybe Text) -- ^ Optional arch suffix (e.g. @Just "x86_64"@ for @sha256sums_x86_64@)
  | ChkKindSha512 !(Maybe Text)
  | ChkKindB2     !(Maybe Text)
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Pure .nvchecker.toml parser (standard Arch / nvchecker subset)

data TomlVal
  = TVStr  !Text
  | TVBool !Bool
  | TVRaw  !Text
  deriving (Eq, Show)

-- | Parse standard Arch @.nvchecker.toml@ sections into 'NvCheckerEntry' values.
-- Ignores @[__config__]@ and unknown optional keys so standard @nvchecker@
-- files work unchanged.
parseNvCheckerToml :: Text -> Either Text [NvCheckerEntry]
parseNvCheckerToml raw = do
  sections <- parseSections Nothing Map.empty [] (zip [1 :: Int ..] (T.lines raw))
  mapM buildEntry [s | s@(nm, _) <- sections, nm /= "__config__"]
  where
    parseSections curNm curMap acc [] =
      Right (reverse (maybe acc (\n -> (n, curMap) : acc) curNm))
    parseSections curNm curMap acc ((lnNo, rawLine) : rest) =
      let line = T.strip (stripTomlComment rawLine)
      in if T.null line
           then parseSections curNm curMap acc rest
           else if "[" `T.isPrefixOf` line && "]" `T.isSuffixOf` line
             then do
               secName <- parseSectionHeader lnNo (T.strip (T.drop 1 (T.dropEnd 1 line)))
               let acc' = maybe acc (\n -> (n, curMap) : acc) curNm
               parseSections (Just secName) Map.empty acc' rest
             else case curNm of
               Nothing ->
                 Left (".nvchecker.toml:" <> T.pack (show lnNo) <> ": key-value pair before any [section] header")
               Just _ -> do
                 (k, v) <- parseKvLine lnNo line
                 parseSections curNm (Map.insert k v curMap) acc rest

    parseSectionHeader lnNo s
      | T.null s = Left (".nvchecker.toml:" <> T.pack (show lnNo) <> ": empty [section] header")
      | "\"" `T.isPrefixOf` s && "\"" `T.isSuffixOf` s && T.length s >= 2 =
          parseBasicStr lnNo (T.drop 1 (T.dropEnd 1 s))
      | "'" `T.isPrefixOf` s && "'" `T.isSuffixOf` s && T.length s >= 2 =
          Right (T.drop 1 (T.dropEnd 1 s))
      | otherwise = Right s

    parseKvLine lnNo line =
      case T.breakOn "=" line of
        (kRaw, eqVal) | not (T.null eqVal) -> do
          let k = T.strip kRaw
              vRaw = T.strip (T.drop 1 eqVal)
          if T.null k
            then Left (".nvchecker.toml:" <> T.pack (show lnNo) <> ": empty key")
            else do
              v <- parseTomlVal lnNo vRaw
              Right (k, v)
        _ -> Left (".nvchecker.toml:" <> T.pack (show lnNo) <> ": expected `key = value`")

    parseTomlVal lnNo vRaw
      | "'" `T.isPrefixOf` vRaw && "'" `T.isSuffixOf` vRaw && T.length vRaw >= 2 =
          Right (TVStr (T.drop 1 (T.dropEnd 1 vRaw)))
      | "\"" `T.isPrefixOf` vRaw && "\"" `T.isSuffixOf` vRaw && T.length vRaw >= 2 =
          TVStr <$> parseBasicStr lnNo (T.drop 1 (T.dropEnd 1 vRaw))
      | vRaw == "true"  = Right (TVBool True)
      | vRaw == "false" = Right (TVBool False)
      | otherwise       = Right (TVRaw vRaw)

    parseBasicStr lnNo = go [] . T.unpack
      where
        go acc [] = Right (T.pack (reverse acc))
        go acc ('\\' : c : cs) = case c of
          '\\' -> go ('\\' : acc) cs
          '"'  -> go ('"'  : acc) cs
          'n'  -> go ('\n' : acc) cs
          't'  -> go ('\t' : acc) cs
          'r'  -> go ('\r' : acc) cs
          _    -> go (c : '\\' : acc) cs
        go _ ['\\'] = Left (".nvchecker.toml:" <> T.pack (show lnNo) <> ": trailing backslash in string")
        go acc (c : cs) = go (c : acc) cs

    buildEntry (sec, kv) = do
      srcKind <- case Map.lookup "source" kv of
        Just (TVStr s) -> Right (T.toLower (T.strip s))
        _              -> Left (".nvchecker.toml [" <> sec <> "]: missing required string field `source`")
      src <- case srcKind of
        "github" -> do
          repo <- reqStrField sec kv "github"
          let useLatest = optBoolField kv "use_latest_release" False
              useMaxTag = optBoolField kv "use_max_tag" False
              useMaxRel = optBoolField kv "use_max_release" False
              incPre    = optBoolField kv "include_prereleases" False
              mode
                | useLatest = GhLatestRelease
                | useMaxTag = GhMaxTag
                | useMaxRel = GhMaxRelease
                | otherwise = GhMaxRelease
          Right (NvGithub repo mode incPre)
        "tangled" -> do
          target <- reqStrField sec kv "tangled"
          let annOnly = optBoolField kv "use_annotated_only" False
          Right (NvTangled target annOnly)
        "git" -> do
          url <- reqStrField sec kv "git"
          Right (NvGit url)
        other ->
          Left (".nvchecker.toml [" <> sec <> "]: unsupported source `" <> other <> "` (supported: github, tangled, git)")
      let mPref = optStrField kv "prefix"
          mInc  = optStrField kv "include_regex"
          mExc  = optStrField kv "exclude_regex"
      -- Eagerly validate regex syntax so broken filters fail loudly.
      maybe (Right ()) (\r -> const () <$> regexFullMatch r "") mInc
      maybe (Right ()) (\r -> const () <$> regexFullMatch r "") mExc
      Right NvCheckerEntry
        { nveSection      = sec
        , nveSource       = src
        , nvePrefix       = mPref
        , nveIncludeRegex = mInc
        , nveExcludeRegex = mExc
        }

    reqStrField sec kv k = case Map.lookup k kv of
      Just (TVStr s) | not (T.null (T.strip s)) -> Right (T.strip s)
      _ -> Left (".nvchecker.toml [" <> sec <> "]: missing required string field `" <> k <> "`")

    optStrField kv k = case Map.lookup k kv of
      Just (TVStr s) -> Just s
      _              -> Nothing

    optBoolField kv k def = case Map.lookup k kv of
      Just (TVBool b) -> b
      _               -> def

stripTomlComment :: Text -> Text
stripTomlComment = T.pack . go False False . T.unpack
  where
    go _ _ [] = []
    go True dq ('\'' : cs)      = '\'' : go False dq cs
    go True dq (c : cs)         = c : go True dq cs
    go sq True ('\\' : c : cs)  = '\\' : c : go sq True cs
    go sq True ('"' : cs)       = '"' : go sq False cs
    go sq True (c : cs)         = c : go sq True cs
    go False False ('#' : _)    = []
    go False False ('\'' : cs)  = '\'' : go True False cs
    go False False ('"' : cs)   = '"' : go False True cs
    go False False (c : cs)     = c : go False False cs

-- | Select the matching @.nvchecker.toml@ section for @pkgBase@ (exact section
-- match first, falling back to a lone section when unambiguous).
selectNvEntry :: Text -> [NvCheckerEntry] -> Either Text NvCheckerEntry
selectNvEntry pkgBase entries =
  case filter (\e -> nveSection e == pkgBase) entries of
    (e : _) -> Right e
    [] -> case entries of
      [only] -> Right only
      []     -> Left ".nvchecker.toml contains no package sections"
      _      -> Left
        (".nvchecker.toml has no [" <> pkgBase <> "] section (found: "
          <> T.intercalate ", " (map nveSection entries) <> ")")

-- ---------------------------------------------------------------------------
-- Zero-dependency linear-time Thompson NFA regex matcher (full-string match)

data RNode
  = REps
  | RChar !(Char -> Bool)
  | RSeq  !RNode !RNode
  | RAlt  !RNode !RNode
  | RStar !RNode
  | RPlus !RNode
  | ROpt  !RNode

data NfaStep
  = StepMatch
  | StepChar !(Char -> Bool) !Int
  | StepEps  ![Int]

-- | Compile and evaluate a full-string regular expression match (matching
-- standard @nvchecker@ @include_regex@ / @exclude_regex@ semantics).
-- Supports @^@, @$@, @.@, @[...]@, @[^...]@, @\\d/\\w/\\s/\\D/\\W/\\S@,
-- escapes, @(...)@, @(?:...)@, @|@, @*@, @+@, @?@, and @{m,n}@ in O(|pat|*|str|).
regexFullMatch :: Text -> Text -> Either Text Bool
regexFullMatch pat0 input = do
  let pat1 = fromMaybe pat0 (T.stripPrefix "^" pat0)
      pat  = fromMaybe pat1 (T.stripSuffix "$" pat1)
  ast <- parseRegex (T.unpack pat)
  let (startSt, trans) = compileNfa ast
      initSet = epsClosure trans (IS.singleton startSt)
      finalSet = T.foldl' (stepSet trans) initSet input
  Right (any (isMatchState trans) (IS.toList finalSet))
  where
    isMatchState trans s = case IM.lookup s trans of
      Just StepMatch -> True
      _              -> False

    epsClosure trans s0 = go s0 (IS.toList s0)
      where
        go vis [] = vis
        go vis (s : qs) = case IM.lookup s trans of
          Just (StepEps nexts) ->
            let fresh = filter (`IS.notMember` vis) nexts
            in go (F.foldl' (flip IS.insert) vis fresh) (fresh ++ qs)
          _ -> go vis qs

    stepSet trans cur c =
      let moved = IS.fromList
            [ nxt
            | s <- IS.toList cur
            , Just (StepChar predC nxt) <- [IM.lookup s trans]
            , predC c
            ]
      in epsClosure trans moved

parseRegex :: String -> Either Text RNode
parseRegex s = do
  (node, rest) <- parseAlt s
  if null rest
    then Right node
    else Left ("invalid regex: unexpected '" <> T.pack (take 16 rest) <> "'")

parseAlt :: String -> Either Text (RNode, String)
parseAlt s = do
  (lhs, rest) <- parseConcat s
  case rest of
    ('|' : r1) -> do
      (rhs, r2) <- parseAlt r1
      Right (RAlt lhs rhs, r2)
    _ -> Right (lhs, rest)

parseConcat :: String -> Either Text (RNode, String)
parseConcat s0 = go [] s0
  where
    go acc s = case s of
      []      -> Right (combine (reverse acc), [])
      '|' : _ -> Right (combine (reverse acc), s)
      ')' : _ -> Right (combine (reverse acc), s)
      _ -> do
        (atom, r1) <- parseQuant s
        go (atom : acc) r1
    combine []       = REps
    combine [x]      = x
    combine (x : xs) = F.foldl' RSeq x xs

parseQuant :: String -> Either Text (RNode, String)
parseQuant s = do
  (base, r1) <- parseAtom s
  applyQuant base r1
  where
    applyQuant node ('*' : '?' : r) = applyQuant (RStar node) r
    applyQuant node ('*' : r)       = applyQuant (RStar node) r
    applyQuant node ('+' : '?' : r) = applyQuant (RPlus node) r
    applyQuant node ('+' : r)       = applyQuant (RPlus node) r
    applyQuant node ('?' : '?' : r) = applyQuant (ROpt node) r
    applyQuant node ('?' : r)       = applyQuant (ROpt node) r
    applyQuant node ('{' : r) = case parseBraces r of
      Just (lo, mHi, after0) ->
        let after = case after0 of
              '?' : xs -> xs
              _        -> after0
            expanded = expandBounds node lo mHi
        in applyQuant expanded after
      Nothing -> Right (node, '{' : r)
    applyQuant node r = Right (node, r)

    expandBounds node lo mHi =
      let req = foldr RSeq REps (replicate lo node)
          tailPart = case mHi of
            Nothing -> RStar node
            Just hi -> foldr RSeq REps (replicate (max 0 (hi - lo)) (ROpt node))
      in RSeq req tailPart

    parseBraces str =
      let (d1, r1) = span isDigit str
      in if null d1
           then Nothing
           else case reads d1 of
             [(lo, "")] | lo <= 64 -> case r1 of
               '}' : after -> Just (lo, Just lo, after)
               ',' : '}' : after -> Just (lo, Nothing, after)
               ',' : r2 ->
                 let (d2, r3) = span isDigit r2
                 in case (reads d2, r3) of
                      ([(hi, "")], '}' : after) | hi >= lo && hi <= 64 ->
                        Just (lo, Just hi, after)
                      _ -> Nothing
               _ -> Nothing
             _ -> Nothing

parseAtom :: String -> Either Text (RNode, String)
parseAtom [] = Left "unexpected end of regex"
parseAtom ('(' : '?' : ':' : r) = parseGroup r
parseAtom ('(' : r)             = parseGroup r
parseAtom ('[' : r)             = parseCharClass r
parseAtom ('.' : r)             = Right (RChar (const True), r)
parseAtom ('\\' : c : r)        = Right (RChar (escapePred c), r)
parseAtom ['\\']                = Left "invalid regex: trailing backslash"
parseAtom (c : _)
  | c `elem` ("*+?)" :: String) = Left ("invalid regex: unexpected quantifier/token '" <> T.singleton c <> "'")
parseAtom (c : r)               = Right (RChar (== c), r)

parseGroup :: String -> Either Text (RNode, String)
parseGroup r = do
  (inner, rest) <- parseAlt r
  case rest of
    ')' : after -> Right (inner, after)
    _           -> Left "invalid regex: unclosed '('"

parseCharClass :: String -> Either Text (RNode, String)
parseCharClass r0 =
  let (neg, r1) = case r0 of
        '^' : xs -> (True, xs)
        _        -> (False, r0)
  in goClass neg [] r1
  where
    goClass _ _ [] = Left "invalid regex: unclosed '['"
    goClass neg preds (']' : after)
      | not (null preds) =
          let p c = any ($ c) preds
          in Right (RChar (if neg then not . p else p), after)
    goClass neg preds ('\\' : c : rest) =
      goClass neg (escapePred c : preds) rest
    goClass neg preds (a : '-' : b : rest)
      | b /= ']' =
          let p c = c >= a && c <= b
          in goClass neg (p : preds) rest
    goClass neg preds (c : rest) =
      goClass neg ((== c) : preds) rest

escapePred :: Char -> (Char -> Bool)
escapePred 'd' = isDigit
escapePred 'D' = not . isDigit
escapePred 'w' = \c -> isAlphaNum c || c == '_'
escapePred 'W' = \c -> not (isAlphaNum c || c == '_')
escapePred 's' = isSpace
escapePred 'S' = not . isSpace
escapePred c   = (== c)

compileNfa :: RNode -> (Int, IntMap NfaStep)
compileNfa root =
  let (st0, end0, _, mp0) = build root 0 IM.empty
      mp1 = IM.insert end0 StepMatch mp0
  in (st0, mp1)
  where
    build :: RNode -> Int -> IntMap NfaStep -> (Int, Int, Int, IntMap NfaStep)
    build REps nxt mp =
      let s = nxt
          e = nxt + 1
      in (s, e, nxt + 2, IM.insert s (StepEps [e]) mp)
    build (RChar p) nxt mp =
      let s = nxt
          e = nxt + 1
      in (s, e, nxt + 2, IM.insert s (StepChar p e) mp)
    build (RSeq a b) nxt mp =
      let (s1, e1, nxt1, mp1) = build a nxt mp
          (s2, e2, nxt2, mp2) = build b nxt1 mp1
      in (s1, e2, nxt2, IM.insert e1 (StepEps [s2]) mp2)
    build (RAlt a b) nxt mp =
      let s = nxt
          e = nxt + 1
          (s1, e1, nxt1, mp1) = build a (nxt + 2) mp
          (s2, e2, nxt2, mp2) = build b nxt1 mp1
          mp3 = IM.insert s (StepEps [s1, s2])
              $ IM.insert e1 (StepEps [e])
              $ IM.insert e2 (StepEps [e]) mp2
      in (s, e, nxt2, mp3)
    build (RStar a) nxt mp =
      let s = nxt
          e = nxt + 1
          (s1, e1, nxt1, mp1) = build a (nxt + 2) mp
          mp2 = IM.insert s (StepEps [s1, e])
              $ IM.insert e1 (StepEps [s1, e]) mp1
      in (s, e, nxt1, mp2)
    build (RPlus a) nxt mp =
      let s = nxt
          e = nxt + 1
          (s1, e1, nxt1, mp1) = build a (nxt + 2) mp
          mp2 = IM.insert s (StepEps [s1])
              $ IM.insert e1 (StepEps [s1, e]) mp1
      in (s, e, nxt1, mp2)
    build (ROpt a) nxt mp =
      let s = nxt
          e = nxt + 1
          (s1, e1, nxt1, mp1) = build a (nxt + 2) mp
          mp2 = IM.insert s (StepEps [s1, e])
              $ IM.insert e1 (StepEps [e]) mp1
      in (s, e, nxt1, mp2)

-- ---------------------------------------------------------------------------
-- Pure Arch vercmp (alpm_pkg_vercmp / rpmvercmp)

-- | Compare two Arch version strings following @vercmp(8)@ / @alpm_pkg_vercmp@.
compareArchVersion :: Text -> Text -> Ordering
compareArchVersion a b
  | a == b    = EQ
  | otherwise =
      let (ea, va, ra) = splitEVR a
          (eb, vb, rb) = splitEVR b
      in case compareVerSegs ea eb of
           EQ -> case compareVerSegs va vb of
             EQ -> case (ra, rb) of
               (Just r1, Just r2) -> compareVerSegs r1 r2
               _                  -> EQ
             ordV -> ordV
           ordE -> ordE
  where
    splitEVR txt =
      let (ep, rest1) = case T.breakOn ":" txt of
            (e, r) | not (T.null r) -> (e, T.drop 1 r)
            _                       -> ("0", txt)
          (ver, mRel) = case T.breakOnEnd "-" rest1 of
            ("", v) -> (v, Nothing)
            (vDash, r) -> (T.dropEnd 1 vDash, Just r)
      in (ep, ver, mRel)

compareVerSegs :: Text -> Text -> Ordering
compareVerSegs = go
  where
    go s1 s2
      | T.null s1 && T.null s2 = EQ
      | otherwise =
          let (sep1, r1) = T.span (not . isAlphaNum) s1
              (sep2, r2) = T.span (not . isAlphaNum) s2
          in if T.null r1 && T.null r2
               then compare (T.length sep1) (T.length sep2)
               else if T.length sep1 /= T.length sep2 && (not (T.null sep1) || not (T.null sep2))
                 then
                   -- Differing separator lengths before segments: check if one side ended
                   if T.null r1
                     then LT
                     else if T.null r2
                       then GT
                       else compareSegs r1 r2
                 else compareSegs r1 r2

    compareSegs r1 r2
      | T.null r1 && T.null r2 = EQ
      | T.null r1 =
          -- In alpm_pkg_vercmp, trailing alpha (e.g. 1.0a vs 1.0) is OLDER than 1.0!
          case T.uncons r2 of
            Just (c, _) | isAlpha c -> GT
            _                       -> LT
      | T.null r2 =
          case T.uncons r1 of
            Just (c, _) | isAlpha c -> LT
            _                       -> GT
      | otherwise =
          let c1 = T.head r1
              c2 = T.head r2
              d1 = isDigit c1
              d2 = isDigit c2
          in case (d1, d2) of
               (True, False) -> GT
               (False, True) -> LT
               (True, True) ->
                 let (n1, t1) = T.span isDigit r1
                     (n2, t2) = T.span isDigit r2
                     z1 = T.dropWhile (== '0') n1
                     z2 = T.dropWhile (== '0') n2
                 in case compare (T.length z1) (T.length z2) of
                      EQ -> case compare z1 z2 of
                        EQ -> go t1 t2
                        o  -> o
                      o -> o
               (False, False) ->
                 let (a1, t1) = T.span isAlpha r1
                     (a2, t2) = T.span isAlpha r2
                 in case compare a1 a2 of
                      EQ -> go t1 t2
                      o  -> o

-- ---------------------------------------------------------------------------
-- Pure CIDv1 Base32 -> SHA-256 hex decoder (Tangled org.tangled.repo.artifact)

-- | Extract the embedded 64-char lowercase SHA-256 hex digest from a CIDv1
-- multibase-base32 string (e.g. @bafkrei...@ from ATProto blob @ref.$link@).
cidV1Sha256Hex :: Text -> Maybe Text
cidV1Sha256Hex raw = do
  (prefixChar, body) <- T.uncons (T.strip raw)
  if prefixChar /= 'b' && prefixChar /= 'B'
    then Nothing
    else do
      bytes <- decodeBase32 (T.toLower body)
      (cidVer, r1)  <- readUvarint bytes
      if cidVer /= 1
        then Nothing
        else do
          (_, r2)        <- readUvarint r1 -- multicodec (e.g. 0x55 raw)
          (hashCode, r3) <- readUvarint r2
          (hashLen, r4)  <- readUvarint r3
          if hashCode == 0x12 && hashLen == 0x20 && length r4 == 32
            then Just (bytesToHex r4)
            else Nothing
  where
    b32Val c
      | c >= 'a' && c <= 'z' = Just (ord c - ord 'a')
      | c >= '2' && c <= '7' = Just (26 + ord c - ord '2')
      | otherwise            = Nothing

    decodeBase32 txt = go 0 (0 :: Int) [] (T.unpack txt)
      where
        go _ _ acc [] = Just (reverse acc)
        go bits buf acc (c : cs) = do
          v <- b32Val c
          let buf'  = (buf `shiftL` 5) .|. v
              bits' = bits + 5
          if bits' >= 8
            then
              let shiftAmt = bits' - 8
                  byte = fromIntegral ((buf' `shiftR` shiftAmt) .&. 0xff) :: Word8
              in go shiftAmt (buf' .&. ((1 `shiftL` shiftAmt) - 1)) (byte : acc) cs
            else go bits' buf' acc cs

    readUvarint = goV 0 0
      where
        goV :: Int -> Int -> [Word8] -> Maybe (Int, [Word8])
        goV _ _ [] = Nothing
        goV shiftAcc valAcc (b : bs)
          | shiftAcc > 56 = Nothing
          | otherwise =
              let chunk = fromIntegral (b .&. 0x7f) :: Int
                  val'  = valAcc .|. (chunk `shiftL` shiftAcc)
              in if (b .&. 0x80) == 0
                   then Just (val', bs)
                   else goV (shiftAcc + 7) val' bs

    bytesToHex = T.concat . map byteHex
    byteHex w =
      let h = showHex w ""
      in T.pack (if length h == 1 then '0' : h else h)

-- ---------------------------------------------------------------------------
-- Pure JSON & ls-remote decoders for GitHub, Tangled, and Git

extractSha256Digest :: Text -> Maybe Text
extractSha256Digest raw = do
  hex <- T.stripPrefix "sha256:" (T.toLower (T.strip raw))
  if T.length hex == 64 && T.all isHexDigit hex
    then Just hex
    else Nothing

decodeGithubReleaseObj :: Bool -> JVal -> Maybe (Text, Map Text Text)
decodeGithubReleaseObj includePrereleases obj =
  let isDraft = fromMaybe False (jField "draft" obj >>= jBool)
      isPre   = fromMaybe False (jField "prerelease" obj >>= jBool)
  in if isDraft || (isPre && not includePrereleases)
       then Nothing
       else do
         tag <- jField "tag_name" obj >>= jStr
         let assets = fromMaybe [] (jField "assets" obj >>= jArr)
             digs = Map.fromList
               [ (nm, hex)
               | a <- assets
               , Just nm  <- [jField "name" a >>= jStr]
               , Just raw <- [jField "digest" a >>= jStr]
               , Just hex <- [extractSha256Digest raw]
               ]
         Just (tag, digs)

-- | Decode @GET /repos/{owner}/{repo}/releases@ JSON array into
-- @(tag_name, asset_sha256_map)@ pairs, skipping drafts (and prereleases unless enabled).
decodeGithubReleasesJson :: Bool -> Text -> Either Text [(Text, Map Text Text)]
decodeGithubReleasesJson includePrereleases raw = do
  root <- parseJson raw
  case jArr root of
    Just arr -> Right [x | v <- arr, Just x <- [decodeGithubReleaseObj includePrereleases v]]
    Nothing -> case jField "message" root >>= jStr of
      Just msg -> Left ("GitHub releases API error: " <> msg)
      Nothing  -> Left "GitHub releases JSON is not an array"

-- | Decode a single GitHub release object (@/releases/latest@ or @/releases/tags/{tag}@).
decodeGithubReleaseOneJson :: Bool -> Text -> Either Text (Text, Map Text Text)
decodeGithubReleaseOneJson includePrereleases raw = do
  root <- parseJson raw
  case jField "message" root >>= jStr of
    Just msg | jField "tag_name" root == Nothing -> Left ("GitHub release API error: " <> msg)
    _ -> case decodeGithubReleaseObj includePrereleases root of
      Just res -> Right res
      Nothing  -> Left "GitHub release is a draft or prerelease (or missing tag_name)"

-- | Decode @GET /repos/{owner}/{repo}/tags@ JSON array into @(tag_name, commit_sha)@.
decodeGithubTagsJson :: Text -> Either Text [(Text, Text)]
decodeGithubTagsJson raw = do
  root <- parseJson raw
  case jArr root of
    Just arr ->
      Right
        [ (nm, sha)
        | v <- arr
        , Just nm  <- [jField "name" v >>= jStr]
        , Just sha <- [jField "commit" v >>= jField "sha" >>= jStr]
        ]
    Nothing -> case jField "message" root >>= jStr of
      Just msg -> Left ("GitHub tags API error: " <> msg)
      Nothing  -> Left "GitHub tags JSON is not an array"

-- | Decode @org.tangled.temp.git.listTags@ JSON into
-- @(tag_name, peeled_commit_oid, asset_digests, asset_blob_urls)@.
decodeTangledListTagsJson
  :: Text -- ^ Authoritative repository DID (@did:plc:...@)
  -> Bool -- ^ Annotated release tags only?
  -> Text -- ^ Raw JSON response
  -> Either Text [(Text, Text, Map Text Text, Map Text Text)]
decodeTangledListTagsJson repoDid annotatedOnly raw = do
  root <- parseJson raw
  tagsArr <- case jField "tags" root >>= jArr of
    Just xs -> Right xs
    Nothing -> case jField "message" root >>= jStr of
      Just msg -> Left ("Tangled listTags error: " <> msg)
      Nothing  -> Left "Tangled listTags JSON missing 'tags' array"
  Right [item | t <- tagsArr, Just item <- [decodeOne t]]
  where
    decodeOne t =
      let hasAnn = case jField "annotation" t of
            Just JNull -> False
            Just _     -> True
            Nothing    -> False
      in if annotatedOnly && not hasAnn
           then Nothing
           else do
             nm  <- jField "name" t >>= jStr
             oid <- jField "oid" t >>= jStr
             let arts = fromMaybe [] (jField "artifacts" t >>= jArr)
                 parsedArts =
                   [ (artName, cid, mSha)
                   | a <- arts
                   , Just val     <- [jField "value" a]
                   , Just artName <- [jField "name" val >>= jStr]
                   , Just cid     <- [jField "artifact" val >>= jField "ref" >>= jField "$link" >>= jStr]
                   , let mSha = cidV1Sha256Hex cid
                   ]
                 digs  = Map.fromList [(nmA, sha) | (nmA, _, Just sha) <- parsedArts]
                 blobs = Map.fromList [(nmA, "https://tangled.org/blob/" <> repoDid <> "/" <> cid) | (nmA, cid, _) <- parsedArts]
             Just (nm, oid, digs, blobs)

-- | Parse @git ls-remote --tags@ stdout into @(tag_name, peeled_commit_oid)@,
-- preferring peeled @^{}@ commit OIDs for annotated tags.
parseGitLsRemoteTags :: Text -> [(Text, Text)]
parseGitLsRemoteTags raw =
  Map.toList (F.foldl' insertLine Map.empty (T.lines raw))
  where
    insertLine acc line =
      case T.words line of
        [oid, ref]
          | Just tagRaw <- T.stripPrefix "refs/tags/" ref ->
              case T.stripSuffix "^{}" tagRaw of
                Just tagName -> Map.insert tagName oid acc
                Nothing      -> Map.insertWith (\_ old -> old) tagRaw oid acc
        _ -> acc

-- ---------------------------------------------------------------------------
-- Candidate filtering & highest-version selection

-- | Filter raw tag candidates using @.nvchecker.toml@'s @exclude_regex@,
-- @include_regex@, and @prefix@, then pick the highest Arch version.
selectBestRelease
  :: NvCheckerEntry
  -> [(Text, Maybe Text, Map Text Text, Map Text Text)]
  -> Text -- ^ Human-readable source label
  -> Either Text UpstreamRelease
selectBestRelease entry candidates srcLabel = do
  filtered <- foldM keepCandidate [] candidates
  let prefFiltered = case (nveIncludeRegex entry, nvePrefix entry) of
        (Nothing, Just p)
          | not (T.null p) && any (\(t, _, _, _) -> p `T.isPrefixOf` t) filtered ->
              filter (\(t, _, _, _) -> p `T.isPrefixOf` t) filtered
        _ -> filtered
      normalized =
        [ (stripPref tag, tag, mOid, digs, blobs)
        | (tag, mOid, digs, blobs) <- prefFiltered
        , let ver = stripPref tag
        , not (T.null ver)
        ]
  case sortBy (\(v1, _, _, _, _) (v2, _, _, _, _) -> compareArchVersion v2 v1) normalized of
    [] -> Left ("no matching upstream release/tag found for [" <> nveSection entry <> "] (" <> srcLabel <> ")")
    ((ver, tag, mOid, digs, blobs) : _) ->
      Right UpstreamRelease
        { urVersion      = ver
        , urTagName      = tag
        , urCommitOid    = mOid
        , urAssetDigests = digs
        , urAssetBlobs   = blobs
        , urSourceLabel  = srcLabel
        }
  where
    stripPref tag = case nvePrefix entry of
      Just p  -> fromMaybe tag (T.stripPrefix p tag)
      Nothing -> tag

    keepCandidate acc c@(tag, _, _, _) = do
      excluded <- case nveExcludeRegex entry of
        Nothing -> Right False
        Just rx -> regexFullMatch rx tag
      if excluded
        then Right acc
        else do
          included <- case nveIncludeRegex entry of
            Nothing -> Right True
            Just rx -> regexFullMatch rx tag
          Right (if included then c : acc else acc)

-- ---------------------------------------------------------------------------
-- Live upstream resolution (GitHub, Tangled, Git)

bumpCurlGet :: Maybe Text -> [Text] -> Text -> IO (Either Text Text)
bumpCurlGet mTok extraHeaders url = do
  let cfgLines =
        ["header = \"User-Agent: maur/0.1\""]
        ++ map (\h -> "header = \"" <> escapeCurl h <> "\"") extraHeaders
        ++ maybe [] (\t -> ["header = \"Authorization: Bearer " <> escapeCurl t <> "\""]) mTok
      stdinCfg = T.unpack (T.unlines cfgLines)
  (ec, out, err) <- readProcessWithExitCode "curl" ["-fsSL", "--retry", "3", "--max-time", "30", "-K", "-", T.unpack url] stdinCfg
  case ec of
    ExitSuccess   -> pure (Right (T.pack out))
    ExitFailure c ->
      pure (Left ("HTTP request failed (exit " <> T.pack (show c) <> ") for " <> url <> ": " <> T.strip (T.pack err)))
  where
    escapeCurl = T.replace "\"" "\\\"" . T.replace "\\" "\\\\"

-- | Resolve the commit SHA for a GitHub tag (used lazily when a recipe pins
-- @git+https://github.com/...#commit=<oid>@).
resolveGithubTagCommitOid :: Text -> Text -> IO (Either Text Text)
resolveGithubTagCommitOid ownerRepo tagName = do
  mTok <- discoverGithubToken
  let url = githubApiBase <> "/repos/" <> ownerRepo <> "/commits/" <> tagName
  eRaw <- bumpCurlGet mTok ["Accept: application/vnd.github+json", "X-GitHub-Api-Version: 2022-11-28"] url
  pure (eRaw >>= decodeGithubCommitSha)

-- | Discover the latest matching upstream release/tag (or verify an explicit
-- requested version) according to @.nvchecker.toml@.
resolveUpstreamRelease
  :: MaurConfig
  -> NvCheckerEntry
  -> Maybe Text -- ^ Optional explicit version (e.g. @"0.53.0"@ without prefix)
  -> Bool       -- ^ Allow prereleases / force lookup
  -> IO (Either Text UpstreamRelease)
resolveUpstreamRelease cfg entry mExplicitVer forceFlag =
  case nveSource entry of
    NvGithub ownerRepo mode incPre0 -> do
      let incPre = incPre0 || forceFlag
          ghHdrs = ["Accept: application/vnd.github+json", "X-GitHub-Api-Version: 2022-11-28"]
          srcLbl = "github:" <> ownerRepo
      mTok <- discoverGithubToken
      case mExplicitVer of
        Just ver -> do
          let tagName = fromMaybe "" (nvePrefix entry) <> ver
          case mode of
            GhMaxTag -> do
              eOid <- resolveGithubTagCommitOid ownerRepo tagName
              pure $ case eOid of
                Left err  -> Left ("GitHub tag " <> tagName <> " not found: " <> err)
                Right oid -> Right UpstreamRelease
                  { urVersion      = ver
                  , urTagName      = tagName
                  , urCommitOid    = Just oid
                  , urAssetDigests = Map.empty
                  , urAssetBlobs   = Map.empty
                  , urSourceLabel  = srcLbl
                  }
            _ -> do
              let url = githubApiBase <> "/repos/" <> ownerRepo <> "/releases/tags/" <> tagName
              eRaw <- bumpCurlGet mTok ghHdrs url
              pure $ case eRaw >>= decodeGithubReleaseOneJson incPre of
                Left err -> Left ("GitHub release " <> tagName <> " verification failed: " <> err)
                Right (tName, digs) -> Right UpstreamRelease
                  { urVersion      = ver
                  , urTagName      = tName
                  , urCommitOid    = Nothing
                  , urAssetDigests = digs
                  , urAssetBlobs   = Map.empty
                  , urSourceLabel  = srcLbl
                  }
        Nothing ->
          case mode of
            GhLatestRelease -> do
              let url = githubApiBase <> "/repos/" <> ownerRepo <> "/releases/latest"
              eRaw <- bumpCurlGet mTok ghHdrs url
              pure $ case eRaw >>= decodeGithubReleaseOneJson incPre of
                Left err            -> Left err
                Right (tName, digs) -> selectBestRelease entry [(tName, Nothing, digs, Map.empty)] srcLbl
            GhMaxRelease -> do
              eAll <- fetchGithubPages mTok ghHdrs (\p -> githubApiBase <> "/repos/" <> ownerRepo <> "/releases?per_page=100&page=" <> T.pack (show p))
                        (decodeGithubReleasesJson incPre)
              pure $ case eAll of
                Left err -> Left err
                Right rs ->
                  let cands = [(t, Nothing, d, Map.empty) | (t, d) <- rs]
                  in selectBestRelease entry cands srcLbl
            GhMaxTag -> do
              eAll <- fetchGithubPages mTok ghHdrs (\p -> githubApiBase <> "/repos/" <> ownerRepo <> "/tags?per_page=100&page=" <> T.pack (show p))
                        decodeGithubTagsJson
              pure $ case eAll of
                Left err -> Left err
                Right ts ->
                  let cands = [(t, Just oid, Map.empty, Map.empty) | (t, oid) <- ts]
                  in selectBestRelease entry cands srcLbl

    NvTangled target annOnly -> do
      eDid <- if "did:" `T.isPrefixOf` target
        then pure (Right target)
        else do
          eRes <- tangledResolve cfg target Nothing Nothing
          pure $ case eRes of
            Left err -> Left (renderTangledError err)
            Right r  -> Right (trrRepoDid r)
      case eDid of
        Left err -> pure (Left err)
        Right repoDid -> do
          let appview = T.dropWhileEnd (== '/') (cfgTangledAppview cfg)
              url     = appview <> "/xrpc/org.tangled.temp.git.listTags?repo=" <> repoDid
              srcLbl  = "tangled:" <> target
          eRaw <- bumpCurlGet Nothing [] url
          pure $ case eRaw >>= decodeTangledListTagsJson repoDid annOnly of
            Left err -> Left err
            Right tags ->
              let cands = [(nm, Just oid, digs, blobs) | (nm, oid, digs, blobs) <- tags]
              in case mExplicitVer of
                   Nothing -> selectBestRelease entry cands srcLbl
                   Just ver ->
                     let wantTag = fromMaybe "" (nvePrefix entry) <> ver
                     in case [c | c@(nm, _, _, _) <- cands, nm == wantTag] of
                          ((nm, mOid, digs, blobs) : _) ->
                            Right UpstreamRelease
                              { urVersion      = ver
                              , urTagName      = nm
                              , urCommitOid    = mOid
                              , urAssetDigests = digs
                              , urAssetBlobs   = blobs
                              , urSourceLabel  = srcLbl
                              }
                          [] -> Left ("Tangled tag '" <> wantTag <> "' not found on " <> target)

    NvGit gitUrl -> do
      (ec, out, err) <- readProcessWithExitCode "git" ["ls-remote", "--tags", T.unpack gitUrl] ""
      case ec of
        ExitFailure c ->
          pure (Left ("git ls-remote --tags failed (exit " <> T.pack (show c) <> ") for " <> gitUrl <> ": " <> T.strip (T.pack err)))
        ExitSuccess -> do
          let tags   = parseGitLsRemoteTags (T.pack out)
              cands  = [(nm, Just oid, Map.empty, Map.empty) | (nm, oid) <- tags]
              srcLbl = "git:" <> gitUrl
          pure $ case mExplicitVer of
            Nothing -> selectBestRelease entry cands srcLbl
            Just ver ->
              let wantTag = fromMaybe "" (nvePrefix entry) <> ver
              in case [c | c@(nm, _, _, _) <- cands, nm == wantTag] of
                   ((nm, mOid, digs, blobs) : _) ->
                     Right UpstreamRelease
                       { urVersion      = ver
                       , urTagName      = nm
                       , urCommitOid    = mOid
                       , urAssetDigests = digs
                       , urAssetBlobs   = blobs
                       , urSourceLabel  = srcLbl
                       }
                   [] -> Left ("git tag '" <> wantTag <> "' not found at " <> gitUrl)

fetchGithubPages
  :: Maybe Text
  -> [Text]
  -> (Int -> Text)
  -> (Text -> Either Text [a])
  -> IO (Either Text [a])
fetchGithubPages mTok hdrs mkUrl decodePage = go 1 []
  where
    maxPages = 10 :: Int
    go page acc
      | page > maxPages = pure (Right acc)
      | otherwise = do
          eRaw <- bumpCurlGet mTok hdrs (mkUrl page)
          case eRaw of
            Left err -> pure (Left err)
            Right raw -> do
              let rawCount = case parseJson raw of
                    Right (JArr xs) -> length xs
                    _               -> 0
              case decodePage raw of
                Left err -> pure (Left err)
                Right items ->
                  let acc' = acc ++ items
                  in if rawCount < 100
                       then pure (Right acc')
                       else go (page + 1) acc'

-- ---------------------------------------------------------------------------
-- Pure source rewriting & recipe rewriters

-- | Single-pass left-to-right substitution over @(needle, replacement)@ pairs
-- (longest non-empty needle wins at each position; replacements are never
-- re-scanned).
replacePairs :: [(Text, Text)] -> Text -> Text
replacePairs pairs0 txt =
  if null pairs then txt else go [] txt
  where
    pairs =
      sortBy (\(a, _) (b, _) -> compare (T.length b) (T.length a))
        [(n, r) | (n, r) <- pairs0, not (T.null n), n /= r]

    go acc s
      | T.null s = T.concat (reverse acc)
      | otherwise = case matchFirst pairs s of
          Just (rep, rest) -> go (rep : acc) rest
          Nothing ->
            let (c, rest) = (T.take 1 s, T.drop 1 s)
            in go (c : acc) rest

    matchFirst [] _ = Nothing
    matchFirst ((n, r) : ps) s = case T.stripPrefix n s of
      Just rest -> Just (r, rest)
      Nothing   -> matchFirst ps s

-- | Extract the asset filename if @url@ points to a GitHub release download
-- (@https://github.com/<owner>/<repo>/releases/download/<tag>/<asset>@).
extractGithubReleaseAssetName :: Text -> Maybe Text
extractGithubReleaseAssetName url =
  case T.breakOn "/releases/download/" url of
    (_, rest) | not (T.null rest) ->
      let afterDl = T.drop (T.length "/releases/download/") rest
          (_, slashAsset) = T.breakOn "/" afterDl
          asset = T.drop 1 slashAsset
      in if T.null asset || "/" `T.isInfixOf` asset
           then Nothing
           else Just (fst (T.breakOn "?" (fst (T.breakOn "#" asset))))
    _ -> Nothing

-- | Rewrite one declarative source entry (@[alias::][git+]<url>[#...]@) from
-- @(oldVer, oldTag)@ to @(newVer, newTag, mNewCommitOid, assetBlobs)@.
rewriteSourceEntry
  :: Text            -- ^ oldVer
  -> Text            -- ^ newVer
  -> Text            -- ^ oldTag
  -> Text            -- ^ newTag
  -> Maybe Text      -- ^ optional new peeled 40-char commit OID
  -> Map Text Text   -- ^ filename -> canonical blob URL (e.g. Tangled CID blob)
  -> Text            -- ^ raw source entry
  -> Text
rewriteSourceEntry oldVer newVer oldTag newTag mNewOid assetBlobs raw =
  let (mAlias, body) = case T.breakOn "::" raw of
        (a, rest) | not (T.null rest) && not ("://" `T.isInfixOf` a) ->
          (Just a, T.drop 2 rest)
        _ -> (Nothing, raw)
      verPairs = [(oldTag, newTag), (oldVer, newVer)]
      mAlias'  = fmap (replacePairs verPairs) mAlias
      body'
        | "git+" `T.isPrefixOf` body =
            let body1 = case mNewOid of
                  Just newOid -> replaceGitCommitFrag newOid body
                  Nothing     -> body
            in replacePairs verPairs body1
        | Just aliasNm <- mAlias'
        , Just newBlobUrl <- Map.lookup aliasNm assetBlobs
        , "/blob/" `T.isInfixOf` body =
            newBlobUrl
        | otherwise =
            replacePairs verPairs body
  in case mAlias' of
       Just a  -> a <> "::" <> body'
       Nothing -> body'

replaceGitCommitFrag :: Text -> Text -> Text
replaceGitCommitFrag newOid url =
  case T.breakOn "#commit=" url of
    (before, rest) | not (T.null rest) ->
      let afterEq = T.drop (T.length "#commit=") rest
          (oldHash, tailPart) = T.span isHexDigit afterEq
      in if T.length oldHash >= 7
           then before <> "#commit=" <> newOid <> tailPart
           else url
    _ -> url

-- | Preservatively update @KBUILD.kl@ @meta { ... }@ fields (@version@,
-- @release@, @provides@, @noextract@, @sources@, and @sha256sums@) without
-- modifying recipe entries or comments, then validate via @kline@'s parser
-- and static checker.
rewriteKbuildMeta
  :: Text            -- ^ oldVer
  -> Text            -- ^ newVer
  -> Text            -- ^ oldTag
  -> Text            -- ^ newTag
  -> Maybe Text      -- ^ optional new commit OID
  -> Map Text Text   -- ^ optional asset blob URL map (Tangled)
  -> [Text]          -- ^ verified sha256sums (parallel to sources)
  -> Text            -- ^ original KBUILD.kl text
  -> Either Text Text
rewriteKbuildMeta oldVer newVer oldTag newTag mNewOid assetBlobs newSums rawSrc = do
  let ls = T.lines rawSrc
  newLs <- rewriteMetaBlock ls
  let newSrc = T.unlines newLs
  case parseScript "KBUILD.kl" newSrc of
    Left diag -> Left ("updated KBUILD.kl syntax error: " <> formatDiag diag)
    Right sc  -> case checkModule sc of
      Left diag -> Left ("updated KBUILD.kl check error: " <> formatDiag diag)
      Right _   -> Right newSrc
  where
    verPairs = [(oldTag, newTag), (oldVer, newVer)]

    rewriteMetaBlock = findMeta []
    findMeta _ [] = Left "KBUILD.kl missing static `meta { ... }` block"
    findMeta pre (l : rest)
      | "meta" `T.isPrefixOf` T.stripStart l && "{" `T.isInfixOf` l =
          let (body, closingAndAfter) = span (\x -> T.strip x /= "}") rest
              body' = rewriteBody body
          in Right (reverse pre ++ [l] ++ body' ++ closingAndAfter)
      | otherwise = findMeta (l : pre) rest

    rewriteBody [] = []
    rewriteBody (l : rest)
      | isMetaField "version" l =
          replaceScalarVal ("\"" <> newVer <> "\"") l : rewriteBody rest
      | isMetaField "release" l =
          let rhs = T.strip (T.drop 1 (snd (T.breakOn "=" l)))
              newVal = if "\"" `T.isPrefixOf` rhs then "\"1\"" else "1"
          in replaceScalarVal newVal l : rewriteBody rest
      | isMetaField "provides" l =
          let (arrLines, after) = takeBracketBlock l rest
              updated = map (mapDqLiterals (T.replace ("=" <> oldVer) ("=" <> newVer))) arrLines
          in updated ++ rewriteBody after
      | isMetaField "noextract" l =
          let (arrLines, after) = takeBracketBlock l rest
              updated = map (mapDqLiterals (replacePairs verPairs)) arrLines
          in updated ++ rewriteBody after
      | isMetaField "sources" l =
          let (arrLines, after) = takeBracketBlock l rest
              updated = map (mapDqLiterals (rewriteSourceEntry oldVer newVer oldTag newTag mNewOid assetBlobs)) arrLines
          in updated ++ rewriteBody after
      | isMetaField "sha256sums" l =
          let (_, after) = takeBracketBlock l rest
              rendered = renderKbuildArrayField l newSums
          in rendered ++ rewriteBody after
      | otherwise = l : rewriteBody rest

    isMetaField key ln =
      let s = T.stripStart ln
      in case T.stripPrefix key s of
           Just r ->
             let r1 = T.stripStart r
             in "=" `T.isPrefixOf` r1
           Nothing -> False

    replaceScalarVal newVal ln =
      let (lhs, eqRest) = T.breakOn "=" ln
          afterEq = T.drop 1 eqRest
          (leadWs, _) = T.span isSpace afterEq
          ws = if T.null leadWs then " " else leadWs
      in lhs <> "=" <> ws <> newVal

    takeBracketBlock firstLine rest
      | not ("[" `T.isInfixOf` firstLine) = ([firstLine], rest)
      | "]" `T.isInfixOf` snd (T.breakOn "[" firstLine) = ([firstLine], rest)
      | otherwise = goB [firstLine] rest
      where
        goB acc [] = (reverse acc, [])
        goB acc (x : xs)
          | "]" `T.isInfixOf` x = (reverse (x : acc), xs)
          | otherwise           = goB (x : acc) xs

    renderKbuildArrayField firstLine items =
      let (lhs, _) = T.breakOn "=" firstLine
          indent   = T.takeWhile isSpace firstLine
          itemInd  = indent <> "  "
      in case items of
           []  -> [lhs <> "= []"]
           [x] -> [lhs <> "= [\"" <> escapeDq x <> "\"]"]
           xs  ->
             [lhs <> "= ["]
             ++ [ itemInd <> "\"" <> escapeDq x <> "\"" <> (if idx < length xs then "," else "")
                | (idx, x) <- zip [1 :: Int ..] xs
                ]
             ++ [indent <> "]"]

    escapeDq = T.replace "\"" "\\\"" . T.replace "\\" "\\\\"

-- | Map a transformation over every double-quoted string literal on a line.
mapDqLiterals :: (Text -> Text) -> Text -> Text
mapDqLiterals f = T.pack . go . T.unpack
  where
    go [] = []
    go ('"' : cs) =
      let (litStr, rest) = takeDq [] cs
      in '"' : T.unpack (escapeDq (f (T.pack litStr))) ++ case rest of
           Just after -> '"' : go after
           Nothing    -> []
    go (c : cs) = c : go cs

    takeDq acc [] = (reverse acc, Nothing)
    takeDq acc ('\\' : c : cs) = takeDq (c : acc) cs
    takeDq acc ('"' : cs) = (reverse acc, Just cs)
    takeDq acc (c : cs) = takeDq (c : acc) cs

    escapeDq = T.replace "\"" "\\\"" . T.replace "\\" "\\\\"

-- | Detect which checksum array a @PKGBUILD@ declares (defaults to
-- @sha256sums@ when none is found).
detectPkgbuildChecksumKind :: Text -> Text -> ChecksumKind
detectPkgbuildChecksumKind arch raw =
  let ls = map T.stripStart (T.lines raw)
      hasKey k = any (\l -> (k <> "=(") `T.isPrefixOf` l || (k <> " =(") `T.isPrefixOf` l) ls
  in if hasKey ("sha256sums_" <> arch) then ChkKindSha256 (Just arch)
     else if hasKey "sha256sums"       then ChkKindSha256 Nothing
     else if hasKey ("b2sums_" <> arch) then ChkKindB2 (Just arch)
     else if hasKey "b2sums"           then ChkKindB2 Nothing
     else if hasKey ("sha512sums_" <> arch) then ChkKindSha512 (Just arch)
     else if hasKey "sha512sums"       then ChkKindSha512 Nothing
     else ChkKindSha256 Nothing

checksumArrayVarName :: ChecksumKind -> Text
checksumArrayVarName = \case
  ChkKindSha256 Nothing  -> "sha256sums"
  ChkKindSha256 (Just a) -> "sha256sums_" <> a
  ChkKindSha512 Nothing  -> "sha512sums"
  ChkKindSha512 (Just a) -> "sha512sums_" <> a
  ChkKindB2     Nothing  -> "b2sums"
  ChkKindB2     (Just a) -> "b2sums_" <> a

-- | Update top-level @pkgver=@, @pkgrel=1@, and any pinned commit OID
-- (@_commit=<40hex>@ or @#commit=<40hex>@) in a @PKGBUILD@.
rewritePkgbuildVersion
  :: Text        -- ^ newVer
  -> Maybe Text  -- ^ optional new peeled 40-char commit OID
  -> Text        -- ^ original PKGBUILD text
  -> Text
rewritePkgbuildVersion newVer mNewOid raw =
  T.unlines (go 0 (T.lines raw))
  where
    go _ [] = []
    go depth (l : rest) =
      let trimmed = T.strip l
          depth'  = updateDepth depth trimmed
          l1
            | depth == 0 && "pkgver=" `T.isPrefixOf` l = "pkgver=" <> newVer
            | depth == 0 && "pkgrel=" `T.isPrefixOf` l = "pkgrel=1"
            | depth == 0, Just oid <- mNewOid, Just rhs <- T.stripPrefix "_commit=" l =
                let clean = T.dropWhile (\c -> c == '\'' || c == '"') (T.takeWhile (\c -> not (isSpace c) && c /= '#') rhs)
                    rawHex = T.takeWhile isHexDigit clean
                in if T.length rawHex >= 7
                     then "_commit=" <> T.replace rawHex oid rhs
                     else l
            | Just oid <- mNewOid, "#commit=" `T.isInfixOf` l =
                replaceGitCommitFrag oid l
            | otherwise = l
      in l1 : go depth' rest

    updateDepth d t =
      let opens  = T.count "{" t
          closes = T.count "}" t
      in max 0 (d + opens - closes)

-- | Replace the matching checksum array (@sha256sums=(...)@ / @b2sums=(...)@ /
-- @sha512sums=(...)@) in a @PKGBUILD@ preservatively.
rewritePkgbuildChecksums :: ChecksumKind -> [Text] -> Text -> Text
rewritePkgbuildChecksums kind newSums raw =
  let varNm = checksumArrayVarName kind
      ls    = T.lines raw
  in case replaceArr varNm ls of
       Just outLs -> T.unlines outLs
       Nothing    -> raw
  where
    renderedLines varNm = case newSums of
      []  -> [varNm <> "=()"]
      [x] -> [varNm <> "=('" <> x <> "')"]
      (x : xs) ->
        let pad = T.replicate (T.length varNm + 2) " "
            firstL = varNm <> "=('" <> x <> "'"
            midLs  = [pad <> "'" <> s <> "'" | s <- init xs]
            lastL  = pad <> "'" <> last xs <> "')"
        in firstL : midLs ++ [lastL]

    replaceArr varNm = go 0 []
      where
        go _ _ [] = Nothing
        go depth acc (l : rest) =
          let trimmed = T.strip l
              depth'  = max 0 (depth + T.count "{" trimmed - T.count "}" trimmed)
          in if depth == 0 && (varNm <> "=(") `T.isPrefixOf` T.stripStart l
               then
                 let (_, afterOpen) = T.breakOn "(" l
                     rest' = if ")" `T.isInfixOf` afterOpen then rest else dropUntilParen rest
                 in Just (reverse acc ++ renderedLines varNm ++ rest')
               else go depth' (l : acc) rest

        dropUntilParen [] = []
        dropUntilParen (x : xs)
          | ")" `T.isInfixOf` x = xs
          | otherwise           = dropUntilParen xs

-- ---------------------------------------------------------------------------
-- Streaming file hashing & download + upstream digest verification

-- | Stream-compute the checksum of a file on disk using coreutils (@sha256sum@,
-- @sha512sum@, or @b2sum@) so large binary assets use O(1) memory.
computeFileChecksum :: ChecksumKind -> FilePath -> IO (Either Text Text)
computeFileChecksum kind path = do
  let bin = case kind of
        ChkKindSha256 _ -> "sha256sum"
        ChkKindSha512 _ -> "sha512sum"
        ChkKindB2     _ -> "b2sum"
  (ec, out, err) <- readProcessWithExitCode bin [path] ""
  case ec of
    ExitSuccess ->
      case words out of
        (h : _) -> pure (Right (T.toLower (T.pack h)))
        []      -> pure (Left (T.pack bin <> " returned empty output for " <> T.pack path))
    ExitFailure c ->
      pure (Left (T.pack bin <> " failed (exit " <> T.pack (show c) <> ") for " <> T.pack path <> ": " <> T.strip (T.pack err)))

-- | Cross-check a downloaded file's actual SHA-256 against any upstream
-- release asset digest (GitHub @assets[].digest@ or Tangled CIDv1 SHA-256).
-- Returns @Right True@ when verified against an upstream digest, @Right False@
-- when no upstream digest was published for that asset, and @Left@ (fail-closed)
-- on digest mismatch.
verifyAssetDigest :: Map Text Text -> Text -> Text -> Text -> Either Text Bool
verifyAssetDigest digests fname url actualSha =
  let mExpected =
        case Map.lookup fname digests of
          Just d  -> Just d
          Nothing -> extractGithubReleaseAssetName url >>= (`Map.lookup` digests)
  in case mExpected of
       Nothing -> Right False
       Just expSha
         | actualSha == expSha -> Right True
         | otherwise ->
             Left ("upstream release digest mismatch for " <> fname
                    <> ": expected " <> expSha <> ", downloaded " <> actualSha)

-- | Pure offline verification replacing @makepkg --verifysource@:
-- verifies every HTTP(S) and local file referenced in a freshly parsed
-- @.SRCINFO@ against its declared integrity checksums in @downloadDir@ or
-- @recipeDir@, failing closed on any missing file or digest mismatch with
-- zero @PKGBUILD@ execution and zero network fallback.
verifySrcInfoFiles
  :: Text     -- ^ Host architecture (e.g. @"x86_64"@)
  -> FilePath -- ^ Recipe directory (for local non-URL source files)
  -> FilePath -- ^ Bump download cache directory (for HTTP(S) source files)
  -> SrcInfo
  -> IO (Either Text ())
verifySrcInfoFiles arch recipeDir downloadDir si =
  goEntries (effectiveSourceEntries arch si)
  where
    goEntries [] = pure (Right ())
    goEntries ((rawSrc, algoSums) : rest) =
      case parseSourceSpec rawSrc of
        SrcGit {} -> goEntries rest
        SrcHttp fname _ -> do
          let fp = downloadDir </> T.unpack fname
          verifyOneFile fname fp algoSums >>= \case
            Left err -> pure (Left err)
            Right () -> goEntries rest
        SrcLocal fname -> do
          let fp = recipeDir </> T.unpack fname
          verifyOneFile fname fp algoSums >>= \case
            Left err -> pure (Left err)
            Right () -> goEntries rest

    verifyOneFile fname fp algoSums = do
      ex <- doesFileExist fp
      if not ex
        then pure (Left ("offline source verification failed: missing file '" <> fname <> "' at " <> T.pack fp))
        else goAlgos fname fp algoSums

    goAlgos _ _ [] = pure (Right ())
    goAlgos fname fp ((algo, expectedRaw) : rest)
      | T.null expectedRaw || T.toUpper expectedRaw == "SKIP" = goAlgos fname fp rest
      | otherwise = do
          let bin = T.unpack (checksumCmd algo)
          (ec, out, err) <- readProcessWithExitCode bin [fp] ""
          case ec of
            ExitFailure c ->
              pure (Left (T.pack bin <> " failed (exit " <> T.pack (show c) <> ") verifying " <> fname <> ": " <> T.strip (T.pack err)))
            ExitSuccess ->
              case words out of
                (actualStr : _)
                  | T.toLower (T.pack actualStr) == T.toLower expectedRaw -> goAlgos fname fp rest
                  | otherwise ->
                      pure (Left ("offline checksum mismatch for " <> fname <> " (" <> T.pack bin
                        <> "): expected " <> T.toLower expectedRaw <> ", got " <> T.toLower (T.pack actualStr)))
                [] ->
                  pure (Left (T.pack bin <> " returned empty output verifying " <> fname))

-- | Run a read-only metadata @makepkg@ query (such as @--printsrcinfo@ or
-- @--packagelist@) inside 'Maur.Sandbox.srcinfoSandbox' (rootless
-- @pivot_root@, @net:none@, @pkgDir@ read-only at @/work@, Landlock,
-- hardened seccomp, strict @rlimit@, and 15 s timeout).
--
-- Stdout and stderr are opened on FDs 1 and 2 inside a forked @guard@ child
-- BEFORE entering @pivot_root@/Landlock so the sandbox exposes zero writable
-- host paths while staying single-threaded for GHC @-V0@.
runSandboxedMakepkgRead :: MaurConfig -> FilePath -> [Text] -> IO (Either Text Text)
runSandboxedMakepkgRead cfg pkgDir mkArgs = do
  canonDir <- canonicalizePath pkgDir
  (ecTmp, tmpOut, tmpErr) <- readProcessWithExitCode "mktemp" ["-d", "/tmp/maur-srcinfo-XXXXXX"] ""
  case ecTmp of
    ExitFailure _ -> pure (Left ("mktemp -d failed: " <> T.strip (T.pack tmpErr)))
    ExitSuccess -> do
      let ioDir   = T.unpack (T.strip (T.pack tmpOut))
          outFile = ioDir </> "stdout"
          errFile = ioDir </> "stderr"
      bracket (pure ioDir) (\d -> do ex <- doesDirectoryExist d; when ex (removeDirectoryRecursive d)) $ \_ -> do
        rc <- runPosix [] $ closed $ do
          guard $ closed $ do
            fdRead  (Fd 0) (lit "/dev/null")
            fdWrite (Fd 1) (lit (T.pack outFile))
            fdWrite (Fd 2) (lit (T.pack errFile))
            liftAbort (sandboxedMakepkgReadProg cfg canonDir mkArgs)
          exit 0
        outTxt <- do
          ex <- doesFileExist outFile
          if ex then TE.decodeUtf8Lenient <$> BS.readFile outFile else pure ""
        errTxt <- do
          ex <- doesFileExist errFile
          if ex then TE.decodeUtf8Lenient <$> BS.readFile errFile else pure ""
        if rc == 0
          then pure (Right outTxt)
          else
            let detail = T.strip errTxt
                msg    = if T.null detail
                           then "sandboxed makepkg " <> T.unwords mkArgs <> " failed (exit " <> T.pack (show rc) <> ")"
                           else "sandboxed makepkg " <> T.unwords mkArgs <> " failed (exit " <> T.pack (show rc) <> "): " <> detail
            in pure (Left msg)

-- | Strictly offline, read-only sandboxed @makepkg --printsrcinfo@.
runSandboxedPrintSrcInfo :: MaurConfig -> FilePath -> IO (Either Text Text)
runSandboxedPrintSrcInfo cfg pkgDir =
  runSandboxedMakepkgRead cfg pkgDir ["--printsrcinfo"]

-- | Download HTTP(S) sources into @downloadDir@ (reusing cached files only
-- when their SHA-256 already matches an upstream digest), verify every asset
-- against upstream GitHub @assets[].digest@ or Tangled CIDv1 SHA-256 digests
-- (failing closed on mismatch), and return @(sha256sums, pkgbuildKindSums, statusLog)@.
downloadAndVerifySources
  :: FilePath          -- ^ Recipe directory (for local non-URL files)
  -> FilePath          -- ^ Isolated download cache directory (@$XDG_CACHE_HOME/maur/bump/<pkg>@)
  -> ChecksumKind      -- ^ Checksum kind needed for PKGBUILD (often SHA-256)
  -> Maybe UpstreamRelease
  -> [Text]            -- ^ Target (already rewritten) source entries
  -> [Text]            -- ^ Prior checksums (used to preserve SKIP on local files if set)
  -> IO (Either Text ([Text], [Text], [Text]))
downloadAndVerifySources recipeDir downloadDir pbKind mRelease targetSources oldSums = do
  createDirectoryIfMissing True downloadDir
  let paddedOld = oldSums ++ repeat ""
  go [] [] [] (zip targetSources paddedOld)
  where
    digests = maybe Map.empty urAssetDigests mRelease

    go accSha accPb accLogs [] =
      pure (Right (reverse accSha, reverse accPb, reverse accLogs))
    go accSha accPb accLogs ((rawSrc, oldSum) : rest) =
      case parseSourceSpec rawSrc of
        SrcGit dirNm _ ref ->
          let refNote = case ref of
                GitCommit c -> "commit " <> T.take 12 c
                GitTag t    -> "tag " <> t
                GitBranch b -> "branch " <> b
                GitHead     -> "HEAD"
              msg = "  [git]      " <> dirNm <> " (" <> refNote <> ") -> SKIP"
          in go ("SKIP" : accSha) ("SKIP" : accPb) (msg : accLogs) rest

        SrcLocal fname ->
          if T.toUpper oldSum == "SKIP"
            then go ("SKIP" : accSha) ("SKIP" : accPb) ("  [local]    " <> fname <> " -> SKIP" : accLogs) rest
            else do
              let localPath = recipeDir </> T.unpack fname
              ex <- doesFileExist localPath
              if not ex
                then pure (Left ("local source file missing: " <> T.pack localPath))
                else do
                  eSha <- computeFileChecksum (ChkKindSha256 Nothing) localPath
                  case eSha of
                    Left err -> pure (Left err)
                    Right sha256 -> do
                      ePb <- case pbKind of
                        ChkKindSha256 _ -> pure (Right sha256)
                        _               -> computeFileChecksum pbKind localPath
                      case ePb of
                        Left err -> pure (Left err)
                        Right pbHash ->
                          let msg = "  [local]    " <> fname <> " -> " <> T.take 12 sha256 <> "..."
                          in go (sha256 : accSha) (pbHash : accPb) (msg : accLogs) rest

        SrcHttp fname url -> do
          let destPath = downloadDir </> T.unpack fname
              mExpected =
                case Map.lookup fname digests of
                  Just d  -> Just d
                  Nothing -> extractGithubReleaseAssetName url >>= (`Map.lookup` digests)
          -- Reuse cached file ONLY if it exists AND matches an upstream-attested digest.
          reused <- case mExpected of
            Just expSha -> do
              ex <- doesFileExist destPath
              if not ex
                then pure False
                else do
                  eCur <- computeFileChecksum (ChkKindSha256 Nothing) destPath
                  pure (eCur == Right expSha)
            Nothing -> pure False
          dlRes <- if reused
            then pure (Right ())
            else do
              (ec, _, err) <- readProcessWithExitCode "curl"
                ["-fsSL", "--retry", "3", "-o", destPath, T.unpack url] ""
              pure $ case ec of
                ExitSuccess   -> Right ()
                ExitFailure c -> Left ("download failed (exit " <> T.pack (show c) <> ") for " <> url <> ": " <> T.strip (T.pack err))
          case dlRes of
            Left err -> pure (Left err)
            Right () -> do
              eSha <- computeFileChecksum (ChkKindSha256 Nothing) destPath
              case eSha of
                Left err -> pure (Left err)
                Right actualSha ->
                  case verifyAssetDigest digests fname url actualSha of
                    Left err -> pure (Left err)
                    Right verified -> do
                      ePb <- case pbKind of
                        ChkKindSha256 _ -> pure (Right actualSha)
                        _               -> computeFileChecksum pbKind destPath
                      case ePb of
                        Left err -> pure (Left err)
                        Right pbHash ->
                          let tagLbl =
                                if verified
                                  then if reused then "  [cached]   " else "  [verified] "
                                  else "  [fetched]  "
                              note =
                                if verified
                                  then if reused
                                    then " (cached, matches upstream release digest)"
                                    else " (matches upstream release digest)"
                                  else ""
                              msg = tagLbl <> fname <> " -> " <> T.take 12 actualSha <> "..." <> note
                          in go (actualSha : accSha) (pbHash : accPb) (msg : accLogs) rest
