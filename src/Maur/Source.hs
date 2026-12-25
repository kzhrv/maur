-- | Unified package source identity ('SourceId'), reference grammar
-- ('TargetRef'), canonical flat storage keys ('sourceKey'), and provider
-- binding syntax shared across classic AUR, decentralized Tangled repos,
-- and local recipe directories.
module Maur.Source
  ( SourceId (..)
  , TargetRef (..)
  , normalizePkgDir
  , validateDid
  , sanitizeDid
  , sourceKey
  , sourceKindText
  , renderSourceId
  , tangledCloneDir
  , githubCloneDir
  , sourceWorkDir
  , parseTargetRef
  , classifyTargetRef
  , mergePkgDirOverride
  , mergeGitRefOverride
  , parseProviderEntry
  ) where

import Data.Char (isAlphaNum, isAsciiLower, isDigit, ord)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (doesDirectoryExist)
import System.FilePath (takeFileName, (</>))

import Maur.Crypto (sha256Hex)

-- | Maximum allowed normalized relative @pkg_dir@ length in bytes.
maxPkgDirBytes :: Int
maxPkgDirBytes = 256

-- | Canonical immutable identity of a package source.
data SourceId
  = AurSource     !Text               -- ^ Classic AUR @pkgbase@ (e.g. @"yay"@)
  | TangledSource !Text !Text         -- ^ @(repoDid, normalizedPkgDir)@ (@""@ for repo root)
  | GithubSource  !Text !Text !Text   -- ^ @(ownerLower, repoLower, normalizedPkgDir)@
  | LocalSource   !FilePath           -- ^ Canonical local directory path
  deriving (Eq, Ord, Show)

-- | Parsed CLI or provider target reference prior to resolution.
data TargetRef
  = RefBare         !Text                            -- ^ Bare @pkgname@/@pkgbase@ (e.g. @"ripgrep"@)
  | RefAur          !Text                            -- ^ Explicit @"aur/<name>"@
  | RefGithub       !Text !Text !Text !(Maybe Text)  -- ^ @github/<owner>/<repo>@, @gh:<owner>/<repo>@, or @https://github.com/...@
  | RefTangledDid   !Text !Text !(Maybe Text)        -- ^ @did:plc:<repo>[//<pkg_dir>][@<git_ref>]@
  | RefTangledNamed !Text !Text !Text !(Maybe Text)  -- ^ @[@]<owner>/<slug>[//<pkg_dir>][@<git_ref>]@
  | RefTangledUrl   !Text !Text !(Maybe Text)        -- ^ @https://tangled.org/...@ or knot URL
  | RefLocalDir     !FilePath                        -- ^ Local directory (@.@, @./foo@, @/abs/path@)
  deriving (Eq, Show)

-- | Validate and normalize a repository-relative @pkg_dir@.
-- Strips leading/trailing @/@, collapses @"."@ to @""@, and rejects @..@,
-- empty inner segments, backslashes, NUL bytes, control chars, and paths > 256 bytes.
normalizePkgDir :: Bool -> Text -> Either Text Text
normalizePkgDir allowEmpty raw
  | T.any (== '\0') raw = Left "pkg_dir must not contain NUL bytes"
  | T.any (== '\\') raw = Left ("pkg_dir must use forward slashes: " <> raw)
  | T.any (\c -> ord c < 0x20 || ord c == 0x7f) raw =
      Left ("pkg_dir contains control characters: " <> raw)
  | otherwise =
      let trimmed = T.dropWhile (== '/') (T.dropWhileEnd (== '/') raw)
      in if T.null trimmed || trimmed == "."
           then if allowEmpty
                  then Right ""
                  else Left "relative package path must not be empty"
           else
             let segs = T.splitOn "/" trimmed
             in if any (\s -> T.null s || s == "." || s == "..") segs
                  then Left ("invalid path segment in pkg_dir: " <> raw)
                  else
                    let norm = T.intercalate "/" segs
                    in if T.length norm > maxPkgDirBytes
                         then Left ("pkg_dir exceeds 256 bytes: " <> norm)
                         else Right norm

-- | Validate a DID string (@did:<method>:<id>@).
validateDid :: Text -> Either Text Text
validateDid raw =
  let s = T.strip raw
  in case T.stripPrefix "did:" s of
       Nothing -> Left ("expected a DID, got: " <> raw)
       Just rest ->
         let (method, afterColon) = T.breakOn ":" rest
         in case T.stripPrefix ":" afterColon of
              Nothing -> Left ("malformed DID: " <> raw)
              Just ident
                | T.null method
                    || not (T.all (\c -> isAsciiLower c || isDigit c) method)
                    || T.null ident
                    || T.any (\c -> c == '/' || c == '?' || c == '#' || ord c <= 0x20 || ord c == 0x7f) ident ->
                    Left ("malformed DID: " <> raw)
                | otherwise -> Right s

-- | Map a DID onto a flat filesystem/git-ref-safe identifier (e.g. @did_plc_...@).
sanitizeDid :: Text -> Text
sanitizeDid = T.map (\c -> if isAlphaNum c || c `elem` ("._+-" :: String) then c else '_')

slugHint :: Text -> Text
slugHint dir =
  let raw = T.map (\c -> if isAlphaNum c || c == '-' || c == '_' then c else '_') dir
      trimmed = T.take 24 (T.dropWhile (== '_') (T.dropWhileEnd (== '_') raw))
  in if T.null trimmed then "pkg" else trimmed

-- | Canonical flat storage key usable across @caps/@, @reviewed/@, @vcs/@,
-- @work/@, and @ledger.git@ refs (@pkg/@, @builds/@, @anchor/@).
--
-- For classic AUR packages, returns the @pkgbase@ unchanged (100% backwards
-- compatible with existing @maur@ state).
sourceKey :: SourceId -> Text
sourceKey (AurSource base) = base
sourceKey (TangledSource did "") = "tangled--" <> sanitizeDid did
sourceKey (TangledSource did dir) =
  "tangled--" <> sanitizeDid did <> "--" <> slugHint dir <> "-" <> T.take 8 (sha256Hex (TE.encodeUtf8 dir))
sourceKey (GithubSource owner repo "") =
  "github--" <> sanitizeDid (T.toLower owner) <> "--" <> sanitizeDid (T.toLower repo)
sourceKey (GithubSource owner repo dir) =
  "github--" <> sanitizeDid (T.toLower owner) <> "--" <> sanitizeDid (T.toLower repo)
    <> "--" <> slugHint dir <> "-" <> T.take 8 (sha256Hex (TE.encodeUtf8 dir))
sourceKey (LocalSource p) = T.pack (takeFileName p)

sourceKindText :: SourceId -> Text
sourceKindText AurSource {}     = "aur"
sourceKindText TangledSource {} = "tangled"
sourceKindText GithubSource {}  = "github"
sourceKindText LocalSource {}   = "local"

renderSourceId :: SourceId -> Text
renderSourceId (AurSource base)         = "aur/" <> base
renderSourceId (TangledSource did "")   = did
renderSourceId (TangledSource did d)    = did <> "//" <> d
renderSourceId (GithubSource o r "")    = "github/" <> o <> "/" <> r
renderSourceId (GithubSource o r d)     = "github/" <> o <> "/" <> r <> "//" <> d
renderSourceId (LocalSource p)          = T.pack p

-- | Shared Git clone directory for a Tangled repository (cloned once per @repo_did@).
tangledCloneDir :: FilePath -> Text -> FilePath
tangledCloneDir cacheDir repoDid =
  cacheDir </> "packages" </> "tangled" </> T.unpack (sanitizeDid repoDid)

-- | Shared Git clone directory for a GitHub repository (cloned once per @owner/repo@).
githubCloneDir :: FilePath -> Text -> Text -> FilePath
githubCloneDir cacheDir owner repo =
  cacheDir </> "packages" </> "github"
    </> T.unpack (sanitizeDid (T.toLower owner) <> "--" <> sanitizeDid (T.toLower repo))

-- | Build work directory for a 'SourceId':
-- * AUR: @$XDG_CACHE_HOME/maur/packages/<pkgbase>@ (unchanged)
-- * Tangled / GitHub: @$XDG_CACHE_HOME/maur/work/<sourceKey>@ (clean materialized archive)
-- * Local: the directory itself
sourceWorkDir :: FilePath -> SourceId -> FilePath
sourceWorkDir cacheDir (AurSource base)        = cacheDir </> "packages" </> T.unpack base
sourceWorkDir cacheDir s@(TangledSource _ _)   = cacheDir </> "work" </> T.unpack (sourceKey s)
sourceWorkDir cacheDir s@(GithubSource _ _ _)  = cacheDir </> "work" </> T.unpack (sourceKey s)
sourceWorkDir _        (LocalSource p)         = p

-- | Purely parse a CLI target reference string into 'TargetRef'.
parseTargetRef :: Text -> Either Text TargetRef
parseTargetRef raw0 =
  let raw = T.strip raw0
  in if T.null raw
       then Left "empty package reference"
       else if isExplicitLocalPath raw
         then Right (RefLocalDir (T.unpack raw))
         else if "aur/" `T.isPrefixOf` raw
           then
             let nm = T.drop 4 raw
             in if T.null nm || T.any (== '/') nm
                  then Left ("invalid explicit AUR reference: " <> raw)
                  else Right (RefAur nm)
           else if "https://" `T.isPrefixOf` raw || "http://" `T.isPrefixOf` raw
             then parseUrlRef raw
             else do
               (withoutRef, mRef) <- splitTrailingGitRef raw
               let (base, mExplDir) = splitDoubleSlash withoutRef
               explDir <- case mExplDir of
                 Nothing -> Right Nothing
                 Just d  -> Just <$> normalizePkgDir False d
               if "gh:" `T.isPrefixOf` base
                 then parseGithubBased (T.drop 3 base) explDir mRef
                 else if "github:" `T.isPrefixOf` base
                   then parseGithubBased (T.drop 7 base) explDir mRef
                   else if "github/" `T.isPrefixOf` base
                     then parseGithubBased (T.drop 7 base) explDir mRef
                     else if "did:" `T.isPrefixOf` base
                       then parseDidBased base explDir mRef
                       else if T.any (== '/') base
                         then parseNamedBased base explDir mRef
                         else case (explDir, mRef) of
                           (Nothing, Nothing) -> Right (RefBare raw)
                           _ -> Left ("bare package name cannot carry //dir or @ref: " <> raw)

isExplicitLocalPath :: Text -> Bool
isExplicitLocalPath s =
  s == "."
    || s == ".."
    || "./" `T.isPrefixOf` s
    || "../" `T.isPrefixOf` s
    || "/" `T.isPrefixOf` s

parseUrlRef :: Text -> Either Text TargetRef
parseUrlRef raw = do
  (withoutRef, mRef) <- splitTrailingGitRef raw
  let (scheme, rest0) =
        if "https://" `T.isPrefixOf` withoutRef
          then ("https://", T.drop 8 withoutRef)
          else ("http://",  T.drop 7 withoutRef)
      (host, path0) = T.breakOn "/" rest0
      path1 = T.dropWhile (== '/') path0
      (basePath, mExplDir) = splitDoubleSlash path1
  if T.null host || T.null basePath
    then Left ("invalid URL reference: " <> raw)
    else do
      explDir <- case mExplDir of
        Nothing -> Right Nothing
        Just d  -> Just <$> normalizePkgDir False d
      if T.toLower host == "github.com"
        then parseGithubBased basePath explDir mRef
        else do
          let pkgDir = maybe "" id explDir
              cleanUrl = scheme <> host <> "/" <> T.dropWhileEnd (== '/') basePath
          Right (RefTangledUrl cleanUrl pkgDir mRef)

parseGithubBased :: Text -> Maybe Text -> Maybe Text -> Either Text TargetRef
parseGithubBased base explDir mRef =
  let (rawOwner, rest0) = T.breakOn "/" (T.dropWhile (== '/') base)
      owner = T.toLower (T.strip rawOwner)
  in if T.null owner
        || T.null rest0
        || not (T.all (\c -> isAlphaNum c || c == '-' || c == '_') owner)
       then Left ("invalid GitHub reference (expected <owner>/<repo>): " <> base)
       else do
         (slug, inlineDir) <- splitSlugAndDir (T.drop 1 rest0)
         pkgDir <- mergeDirSpecs explDir inlineDir
         Right (RefGithub owner (T.toLower slug) pkgDir mRef)

parseDidBased :: Text -> Maybe Text -> Maybe Text -> Either Text TargetRef
parseDidBased base explDir mRef =
  case T.breakOn "/" base of
    (ownerDidRaw, rest) | not (T.null rest) -> do
      ownerDid <- validateDid ownerDidRaw
      (slug, inlineDir) <- splitSlugAndDir (T.drop 1 rest)
      pkgDir <- mergeDirSpecs explDir inlineDir
      Right (RefTangledNamed ownerDid slug pkgDir mRef)
    _ -> do
      repoDid <- validateDid base
      Right (RefTangledDid repoDid (maybe "" id explDir) mRef)

parseNamedBased :: Text -> Maybe Text -> Maybe Text -> Either Text TargetRef
parseNamedBased base explDir mRef =
  let (rawOwner, rest0) = T.breakOn "/" base
      owner = T.toLower (T.dropWhile (== '@') (T.strip rawOwner))
  in if T.null owner || T.any (== '@') owner
       then Left ("invalid owner handle in reference: " <> base)
       else do
         (slug, inlineDir) <- splitSlugAndDir (T.drop 1 rest0)
         pkgDir <- mergeDirSpecs explDir inlineDir
         Right (RefTangledNamed owner slug pkgDir mRef)

splitSlugAndDir :: Text -> Either Text (Text, Maybe Text)
splitSlugAndDir rest0 =
  let trimmed = T.dropWhile (== '/') (T.dropWhileEnd (== '/') rest0)
  in if T.null trimmed
       then Left "missing repository slug"
       else case T.breakOn "/" trimmed of
         (rawSlug, after) | not (T.null after) -> do
           slug <- cleanSlug rawSlug
           dir  <- normalizePkgDir False (T.drop 1 after)
           Right (slug, Just dir)
         (rawSlug, _) -> do
           slug <- cleanSlug rawSlug
           Right (slug, Nothing)

cleanSlug :: Text -> Either Text Text
cleanSlug raw =
  let s = maybe raw id (T.stripSuffix ".git" (T.strip raw))
  in if T.null s || s == "." || s == ".." || T.any (\c -> ord c <= 0x20 || ord c == 0x7f) s
       then Left ("invalid repository slug: " <> raw)
       else Right s

mergeDirSpecs :: Maybe Text -> Maybe Text -> Either Text Text
mergeDirSpecs (Just _) (Just _) =
  Left "ambiguous package directory: specify either owner/slug//dir or owner/slug/dir, not both"
mergeDirSpecs (Just d) Nothing = Right d
mergeDirSpecs Nothing (Just d) = Right d
mergeDirSpecs Nothing Nothing  = Right ""

splitDoubleSlash :: Text -> (Text, Maybe Text)
splitDoubleSlash s =
  case T.breakOn "//" s of
    (left, right) | not (T.null right) -> (left, Just (T.drop 2 right))
    _ -> (s, Nothing)

splitTrailingGitRef :: Text -> Either Text (Text, Maybe Text)
splitTrailingGitRef input =
  let startIdx = case T.breakOn "://" input of
        (pre, suf) | not (T.null suf) ->
          let afterScheme = T.drop 3 suf
              (hostPart, _) = T.breakOn "/" afterScheme
          in T.length pre + 3 + T.length hostPart
        _ -> if "@" `T.isPrefixOf` input then 1 else 0
      (prefixPart, searchable) = T.splitAt startIdx input
      (beforeLastAt, afterLastAt) = T.breakOnEnd "@" searchable
  in if T.null beforeLastAt
       then Right (input, Nothing)
       else
         let headStr = prefixPart <> T.dropEnd 1 beforeLastAt
             tailStr = afterLastAt
         in if T.null tailStr || T.any (\c -> ord c <= 0x20 || ord c == 0x7f) tailStr
              then Left ("invalid @ref in reference: " <> input)
              else Right (headStr, Just tailStr)

-- | Classify a CLI target, treating an existing directory on disk as
-- 'RefLocalDir' before applying 'parseTargetRef'.
classifyTargetRef :: Text -> IO (Either Text TargetRef)
classifyTargetRef raw = do
  isDir <- doesDirectoryExist (T.unpack raw)
  if isDir
    then pure (Right (RefLocalDir (T.unpack raw)))
    else pure (parseTargetRef raw)

-- | Merge an inline @//dir@ with an explicit CLI @--dir@ override, rejecting conflicts.
mergePkgDirOverride :: Text -> Maybe Text -> Either Text Text
mergePkgDirOverride "" Nothing = Right ""
mergePkgDirOverride d Nothing  = Right d
mergePkgDirOverride "" (Just f) = normalizePkgDir True f
mergePkgDirOverride d (Just f) = do
  nf <- normalizePkgDir True f
  if nf == d
    then Right nf
    else Left ("conflicting inline package directory '" <> d <> "' and --dir '" <> nf <> "'")

-- | Merge an inline @@ref@ with an explicit CLI @--branch@/@--rev@ override, rejecting conflicts.
mergeGitRefOverride :: Maybe Text -> Maybe Text -> Either Text (Maybe Text)
mergeGitRefOverride Nothing Nothing = Right Nothing
mergeGitRefOverride (Just a) Nothing = Right (Just a)
mergeGitRefOverride Nothing (Just b) = Right (Just (T.strip b))
mergeGitRefOverride (Just a) (Just b)
  | a == T.strip b = Right (Just a)
  | otherwise = Left ("conflicting inline @ref '" <> a <> "' and explicit ref '" <> T.strip b <> "'")

-- | Parse one @config.kl@ @providers = [...]@ entry:
-- * @"<dep_spec> -> <qualified_ref>"@ (works for any dep spec including @gtk+@, @libfoo.so=1-64@)
-- * Shorthand @"<pkgname>=<qualified_ref>"@ when @<pkgname>@ contains no @=@, @<@, @>@.
parseProviderEntry :: Text -> Either Text (Text, Text)
parseProviderEntry raw0 =
  let raw = T.strip raw0
  in case T.breakOn "->" raw of
       (lhs, rhs) | not (T.null rhs) ->
         let dep = T.strip lhs
             ref = T.strip (T.drop 2 rhs)
         in if T.null dep || T.null ref
              then Left ("invalid provider entry (expected 'dep -> ref'): " <> raw0)
              else Right (dep, ref)
       _ ->
         case T.breakOn "=" raw of
           (lhs, rhs) | not (T.null rhs) ->
             let dep = T.strip lhs
                 ref = T.strip (T.drop 1 rhs)
             in if T.null dep || T.null ref || T.any (\c -> c == '<' || c == '>') dep
                  then Left ("invalid provider entry (use 'dep -> ref' for versioned deps): " <> raw0)
                  else Right (dep, ref)
           _ -> Left ("invalid provider entry (expected 'dep -> ref'): " <> raw0)
