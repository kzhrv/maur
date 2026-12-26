-- | Declarative @KBUILD.kl@ helpers: source parsing, automatic fetch +
-- SHA-256 verification + archive extraction, @.PKGINFO@ generation, and
-- root-owned @.pkg.tar.zst@ packaging (zero @fakeroot@, zero @bash@).
module Maur.Kbuild
  ( GitRef (..)
  , SourceSpec (..)
  , parseSourceSpec
  , autoPrepareProg
  , renderPkgInfo
  , defaultPkgArchivePath
  , kbuildStagingPkgDir
  , packArchiveProg
  , kbuildAutoPackProg
  ) where

import Data.List (isSuffixOf)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath (takeFileName, (</>))
import System.Posix.Types (Fd (..))

import Kline
import Kline.Frontend.Check (CheckedModule (..))
import Kline.Frontend.Meta (metaText)
import Maur.Recipe
  ( Recipe (..)
  , recipeArch
  , recipeBackup
  , recipeBaseName
  , recipeCheckDepends
  , recipeConflicts
  , recipeDepends
  , recipeDesc
  , recipeGroups
  , recipeLicense
  , recipeMakeDepends
  , recipeNoExtract
  , recipeOptDepends
  , recipeProvides
  , recipeReplaces
  , recipeSha256Sums
  , recipeSources
  , recipeUrl
  , recipeVersion
  )
import Maur.SrcInfo (renderDepSpec)

-- | Git checkout target parsed from a @git+<url>#...@ source fragment.
data GitRef
  = GitHead
  | GitBranch !Text
  | GitTag !Text
  | GitCommit !Text
  deriving (Eq, Show)

-- | Declarative source entry parsed from @KBUILD.kl@ @meta.sources@.
data SourceSpec
  = SrcHttp !Text !Text         -- ^ local filename, HTTP(S) URL
  | SrcGit  !Text !Text !GitRef -- ^ local checkout dir name, git URL, ref
  | SrcLocal !Text              -- ^ local file path relative to recipe dir
  deriving (Eq, Show)

-- | Parse a declarative source string (@[alias::][git+]<url>[#branch=|#tag=|#commit=]@).
parseSourceSpec :: Text -> SourceSpec
parseSourceSpec raw0 =
  let raw = T.strip raw0
      (mAlias, body) = case T.breakOn "::" raw of
        (a, rest)
          | not (T.null rest) && not ("://" `T.isInfixOf` a) ->
              (Just a, T.drop 2 rest)
        _ -> (Nothing, raw)
  in case T.stripPrefix "git+" body of
       Just gitBody ->
         let (urlPart, frag) = T.breakOn "#" gitBody
             cleanUrl = fst (T.breakOn "?" urlPart)
             ref = parseGitFrag frag
             defDir = stripGitSuffix (lastSegment cleanUrl)
             dirNm = maybe defDir id mAlias
         in SrcGit dirNm cleanUrl ref
       Nothing
         | "http://" `T.isPrefixOf` body || "https://" `T.isPrefixOf` body ->
             let cleanPath = fst (T.breakOn "?" (fst (T.breakOn "#" body)))
                 fname     = maybe (lastSegment cleanPath) id mAlias
             in SrcHttp fname body
         | otherwise ->
             SrcLocal (maybe body id mAlias)
  where
    lastSegment u =
      let trimmed = T.dropWhileEnd (== '/') u
      in T.pack (takeFileName (T.unpack trimmed))

    stripGitSuffix s = maybe s id (T.stripSuffix ".git" s)

    parseGitFrag f
      | T.null f = GitHead
      | Just b <- T.stripPrefix "#branch=" f = GitBranch (fst (T.breakOn "?" b))
      | Just t <- T.stripPrefix "#tag=" f    = GitTag (fst (T.breakOn "?" t))
      | Just c <- T.stripPrefix "#commit=" f = GitCommit (fst (T.breakOn "?" c))
      | otherwise = GitHead

-- | Declarative @prepare@ continuation generated automatically when a
-- @KBUILD.kl@ specifies @meta.sources@ without a manual @entry prepare@.
--
-- Downloads HTTP(S) files with @curl@, verifies non-@SKIP@ @sha256sums@ via
-- sealed @memfd@ 'fdHeredoc' -> @sha256sum -c -@, extracts archives into
-- @<workDir>/.kbuild/src@, and clones/checks out @git+@ repos.
autoPrepareProg :: KlineTerm r => FilePath -> Recipe -> Closed r
autoPrepareProg workDir recipe =
  let srcDir  = workDir </> ".kbuild" </> "src"
      noExSet = Set.fromList (recipeNoExtract recipe)
      sources = map parseSourceSpec (recipeSources recipe)
      sums    = recipeSha256Sums recipe ++ repeat "SKIP"
      pairs   = zip sources sums
  in closed $ do
       fsMkdir (lit (T.pack srcDir))
       mapM_ (fetchOne noExSet srcDir) pairs
       exit 0
  where
    fetchOne noExSet srcDir (spec, sha) = case spec of
      SrcHttp fname url -> do
        let dest = lit (T.pack (srcDir </> T.unpack fname))
        guard (closed (exec (lit "curl") [ArgVal (lit "-fsSL"), ArgVal (lit "-o"), ArgVal dest, ArgVal (lit url)]))
        verifySha sha dest
        if not (Set.member fname noExSet) && isExtractable (T.unpack fname)
          then guard (closed (exec (lit "bsdtar") [ArgVal (lit "-C"), ArgVal (lit (T.pack srcDir)), ArgVal (lit "-xf"), ArgVal dest]))
          else pure ()
      SrcGit dirName url ref -> do
        let dest = lit (T.pack (srcDir </> T.unpack dirName))
        guard $ closed $
          branchTail
            (CondIsDir (concatVals [dest, lit "/.git"]))
            (closed $ do
              cd dest
              guard (closed (exec (lit "git") [ArgVal (lit "fetch"), ArgVal (lit "--quiet"), ArgVal (lit "--tags"), ArgVal (lit "origin")]))
              checkoutGitRef ref)
            (closed $ do
              guard (closed (exec (lit "git") [ArgVal (lit "clone"), ArgVal (lit "--quiet"), ArgVal (lit url), ArgVal dest]))
              cd dest
              checkoutGitRef ref)
      SrcLocal fname -> do
        let localPath = lit (T.pack (workDir </> T.unpack fname))
        verifySha sha localPath

    verifySha sha pathVal
      | T.null sha || T.toUpper sha == "SKIP" = pure ()
      | otherwise =
          guard $ closed $ do
            fdHeredoc (Fd 0) (concatVals [lit sha, lit "  ", pathVal, lit "\n"])
            exec (lit "sha256sum") [ArgVal (lit "-c"), ArgVal (lit "--status"), ArgVal (lit "-")]

    checkoutGitRef GitHead        = exit 0
    checkoutGitRef (GitCommit c)  = exec (lit "git") [ArgVal (lit "checkout"), ArgVal (lit "--quiet"), ArgVal (lit c)]
    checkoutGitRef (GitTag t)     = exec (lit "git") [ArgVal (lit "checkout"), ArgVal (lit "--quiet"), ArgVal (lit ("tags/" <> t))]
    checkoutGitRef (GitBranch b)  = exec (lit "git") [ArgVal (lit "checkout"), ArgVal (lit "--quiet"), ArgVal (lit ("origin/" <> b))]

    isExtractable fn =
      any (`isSuffixOf` fn) [".tar.gz", ".tgz", ".tar.xz", ".tar.zst", ".tar.bz2", ".tar", ".zip"]

renderPkgInfoParts :: Text -> Recipe -> (Text, Text)
renderPkgInfoParts hostArch recipe =
  let name = recipeBaseName recipe
      arch = effectivePkgArch hostArch recipe
      fbXdata = case recipe of
        NativeKbuild _ cm ->
          maybe [] (\t -> ["xdata = tangled.feedback.title=" <> t]) (metaText "feedback_title" (cmMeta cm))
            ++ maybe [] (\u -> ["xdata = tangled.feedback.uri=" <> u]) (metaText "feedback_uri" (cmMeta cm))
        _ -> []
      pre =
        [ "# Generated by maur pack"
        , "pkgname = " <> name
        , "pkgbase = " <> name
        , "xdata = pkgtype=pkg"
        ]
        ++ fbXdata
        ++ [ "pkgver = " <> recipeVersion recipe
           , "pkgdesc = " <> recipeDesc recipe
           ]
        ++ maybe [] (\u -> ["url = " <> u]) (recipeUrl recipe)
        ++ [ "arch = " <> arch ]
      post =
        map ("license = " <>) (recipeLicense recipe)
          ++ map ("replaces = " <>) (recipeReplaces recipe)
          ++ map ("group = " <>) (recipeGroups recipe)
          ++ map ("conflict = " <>) (recipeConflicts hostArch recipe)
          ++ map ("provides = " <>) (recipeProvides hostArch recipe)
          ++ map ("backup = " <>) (recipeBackup recipe)
          ++ map (\d -> "depend = " <> renderDepSpec d) (recipeDepends hostArch recipe)
          ++ map ("optdepend = " <>) (recipeOptDepends recipe)
          ++ map (\d -> "makedepend = " <> renderDepSpec d) (recipeMakeDepends hostArch recipe)
          ++ map (\d -> "checkdepend = " <> renderDepSpec d) (recipeCheckDepends hostArch recipe)
  in (T.unlines pre, T.unlines post)

-- | Generate a valid Arch @.PKGINFO@ file purely from a 'Recipe'\'s static metadata.
renderPkgInfo
  :: Text   -- ^ Host architecture (e.g. @"x86_64"@)
  -> Text   -- ^ Packager string
  -> Int    -- ^ Build UNIX timestamp
  -> Int    -- ^ Installed payload size in bytes
  -> Recipe
  -> Text
renderPkgInfo hostArch packager buildDate sizeBytes recipe =
  let (pre, post) = renderPkgInfoParts hostArch recipe
      dyn = T.unlines
        [ "builddate = " <> T.pack (show buildDate)
        , "packager = " <> packager
        , "size = " <> T.pack (show sizeBytes)
        ]
  in pre <> dyn <> post

effectivePkgArch :: Text -> Recipe -> Text
effectivePkgArch hostArch recipe = case recipeArch recipe of
  ["any"] -> "any"
  _       -> hostArch

-- | Default Arch package archive path for a recipe (@<workDir>/<name>-<ver>-<arch>.pkg.tar.zst@).
defaultPkgArchivePath :: Text -> FilePath -> Recipe -> FilePath
defaultPkgArchivePath hostArch workDir recipe =
  let name = recipeBaseName recipe
      ver  = recipeVersion recipe
      arch = effectivePkgArch hostArch recipe
  in workDir </> T.unpack (name <> "-" <> ver <> "-" <> arch <> ".pkg.tar.zst")

-- | Staging directory populated by a @KBUILD.kl@ @entry package@ step
-- (@<workDir>/.kbuild/pkg/<name>@).
kbuildStagingPkgDir :: FilePath -> Recipe -> FilePath
kbuildStagingPkgDir workDir recipe =
  workDir </> ".kbuild" </> "pkg" </> T.unpack (recipeBaseName recipe)

-- | Pure zero-bash @kline@ continuation synthesized by @maur@ as @entry pack@
-- whenever a @KBUILD.kl@ defines @entry package@.
--
-- Runs inside @tidyPackSandbox@ (@net:none@, @map_root=true@), generates
-- @.PKGINFO@ directly from @meta { ... }@, unsets @LC_ALL@ with
-- @LC_CTYPE=C.UTF-8@, emits @.MTREE@ + root-owned @.pkg.tar.zst@, and writes
-- @.maur-packagelist@.
kbuildAutoPackProg
  :: KlineTerm r
  => Text     -- ^ Host architecture (e.g. @"x86_64"@)
  -> FilePath -- ^ Recipe workDir
  -> Recipe
  -> Closed r
kbuildAutoPackProg hostArch workDir recipe =
  let pkgDir          = kbuildStagingPkgDir workDir recipe
      outPath         = defaultPkgArchivePath hostArch workDir recipe
      pkgListPath     = workDir </> ".maur-packagelist"
      (preDyn, postDyn) = renderPkgInfoParts hostArch recipe
  in closed $ do
       cd (lit (T.pack pkgDir))
       guard (closed (exec (lit "rm") [ArgVal (lit "-f"), ArgVal (lit ".PKGINFO"), ArgVal (lit ".MTREE")]))
       sizeBytes <- capture $ closed $
         pipeAll
           [ closed (exec (lit "du") [ArgVal (lit "-sb"), ArgVal (lit ".")])
           , closed (exec (lit "cut") [ArgVal (lit "-f1")])
           ]
       buildTs  <- capture (closed (exec (lit "date") [ArgVal (lit "+%s")]))
       packager <- envGetOr "PACKAGER" (lit "Unknown Packager")
       entries  <- glob (lit "*") False
       let pkgInfoVal = concatVals
             [ lit preDyn
             , lit "builddate = ", buildTs, lit "\n"
             , lit "packager = ", packager, lit "\n"
             , lit "size = ", sizeBytes, lit "\n"
             , lit postDyn
             ]
       fsWriteWith (lit ".PKGINFO") pkgInfoVal 0o644 True
       envUnset "LC_ALL"
       envSet "LANG"       (lit "C")
       envSet "LC_CTYPE"   (lit "C.UTF-8")
       envSet "LC_COLLATE" (lit "C")
       guard $ closed $
         pipeAll
           [ closed $
               exec (lit "bsdtar")
                 ( map (ArgVal . lit)
                     [ "--uid", "0", "--gid", "0"
                     , "--uname", "root", "--gname", "root"
                     , "-cf", "-"
                     , "--format=mtree"
                     , "--options=!all,use-set,type,uid,gid,mode,time,size,sha256,link"
                     , "--exclude", ".MTREE"
                     , ".PKGINFO"
                     ] ++ [ArgSplice entries]
                 )
           , closed $ do
               fdWrite (Fd 1) (lit ".MTREE")
               exec (lit "gzip") [ArgVal (lit "-c"), ArgVal (lit "-f"), ArgVal (lit "-n")]
           ]
       guard $ closed $
         pipeAll
           [ closed $
               exec (lit "bsdtar")
                 ( map (ArgVal . lit)
                     [ "--uid", "0", "--gid", "0"
                     , "--uname", "root", "--gname", "root"
                     , "--no-fflags"
                     , "-cf", "-"
                     , ".PKGINFO"
                     , ".MTREE"
                     ] ++ [ArgSplice entries]
                 )
           , closed $
               exec (lit "zstd")
                 [ ArgVal (lit "-q"), ArgVal (lit "-T0"), ArgVal (lit "-f")
                 , ArgVal (lit "-o"), ArgVal (lit (T.pack outPath))
                 ]
           ]
       fsWriteWith (lit (T.pack pkgListPath)) (lit (T.pack outPath <> "\n")) 0o644 True
       exec (lit "echo") [ArgVal (lit ("packaged: " <> T.pack outPath))]

-- | Pack a staged package directory into a root-owned @.pkg.tar.zst@ via
-- @bsdtar@ + @gzip@ (for @.MTREE@) + @zstd@.
--
-- Emits @.MTREE@ so @pacman@ and @maur@ Checkpoint 2 artifact inspection
-- (SUID/SGID detection, @.MTREE@ diffs) have full visibility, keeps @.PKGINFO@
-- and @.MTREE@ first in the tar stream for @libalpm@, and sets
-- @LANG=C@ + @LC_CTYPE=C.UTF-8@ (with @LC_ALL@ unset) so Unicode filenames
-- archive cleanly without locale errors.
packArchiveProg
  :: KlineTerm r
  => FilePath   -- ^ Staging pkgdir containing .PKGINFO and payload entries
  -> [Text]     -- ^ Top-level payload entries (excluding .PKGINFO / .MTREE)
  -> FilePath   -- ^ Output .pkg.tar.zst path
  -> Closed r
packArchiveProg pkgDir payloadEntries outPath =
  let cleanEntries = filter (\e -> e /= ".PKGINFO" && e /= ".MTREE") payloadEntries
      mtreePath    = pkgDir </> ".MTREE"
  in closed $ do
       envUnset "LC_ALL"
       envSet "LANG"       (lit "C")
       envSet "LC_CTYPE"   (lit "C.UTF-8")
       envSet "LC_COLLATE" (lit "C")
       guard $ closed $
         pipeAll
           [ closed $
               exec (lit "bsdtar") $
                 map (ArgVal . lit)
                   ( [ "--uid", "0", "--gid", "0"
                     , "--uname", "root", "--gname", "root"
                     , "-C", T.pack pkgDir
                     , "-cf", "-"
                     , "--format=mtree"
                     , "--options=!all,use-set,type,uid,gid,mode,time,size,sha256,link"
                     , "--exclude", ".MTREE"
                     , ".PKGINFO"
                     ] ++ cleanEntries
                   )
           , closed $ do
               fdWrite (Fd 1) (lit (T.pack mtreePath))
               exec (lit "gzip") [ArgVal (lit "-c"), ArgVal (lit "-f"), ArgVal (lit "-n")]
           ]
       pipeAll
         [ closed $
             exec (lit "bsdtar") $
               map (ArgVal . lit)
                 ( [ "--uid", "0", "--gid", "0"
                   , "--uname", "root", "--gname", "root"
                   , "--no-fflags"
                   , "-C", T.pack pkgDir
                   , "-cf", "-"
                   , ".PKGINFO"
                   , ".MTREE"
                   ] ++ cleanEntries
                 )
         , closed $
             exec (lit "zstd")
               [ ArgVal (lit "-q"), ArgVal (lit "-T0"), ArgVal (lit "-f")
               , ArgVal (lit "-o"), ArgVal (lit (T.pack outPath))
               ]
         ]
