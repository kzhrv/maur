-- | Lightweight zero-bash, zero-@gendb@ VCS (@--devel@) update checker.
--
-- Extracts floating @git+@ source URLs directly from @.SRCINFO@ or @KBUILD.kl@
-- @meta.sources@, probes remote refs via @git ls-remote@ (zero clones, zero
-- disk writes), and compares against either persisted @$XDG_STATE_HOME/maur/vcs/@
-- SHAs or Arch's standard @pkgver()@ @.g<shortsha>@ suffix for Day-1 fallback.
module Maur.Vcs
  ( VcsSource (..)
  , isDevelPkgName
  , extractGitSources
  , extractPkgverShortSha
  , vcsNeedsUpdate
  , readVcsShas
  , writeVcsShas
  , lsRemoteSha
  , probeVcsSources
  , fetchAurSrcInfoOnline
  ) where

import Data.Char (isHexDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory)
import System.Process
  ( CreateProcess (..)
  , proc
  , readCreateProcessWithExitCode
  , readProcessWithExitCode
  )

import Maur.Config (MaurConfig (..), pkgVcsFile)

-- | A floating (unpinned) upstream Git source extracted from a recipe.
data VcsSource = VcsSource
  { vcsUrl :: !Text -- ^ Upstream git URL (without @git+@ prefix or @?signed@ query)
  , vcsRef :: !Text -- ^ Ref passed to @git ls-remote@ (@HEAD@ or @refs/heads/<branch>@)
  }
  deriving (Eq, Ord, Show)

-- | Heuristic matching Arch's VCS package naming convention.
isDevelPkgName :: Text -> Bool
isDevelPkgName nm = "-git" `T.isSuffixOf` nm

-- | Extract floating @git+@ sources from @.SRCINFO@ @source@ or @KBUILD.kl@
-- @meta.sources@ entries. Pinned @#tag=@ and @#commit=@ entries are ignored.
extractGitSources :: [Text] -> [VcsSource]
extractGitSources = mapMaybe parseOne
  where
    parseOne raw0 =
      let raw1 = stripAlias (T.strip raw0)
      in case T.stripPrefix "git+" raw1 of
           Nothing -> Nothing
           Just rest ->
             let (urlPart, fragPart) = T.breakOn "#" rest
                 cleanUrl = fst (T.breakOn "?" urlPart)
             in if T.null cleanUrl
                  then Nothing
                  else case parseFrag fragPart of
                    Nothing  -> Nothing
                    Just ref -> Just (VcsSource cleanUrl ref)

    stripAlias s = case T.breakOn "::" s of
      (prefix, rest)
        | not (T.null rest) && not ("://" `T.isInfixOf` prefix) -> T.drop 2 rest
      _ -> s

    parseFrag frag
      | T.null frag = Just "HEAD"
      | Just br <- T.stripPrefix "#branch=" frag =
          let cleanBr = fst (T.breakOn "?" br)
          in if T.null cleanBr then Just "HEAD" else Just ("refs/heads/" <> cleanBr)
      | "#tag="    `T.isPrefixOf` frag = Nothing
      | "#commit=" `T.isPrefixOf` frag = Nothing
      | otherwise = Just "HEAD"

-- | Extract Arch's standard VCS @pkgver()@ short git SHA (e.g. @1.2.r14.g9f3a2b1-1@
-- -> @Just "9f3a2b1"@) for zero-@gendb@ Day-1 comparison against @git ls-remote@.
extractPkgverShortSha :: Text -> Maybe Text
extractPkgverShortSha ver =
  let noEpoch = case T.breakOn ":" ver of
        (_, r) | not (T.null r) -> T.drop 1 r
        _                       -> ver
      noRel = case T.breakOnEnd "-" noEpoch of
        ("", _) -> noEpoch
        (pre, _) -> T.dropEnd 1 pre
      segs = T.split (\c -> c == '.' || c == '_' || c == '-' || c == '+') noRel
      extractSeg s = case T.uncons s of
        Just ('g', hex)
          | T.length hex >= 7 && T.length hex <= 40 && T.all isHexDigit hex ->
              Just (T.toLower hex)
        _ -> Nothing
  in case mapMaybe extractSeg (reverse segs) of
       (sha : _) -> Just sha
       []        -> Nothing

-- | Pure decision logic for whether a VCS package has upstream commits newer
-- than what is installed/recorded locally.
vcsNeedsUpdate
  :: Maybe Text         -- ^ Installed local package version (for .g<shortsha> fallback)
  -> Map Text Text      -- ^ Persisted url -> full 40-char SHA from previous maur build
  -> Map Text Text      -- ^ Freshly probed url -> full 40-char remote SHA
  -> Bool
vcsNeedsUpdate mLocalVer savedShas remoteShas
  | Map.null remoteShas = False
  | not (Map.null savedShas) =
      any (\(u, rsha) -> Map.lookup u savedShas /= Just rsha) (Map.toList remoteShas)
  | otherwise =
      case mLocalVer >>= extractPkgverShortSha of
        Just shortSha ->
          not (any (\rsha -> shortSha `T.isPrefixOf` T.toLower rsha) (Map.elems remoteShas))
        Nothing -> True

-- | Read persisted @url -> sha@ map from @$XDG_STATE_HOME/maur/vcs/<pkgbase>@.
readVcsShas :: MaurConfig -> Text -> IO (Map Text Text)
readVcsShas cfg pkgBase = do
  let fp = pkgVcsFile cfg pkgBase
  exists <- doesFileExist fp
  if not exists
    then pure Map.empty
    else do
      txt <- TIO.readFile fp
      pure $ Map.fromList
        [ (url, sha)
        | line <- T.lines txt
        , let ws = T.words line
        , [sha, url] <- [ws]
        ]

-- | Atomically persist @url -> sha@ map after building a VCS package.
writeVcsShas :: MaurConfig -> Text -> Map Text Text -> IO ()
writeVcsShas cfg pkgBase shas
  | Map.null shas = pure ()
  | otherwise = do
      let fp  = pkgVcsFile cfg pkgBase
          tmp = fp <> ".tmp"
          body = T.unlines [sha <> " " <> url | (url, sha) <- Map.toAscList shas]
      createDirectoryIfMissing True (takeDirectory fp)
      TIO.writeFile tmp body
      renameFile tmp fp

-- | Probe a single floating git source via @git ls-remote@ without cloning.
lsRemoteSha :: VcsSource -> IO (Either Text Text)
lsRemoteSha (VcsSource url ref) = do
  baseEnv <- getEnvironment
  let env' = ("GIT_TERMINAL_PROMPT", "0") : filter ((/= "GIT_TERMINAL_PROMPT") . fst) baseEnv
      cp   = (proc "git" ["ls-remote", "--quiet", T.unpack url, T.unpack ref]) { env = Just env' }
  (ec, out, err) <- readCreateProcessWithExitCode cp ""
  case ec of
    ExitFailure c ->
      pure $ Left ("git ls-remote failed for " <> url <> " (exit " <> T.pack (show c) <> "): " <> T.strip (T.pack err))
    ExitSuccess ->
      case map T.words (T.lines (T.pack out)) of
        ((sha : _) : _) | T.length sha >= 7 -> pure (Right (T.toLower sha))
        _ -> pure (Left ("git ls-remote returned no matching ref '" <> ref <> "' for " <> url))

-- | Probe all floating git sources and return a @url -> sha@ map.
probeVcsSources :: [VcsSource] -> IO (Either Text (Map Text Text))
probeVcsSources = go Map.empty
  where
    go acc [] = pure (Right acc)
    go acc (src : rest) = do
      eSha <- lsRemoteSha src
      case eSha of
        Left err  -> pure (Left err)
        Right sha -> go (Map.insert (vcsUrl src) sha acc) rest

-- | Fetch raw @.SRCINFO@ text directly from AUR cgit for an uncached @*-git@
-- package (read-only HTTP GET, zero clone, zero bash execution).
fetchAurSrcInfoOnline :: MaurConfig -> Text -> IO (Either Text Text)
fetchAurSrcInfoOnline cfg pkgBase = do
  let url = cfgAurUrl cfg <> "/cgit/aur.git/plain/.SRCINFO?h=" <> pkgBase
  (ec, out, err) <- readProcessWithExitCode "curl" ["-fsSL", "--max-time", "15", T.unpack url] ""
  case ec of
    ExitSuccess   -> pure (Right (T.pack out))
    ExitFailure c ->
      pure $ Left ("failed to fetch .SRCINFO for " <> pkgBase <> " (exit " <> T.pack (show c) <> "): " <> T.strip (T.pack err))
