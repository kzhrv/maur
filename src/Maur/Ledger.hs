-- | Secondary bare attestation git ledger (@$XDG_STATE_HOME/maur/ledger.git@)
-- and shared hardened git plumbing used across @Maur.Ledger@ and @Maur.Review@.
--
-- Approve-only 2-checkpoint design (nothing is committed on rejected reviews or
-- failed builds):
--
-- * One shared bare git repository at @$XDG_STATE_HOME/maur/ledger.git@
--   (strictly separate from @$XDG_CACHE_HOME/maur/packages/@; untouched by
--   @maur clean --all@; never checked out to a working tree).
-- * Checkpoint 1 — @refs/heads/pkg/\<base\>@: linear chain of approved reviews
--   (@pkg/\<base\>~N@ is always @N@ approved releases back). Stores
--   @review.json@ (@maur.ledger/v2@), reviewed @plan.kl@, optional @diff.patch@,
--   bounded @snapshot/@, and optional @attestations/*.json@.
-- * Checkpoint 2 — @refs/heads/builds/\<base\>@: linear chain of completed build
--   receipts (1 commit after @pack@ succeeds, linked back to @review_commit@).
--   Stores @build.json@ (@maur.build/v1@), executed @plan.kl@ (capturing any
--   mid-build @--step@ capability grants), and per-archive @artifacts/*.PKGINFO@
--   + @artifacts/*.MTREE@.
-- * @refs/tags/anchor/\<base\>@: baseline commit for cumulative boiling-frog
--   diffs (auto-set on first approval; movable via @--anchor@).
-- * @refs/maur/diff/\<base\>/\<diff_sha256\>@: local O(1) cache pointer for
--   verified @checked@ reviewer attestations.
module Maur.Ledger
  ( -- * Shared hardened git plumbing
    withPrivateTempDir
  , isValidGitSha
  , safeGitExit
  , safeGit
    -- * Limits
  , maxSnapshotBlobBytes
  , maxSnapshotTotalBytes
  , maxStoredDiffBytes
  , maxArtifactMetaBytes
    -- * Data types
  , SnapshotFile (..)
  , SnapshotOmitted (..)
  , ReviewAttestation (..)
  , ReviewProvenance (..)
  , defaultAurProvenance
  , ChainSummary (..)
  , emptyChainSummary
  , LedgerRecord (..)
  , LedgerCommitInput (..)
  , BuildStepTrace (..)
  , BuiltArchiveInfo (..)
  , archivePkgKey
  , BuildReceipt (..)
  , WindowDiffResult (..)
    -- * Timestamps & ref helpers
  , formatEpochUtc
  , currentUtcIso8601
  , safeLedgerRefName
  , pkgApprovedRef
  , pkgBuildsRef
  , pkgAnchorRef
  , pkgDiffCacheRef
    -- * Attestation & JSON serialization
  , renderAttestationJson
  , parseAttestationVal
  , filterValidAttestations
  , renderLedgerRecordJson
  , parseLedgerRecordJson
  , renderBuildReceiptJson
  , parseBuildReceiptJson
    -- * Bare ledger.git operations
  , ensureLedgerRepo
  , latestApprovedLedgerCommit
  , commitLedgerRecord
  , commitBuildReceipt
  , findCachedAttestations
  , queryChainSummary
  , readLedgerHistory
  , readBuildHistory
  , readLedgerDiffPatch
  , readLedgerPlanKl
  , readLedgerCommitPlanKl
  , readLatestBuildMtree
  , computeLedgerWindowDiff
  , setLedgerAnchor
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, bracket, displayException, onException, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isHexDigit)
import Data.Foldable qualified as F
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Numeric (showFFloat)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, hSetBinaryMode)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Directory qualified as PosixDir
import System.Posix.Process (getProcessID)
import System.Posix.Time (epochTime)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  , terminateProcess
  , waitForProcess
  )

import Maur.Config (MaurConfig (..), ledgerGitDir)
import Maur.Crypto (sha256Hex)
import Maur.Json (JVal (..), jArr, jBool, jField, jInt, jNum, jStr, parseJson, renderJsonStr)
import Maur.SrcInfo (computeSrcInfoDepDelta, parseSrcInfo)

-- ---------------------------------------------------------------------------
-- Security limits

-- | Maximum individual tracked file stored inside ledger @snapshot/@ (512 KiB).
maxSnapshotBlobBytes :: Int
maxSnapshotBlobBytes = 512 * 1024

-- | Maximum total @snapshot/@ bytes stored per ledger commit (4 MiB).
maxSnapshotTotalBytes :: Int
maxSnapshotTotalBytes = 4 * 1024 * 1024

-- | Maximum @diff.patch@ bytes stored inside a ledger commit (2 MiB).
maxStoredDiffBytes :: Int
maxStoredDiffBytes = 2 * 1024 * 1024

-- | Maximum individual @.MTREE@/@.PKGINFO@ blob stored in @builds/\<base\>@ (2 MiB).
maxArtifactMetaBytes :: Int
maxArtifactMetaBytes = 2 * 1024 * 1024

-- ---------------------------------------------------------------------------
-- Shared hardened git plumbing (used by both Maur.Ledger and Maur.Review)

withPrivateTempDir :: String -> (FilePath -> IO a) -> IO a
withPrivateTempDir prefixName action = do
  tmpBase <- getTemporaryDirectory
  pid     <- getProcessID
  let createUnique :: Int -> IO FilePath
      createUnique n
        | n > 1024  = ioError (userError "failed to allocate unique private temp directory")
        | otherwise = do
            let dir = tmpBase </> (prefixName <> "-" <> show pid <> "-" <> show n)
            eOk <- try @IOException (PosixDir.createDirectory dir 0o700)
            case eOk of
              Right () -> pure dir
              Left err | isAlreadyExistsError err -> createUnique (n + 1)
                       | otherwise                -> ioError err
  bracket (createUnique 0) (\d -> void (try @IOException (removeDirectoryRecursive d))) action

isValidGitSha :: Text -> Bool
isValidGitSha s =
  let n = T.length s
  in n >= 40 && n <= 64 && T.all isHexDigit s

strippedGitEnvVars :: Set.Set String
strippedGitEnvVars = Set.fromList
  [ "GIT_CONFIG_GLOBAL"
  , "GIT_CONFIG_NOSYSTEM"
  , "GIT_CONFIG_PARAMETERS"
  , "GIT_CONFIG_COUNT"
  , "GIT_TERMINAL_PROMPT"
  , "GIT_INDEX_FILE"
  , "GIT_DIR"
  , "GIT_WORK_TREE"
  , "GIT_COMMON_DIR"
  , "GIT_OBJECT_DIRECTORY"
  , "GIT_ALTERNATE_OBJECT_DIRECTORIES"
  , "GIT_EXTERNAL_DIFF"
  , "GIT_DIFF_OPTS"
  , "GIT_PAGER"
  , "GIT_ATTR_NOSYSTEM"
  , "GIT_AUTHOR_NAME"
  , "GIT_AUTHOR_EMAIL"
  , "GIT_AUTHOR_DATE"
  , "GIT_COMMITTER_NAME"
  , "GIT_COMMITTER_EMAIL"
  , "GIT_COMMITTER_DATE"
  , "PAGER"
  ]

buildSafeGitEnv :: [(String, String)] -> Maybe FilePath -> IO [(String, String)]
buildSafeGitEnv extraEnv mIndexFile = do
  let extraKeys = Set.fromList (map fst extraEnv)
  baseEnv <- filter (\(k, _) -> not (Set.member k strippedGitEnvVars || Set.member k extraKeys)) <$> getEnvironment
  let overrides =
        [ ("GIT_CONFIG_GLOBAL", "/dev/null")
        , ("GIT_CONFIG_NOSYSTEM", "1")
        , ("GIT_TERMINAL_PROMPT", "0")
        , ("GIT_ATTR_NOSYSTEM", "1")
        ]
        ++ extraEnv
        ++ maybe [] (\idx -> [("GIT_INDEX_FILE", idx)]) mIndexFile
  pure (overrides ++ baseEnv)

safeGitArgs :: FilePath -> [String] -> [String]
safeGitArgs workDir args =
  [ "-C", workDir
  , "-c", "core.hooksPath=/dev/null"
  , "-c", "core.fsmonitor=false"
  , "-c", "diff.external="
  , "-c", "core.attributesFile=/dev/null"
  , "-c", "core.autocrlf=false"
  , "--no-pager"
  ] ++ args

-- | Execute a hardened @git@ command returning raw untouched 'ByteString'
-- stdout/stderr and exact 'ExitCode'.
safeGitExit
  :: FilePath
  -> [(String, String)]
  -> Maybe FilePath
  -> ByteString
  -> [String]
  -> IO (Either Text (ExitCode, ByteString, ByteString))
safeGitExit workDir extraEnv mIndexFile stdinBs args = do
  cleanEnv <- buildSafeGitEnv extraEnv mIndexFile
  let cp = (proc "git" (safeGitArgs workDir args))
        { std_in  = CreatePipe
        , std_out = CreatePipe
        , std_err = CreatePipe
        , env     = Just cleanEnv
        }
  eCreated <- try @IOException (createProcess cp)
  case eCreated of
    Left err ->
      pure (Left ("failed to execute git: " <> T.pack (displayException err)))
    Right (Just hIn, Just hOut, Just hErr, ph) -> do
      let cleanup = do
            void (try @IOException (hClose hIn))
            void (try @IOException (hClose hOut))
            void (try @IOException (hClose hErr))
            void (try @IOException (terminateProcess ph))
            void (try @IOException (waitForProcess ph))
      flip onException cleanup $ do
        hSetBinaryMode hIn  True
        hSetBinaryMode hOut True
        hSetBinaryMode hErr True
        inDone <- newEmptyMVar
        outVar <- newEmptyMVar
        errVar <- newEmptyMVar
        void $ forkIO $ do
          _ <- try @IOException (BS.hPut hIn stdinBs >> hClose hIn)
          putMVar inDone ()
        void $ forkIO $ do
          eOut <- try @IOException (BS.hGetContents hOut)
          void (try @IOException (hClose hOut))
          putMVar outVar eOut
        void $ forkIO $ do
          eErr <- try @IOException (BS.hGetContents hErr)
          void (try @IOException (hClose hErr))
          putMVar errVar eErr
        takeMVar inDone
        eOut <- takeMVar outVar
        eErr <- takeMVar errVar
        ec   <- waitForProcess ph
        case (eOut, eErr) of
          (Right outBs, Right errBs) -> pure (Right (ec, outBs, errBs))
          (Left err, _) -> pure (Left ("failed reading git stdout: " <> T.pack (displayException err)))
          (_, Left err) -> pure (Left ("failed reading git stderr: " <> T.pack (displayException err)))
    Right (_, _, _, ph) -> do
      void (try @IOException (terminateProcess ph))
      void (try @IOException (waitForProcess ph))
      pure (Left "git process did not provide expected pipes")

-- | Execute a hardened @git@ command, returning 'Right' stdout on exit 0.
safeGit
  :: FilePath
  -> [(String, String)]
  -> Maybe FilePath
  -> ByteString
  -> [String]
  -> IO (Either Text ByteString)
safeGit workDir extraEnv mIndexFile stdinBs args = do
  res <- safeGitExit workDir extraEnv mIndexFile stdinBs args
  pure $ case res of
    Left err -> Left err
    Right (ExitSuccess, outBs, _) -> Right outBs
    Right (ExitFailure c, _, errBs) ->
      Left $
        "git " <> T.pack (unwords (take 2 args))
          <> " failed (exit " <> T.pack (show c) <> "): "
          <> T.strip (TE.decodeUtf8Lenient errBs)

-- ---------------------------------------------------------------------------
-- Data types

-- | One bounded tracked file captured during TOCTOU snapshotting for storage
-- under @snapshot/@ inside @ledger.git@.
data SnapshotFile = SnapshotFile
  { sfPath   :: !Text
  , sfMode   :: !Text       -- ^ @"100644"@, @"100755"@, or @"120000"@
  , sfBytes  :: !ByteString
  , sfSha256 :: !Text
  }
  deriving (Eq, Show)

-- | Metadata for an oversized tracked file omitted from @snapshot/@ (still
-- covered by @to_tree_sha256@).
data SnapshotOmitted = SnapshotOmitted
  { soPath   :: !Text
  , soBytes  :: !Int
  , soSha256 :: !Text
  }
  deriving (Eq, Show)

-- | One structured attestation produced by a configured external reviewer
-- (e.g., @aur-diff-check@ / Jev) bound strictly to @diff_sha256@.
data ReviewAttestation = ReviewAttestation
  { raHook          :: !Text              -- ^ Reviewer label (e.g. @"aur-diff-check"@)
  , raBase          :: !Text
  , raDiffSha256    :: !Text
  , raStatus        :: !Text              -- ^ @"checked"@ or @"not_checked"@
  , raVerdict       :: !(Maybe Text)      -- ^ e.g. @"no_obvious_red_flags"@
  , raModel         :: !(Maybe Text)
  , raPromptVersion :: !(Maybe Text)
  , raResponseId    :: !(Maybe Text)
  , raProbabilities :: !(Map Text Double)
  , raConfidence    :: !(Maybe Double)
  , raWarnings      :: ![Text]
  , raReason        :: !(Maybe Text)
  , raCached        :: !Bool
  }
  deriving (Eq, Show)

-- | Optional source provenance metadata recorded in @review.json@
-- (@maur.ledger/v2@) and exported to external diff reviewers.
data ReviewProvenance = ReviewProvenance
  { rpSourceKind      :: !Text          -- ^ @"aur"@ | @"tangled"@ | @"local"@ (default @"aur"@)
  , rpRepoDid         :: !(Maybe Text)
  , rpPkgDir          :: !(Maybe Text)
  , rpKnotHost        :: !(Maybe Text)
  , rpOwnerDid        :: !(Maybe Text)
  , rpOwnerHandle     :: !(Maybe Text)
  , rpSlug            :: !(Maybe Text)
  , rpProvenanceClaim :: !(Maybe Text)  -- ^ @"verified"@ | @"unclaimed"@ | @"pds_unreachable"@
  , rpOperation       :: !Text          -- ^ @"review"@ | @"install"@ | @"upgrade"@ | @"provider_switch"@ | @"branch_switch"@
  }
  deriving (Eq, Show)

defaultAurProvenance :: ReviewProvenance
defaultAurProvenance = ReviewProvenance
  { rpSourceKind      = "aur"
  , rpRepoDid         = Nothing
  , rpPkgDir          = Nothing
  , rpKnotHost        = Nothing
  , rpOwnerDid        = Nothing
  , rpOwnerHandle     = Nothing
  , rpSlug            = Nothing
  , rpProvenanceClaim = Nothing
  , rpOperation       = "review"
  }

-- | Zero-cost trajectory summary computed locally from @ledger.git@ for a
-- package prior to review.
data ChainSummary = ChainSummary
  { csChainLength        :: !Int
  , csLastApprovedCommit :: !(Maybe Text) -- ^ Commit SHA in @ledger.git@ (@pkg/\<base\>@)
  , csLastUpstreamCommit :: !(Maybe Text) -- ^ Last approved AUR/Tangled commit SHA
  , csLastTreeSha256     :: !(Maybe Text) -- ^ Last approved TOCTOU tree fingerprint
  , csLastOwnerDid       :: !(Maybe Text) -- ^ Last approved Tangled owner DID (if any)
  , csLastKnotHost       :: !(Maybe Text) -- ^ Last approved Tangled knot host (if any)
  , csHasAnchor          :: !Bool
  , csRecentRisk         :: ![Text]       -- ^ Compact recent warnings/elevated-manual notes
  }
  deriving (Eq, Show)

emptyChainSummary :: ChainSummary
emptyChainSummary = ChainSummary
  { csChainLength        = 0
  , csLastApprovedCommit = Nothing
  , csLastUpstreamCommit = Nothing
  , csLastTreeSha256     = Nothing
  , csLastOwnerDid       = Nothing
  , csLastKnotHost       = Nothing
  , csHasAnchor          = False
  , csRecentRisk         = []
  }

-- | Canonical @review.json@ payload (@schema: "maur.ledger/v2"@) committed on
-- @refs/heads/pkg/\<base\>@ upon human approval.
data LedgerRecord = LedgerRecord
  { lrTimestamp        :: !Text
  , lrBase             :: !Text
  , lrKind             :: !Text
  , lrMode             :: !Text           -- ^ @"batch"@ or @"interactive"@
  , lrFromCommit       :: !(Maybe Text)
  , lrToCommit         :: !Text
  , lrFromTreeSha256   :: !(Maybe Text)
  , lrToTreeSha256     :: !Text
  , lrDirtyWorktree    :: !Bool
  , lrChainContinuous  :: !Bool
  , lrChainBreakReason :: !(Maybe Text)
  , lrDiffSha256       :: !Text
  , lrDiffBytes        :: !Int
  , lrDiffStored       :: !Bool
  , lrDepDelta         :: ![Text]
  , lrPlanSha256       :: !(Maybe Text)
  , lrStepHashes       :: !(Map Text Text)
  , lrTrackedFiles     :: !Int
  , lrSnapshotOmitted  :: ![SnapshotOmitted]
  , lrAttestations     :: ![ReviewAttestation]
  , lrProvenance       :: !ReviewProvenance
  }
  deriving (Eq, Show)

-- | Full input payload required to create one approved review commit in @ledger.git@.
data LedgerCommitInput = LedgerCommitInput
  { lciBase             :: !Text
  , lciKind             :: !Text
  , lciMode             :: !Text
  , lciFromCommit       :: !(Maybe Text)
  , lciToCommit         :: !Text
  , lciToTreeSha256     :: !Text
  , lciDirtyWorktree    :: !Bool
  , lciDiffBytes        :: !ByteString
  , lciDiffSha256       :: !Text
  , lciDepDelta         :: ![Text]
  , lciPlanKl           :: !(Maybe Text)
  , lciStepHashes       :: !(Map Text Text)
  , lciTrackedFiles     :: !Int
  , lciSnapshotFiles    :: ![SnapshotFile]
  , lciSnapshotOmitted  :: ![SnapshotOmitted]
  , lciAttestations     :: ![ReviewAttestation]
  , lciProvenance       :: !ReviewProvenance
  }
  deriving (Eq, Show)

-- | Compact execution trace entry for one @plan.kl@ step during a build.
data BuildStepTrace = BuildStepTrace
  { bstName        :: !Text   -- ^ Step entry name (e.g. @"build"@, @"pack"@)
  , bstStatus      :: !Text   -- ^ @"ok"@, @"skipped"@, or @"retried"@
  , bstGrants      :: ![Text] -- ^ Live capability grants applied on this step (e.g. @["+net"]@)
  , bstAuditEvents :: ![Text] -- ^ Formatted kernel @seccomp_unotify@ denials observed on this step
  }
  deriving (Eq, Show)

-- | Inspected metadata and integrity summary for one built @.pkg.tar.*@ archive.
data BuiltArchiveInfo = BuiltArchiveInfo
  { baiName      :: !Text   -- ^ Archive basename (e.g. @"gufo-0.43.0-1-x86_64.pkg.tar.xz"@)
  , baiSha256    :: !Text   -- ^ FIPS 180-4 SHA-256 of the archive file
  , baiBytes     :: !Int    -- ^ File size in bytes
  , baiPkgInfo   :: !Text   -- ^ Extracted @.PKGINFO@ content (stored in @artifacts/@, not duplicated in build.json)
  , baiMtree     :: !Text   -- ^ Decompressed @.MTREE@ content (stored in @artifacts/@, not duplicated in build.json)
  , baiRiskFlags :: ![Text] -- ^ Notable security signals (SUID/SGID, @.INSTALL@, @/etc/sudoers*@, systemd units)
  }
  deriving (Eq, Show)

-- | Canonical @build.json@ payload (@schema: "maur.build/v1"@) committed once
-- onto @refs/heads/builds/\<base\>@ after @pack@ succeeds.
data BuildReceipt = BuildReceipt
  { brTimestamp    :: !Text
  , brBase         :: !Text
  , brVersion      :: !Text
  , brReviewCommit :: !(Maybe Text) -- ^ Linked @refs/heads/pkg/\<base\>@ ledger commit SHA
  , brPlanSha256   :: !Text         -- ^ SHA-256 of the executed @plan.kl@
  , brPlanDrifted  :: !Bool         -- ^ True if executed @plan.kl@ differed from reviewed @plan.kl@
  , brPlanDelta    :: ![Text]       -- ^ Capability/step drift between reviewed and executed @plan.kl@
  , brStepTrace    :: ![BuildStepTrace]
  , brArchives     :: ![BuiltArchiveInfo]
  }
  deriving (Eq, Show)

-- | Result of a collapsed boiling-frog net diff computed purely from @ledger.git@.
data WindowDiffResult = WindowDiffResult
  { wdrFromLedgerCommit :: !Text
  , wdrToLedgerCommit   :: !Text
  , wdrFromLabel        :: !Text
  , wdrSteps            :: !Int
  , wdrDiffBytes        :: !ByteString
  , wdrDepDelta         :: ![Text]
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Pure UTC ISO-8601 timestamps & safe ref naming

formatEpochUtc :: Integer -> Text
formatEpochUtc secs =
  let (days0, remDay) = secs `divMod` 86400
      (hh, remHr)     = remDay `divMod` 3600
      (mm, ss)        = remHr `divMod` 60
      z   = days0 + 719468
      era = (if z >= 0 then z else z - 146096) `div` 146097
      doe = z - era * 146097
      yoe = (doe - doe `div` 1460 + doe `div` 36524 - doe `div` 146096) `div` 365
      y0  = yoe + era * 400
      doy = doe - (365 * yoe + yoe `div` 4 - yoe `div` 100)
      mp  = (5 * doy + 2) `div` 153
      dd  = doy - (153 * mp + 2) `div` 5 + 1
      mo  = mp + (if mp < 10 then 3 else -9)
      yr  = y0 + (if mo <= 2 then 1 else 0)
  in pad 4 yr <> "-" <> pad 2 mo <> "-" <> pad 2 dd
       <> "T" <> pad 2 hh <> ":" <> pad 2 mm <> ":" <> pad 2 ss <> "Z"
  where
    pad w n =
      let s = show n
      in T.pack (replicate (max 0 (w - length s)) '0' <> s)

currentUtcIso8601 :: IO Text
currentUtcIso8601 = do
  ep <- epochTime
  pure (formatEpochUtc (round (realToFrac ep :: Double)))

-- | Map an Arch @pkgbase@ onto a git-ref-safe component (escaping @..@ or
-- trailing @.lock@ so @git update-ref@ never rejects a ref name).
safeLedgerRefName :: Text -> Text
safeLedgerRefName raw =
  let cleaned = T.map (\c -> if isSafeRefChar c then c else '_') raw
      noDotDot = T.replace ".." "_dotdot_" cleaned
      noLeadDot = maybe noDotDot ("_dot_" <>) (T.stripPrefix "." noDotDot)
      noLock = case T.stripSuffix ".lock" noLeadDot of
        Just pre -> pre <> "_lock"
        Nothing  -> noLeadDot
  in if T.null noLock then "_empty_" else noLock
  where
    isSafeRefChar c = isAlphaNum c || c `elem` ("@._+-" :: String)

pkgApprovedRef :: Text -> Text
pkgApprovedRef base = "refs/heads/pkg/" <> safeLedgerRefName base

pkgBuildsRef :: Text -> Text
pkgBuildsRef base = "refs/heads/builds/" <> safeLedgerRefName base

pkgAnchorRef :: Text -> Text
pkgAnchorRef base = "refs/tags/anchor/" <> safeLedgerRefName base

pkgDiffCacheRef :: Text -> Text -> Text
pkgDiffCacheRef base dsha =
  "refs/maur/diff/" <> safeLedgerRefName base <> "/" <> T.toLower dsha

-- ---------------------------------------------------------------------------
-- Attestation, review.json & build.json serialization / parsing

renderNum :: Double -> Text
renderNum d
  | isNaN d || isInfinite d = "0"
  | otherwise               = T.pack (showFFloat (Just 6) d "")

renderMaybeStr :: Maybe Text -> Text
renderMaybeStr = maybe "null" renderJsonStr

renderAttestationJson :: ReviewAttestation -> Text
renderAttestationJson a =
  "{"
    <> "\"schema\":\"maur.attest/v1\""
    <> ",\"hook\":"           <> renderJsonStr (raHook a)
    <> ",\"base\":"           <> renderJsonStr (raBase a)
    <> ",\"diff_sha256\":"    <> renderJsonStr (raDiffSha256 a)
    <> ",\"status\":"         <> renderJsonStr (raStatus a)
    <> ",\"verdict\":"        <> renderMaybeStr (raVerdict a)
    <> ",\"model\":"          <> renderMaybeStr (raModel a)
    <> ",\"prompt_version\":" <> renderMaybeStr (raPromptVersion a)
    <> ",\"response_id\":"    <> renderMaybeStr (raResponseId a)
    <> ",\"probabilities\":{"
        <> T.intercalate ","
             [ renderJsonStr k <> ":" <> renderNum v
             | (k, v) <- Map.toAscList (raProbabilities a)
             ]
        <> "}"
    <> ",\"confidence\":"     <> maybe "null" renderNum (raConfidence a)
    <> ",\"warnings\":["      <> T.intercalate "," (map renderJsonStr (raWarnings a)) <> "]"
    <> ",\"reason\":"         <> renderMaybeStr (raReason a)
    <> ",\"cached\":"         <> (if raCached a then "true" else "false")
    <> "}"

parseAttestationVal :: JVal -> Maybe ReviewAttestation
parseAttestationVal v = do
  schema <- jField "schema" v >>= jStr
  if schema /= "maur.attest/v1"
    then Nothing
    else do
      hook   <- jField "hook" v >>= jStr
      base   <- jField "base" v >>= jStr
      dsha   <- jField "diff_sha256" v >>= jStr
      status <- jField "status" v >>= jStr
      if T.null hook || T.null base || T.null status
        then Nothing
        else do
          let probs = case jField "probabilities" v of
                Just (JObj pm) ->
                  Map.fromList
                    [ (k, d)
                    | (k, pv) <- Map.toAscList pm
                    , Just d <- [jNum pv]
                    , not (isNaN d || isInfinite d)
                    ]
                _ -> Map.empty
              warns = case jField "warnings" v >>= jArr of
                Just xs -> mapMaybe jStr xs
                Nothing -> []
              mConf = case jField "confidence" v >>= jNum of
                Just d | not (isNaN d || isInfinite d) -> Just d
                _ -> Nothing
          Just ReviewAttestation
            { raHook          = hook
            , raBase          = base
            , raDiffSha256    = dsha
            , raStatus        = status
            , raVerdict       = jField "verdict" v >>= jStr
            , raModel         = jField "model" v >>= jStr
            , raPromptVersion = jField "prompt_version" v >>= jStr
            , raResponseId    = jField "response_id" v >>= jStr
            , raProbabilities = probs
            , raConfidence    = mConf
            , raWarnings      = warns
            , raReason        = jField "reason" v >>= jStr
            , raCached        = fromMaybe False (jField "cached" v >>= jBool)
            }

filterValidAttestations
  :: Map Text Text
  -> [ReviewAttestation]
  -> Map Text [ReviewAttestation]
filterValidAttestations expectedShas =
  fmap reverse . F.foldl' step Map.empty
  where
    step acc att =
      case Map.lookup (raBase att) expectedShas of
        Just wantSha | wantSha == raDiffSha256 att ->
          Map.insertWith (++) (raBase att) [att] acc
        _ -> acc

renderOmittedJson :: SnapshotOmitted -> Text
renderOmittedJson o =
  "{\"path\":" <> renderJsonStr (soPath o)
    <> ",\"bytes\":" <> T.pack (show (soBytes o))
    <> ",\"sha256\":" <> renderJsonStr (soSha256 o)
    <> "}"

parseOmittedVal :: JVal -> Maybe SnapshotOmitted
parseOmittedVal v = do
  p <- jField "path" v >>= jStr
  b <- jField "bytes" v >>= jInt
  s <- jField "sha256" v >>= jStr
  Just (SnapshotOmitted p b s)

renderLedgerRecordJson :: LedgerRecord -> Text
renderLedgerRecordJson r =
  let prov = lrProvenance r
      optField k = maybe "" (\val -> "," <> renderJsonStr k <> ":" <> renderJsonStr val)
  in "{"
    <> "\"schema\":\"maur.ledger/v2\""
    <> ",\"ts\":"       <> renderJsonStr (lrTimestamp r)
    <> ",\"base\":"     <> renderJsonStr (lrBase r)
    <> ",\"kind\":"     <> renderJsonStr (lrKind r)
    <> ",\"decision\":\"approved\""
    <> ",\"mode\":"     <> renderJsonStr (lrMode r)
    <> ",\"source_kind\":" <> renderJsonStr (rpSourceKind prov)
    <> optField "repo_did" (rpRepoDid prov)
    <> optField "pkg_dir" (rpPkgDir prov)
    <> optField "knot_host" (rpKnotHost prov)
    <> optField "owner_did" (rpOwnerDid prov)
    <> optField "owner_handle" (rpOwnerHandle prov)
    <> optField "slug" (rpSlug prov)
    <> optField "provenance_claim" (rpProvenanceClaim prov)
    <> ",\"upstream\":{"
        <> "\"from_commit\":"         <> renderMaybeStr (lrFromCommit r)
        <> ",\"to_commit\":"          <> renderJsonStr (lrToCommit r)
        <> ",\"from_tree_sha256\":"   <> renderMaybeStr (lrFromTreeSha256 r)
        <> ",\"to_tree_sha256\":"     <> renderJsonStr (lrToTreeSha256 r)
        <> ",\"dirty_worktree\":"     <> (if lrDirtyWorktree r then "true" else "false")
        <> ",\"chain_continuous\":"   <> (if lrChainContinuous r then "true" else "false")
        <> ",\"chain_break_reason\":" <> renderMaybeStr (lrChainBreakReason r)
        <> "}"
    <> ",\"diff\":{"
        <> "\"sha256\":"  <> renderJsonStr (lrDiffSha256 r)
        <> ",\"bytes\":"  <> T.pack (show (lrDiffBytes r))
        <> ",\"stored\":" <> (if lrDiffStored r then "true" else "false")
        <> ",\"path\":"   <> (if lrDiffStored r then "\"diff.patch\"" else "null")
        <> "}"
    <> ",\"dep_delta\":[" <> T.intercalate "," (map renderJsonStr (lrDepDelta r)) <> "]"
    <> ",\"plan_sha256\":" <> renderMaybeStr (lrPlanSha256 r)
    <> ",\"step_sha256\":{"
        <> T.intercalate ","
             [ renderJsonStr k <> ":" <> renderJsonStr v
             | (k, v) <- Map.toAscList (lrStepHashes r)
             ]
        <> "}"
    <> ",\"snapshot\":{"
        <> "\"tracked_files\":" <> T.pack (show (lrTrackedFiles r))
        <> ",\"omitted\":[" <> T.intercalate "," (map renderOmittedJson (lrSnapshotOmitted r)) <> "]"
        <> "}"
    <> ",\"attestations\":[" <> T.intercalate "," (map renderAttestationJson (lrAttestations r)) <> "]"
    <> "}\n"

parseLedgerRecordJson :: Text -> Maybe LedgerRecord
parseLedgerRecordJson raw = do
  v <- either (const Nothing) Just (parseJson (T.strip raw))
  schema <- jField "schema" v >>= jStr
  if schema /= "maur.ledger/v2"
    then Nothing
    else do
      ts   <- jField "ts" v >>= jStr
      base <- jField "base" v >>= jStr
      kind <- jField "kind" v >>= jStr
      mode <- jField "mode" v >>= jStr
      up   <- jField "upstream" v
      toC  <- jField "to_commit" up >>= jStr
      toT  <- jField "to_tree_sha256" up >>= jStr
      df   <- jField "diff" v
      dSha <- jField "sha256" df >>= jStr
      dLen <- jField "bytes" df >>= jInt
      sn   <- jField "snapshot" v
      nTrk <- jField "tracked_files" sn >>= jInt
      let depD = case jField "dep_delta" v >>= jArr of
            Just xs -> mapMaybe jStr xs
            Nothing -> []
          planSha = jField "plan_sha256" v >>= jStr
          stepShas = case jField "step_sha256" v of
            Just (JObj sm) ->
              Map.fromList [(k, s) | (k, sv) <- Map.toAscList sm, Just s <- [jStr sv]]
            _ -> Map.empty
          omit = case jField "omitted" sn >>= jArr of
            Just xs -> mapMaybe parseOmittedVal xs
            Nothing -> []
          atts = case jField "attestations" v >>= jArr of
            Just xs -> mapMaybe parseAttestationVal xs
            Nothing -> []
      Just LedgerRecord
        { lrTimestamp        = ts
        , lrBase             = base
        , lrKind             = kind
        , lrMode             = mode
        , lrFromCommit       = jField "from_commit" up >>= jStr
        , lrToCommit         = toC
        , lrFromTreeSha256   = jField "from_tree_sha256" up >>= jStr
        , lrToTreeSha256     = toT
        , lrDirtyWorktree    = fromMaybe False (jField "dirty_worktree" up >>= jBool)
        , lrChainContinuous  = fromMaybe True (jField "chain_continuous" up >>= jBool)
        , lrChainBreakReason = jField "chain_break_reason" up >>= jStr
        , lrDiffSha256       = dSha
        , lrDiffBytes        = dLen
        , lrDiffStored       = fromMaybe False (jField "stored" df >>= jBool)
        , lrDepDelta         = depD
        , lrPlanSha256       = planSha
        , lrStepHashes       = stepShas
        , lrTrackedFiles     = nTrk
        , lrSnapshotOmitted  = omit
        , lrAttestations     = atts
        , lrProvenance       = ReviewProvenance
            { rpSourceKind      = fromMaybe "aur" (jField "source_kind" v >>= jStr)
            , rpRepoDid         = jField "repo_did" v >>= jStr
            , rpPkgDir          = jField "pkg_dir" v >>= jStr
            , rpKnotHost        = jField "knot_host" v >>= jStr
            , rpOwnerDid        = jField "owner_did" v >>= jStr
            , rpOwnerHandle     = jField "owner_handle" v >>= jStr
            , rpSlug            = jField "slug" v >>= jStr
            , rpProvenanceClaim = jField "provenance_claim" v >>= jStr
            , rpOperation       = fromMaybe "review" (jField "operation" v >>= jStr)
            }
        }

renderStepTraceJson :: BuildStepTrace -> Text
renderStepTraceJson st =
  "{\"name\":" <> renderJsonStr (bstName st)
    <> ",\"status\":" <> renderJsonStr (bstStatus st)
    <> ",\"grants\":[" <> T.intercalate "," (map renderJsonStr (bstGrants st)) <> "]"
    <> ",\"audit_events\":[" <> T.intercalate "," (map renderJsonStr (bstAuditEvents st)) <> "]"
    <> "}"

parseStepTraceVal :: JVal -> Maybe BuildStepTrace
parseStepTraceVal v = do
  nm <- jField "name" v >>= jStr
  st <- jField "status" v >>= jStr
  let gs = maybe [] (mapMaybe jStr) (jField "grants" v >>= jArr)
      es = maybe [] (mapMaybe jStr) (jField "audit_events" v >>= jArr)
  Just (BuildStepTrace nm st gs es)

renderArchiveJson :: BuiltArchiveInfo -> Text
renderArchiveJson a =
  "{\"name\":" <> renderJsonStr (baiName a)
    <> ",\"sha256\":" <> renderJsonStr (baiSha256 a)
    <> ",\"bytes\":" <> T.pack (show (baiBytes a))
    <> ",\"risk_flags\":[" <> T.intercalate "," (map renderJsonStr (baiRiskFlags a)) <> "]"
    <> "}"

parseArchiveVal :: JVal -> Maybe BuiltArchiveInfo
parseArchiveVal v = do
  nm  <- jField "name" v >>= jStr
  sha <- jField "sha256" v >>= jStr
  sz  <- jField "bytes" v >>= jInt
  let rfs = maybe [] (mapMaybe jStr) (jField "risk_flags" v >>= jArr)
  Just (BuiltArchiveInfo nm sha sz "" "" rfs)

renderBuildReceiptJson :: BuildReceipt -> Text
renderBuildReceiptJson r =
  "{"
    <> "\"schema\":\"maur.build/v1\""
    <> ",\"ts\":"            <> renderJsonStr (brTimestamp r)
    <> ",\"base\":"          <> renderJsonStr (brBase r)
    <> ",\"version\":"       <> renderJsonStr (brVersion r)
    <> ",\"review_commit\":" <> renderMaybeStr (brReviewCommit r)
    <> ",\"plan_sha256\":"   <> renderJsonStr (brPlanSha256 r)
    <> ",\"plan_drifted\":"  <> (if brPlanDrifted r then "true" else "false")
    <> ",\"plan_delta\":["   <> T.intercalate "," (map renderJsonStr (brPlanDelta r)) <> "]"
    <> ",\"steps\":["        <> T.intercalate "," (map renderStepTraceJson (brStepTrace r)) <> "]"
    <> ",\"archives\":["     <> T.intercalate "," (map renderArchiveJson (brArchives r)) <> "]"
    <> "}\n"

parseBuildReceiptJson :: Text -> Maybe BuildReceipt
parseBuildReceiptJson raw = do
  v <- either (const Nothing) Just (parseJson (T.strip raw))
  schema <- jField "schema" v >>= jStr
  if schema /= "maur.build/v1"
    then Nothing
    else do
      ts   <- jField "ts" v >>= jStr
      base <- jField "base" v >>= jStr
      ver  <- jField "version" v >>= jStr
      psha <- jField "plan_sha256" v >>= jStr
      let revC  = jField "review_commit" v >>= jStr
          drift = fromMaybe False (jField "plan_drifted" v >>= jBool)
          pdel  = maybe [] (mapMaybe jStr) (jField "plan_delta" v >>= jArr)
          stps  = maybe [] (mapMaybe parseStepTraceVal) (jField "steps" v >>= jArr)
          arcs  = maybe [] (mapMaybe parseArchiveVal) (jField "archives" v >>= jArr)
      Just BuildReceipt
        { brTimestamp    = ts
        , brBase         = base
        , brVersion      = ver
        , brReviewCommit = revC
        , brPlanSha256   = psha
        , brPlanDrifted  = drift
        , brPlanDelta    = pdel
        , brStepTrace    = stps
        , brArchives     = arcs
        }

-- ---------------------------------------------------------------------------
-- Bare ledger.git initialization, commit creation, and queries

ensureLedgerRepo :: FilePath -> IO (Either Text ())
ensureLedgerRepo dir = do
  hasHead <- doesFileExist (dir </> "HEAD")
  if hasHead
    then pure (Right ())
    else do
      eMk <- try @IOException $ do
        createDirectoryIfMissing True (takeDirectory dir)
        eDir <- try @IOException (PosixDir.createDirectory dir 0o700)
        case eDir of
          Right () -> pure ()
          Left err | isAlreadyExistsError err -> pure ()
                   | otherwise                -> ioError err
      case eMk of
        Left err ->
          pure (Left ("failed creating ledger.git dir: " <> T.pack (displayException err)))
        Right () -> do
          eInit <- safeGit dir [] Nothing BS.empty ["init", "--bare", "--quiet"]
          pure (const () <$> eInit)

resolveRef :: FilePath -> Text -> IO (Maybe Text)
resolveRef dir ref = do
  res <- safeGitExit dir [] Nothing BS.empty ["rev-parse", "--verify", "--quiet", T.unpack ref <> "^{commit}"]
  pure $ case res of
    Right (ExitSuccess, outBs, _) ->
      let sha = T.toLower (T.strip (TE.decodeUtf8Lenient outBs))
      in if isValidGitSha sha then Just sha else Nothing
    _ -> Nothing

latestApprovedLedgerCommit :: MaurConfig -> Text -> IO (Maybe Text)
latestApprovedLedgerCommit cfg pkgBase = do
  let dir = ledgerGitDir cfg
  hasRepo <- doesFileExist (dir </> "HEAD")
  if not hasRepo
    then pure Nothing
    else resolveRef dir (pkgApprovedRef pkgBase)

readCommitRecord :: FilePath -> Text -> IO (Maybe LedgerRecord)
readCommitRecord dir commitSha = do
  res <- safeGitExit dir [] Nothing BS.empty ["show", T.unpack commitSha <> ":review.json"]
  pure $ case res of
    Right (ExitSuccess, outBs, _) ->
      parseLedgerRecordJson (TE.decodeUtf8Lenient outBs)
    _ -> Nothing

readCommitBuildReceipt :: FilePath -> Text -> IO (Maybe BuildReceipt)
readCommitBuildReceipt dir commitSha = do
  res <- safeGitExit dir [] Nothing BS.empty ["show", T.unpack commitSha <> ":build.json"]
  pure $ case res of
    Right (ExitSuccess, outBs, _) ->
      parseBuildReceiptJson (TE.decodeUtf8Lenient outBs)
    _ -> Nothing

hashBlob :: FilePath -> ByteString -> IO (Either Text Text)
hashBlob dir bs = do
  eOut <- safeGit dir [] Nothing bs ["hash-object", "-w", "--stdin"]
  pure $ do
    outBs <- eOut
    let oid = T.toLower (T.strip (TE.decodeUtf8Lenient outBs))
    if isValidGitSha oid
      then Right oid
      else Left ("invalid blob SHA from ledger.git hash-object: " <> oid)

writeLedgerTree :: FilePath -> [(Text, Text, Text)] -> IO (Either Text Text)
writeLedgerTree dir entries =
  withPrivateTempDir "maur-ledger-idx" $ \tmpDir -> do
    let idxFile = tmpDir </> "index"
        payload = BS.concat
          [ TE.encodeUtf8 (m <> " " <> oid <> "\t" <> p) <> BS.singleton 0
          | (m, oid, p) <- entries
          ]
    eUpd <- safeGit dir [] (Just idxFile) payload ["update-index", "-z", "--index-info"]
    case eUpd of
      Left err -> pure (Left err)
      Right _  -> do
        eTree <- safeGit dir [] (Just idxFile) BS.empty ["write-tree"]
        pure $ do
          outBs <- eTree
          let tsha = T.toLower (T.strip (TE.decodeUtf8Lenient outBs))
          if isValidGitSha tsha
            then Right tsha
            else Left ("invalid tree SHA from ledger.git write-tree: " <> tsha)

commitLedgerTree :: FilePath -> Text -> Text -> [Text] -> Text -> IO (Either Text Text)
commitLedgerTree dir ts treeSha parents msg = do
  let tsStr = T.unpack ts
      identEnv =
        [ ("GIT_AUTHOR_NAME", "maur")
        , ("GIT_AUTHOR_EMAIL", "maur@localhost")
        , ("GIT_AUTHOR_DATE", tsStr)
        , ("GIT_COMMITTER_NAME", "maur")
        , ("GIT_COMMITTER_EMAIL", "maur@localhost")
        , ("GIT_COMMITTER_DATE", tsStr)
        ]
      parentArgs = concatMap (\p -> ["-p", T.unpack p]) parents
  eOut <- safeGit dir identEnv Nothing (TE.encodeUtf8 msg) (["commit-tree", T.unpack treeSha] ++ parentArgs)
  pure $ do
    outBs <- eOut
    let csha = T.toLower (T.strip (TE.decodeUtf8Lenient outBs))
    if isValidGitSha csha
      then Right csha
      else Left ("invalid commit SHA from ledger.git commit-tree: " <> csha)

updateRefCas :: FilePath -> Text -> Text -> Maybe Text -> IO (Either Text ())
updateRefCas dir ref newSha mOldSha = do
  let oldArg = maybe "0000000000000000000000000000000000000000" T.unpack mOldSha
  eOut <- safeGit dir [] Nothing BS.empty ["update-ref", T.unpack ref, T.unpack newSha, oldArg]
  pure (const () <$> eOut)

updateRefForce :: FilePath -> Text -> Text -> IO (Either Text ())
updateRefForce dir ref newSha = do
  eOut <- safeGit dir [] Nothing BS.empty ["update-ref", T.unpack ref, T.unpack newSha]
  pure (const () <$> eOut)

sanitizeFileComponent :: Text -> Text
sanitizeFileComponent raw =
  let cleaned = T.map (\c -> if isAlphaNum c || c == '-' || c == '_' || c == '.' then c else '_') raw
      noDotDot = T.replace ".." "_" cleaned
  in if T.null noDotDot then "item" else noDotDot

pad2 :: Int -> Text
pad2 n = let s = show n in T.pack (replicate (max 0 (2 - length s)) '0' <> s)

formatReviewCommitMessage :: LedgerRecord -> Text
formatReviewCommitMessage r =
  let range = case lrFromCommit r of
        Just f  -> T.take 12 f <> ".." <> T.take 12 (lrToCommit r)
        Nothing -> "(initial).." <> T.take 12 (lrToCommit r)
      attestTag = case filter (\a -> raStatus a == "checked") (lrAttestations r) of
        (a : _) | not (Map.null (raProbabilities a)) ->
          let pct k = case Map.lookup k (raProbabilities a) of
                Just p  -> T.pack (showFFloat (Just 1) (p * 100) "%")
                Nothing -> "-"
          in " [nothing=" <> pct "no_obvious_red_flags"
               <> " manual=" <> pct "needs_manual_review"
               <> " suspicious=" <> pct "suspicious_behavior" <> "]"
        _ -> case lrAttestations r of
          (a : _) -> " [" <> raStatus a <> "]"
          []      -> " [diff-only]"
      subj = lrBase r <> ": approved " <> range <> attestTag
      trailers =
        [ "Decision: approved"
        , "Mode: " <> lrMode r
        ]
        ++ maybe [] (\f -> ["Upstream-From: " <> f]) (lrFromCommit r)
        ++ [ "Upstream-To: " <> lrToCommit r
           , "Tree-SHA256: " <> lrToTreeSha256 r
           , "Diff-SHA256: " <> lrDiffSha256 r
           ]
        ++ maybe [] (\ps -> ["Plan-SHA256: " <> ps]) (lrPlanSha256 r)
        ++ [ "Chain-Continuous: " <> if lrChainContinuous r then "true" else "false"
           ]
        ++ [ "Attestation: " <> raHook a <> " " <> raStatus a
               <> maybe "" (" " <>) (raVerdict a)
               <> maybe "" (" " <>) (raModel a)
           | a <- lrAttestations r
           ]
  in subj <> "\n\n" <> T.unlines trailers

-- | Checkpoint 1: commit one approved review packet (@review.json@, reviewed
-- @plan.kl@, optional @diff.patch@, optional @attestations/*.json@, and
-- @snapshot/*@) onto @refs/heads/pkg/\<base\>@ in @$XDG_STATE_HOME/maur/ledger.git@.
commitLedgerRecord :: MaurConfig -> LedgerCommitInput -> IO (Either Text Text)
commitLedgerRecord cfg inp = do
  let dir  = ledgerGitDir cfg
      base = lciBase inp
  eInit <- ensureLedgerRepo dir
  case eInit of
    Left err -> pure (Left err)
    Right () -> do
      ts <- currentUtcIso8601
      mPrevPkg <- resolveRef dir (pkgApprovedRef base)
      mPrevRec <- case mPrevPkg of
        Nothing -> pure Nothing
        Just c  -> readCommitRecord dir c
      let (fromTreeSha, chainCont, breakReason) = case mPrevRec of
            Nothing -> (Nothing, True, Nothing)
            Just pr ->
              case lciFromCommit inp of
                Nothing ->
                  (Just (lrToTreeSha256 pr), False, Just "reset_or_force_review")
                Just fc
                  | fc == lrToCommit pr -> (Just (lrToTreeSha256 pr), True, Nothing)
                  | otherwise           -> (Just (lrToTreeSha256 pr), False, Just "commit_discontinuity")
          diffLen    = BS.length (lciDiffBytes inp)
          diffStored = diffLen > 0 && diffLen <= maxStoredDiffBytes
          planSha    = sha256Hex . TE.encodeUtf8 <$> lciPlanKl inp
          rec = LedgerRecord
            { lrTimestamp        = ts
            , lrBase             = base
            , lrKind             = lciKind inp
            , lrMode             = lciMode inp
            , lrFromCommit       = lciFromCommit inp
            , lrToCommit         = lciToCommit inp
            , lrFromTreeSha256   = fromTreeSha
            , lrToTreeSha256     = lciToTreeSha256 inp
            , lrDirtyWorktree    = lciDirtyWorktree inp
            , lrChainContinuous  = chainCont
            , lrChainBreakReason = breakReason
            , lrDiffSha256       = lciDiffSha256 inp
            , lrDiffBytes        = diffLen
            , lrDiffStored       = diffStored
            , lrDepDelta         = lciDepDelta inp
            , lrPlanSha256       = planSha
            , lrStepHashes       = lciStepHashes inp
            , lrTrackedFiles     = lciTrackedFiles inp
            , lrSnapshotOmitted  = lciSnapshotOmitted inp
            , lrAttestations     = lciAttestations inp
            , lrProvenance       = lciProvenance inp
            }
          msg = formatReviewCommitMessage rec

      eTreeItems <- buildTreeItems dir rec diffStored
      case eTreeItems of
        Left err -> pure (Left err)
        Right items -> do
          eTree <- writeLedgerTree dir items
          case eTree of
            Left err -> pure (Left err)
            Right treeSha -> do
              eCApp <- commitLedgerTree dir ts treeSha (maybeToList mPrevPkg) msg
              case eCApp of
                Left err -> pure (Left err)
                Right cApp -> do
                  eUpdPkg <- updateRefCas dir (pkgApprovedRef base) cApp mPrevPkg
                  case eUpdPkg of
                    Left err -> pure (Left err)
                    Right () -> do
                      mAnc <- resolveRef dir (pkgAnchorRef base)
                      case mAnc of
                        Nothing -> void (updateRefCas dir (pkgAnchorRef base) cApp Nothing)
                        Just _  -> pure ()
                      let hasCheckedAtt = any (\a -> raStatus a == "checked") (lciAttestations inp)
                      if hasCheckedAtt && not (T.null (lciDiffSha256 inp))
                        then void (updateRefForce dir (pkgDiffCacheRef base (lciDiffSha256 inp)) cApp)
                        else pure ()
                      pure (Right cApp)
  where
    buildTreeItems dir rec diffStored = do
      eRev <- hashBlob dir (TE.encodeUtf8 (renderLedgerRecordJson rec))
      case eRev of
        Left err -> pure (Left err)
        Right revOid -> do
          eDiffItem <- if diffStored
            then fmap (\oid -> [("100644", oid, "diff.patch")]) <$> hashBlob dir (lciDiffBytes inp)
            else pure (Right [])
          case eDiffItem of
            Left err -> pure (Left err)
            Right diffEntry -> do
              ePlanItem <- case lciPlanKl inp of
                Just pkl | not (T.null pkl) ->
                  fmap (\oid -> [("100644", oid, "plan.kl")]) <$> hashBlob dir (TE.encodeUtf8 pkl)
                _ -> pure (Right [])
              case ePlanItem of
                Left err -> pure (Left err)
                Right planEntry -> do
                  eAttItems <- hashAllAtts dir (zip [1 :: Int ..] (lciAttestations inp))
                  case eAttItems of
                    Left err -> pure (Left err)
                    Right attEntries -> do
                      eSnapItems <- hashAllSnaps dir (lciSnapshotFiles inp)
                      pure $ case eSnapItems of
                        Left err -> Left err
                        Right snapEntries ->
                          Right ([("100644", revOid, "review.json")] ++ diffEntry ++ planEntry ++ attEntries ++ snapEntries)

    hashAllAtts _ [] = pure (Right [])
    hashAllAtts dir ((idx, att) : rest) = do
      let nm = "attestations/" <> pad2 idx <> "-" <> sanitizeFileComponent (raHook att) <> ".json"
      eOid <- hashBlob dir (TE.encodeUtf8 (renderAttestationJson att <> "\n"))
      case eOid of
        Left err  -> pure (Left err)
        Right oid -> fmap (("100644", oid, nm) :) <$> hashAllAtts dir rest

    hashAllSnaps _ [] = pure (Right [])
    hashAllSnaps dir (sf : rest) = do
      eOid <- hashBlob dir (sfBytes sf)
      case eOid of
        Left err  -> pure (Left err)
        Right oid -> fmap ((sfMode sf, oid, "snapshot/" <> sfPath sf) :) <$> hashAllSnaps dir rest

-- | Stable artifact key for @artifacts/\<key\>.{PKGINFO,MTREE}@ inside
-- @refs/heads/builds/\<base\>@: uses @pkgname@ from @.PKGINFO@ when available
-- (so @git diff@ tracks archives continuously across version upgrades),
-- falling back to the archive basename.
archivePkgKey :: BuiltArchiveInfo -> Text
archivePkgKey a =
  let fromPkgInfo =
        [ T.strip v
        | ln <- T.lines (baiPkgInfo a)
        , Just v <- [T.stripPrefix "pkgname =" (T.strip ln)]
        , not (T.null (T.strip v))
        ]
  in case fromPkgInfo of
       (p : _) -> p
       []      -> baiName a

-- | Checkpoint 2: commit one completed build receipt (@build.json@, executed
-- @plan.kl@, and per-archive @artifacts/*.PKGINFO@ + @artifacts/*.MTREE@) onto
-- @refs/heads/builds/\<base\>@ after @pack@ succeeds.
commitBuildReceipt :: MaurConfig -> BuildReceipt -> Text -> IO (Either Text Text)
commitBuildReceipt cfg receipt executedPlanKl = do
  let dir  = ledgerGitDir cfg
      base = brBase receipt
  eInit <- ensureLedgerRepo dir
  case eInit of
    Left err -> pure (Left err)
    Right () -> do
      mPrevBuild <- resolveRef dir (pkgBuildsRef base)
      let driftTag = if brPlanDrifted receipt then " [CAP-DRIFT]" else ""
          subj = base <> ": built " <> brVersion receipt
                   <> " (" <> T.pack (show (length (brArchives receipt))) <> " archive(s))" <> driftTag
          trailers =
            [ "Version: " <> brVersion receipt
            , "Executed-Plan-SHA256: " <> brPlanSha256 receipt
            , "Plan-Drifted: " <> if brPlanDrifted receipt then "true" else "false"
            ]
            ++ maybe [] (\rc -> ["Review-Commit: " <> rc]) (brReviewCommit receipt)
            ++ ["Archive: " <> baiName a <> " sha256=" <> T.take 12 (baiSha256 a) | a <- brArchives receipt]
          msg = subj <> "\n\n" <> T.unlines trailers
      eBuildOid <- hashBlob dir (TE.encodeUtf8 (renderBuildReceiptJson receipt))
      case eBuildOid of
        Left err -> pure (Left err)
        Right bOid -> do
          ePlanOid <- hashBlob dir (TE.encodeUtf8 executedPlanKl)
          case ePlanOid of
            Left err -> pure (Left err)
            Right pOid -> do
              eArtItems <- hashArchives dir (brArchives receipt)
              case eArtItems of
                Left err -> pure (Left err)
                Right artEntries -> do
                  let treeEntries = [("100644", bOid, "build.json"), ("100644", pOid, "plan.kl")] ++ artEntries
                  eTree <- writeLedgerTree dir treeEntries
                  case eTree of
                    Left err -> pure (Left err)
                    Right treeSha -> do
                      eCommit <- commitLedgerTree dir (brTimestamp receipt) treeSha (maybeToList mPrevBuild) msg
                      case eCommit of
                        Left err -> pure (Left err)
                        Right cSha -> do
                          eUpd <- updateRefCas dir (pkgBuildsRef base) cSha mPrevBuild
                          pure (const cSha <$> eUpd)
  where
    hashArchives _ [] = pure (Right [])
    hashArchives dir (a : rest) = do
      let safeNm = sanitizeFileComponent (archivePkgKey a)
          piBs   = TE.encodeUtf8 (baiPkgInfo a)
          mtBs   = TE.encodeUtf8 (baiMtree a)
      ePi <- if not (BS.null piBs) && BS.length piBs <= maxArtifactMetaBytes
               then fmap (\o -> [("100644", o, "artifacts/" <> safeNm <> ".PKGINFO")]) <$> hashBlob dir piBs
               else pure (Right [])
      case ePi of
        Left err -> pure (Left err)
        Right piEs -> do
          eMt <- if not (BS.null mtBs) && BS.length mtBs <= maxArtifactMetaBytes
                   then fmap (\o -> [("100644", o, "artifacts/" <> safeNm <> ".MTREE")]) <$> hashBlob dir mtBs
                   else pure (Right [])
          case eMt of
            Left err -> pure (Left err)
            Right mtEs -> fmap ((piEs ++ mtEs) ++) <$> hashArchives dir rest

-- | O(1) lookup of prior verified (@status == "checked"@) attestations matching
-- @(pkgBase, diffSha256)@ via @refs/maur/diff/\<base\>/\<sha\>@ in @ledger.git@.
findCachedAttestations :: MaurConfig -> Text -> Text -> IO [ReviewAttestation]
findCachedAttestations cfg pkgBase diffSha256
  | T.null diffSha256 = pure []
  | otherwise = do
      let dir = ledgerGitDir cfg
      hasRepo <- doesFileExist (dir </> "HEAD")
      if not hasRepo
        then pure []
        else do
          mSha <- resolveRef dir (pkgDiffCacheRef pkgBase diffSha256)
          case mSha of
            Nothing -> pure []
            Just cSha -> do
              mRec <- readCommitRecord dir cSha
              pure $ case mRec of
                Nothing -> []
                Just r ->
                  let matching =
                        [ a
                        | a <- lrAttestations r
                        , raStatus a == "checked"
                        , raDiffSha256 a == diffSha256
                        ]
                      dedup = F.foldl'
                        (\m a -> Map.insert (raHook a, raModel a, raPromptVersion a) a m)
                        Map.empty
                        matching
                  in Map.elems dedup

-- | Read chronological approved review history for @pkgBase@ from @refs/heads/pkg/\<base\>@.
readLedgerHistory :: MaurConfig -> Text -> IO [(Text, LedgerRecord)]
readLedgerHistory cfg pkgBase = do
  let dir = ledgerGitDir cfg
      ref = pkgApprovedRef pkgBase
  hasRepo <- doesFileExist (dir </> "HEAD")
  if not hasRepo
    then pure []
    else do
      res <- safeGitExit dir [] Nothing BS.empty
        ["rev-list", "--first-parent", "--reverse", T.unpack ref]
      case res of
        Right (ExitSuccess, outBs, _) -> do
          let shas = filter isValidGitSha (map T.strip (T.lines (TE.decodeUtf8Lenient outBs)))
          pairs <- mapM (\s -> fmap (s,) <$> readCommitRecord dir s) shas
          pure (mapMaybe id pairs)
        _ -> pure []

-- | Read chronological completed build receipts for @pkgBase@ from @refs/heads/builds/\<base\>@.
readBuildHistory :: MaurConfig -> Text -> IO [(Text, BuildReceipt)]
readBuildHistory cfg pkgBase = do
  let dir = ledgerGitDir cfg
      ref = pkgBuildsRef pkgBase
  hasRepo <- doesFileExist (dir </> "HEAD")
  if not hasRepo
    then pure []
    else do
      res <- safeGitExit dir [] Nothing BS.empty
        ["rev-list", "--first-parent", "--reverse", T.unpack ref]
      case res of
        Right (ExitSuccess, outBs, _) -> do
          let shas = filter isValidGitSha (map T.strip (T.lines (TE.decodeUtf8Lenient outBs)))
          pairs <- mapM (\s -> fmap (s,) <$> readCommitBuildReceipt dir s) shas
          pure (mapMaybe id pairs)
        _ -> pure []

-- | Read the exact stored @diff.patch@ bytes from a specific @ledger.git@ commit.
readLedgerDiffPatch :: MaurConfig -> Text -> IO (Maybe ByteString)
readLedgerDiffPatch cfg commitSha = do
  let dir = ledgerGitDir cfg
  res <- safeGitExit dir [] Nothing BS.empty ["show", T.unpack commitSha <> ":diff.patch"]
  pure $ case res of
    Right (ExitSuccess, outBs, _) -> Just outBs
    _                             -> Nothing

-- | Read the latest approved canonical @plan.kl@ committed on @refs/heads/pkg/\<base\>@.
readLedgerPlanKl :: MaurConfig -> Text -> IO (Maybe Text)
readLedgerPlanKl cfg pkgBase = do
  let dir = ledgerGitDir cfg
  hasRepo <- doesFileExist (dir </> "HEAD")
  if not hasRepo
    then pure Nothing
    else readLedgerCommitPlanKl cfg (pkgApprovedRef pkgBase)

-- | Read the stored @plan.kl@ assembly from a specific @ledger.git@ ref or commit SHA.
readLedgerCommitPlanKl :: MaurConfig -> Text -> IO (Maybe Text)
readLedgerCommitPlanKl cfg refOrSha = do
  let dir = ledgerGitDir cfg
  res <- safeGitExit dir [] Nothing BS.empty ["show", T.unpack refOrSha <> ":plan.kl"]
  pure $ case res of
    Right (ExitSuccess, outBs, _) -> Just (TE.decodeUtf8Lenient outBs)
    _                             -> Nothing

-- | Read the latest stored uncompressed @.MTREE@ text for an archive under
-- @refs/heads/builds/\<base\>@ (if present).
readLatestBuildMtree :: MaurConfig -> Text -> Text -> IO (Maybe Text)
readLatestBuildMtree cfg pkgBase archiveName = do
  let dir = ledgerGitDir cfg
      ref = pkgBuildsRef pkgBase <> ":artifacts/" <> sanitizeFileComponent archiveName <> ".MTREE"
  hasRepo <- doesFileExist (dir </> "HEAD")
  if not hasRepo
    then pure Nothing
    else do
      res <- safeGitExit dir [] Nothing BS.empty ["show", T.unpack ref]
      pure $ case res of
        Right (ExitSuccess, outBs, _) -> Just (TE.decodeUtf8Lenient outBs)
        _                             -> Nothing

-- | Compute lightweight local trajectory signals for @pkgBase@ from @ledger.git@.
queryChainSummary :: MaurConfig -> Text -> IO ChainSummary
queryChainSummary cfg pkgBase = do
  let dir = ledgerGitDir cfg
  hasRepo <- doesFileExist (dir </> "HEAD")
  if not hasRepo
    then pure emptyChainSummary
    else do
      mLast   <- resolveRef dir (pkgApprovedRef pkgBase)
      mAnchor <- resolveRef dir (pkgAnchorRef pkgBase)
      case mLast of
        Nothing -> pure emptyChainSummary
        Just lastSha -> do
          eCnt <- safeGitExit dir [] Nothing BS.empty ["rev-list", "--count", T.unpack (pkgApprovedRef pkgBase)]
          let chainLen = case eCnt of
                Right (ExitSuccess, outBs, _) ->
                  case reads (T.unpack (T.strip (TE.decodeUtf8Lenient outBs))) of
                    [(n, "")] -> n
                    _         -> 1
                _ -> 1
          mLastRec <- readCommitRecord dir lastSha
          eRecent <- safeGitExit dir [] Nothing BS.empty ["rev-list", "-n", "5", T.unpack (pkgApprovedRef pkgBase)]
          recentRecs <- case eRecent of
            Right (ExitSuccess, outBs, _) -> do
              let shas = filter isValidGitSha (map T.strip (T.lines (TE.decodeUtf8Lenient outBs)))
              mapMaybe id <$> mapM (readCommitRecord dir) shas
            _ -> pure []
          let risks = concatMap extractRisk recentRecs
          pure ChainSummary
            { csChainLength        = chainLen
            , csLastApprovedCommit = Just lastSha
            , csLastUpstreamCommit = lrToCommit <$> mLastRec
            , csLastTreeSha256     = lrToTreeSha256 <$> mLastRec
            , csLastOwnerDid       = mLastRec >>= rpOwnerDid . lrProvenance
            , csLastKnotHost       = mLastRec >>= rpKnotHost . lrProvenance
            , csHasAnchor          = maybe False (const True) mAnchor
            , csRecentRisk         = risks
            }
  where
    extractRisk r =
      let cBreak = ["chain break at " <> T.take 12 (lrToCommit r) | not (lrChainContinuous r)]
          attRisk = concatMap (attNote (T.take 12 (lrToCommit r))) (lrAttestations r)
      in cBreak ++ attRisk

    attNote shortC a
      | raStatus a == "not_checked" =
          ["prior unchecked review at " <> shortC]
      | Just pNothing <- Map.lookup "no_obvious_red_flags" (raProbabilities a), pNothing <= 0.8 =
          ["elevated prior score at " <> shortC <> " (nothing=" <> T.pack (showFFloat (Just 1) (pNothing * 100) "%") <> ")"]
      | otherwise = []

-- | Compute a collapsed boiling-frog net unified diff across @snapshot/@ inside
-- @ledger.git@ — either @pkg/\<base\>~N..pkg/\<base\>@ (@Just n@) or
-- @anchor/\<base\>..pkg/\<base\>@ (@Nothing@) — plus cumulative @.SRCINFO@
-- dependency/key delta.
computeLedgerWindowDiff :: MaurConfig -> Text -> Maybe Int -> IO (Either Text WindowDiffResult)
computeLedgerWindowDiff cfg pkgBase mSteps = do
  let dir    = ledgerGitDir cfg
      pkgRef = pkgApprovedRef pkgBase
  hasRepo <- doesFileExist (dir </> "HEAD")
  if not hasRepo
    then pure (Left ("no ledger history found for " <> pkgBase))
    else do
      mHead <- resolveRef dir pkgRef
      case mHead of
        Nothing -> pure (Left ("no approved ledger commits found for " <> pkgBase))
        Just headSha -> do
          eBase <- case mSteps of
            Nothing -> do
              mAnc <- resolveRef dir (pkgAnchorRef pkgBase)
              pure $ case mAnc of
                Just a  -> Right (a, "anchor/" <> pkgBase)
                Nothing -> Left ("no anchor tag set for " <> pkgBase)
            Just n
              | n <= 0 -> pure (Left "--window requires a positive integer")
              | otherwise -> do
                  eList <- safeGit dir [] Nothing BS.empty
                    ["rev-list", "-n", show (n + 1), T.unpack pkgRef]
                  pure $ case eList of
                    Left err -> Left err
                    Right outBs ->
                      case filter isValidGitSha (map T.strip (T.lines (TE.decodeUtf8Lenient outBs))) of
                        [] -> Left ("empty ledger history for " <> pkgBase)
                        xs ->
                          let baseSha = lastNonEmpty xs
                              actualSteps = length xs - 1
                          in Right (baseSha, "pkg/" <> pkgBase <> "~" <> T.pack (show actualSteps))
          case eBase of
            Left err -> pure (Left err)
            Right (fromSha, fromLabel) -> do
              eStepCount <- safeGitExit dir [] Nothing BS.empty
                ["rev-list", "--count", T.unpack fromSha <> ".." <> T.unpack headSha]
              let steps = case eStepCount of
                    Right (ExitSuccess, outBs, _) ->
                      case reads (T.unpack (T.strip (TE.decodeUtf8Lenient outBs))) of
                        [(k, "")] -> k
                        _         -> 0
                    _ -> 0
              eDiff <- safeGit dir [] Nothing BS.empty
                [ "diff"
                , "--no-ext-diff"
                , "--no-textconv"
                , "--no-renames"
                , "--full-index"
                , "--color=never"
                , T.unpack fromSha <> ":snapshot"
                , T.unpack headSha <> ":snapshot"
                , "--"
                , "."
                , ":(exclude).SRCINFO"
                ]
              case eDiff of
                Left err -> pure (Left err)
                Right diffBs -> do
                  mOldSi <- readSnapSrcInfo dir fromSha
                  mNewSi <- readSnapSrcInfo dir headSha
                  let delta = case (mOldSi, mNewSi) of
                        (Just o, Just n) -> map T.strip (computeSrcInfoDepDelta (cfgArch cfg) o n)
                        _                -> []
                  pure $ Right WindowDiffResult
                    { wdrFromLedgerCommit = fromSha
                    , wdrToLedgerCommit   = headSha
                    , wdrFromLabel        = fromLabel
                    , wdrSteps            = steps
                    , wdrDiffBytes        = diffBs
                    , wdrDepDelta         = delta
                    }
  where
    lastNonEmpty [x]      = x
    lastNonEmpty (_ : xs) = lastNonEmpty xs
    lastNonEmpty []       = ""

    readSnapSrcInfo dir sha = do
      res <- safeGitExit dir [] Nothing BS.empty ["show", T.unpack sha <> ":snapshot/.SRCINFO"]
      pure $ case res of
        Right (ExitSuccess, outBs, _) ->
          either (const Nothing) Just (parseSrcInfo (TE.decodeUtf8Lenient outBs))
        _ -> Nothing

-- | Move @refs/tags/anchor/\<base\>@ to the current approved ledger commit on
-- @refs/heads/pkg/\<base\>@.
setLedgerAnchor :: MaurConfig -> Text -> IO (Either Text Text)
setLedgerAnchor cfg pkgBase = do
  let dir = ledgerGitDir cfg
  hasRepo <- doesFileExist (dir </> "HEAD")
  if not hasRepo
    then pure (Left ("no ledger history found for " <> pkgBase))
    else do
      mHead <- resolveRef dir (pkgApprovedRef pkgBase)
      case mHead of
        Nothing -> pure (Left ("no approved ledger commits found for " <> pkgBase))
        Just sha -> do
          eUpd <- updateRefForce dir (pkgAnchorRef pkgBase) sha
          pure (const sha <$> eUpd)
