-- | Hardened package review, TOCTOU repository snapshotting, native external
-- reviewer execution (e.g. @aur-diff-check@ / Jev with O(1) ledger cache dedup
-- and zero Python), unified colorized scrollable batch review, atomic commit
-- persistence, and approve-only @ledger.git@ recording.
module Maur.Review
  ( ReviewStatus (..)
  , ReviewDecision (..)
  , BatchPromptTier (..)
  , ReviewTarget (..)
  , ReviewSnapshot (..)
  , ReviewBatchItem (..)
  , PreparedBatchReview (..)
  , readReviewedCommit
  , writeReviewedCommit
  , listReviewedCommits
  , resetReviewedCommit
  , safeReviewGit
  , headCommit
  , computeSrcInfoDepDelta
  , computeReviewStatus
  , snapshotPackageReview
  , prepareBatchReview
  , prepareBatchReviewWithSince
  , prepareBatchReviewTargetsWithSince
  , materializeWorktree
  , parseExternalReviewerJson
  , runExternalReviewers
  , determineBatchPromptTier
  , renderBatchReviewDoc
  , promptBatchReview
  , verifyReviewSnapshots
  , commitReviewSnapshots
  , recordBatchLedger
  , parseReviewAnswer
  , parseProceedAnswer
  , shouldUseColor
  , sanitizeTerminalText
  , colorizeDiff
  , displayInPager
  , displayInPagerWith
  , promptReview
  , promptReviewWith
  , promptReviewWithColor
  , promptProceed
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, bracket, displayException, onException, try)
import Control.Monad (void)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (GeneralCategory (..), generalCategory, isControl, ord)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Numeric (showFFloat, showHex)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  , renameFile
  )
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO
  ( hClose
  , hFlush
  , hIsEOF
  , hIsTerminalDevice
  , hSetBinaryMode
  , stdin
  , stdout
  )
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files
  ( deviceID
  , fileID
  , fileMode
  , fileSize
  , getFdStatus
  , getSymbolicLinkStatus
  , isDirectory
  , isRegularFile
  , isSymbolicLink
  , readSymbolicLink
  )
import System.Posix.IO
  ( OpenFileFlags (..)
  , OpenMode (ReadOnly)
  , closeFd
  , defaultFileFlags
  , fdToHandle
  , openFd
  )
import System.Posix.Process (getProcessID)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, terminateProcess, waitForProcess)

import Maur.Config (ColorMode (..), MaurConfig (..), pkgReviewFile, withAutoOptPaths)
import Maur.Crypto (sha256Hex)
import Maur.Json (JVal (..), jArr, jField, jNum, jStr, parseJson)
import Maur.Ledger
  ( ChainSummary (..)
  , LedgerCommitInput (..)
  , ReviewAttestation (..)
  , ReviewProvenance (..)
  , SnapshotFile (..)
  , SnapshotOmitted (..)
  , commitLedgerRecord
  , defaultAurProvenance
  , findCachedAttestations
  , isValidGitSha
  , maxSnapshotBlobBytes
  , maxSnapshotTotalBytes
  , parseAttestationVal
  , queryChainSummary
  , readLedgerPlanKl
  , safeGit
  , safeGitExit
  , withPrivateTempDir
  )
import Maur.Pacman (resolveRecipeOptPrefixes)
import Maur.Plan
  ( BuildStep (..)
  , CompiledBuildPlan (..)
  , applyPkgCaps
  , compileBuildPlan
  , diffCompiledPlans
  , hasPlanCapWidening
  )
import Maur.Recipe (loadRecipeDir)
import Maur.Source (normalizePkgDir)
import Maur.SrcInfo
  ( SrcInfo
  , computeSrcInfoDepDelta
  , emptySrcInfo
  , parseSrcInfo
  )

-- ---------------------------------------------------------------------------
-- Security limits & constants

emptyTreeSha :: Text
emptyTreeSha = "4b825dc642cb6eb9a060e54bf8d69288fbee4904"

maxReviewTrackedFiles :: Int
maxReviewTrackedFiles = 10000

maxReviewTrackedBytes :: Int
maxReviewTrackedBytes = 64 * 1024 * 1024

-- ---------------------------------------------------------------------------
-- Public data types

data ReviewStatus
  = ReviewClean !Text
  | ReviewInitial !Text ![FilePath] !Text
  | ReviewChanged !Text !Text !Text
  deriving (Eq, Show)

data ReviewDecision
  = Approve
  | ApproveAll
  | SkipPkg
  | AbortAll
  deriving (Eq, Show)

-- | Fail-closed prompt tier computed from external reviewer scores and
-- deterministic @plan_delta@ capability widening checks.
data BatchPromptTier
  = TierDefaultYes       -- ^ Every changed diff checked with nothing > 50% AND zero plan_delta capability widenings
  | TierDefaultNo        -- ^ Manual review (no reviewer), score <= 50%, OR capability widening in plan_delta
  | TierProceedUnchecked -- ^ A configured reviewer failed/errored (status == "not_checked")
  deriving (Eq, Show)

-- | One package target submitted to Checkpoint 1 batch review (supports both
-- classic root-level AUR repos and monorepo Tangled subpackages).
data ReviewTarget = ReviewTarget
  { rtKey        :: !Text
  , rtCloneDir   :: !FilePath
  , rtPkgDir     :: !Text              -- ^ Normalized subdir (@""@ for repo root)
  , rtProvenance :: !ReviewProvenance
  }
  deriving (Eq, Show)

data ReviewSnapshot = ReviewSnapshot
  { rsBase        :: !Text
  , rsOrigDir     :: !FilePath
  , rsCanonDir    :: !FilePath
  , rsPkgDir      :: !Text
  , rsHeadSha     :: !Text
  , rsHeadTreeSha :: !Text
  , rsPrevSeen    :: !(Maybe Text)
  , rsFingerprint :: !Text
  }
  deriving (Eq, Show)

data ReviewBatchItem = ReviewBatchItem
  { rbiBase               :: !Text
  , rbiPkgDir             :: !Text
  , rbiKind               :: !Text
  , rbiHeadSha            :: !Text
  , rbiPrevSha            :: !(Maybe Text)
  , rbiChanged            :: !Bool
  , rbiDirtyWorktree      :: !Bool
  , rbiDepDelta           :: ![Text]
  , rbiPlanKl             :: !(Maybe Text)
  , rbiPlanSha256         :: !(Maybe Text)
  , rbiStepHashes         :: !(Map Text Text)
  , rbiPlanDelta          :: ![Text]
  , rbiDiffBytes          :: !ByteString
  , rbiDiffSha256         :: !Text
  , rbiTrackedFiles       :: !Int
  , rbiSnapshotFiles      :: ![SnapshotFile]
  , rbiSnapshotOmitted    :: ![SnapshotOmitted]
  , rbiChainSummary       :: !ChainSummary
  , rbiCachedAttestations :: ![ReviewAttestation]
  , rbiProvenance         :: !ReviewProvenance
  }
  deriving (Eq, Show)

data PreparedBatchReview = PreparedBatchReview
  { pbrSnapshots  :: ![ReviewSnapshot]
  , pbrItems      :: ![ReviewBatchItem]
  , pbrHasChanges :: !Bool
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Mutable reviewed-commit watermark persistence

readReviewedCommit :: MaurConfig -> Text -> IO (Maybe Text)
readReviewedCommit cfg pkgBase = do
  let fp = pkgReviewFile cfg pkgBase
  exists <- doesFileExist fp
  if not exists
    then pure Nothing
    else do
      txt <- T.strip <$> TIO.readFile fp
      pure (if T.null txt then Nothing else Just txt)

writeReviewedCommit :: MaurConfig -> Text -> Text -> IO ()
writeReviewedCommit cfg pkgBase sha = do
  pid <- getProcessID
  let fp  = pkgReviewFile cfg pkgBase
      tmp = fp <> ".tmp." <> show pid
  createDirectoryIfMissing True (takeDirectory fp)
  TIO.writeFile tmp (T.strip sha <> "\n")
  renameFile tmp fp

listReviewedCommits :: MaurConfig -> IO [(Text, Text)]
listReviewedCommits cfg = do
  let dir = cfgStateDir cfg </> "reviewed"
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      names <- sort <$> listDirectory dir
      fmap concat $ mapM (readOne dir) names
  where
    readOne dir name = do
      let fp = dir </> name
      isFile <- doesFileExist fp
      if not isFile
        then pure []
        else do
          sha <- T.strip <$> TIO.readFile fp
          pure [(T.pack name, sha) | not (T.null sha)]

resetReviewedCommit :: MaurConfig -> Maybe Text -> IO [Text]
resetReviewedCommit cfg (Just pkgBase) = do
  let fp = pkgReviewFile cfg pkgBase
  exists <- doesFileExist fp
  if exists
    then removeFile fp >> pure [pkgBase]
    else pure []
resetReviewedCommit cfg Nothing = do
  entries <- listReviewedCommits cfg
  let names = map fst entries
  mapM_ (\nm -> removeFile (pkgReviewFile cfg nm)) names
  pure names

-- ---------------------------------------------------------------------------
-- Hardened git helpers (delegated to shared Maur.Ledger.safeGit)

safeReviewGit :: FilePath -> Maybe FilePath -> ByteString -> [String] -> IO (Either Text ByteString)
safeReviewGit workDir = safeGit workDir []

safeReviewGitExit :: FilePath -> Maybe FilePath -> ByteString -> [String] -> IO (Either Text (ExitCode, ByteString, ByteString))
safeReviewGitExit workDir = safeGitExit workDir []

headCommit :: FilePath -> IO (Either Text Text)
headCommit workDir = do
  eOut <- safeReviewGit workDir Nothing BS.empty ["rev-parse", "--verify", "HEAD^{commit}"]
  pure $ do
    outBs <- eOut
    let sha = T.strip (TE.decodeUtf8Lenient outBs)
    if isValidGitSha sha
      then Right sha
      else Left ("invalid git HEAD commit SHA: " <> sha)

-- ---------------------------------------------------------------------------
-- TOCTOU repository snapshotting, snapshot capture & private-index tree

data RepoSnapInternal = RepoSnapInternal
  { rsiCanonDir       :: !FilePath
  , rsiHeadSha        :: !Text
  , rsiHeadTreeSha    :: !Text
  , rsiFingerprint    :: !Text
  , rsiTreeSha        :: !(Maybe Text)
  , rsiIsKbuild       :: !Bool
  , rsiTrackedCount   :: !Int
  , rsiSnapshotFiles  :: ![SnapshotFile]
  , rsiSnapshotOmit   :: ![SnapshotOmitted]
  }

parseStageEntries :: ByteString -> Either Text [Text]
parseStageEntries raw =
  let chunks = filter (not . BS.null) (BS.split 0 raw)
  in if length chunks > maxReviewTrackedFiles
       then Left ("repository exceeds maximum tracked file limit (" <> T.pack (show maxReviewTrackedFiles) <> ")")
       else fmap sort (traverse parseOne chunks)
  where
    parseOne chunk =
      let (metaBs, restBs) = BS.break (== 9) chunk
      in if BS.null restBs
           then Left "malformed git ls-files --stage entry (missing tab)"
           else do
             let pathBs = BS.drop 1 restBs
             relPath <- case TE.decodeUtf8' pathBs of
               Left _  -> Left "refusing non-UTF-8 tracked file path in repository"
               Right t -> Right t
             let metaTxt = TE.decodeUtf8Lenient metaBs
             case T.words metaTxt of
               [modeTxt, _oidTxt, stageTxt] -> do
                 if stageTxt /= "0"
                   then Left ("refusing unmerged index entry during review: " <> relPath)
                   else if modeTxt == "160000"
                     then Left ("refusing git submodule/gitlink entry during review: " <> relPath)
                     else do
                       _ <- validateTrackedRelPath relPath
                       Right relPath
               _ -> Left ("malformed git ls-files --stage metadata: " <> metaTxt)

validateTrackedRelPath :: Text -> Either Text [FilePath]
validateTrackedRelPath p
  | T.null p = Left "empty tracked path"
  | T.head p == '/' || T.last p == '/' = Left ("refusing absolute or directory tracked path: " <> p)
  | T.any (== '\0') p = Left ("refusing NUL byte in tracked path: " <> p)
  | otherwise =
      let parts = T.splitOn "/" p
          badPart c = T.null c || c == "." || c == ".." || c == ".git"
      in if any badPart parts
           then Left ("refusing unsafe tracked path component: " <> p)
           else Right (map T.unpack parts)

checkParentDirs :: FilePath -> [FilePath] -> IO (Either Text Bool)
checkParentDirs _ [] = pure (Right True)
checkParentDirs canonDir parts = go canonDir (initParts parts)
  where
    initParts []     = []
    initParts [_]    = []
    initParts (x:xs) = x : initParts xs

    go _ [] = pure (Right True)
    go cur (seg : rest) = do
      let next = cur </> seg
      eSt <- try @IOException (getSymbolicLinkStatus next)
      case eSt of
        Left err
          | isDoesNotExistError err -> pure (Right False)
          | otherwise ->
              pure (Left ("cannot stat parent directory '" <> T.pack next <> "': " <> T.pack (displayException err)))
        Right st
          | isSymbolicLink st ->
              pure (Left ("refusing symlink parent directory in tracked path: " <> T.pack next))
          | not (isDirectory st) ->
              pure (Left ("refusing non-directory parent component in tracked path: " <> T.pack next))
          | otherwise ->
              go next rest

readRegularFileSafe
  :: FilePath
  -> Text
  -> Int
  -> IO (Either Text (Bool, ByteString))
readRegularFileSafe fullPath relPath remainingBytes = do
  eStPath <- try @IOException (getSymbolicLinkStatus fullPath)
  case eStPath of
    Left err ->
      pure (Left ("cannot stat tracked file '" <> relPath <> "': " <> T.pack (displayException err)))
    Right stPath
      | not (isRegularFile stPath) ->
          pure (Left ("tracked path changed from regular file: " <> relPath))
      | otherwise -> do
          let preSize = fromIntegral (fileSize stPath) :: Integer
          if preSize < 0 || preSize > fromIntegral remainingBytes
            then pure (Left ("repository exceeds maximum review byte budget (" <> T.pack (show maxReviewTrackedBytes) <> " bytes)"))
            else do
              let flags = defaultFileFlags { nofollow = True, nonBlock = True, cloexec = True }
              eFd <- try @IOException (openFd fullPath ReadOnly flags)
              case eFd of
                Left err ->
                  pure (Left ("refusing unsafe open of '" <> relPath <> "': " <> T.pack (displayException err)))
                Right fd -> do
                  eStFd <- try @IOException (getFdStatus fd)
                  case eStFd of
                    Left err -> do
                      void (try @IOException (closeFd fd))
                      pure (Left ("fstat failed on '" <> relPath <> "': " <> T.pack (displayException err)))
                    Right stFd
                      | not (isRegularFile stFd)
                          || deviceID stFd /= deviceID stPath
                          || fileID stFd /= fileID stPath -> do
                            void (try @IOException (closeFd fd))
                            pure (Left ("TOCTOU file swap detected on tracked file: " <> relPath))
                      | otherwise -> do
                          let fdSize = fromIntegral (fileSize stFd) :: Integer
                          if fdSize < 0 || fdSize > fromIntegral remainingBytes
                            then do
                              void (try @IOException (closeFd fd))
                              pure (Left ("repository exceeds maximum review byte budget (" <> T.pack (show maxReviewTrackedBytes) <> " bytes)"))
                            else do
                              eRead <- try @IOException $ do
                                h <- fdToHandle fd
                                bracket (pure h) hClose $ \hdl -> do
                                  hSetBinaryMode hdl True
                                  BS.hGet hdl (remainingBytes + 1)
                              case eRead of
                                Left err ->
                                  pure (Left ("read failed on '" <> relPath <> "': " <> T.pack (displayException err)))
                                Right bs
                                  | BS.length bs > remainingBytes ->
                                      pure (Left ("repository exceeds maximum review byte budget (" <> T.pack (show maxReviewTrackedBytes) <> " bytes)"))
                                  | fromIntegral (BS.length bs) /= fdSize ->
                                      pure (Left ("TOCTOU size change detected while reading: " <> relPath))
                                  | otherwise ->
                                      let isExec = (fileMode stFd .&. 0o111) /= 0
                                      in pure (Right (isExec, bs))

data WalkAcc = WalkAcc
  { waFpParts    :: ![ByteString]
  , waIdxItems   :: ![(Text, Text, Text)]
  , waSnapFiles  :: ![SnapshotFile]
  , waSnapOmit   :: ![SnapshotOmitted]
  , waSnapBudget :: !Int
  }

snapshotRepo :: FilePath -> Bool -> IO (Either Text RepoSnapInternal)
snapshotRepo workDir = snapshotRepoAt workDir ""

snapshotRepoAt :: FilePath -> Text -> Bool -> IO (Either Text RepoSnapInternal)
snapshotRepoAt cloneRoot rawPkgDir buildTree =
  case normalizePkgDir True rawPkgDir of
    Left err -> pure (Left err)
    Right pkgDir -> do
      eCanon <- try @IOException (canonicalizePath cloneRoot)
      case eCanon of
        Left err ->
          pure (Left ("cannot canonicalize repo directory '" <> T.pack cloneRoot <> "': " <> T.pack (displayException err)))
        Right canonDir -> do
          isDir <- doesDirectoryExist canonDir
          if not isDir
            then pure (Left ("repository directory does not exist: " <> T.pack canonDir))
            else do
              eTop <- safeReviewGit canonDir Nothing BS.empty ["rev-parse", "--show-toplevel"]
              case eTop of
                Left err -> pure (Left err)
                Right topBs -> do
                  let topStr = T.unpack (T.dropWhileEnd (\c -> c == '\n' || c == '\r') (TE.decodeUtf8Lenient topBs))
                  if topStr /= canonDir
                    then pure (Left ("repository root mismatch: expected '" <> T.pack canonDir <> "', got '" <> T.pack topStr <> "'"))
                    else do
                      let headTreeSpec =
                            if T.null pkgDir
                              then "HEAD^{tree}"
                              else "HEAD:" <> T.unpack pkgDir
                          lsFilesArgs =
                            if T.null pkgDir
                              then ["ls-files", "--stage", "-z"]
                              else ["ls-files", "--stage", "-z", "--", T.unpack pkgDir]
                      eHead     <- headCommit canonDir
                      eHeadTree <- safeReviewGit canonDir Nothing BS.empty ["rev-parse", "--verify", headTreeSpec]
                      eStage    <- safeReviewGit canonDir Nothing BS.empty lsFilesArgs
                      case (eHead, eHeadTree, eStage) of
                        (Left err, _, _) -> pure (Left err)
                        (_, Left err, _) -> pure (Left err)
                        (_, _, Left err) -> pure (Left err)
                        (Right headSha, Right headTreeBs, Right stageBs) -> do
                          let headTreeSha = T.strip (TE.decodeUtf8Lenient headTreeBs)
                          if not (isValidGitSha headTreeSha)
                            then pure (Left ("invalid git HEAD tree SHA: " <> headTreeSha))
                            else case parseStageEntries stageBs of
                              Left err -> pure (Left err)
                              Right rawEntries -> do
                                let prefixSlash = pkgDir <> "/"
                                    entryPairs =
                                      if T.null pkgDir
                                        then [(p, p) | p <- rawEntries]
                                        else [(p, r) | p <- rawEntries, Just r <- [T.stripPrefix prefixSlash p]]
                                    relEntries = map snd entryPairs
                                    isKbuild = "KBUILD.kl" `elem` relEntries
                                    initAcc  = WalkAcc [] [] [] [] maxSnapshotTotalBytes
                                eWalk <- walkEntriesAt canonDir buildTree maxReviewTrackedBytes initAcc entryPairs
                                case eWalk of
                                  Left err -> pure (Left err)
                                  Right wa -> do
                                    let manifestBs = BS.concat $
                                          TE.encodeUtf8 ("maur-snap-v1\0" <> headSha <> "\0")
                                            : reverse (waFpParts wa)
                                        fp = sha256Hex manifestBs
                                    if not buildTree
                                      then pure $ Right RepoSnapInternal
                                        { rsiCanonDir      = canonDir
                                        , rsiHeadSha       = headSha
                                        , rsiHeadTreeSha   = headTreeSha
                                        , rsiFingerprint   = fp
                                        , rsiTreeSha       = Nothing
                                        , rsiIsKbuild      = isKbuild
                                        , rsiTrackedCount  = length entryPairs
                                        , rsiSnapshotFiles = []
                                        , rsiSnapshotOmit  = []
                                        }
                                      else do
                                        eTree <- buildPrivateTree canonDir (reverse (waIdxItems wa))
                                        pure $ case eTree of
                                          Left err -> Left err
                                          Right treeSha -> Right RepoSnapInternal
                                            { rsiCanonDir      = canonDir
                                            , rsiHeadSha       = headSha
                                            , rsiHeadTreeSha   = headTreeSha
                                            , rsiFingerprint   = fp
                                            , rsiTreeSha       = Just treeSha
                                            , rsiIsKbuild      = isKbuild
                                            , rsiTrackedCount  = length entryPairs
                                            , rsiSnapshotFiles = reverse (waSnapFiles wa)
                                            , rsiSnapshotOmit  = reverse (waSnapOmit wa)
                                            }

walkEntriesAt
  :: FilePath
  -> Bool
  -> Int
  -> WalkAcc
  -> [(Text, Text)]   -- ^ @(diskRelFromCloneRoot, treeRelFromPkgDir)@
  -> IO (Either Text WalkAcc)
walkEntriesAt _ _ _ acc [] = pure (Right acc)
walkEntriesAt canonDir buildTree remaining acc ((diskRelTxt, relTxt) : rest) =
  case (validateTrackedRelPath diskRelTxt, validateTrackedRelPath relTxt) of
    (Left err, _) -> pure (Left err)
    (_, Left err) -> pure (Left err)
    (Right parts, Right _) -> do
      eParents <- checkParentDirs canonDir parts
      case eParents of
        Left err -> pure (Left err)
        Right parentsExist -> do
          let fullPath = foldl (</>) canonDir parts
          eSt <- try @IOException (getSymbolicLinkStatus fullPath)
          case eSt of
            Left err
              | isDoesNotExistError err ->
                  let recBs = encodeSnapRecord "M" "" relTxt 0 ""
                      acc'  = acc { waFpParts = recBs : waFpParts acc }
                  in walkEntriesAt canonDir buildTree remaining acc' rest
              | otherwise ->
                  pure (Left ("cannot stat tracked file '" <> diskRelTxt <> "': " <> T.pack (displayException err)))
            Right st
              | not parentsExist ->
                  pure (Left ("TOCTOU parent directory race detected for: " <> diskRelTxt))
              | isSymbolicLink st -> do
                  eTarget <- try @IOException (readSymbolicLink fullPath)
                  case eTarget of
                    Left err ->
                      pure (Left ("readlink failed on '" <> diskRelTxt <> "': " <> T.pack (displayException err)))
                    Right linkTarget -> do
                      let linkBs = TE.encodeUtf8 (T.pack linkTarget)
                          sz     = BS.length linkBs
                      if sz > remaining
                        then pure (Left ("repository exceeds maximum review byte budget (" <> T.pack (show maxReviewTrackedBytes) <> " bytes)"))
                        else do
                          let h     = sha256Hex linkBs
                              recBs = encodeSnapRecord "L" "120000" relTxt sz h
                          eIdx <- maybeHashBlob canonDir buildTree "120000" relTxt linkBs
                          case eIdx of
                            Left err -> pure (Left err)
                            Right mItem ->
                              let acc' = recordCapturedFile buildTree "120000" relTxt linkBs h recBs mItem acc
                              in walkEntriesAt canonDir buildTree (remaining - sz) acc' rest
              | isRegularFile st -> do
                  eFile <- readRegularFileSafe fullPath diskRelTxt remaining
                  case eFile of
                    Left err -> pure (Left err)
                    Right (isExec, bs) -> do
                      let modeTxt = if isExec then "100755" else "100644"
                          sz      = BS.length bs
                          h       = sha256Hex bs
                          recBs   = encodeSnapRecord "F" modeTxt relTxt sz h
                      eIdx <- maybeHashBlob canonDir buildTree modeTxt relTxt bs
                      case eIdx of
                        Left err -> pure (Left err)
                        Right mItem ->
                          let acc' = recordCapturedFile buildTree modeTxt relTxt bs h recBs mItem acc
                          in walkEntriesAt canonDir buildTree (remaining - sz) acc' rest
              | otherwise ->
                  pure (Left ("refusing non-regular tracked file (FIFO/socket/device/dir): " <> diskRelTxt))

recordCapturedFile
  :: Bool
  -> Text
  -> Text
  -> ByteString
  -> Text
  -> ByteString
  -> Maybe (Text, Text, Text)
  -> WalkAcc
  -> WalkAcc
recordCapturedFile buildTree modeTxt relTxt bs h recBs mItem acc =
  let baseAcc = acc
        { waFpParts  = recBs : waFpParts acc
        , waIdxItems = maybe (waIdxItems acc) (: waIdxItems acc) mItem
        }
  in if not buildTree
       then baseAcc
       else
         let sz = BS.length bs
         in if sz <= maxSnapshotBlobBytes && sz <= waSnapBudget acc
              then baseAcc
                { waSnapFiles  = SnapshotFile relTxt modeTxt bs h : waSnapFiles acc
                , waSnapBudget = waSnapBudget acc - sz
                }
              else baseAcc
                { waSnapOmit = SnapshotOmitted relTxt sz h : waSnapOmit acc }

encodeSnapRecord :: Text -> Text -> Text -> Int -> Text -> ByteString
encodeSnapRecord kind modeTxt relTxt byteLen bodyHash =
  let pathBs = TE.encodeUtf8 relTxt
  in TE.encodeUtf8 $
       kind <> "\0" <> modeTxt <> "\0"
         <> T.pack (show (BS.length pathBs)) <> ":" <> relTxt <> "\0"
         <> T.pack (show byteLen) <> ":" <> bodyHash <> "\0"

maybeHashBlob
  :: FilePath
  -> Bool
  -> Text
  -> Text
  -> ByteString
  -> IO (Either Text (Maybe (Text, Text, Text)))
maybeHashBlob _ False _ _ _ = pure (Right Nothing)
maybeHashBlob canonDir True modeTxt relTxt contentBs = do
  eOut <- safeReviewGit canonDir Nothing contentBs ["hash-object", "-w", "--stdin"]
  pure $ do
    outBs <- eOut
    let oid = T.strip (TE.decodeUtf8Lenient outBs)
    if isValidGitSha oid
      then Right (Just (modeTxt, oid, relTxt))
      else Left ("invalid blob SHA from git hash-object: " <> oid)

buildPrivateTree :: FilePath -> [(Text, Text, Text)] -> IO (Either Text Text)
buildPrivateTree _ [] = pure (Right emptyTreeSha)
buildPrivateTree canonDir items =
  withPrivateTempDir "maur-review-idx" $ \tmpDir -> do
    let idxFile = tmpDir </> "index"
        payload = BS.concat
          [ TE.encodeUtf8 (m <> " " <> oid <> "\t" <> p) <> BS.singleton 0
          | (m, oid, p) <- items
          ]
    eUpd <- safeReviewGit canonDir (Just idxFile) payload ["update-index", "-z", "--index-info"]
    case eUpd of
      Left err -> pure (Left err)
      Right _  -> do
        eTree <- safeReviewGit canonDir (Just idxFile) BS.empty ["write-tree"]
        pure $ do
          treeBs <- eTree
          let treeSha = T.strip (TE.decodeUtf8Lenient treeBs)
          if isValidGitSha treeSha
            then Right treeSha
            else Left ("invalid tree SHA from git write-tree: " <> treeSha)

snapshotPackageReview :: MaurConfig -> Text -> FilePath -> IO (Either Text ReviewSnapshot)
snapshotPackageReview cfg pkgBase workDir = do
  mPrev <- readReviewedCommit cfg pkgBase
  eSnap <- snapshotRepo workDir False
  pure $ case eSnap of
    Left err -> Left err
    Right s  -> Right ReviewSnapshot
      { rsBase        = pkgBase
      , rsOrigDir     = workDir
      , rsCanonDir    = rsiCanonDir s
      , rsPkgDir      = ""
      , rsHeadSha     = rsiHeadSha s
      , rsHeadTreeSha = rsiHeadTreeSha s
      , rsPrevSeen    = mPrev
      , rsFingerprint = rsiFingerprint s
      }

-- ---------------------------------------------------------------------------
-- Transaction-wide batch review preparation & approve-only ledger.git commit

prepareBatchReview :: MaurConfig -> [(Text, FilePath)] -> IO (Either Text PreparedBatchReview)
prepareBatchReview cfg = prepareBatchReviewWithSince cfg Nothing

prepareBatchReviewWithSince
  :: MaurConfig
  -> Maybe Text
  -> [(Text, FilePath)]
  -> IO (Either Text PreparedBatchReview)
prepareBatchReviewWithSince cfg mSince rawPairs =
  prepareBatchReviewTargetsWithSince cfg mSince
    [ ReviewTarget base dir "" defaultAurProvenance
    | (base, dir) <- rawPairs
    ]

-- | Generalized monorepo-safe Checkpoint 1 batch review preparation.
-- Supports sibling packages from the same monorepo clone by deduplicating
-- @(canonCloneRoot, pkgDir)@ and scoping @HEAD:\<pkgDir\>^{tree}@, diffs, and
-- recipe loading strictly to @pkgDir@.
prepareBatchReviewTargetsWithSince
  :: MaurConfig
  -> Maybe Text
  -> [ReviewTarget]
  -> IO (Either Text PreparedBatchReview)
prepareBatchReviewTargetsWithSince cfg mSince rawTargets = do
  let sortedTargets = sortOn rtKey rawTargets
  if hasDuplicates (map rtKey sortedTargets)
    then pure (Left "duplicate package key in batch review")
    else go Set.empty [] [] sortedTargets
  where
    hasDuplicates []       = False
    hasDuplicates [_]      = False
    hasDuplicates (x:y:xs) = x == y || hasDuplicates (y:xs)

    resolveSinceRev canonDir rev
      | T.null (T.strip rev) || "-" `T.isPrefixOf` T.strip rev =
          pure (Left ("invalid --since revision: " <> rev))
      | otherwise = do
          eOut <- safeReviewGit canonDir Nothing BS.empty ["rev-parse", "--verify", T.unpack (T.strip rev) <> "^{commit}"]
          pure $ do
            outBs <- eOut
            let sha = T.toLower (T.strip (TE.decodeUtf8Lenient outBs))
            if isValidGitSha sha
              then Right sha
              else Left ("invalid resolved --since commit SHA: " <> sha)

    go _ snapAcc itemAcc [] = do
      let snaps = reverse snapAcc
          items = reverse itemAcc
          hasCh = any rbiChanged items
      pure (Right (PreparedBatchReview snaps items hasCh))
    go seenDirs snapAcc itemAcc (rt : rest) = do
      let base = rtKey rt
          dir  = rtCloneDir rt
          prov = rtProvenance rt
      case normalizePkgDir True (rtPkgDir rt) of
        Left err -> pure (Left ("invalid pkg_dir for " <> base <> ": " <> err))
        Right pkgDir -> do
          mPrev <- readReviewedCommit cfg base
          ePre <- snapshotRepoAt dir pkgDir True
          case ePre of
            Left err -> pure (Left ("review snapshot failed for " <> base <> ": " <> err))
            Right pre ->
              let seenKey = (rsiCanonDir pre, pkgDir)
              in if Set.member seenKey seenDirs
                then pure (Left ("duplicate canonical repository/subdir in batch review: " <> T.pack (rsiCanonDir pre) <> (if T.null pkgDir then "" else "//" <> pkgDir)))
                else case rsiTreeSha pre of
                  Nothing -> pure (Left ("internal error: missing private tree snapshot for " <> base))
                  Just treeSha -> do
                    eEffectivePrev <- case mSince of
                      Just rev -> fmap Just <$> resolveSinceRev (rsiCanonDir pre) rev
                      Nothing  -> pure (Right (if cfgForceReview cfg then Nothing else mPrev))
                    case eEffectivePrev of
                      Left err -> pure (Left ("review --since failed for " <> base <> ": " <> err))
                      Right effectivePrev -> do
                        let dirtyTree = treeSha /= rsiHeadTreeSha pre
                            isUnchanged = case (mSince, effectivePrev) of
                              (Just _, _) -> False
                              (Nothing, Just prevSha) -> prevSha == rsiHeadSha pre && not dirtyTree
                              (Nothing, Nothing)      -> False
                        eDiffAndDelta <-
                          if isUnchanged
                            then pure (Right (BS.empty, []))
                            else computeBatchItemDiffAt cfg base (rsiCanonDir pre) pkgDir effectivePrev treeSha
                        case eDiffAndDelta of
                          Left err -> pure (Left ("review diff failed for " <> base <> ": " <> err))
                          Right (diffBs, depDelta) -> do
                            ePost <- snapshotRepoAt (rsiCanonDir pre) pkgDir False
                            case ePost of
                              Left err -> pure (Left ("post-prepare snapshot failed for " <> base <> ": " <> err))
                              Right post
                                | rsiHeadSha post /= rsiHeadSha pre || rsiFingerprint post /= rsiFingerprint pre ->
                                    pure (Left ("TOCTOU modification detected during review preparation for " <> base))
                                | otherwise -> do
                                    let diffSha = if isUnchanged then "" else sha256Hex diffBs
                                        recipeSubDir =
                                          if T.null pkgDir
                                            then rsiCanonDir pre
                                            else rsiCanonDir pre </> T.unpack pkgDir
                                    cachedAtts <- if T.null diffSha
                                      then pure []
                                      else findCachedAttestations cfg base diffSha
                                    chainSum <- queryChainSummary cfg base
                                    (mPlanKl, mPlanSha, stepShas, planDelta) <-
                                      if isUnchanged
                                        then pure (Nothing, Nothing, Map.empty, [])
                                        else do
                                          mRecipe  <- either (const Nothing) Just <$> loadRecipeDir recipeSubDir
                                          pkgCfg0  <- either (const cfg) id <$> applyPkgCaps cfg base
                                          optPaths <- resolveRecipeOptPrefixes pkgCfg0 mRecipe
                                          let pkgCfg = withAutoOptPaths optPaths pkgCfg0
                                          compiled <- compileBuildPlan pkgCfg base recipeSubDir mRecipe False False
                                          mOldPlan <- readLedgerPlanKl cfg base
                                          let pDelta = diffCompiledPlans mOldPlan compiled
                                              sShas  = Map.fromList [(bsName s, bsSha256 s) | s <- cbpSteps compiled]
                                          pure (Just (cbpPlanKl compiled), Just (cbpPlanSha256 compiled), sShas, pDelta)
                                    let snap = ReviewSnapshot
                                          { rsBase        = base
                                          , rsOrigDir     = dir
                                          , rsCanonDir    = rsiCanonDir pre
                                          , rsPkgDir      = pkgDir
                                          , rsHeadSha     = rsiHeadSha pre
                                          , rsHeadTreeSha = rsiHeadTreeSha pre
                                          , rsPrevSeen    = mPrev
                                          , rsFingerprint = rsiFingerprint pre
                                          }
                                        item = ReviewBatchItem
                                          { rbiBase               = base
                                          , rbiPkgDir             = pkgDir
                                          , rbiKind               = if rsiIsKbuild pre then "KBUILD.kl" else "PKGBUILD"
                                          , rbiHeadSha            = rsiHeadSha pre
                                          , rbiPrevSha            = effectivePrev
                                          , rbiChanged            = not isUnchanged
                                          , rbiDirtyWorktree      = dirtyTree
                                          , rbiDepDelta           = depDelta
                                          , rbiPlanKl             = mPlanKl
                                          , rbiPlanSha256         = mPlanSha
                                          , rbiStepHashes         = stepShas
                                          , rbiPlanDelta          = planDelta
                                          , rbiDiffBytes          = diffBs
                                          , rbiDiffSha256         = diffSha
                                          , rbiTrackedFiles       = rsiTrackedCount pre
                                          , rbiSnapshotFiles      = rsiSnapshotFiles pre
                                          , rbiSnapshotOmitted    = rsiSnapshotOmit pre
                                          , rbiChainSummary       = chainSum
                                          , rbiCachedAttestations = cachedAtts
                                          , rbiProvenance         = prov
                                          }
                                    go (Set.insert seenKey seenDirs) (snap : snapAcc) (item : itemAcc) rest

computeBatchItemDiffAt
  :: MaurConfig
  -> Text
  -> FilePath
  -> Text
  -> Maybe Text
  -> Text
  -> IO (Either Text (ByteString, [Text]))
computeBatchItemDiffAt cfg base canonDir pkgDir mPrev treeSha = do
  startRef <- resolveDiffBaseAt canonDir pkgDir mPrev
  eDiff <- safeReviewGit canonDir Nothing BS.empty
    [ "diff"
    , "--no-ext-diff"
    , "--no-textconv"
    , "--no-renames"
    , "--full-index"
    , "--color=never"
    , T.unpack startRef
    , T.unpack treeSha
    , "--"
    , "."
    , ":(exclude).SRCINFO"
    ]
  case eDiff of
    Left err -> pure (Left err)
    Right diffBs -> do
      mOldSi <- if startRef == emptyTreeSha then pure Nothing else readGitSrcInfo canonDir startRef
      mNewSi <- readGitSrcInfo canonDir treeSha
      let depDelta = case (mOldSi, mNewSi) of
            (Just o, Just n) -> map T.strip (computeSrcInfoDepDelta (cfgArch cfg) o n)
            (Nothing, Just n) -> map T.strip (computeSrcInfoDepDelta (cfgArch cfg) (emptySrcInfo base) n)
            _ -> []
      pure (Right (diffBs, depDelta))

resolveDiffBaseAt :: FilePath -> Text -> Maybe Text -> IO Text
resolveDiffBaseAt _ _ Nothing = pure emptyTreeSha
resolveDiffBaseAt canonDir pkgDir (Just oldSha)
  | not (isValidGitSha oldSha) = pure emptyTreeSha
  | T.null pkgDir = do
      res <- safeReviewGitExit canonDir Nothing BS.empty ["cat-file", "-e", T.unpack oldSha <> "^{commit}"]
      pure $ case res of
        Right (ExitSuccess, _, _) -> oldSha
        _                         -> emptyTreeSha
  | otherwise = do
      res <- safeReviewGitExit canonDir Nothing BS.empty ["rev-parse", "--verify", T.unpack oldSha <> ":" <> T.unpack pkgDir]
      pure $ case res of
        Right (ExitSuccess, outBs, _) ->
          let sha = T.toLower (T.strip (TE.decodeUtf8Lenient outBs))
          in if isValidGitSha sha then sha else emptyTreeSha
        _ -> emptyTreeSha

-- | Populate a clean isolated build worktree (@$XDG_CACHE_HOME/maur/work/\<sourceKey\>@)
-- via hardened @git archive \<approvedCommit\> [-- \<pkgDir\>]@ piped into @bsdtar@,
-- eliminating TOCTOU drift and keeping shared monorepo clones spotless.
materializeWorktree
  :: FilePath   -- ^ Shared git clone root
  -> Text       -- ^ Normalized @pkgDir@ (@""@ for repo root)
  -> Text       -- ^ Approved commit SHA
  -> FilePath   -- ^ Target materialized worktree directory
  -> IO (Either Text ())
materializeWorktree cloneRoot rawPkgDir approvedCommit workDir
  | not (isValidGitSha approvedCommit) =
      pure (Left ("cannot materialize worktree: invalid commit SHA " <> approvedCommit))
  | otherwise = case normalizePkgDir True rawPkgDir of
      Left err -> pure (Left err)
      Right pkgDir -> do
        let archArgs =
              ["archive", "--format=tar", T.unpack approvedCommit]
                ++ [T.unpack pkgDir | not (T.null pkgDir)]
        eTar <- safeReviewGit cloneRoot Nothing BS.empty archArgs
        case eTar of
          Left err -> pure (Left ("git archive failed: " <> err))
          Right tarBs -> do
            ePrep <- try @IOException $ do
              exists <- doesDirectoryExist workDir
              if exists then removeDirectoryRecursive workDir else pure ()
              createDirectoryIfMissing True workDir
            case ePrep of
              Left err -> pure (Left ("failed preparing worktree " <> T.pack workDir <> ": " <> T.pack (displayException err)))
              Right () -> do
                let depth = if T.null pkgDir then 0 else length (T.splitOn "/" pkgDir)
                    stripArgs = ["--strip-components=" <> show depth | depth > 0]
                    cp = (proc "bsdtar" (["-xf", "-", "-C", workDir] ++ stripArgs))
                      { std_in  = CreatePipe
                      , std_out = CreatePipe
                      , std_err = CreatePipe
                      }
                eCreated <- try @IOException (createProcess cp)
                case eCreated of
                  Left err -> pure (Left ("failed executing bsdtar: " <> T.pack (displayException err)))
                  Right (Just hIn, Just hOut, Just hErr, ph) -> do
                    hSetBinaryMode hIn  True
                    hSetBinaryMode hOut True
                    hSetBinaryMode hErr True
                    inDone <- newEmptyMVar
                    errVar <- newEmptyMVar
                    void $ forkIO $ do
                      _ <- try @IOException (BS.hPut hIn tarBs >> hClose hIn)
                      putMVar inDone ()
                    void $ forkIO $ do
                      _ <- try @IOException (BS.hGetContents hOut >> hClose hOut)
                      pure ()
                    void $ forkIO $ do
                      eErr <- try @IOException (BS.hGetContents hErr)
                      void (try @IOException (hClose hErr))
                      putMVar errVar eErr
                    takeMVar inDone
                    eErr <- takeMVar errVar
                    ec <- waitForProcess ph
                    pure $ case ec of
                      ExitSuccess -> Right ()
                      ExitFailure c ->
                        Left ("bsdtar materialize failed (exit " <> T.pack (show c) <> "): "
                          <> either (const "") (T.strip . TE.decodeUtf8Lenient) eErr)
                  Right (_, _, _, ph) -> do
                    void (try @IOException (terminateProcess ph))
                    void (try @IOException (waitForProcess ph))
                    pure (Left "bsdtar missing stdio pipes")

-- ---------------------------------------------------------------------------
-- Native external reviewer runner (zero shell, zero Python, O(1) ledger dedup)

-- | Parse JSON emitted by an external diff reviewer: supports both native
-- @maur.attest/v1@ and @aur-diff-check --format=json@ (verifying @diff_sha256@).
parseExternalReviewerJson
  :: Text -- ^ Reviewer label (e.g. @"aur-diff-check"@)
  -> Text -- ^ pkgBase
  -> Text -- ^ Expected diff SHA-256
  -> Text -- ^ Raw stdout JSON
  -> ReviewAttestation
parseExternalReviewerJson label base expectedSha rawOut =
  case parseJson (T.strip rawOut) of
    Left _ ->
      mkUnchecked label base expectedSha "external reviewer emitted non-JSON output"
    Right v ->
      case parseAttestationVal v of
        Just att ->
          if raDiffSha256 att /= expectedSha
            then mkUnchecked label base expectedSha "diff_sha256 mismatch between maur and reviewer"
            else att { raHook = if T.null (raHook att) then label else raHook att }
        Nothing ->
          -- aur-diff-check --format=json format
          let st = fromMaybe "not_checked" (jField "status" v >>= jStr)
              gotSha = jField "diff_sha256" v >>= jStr
              errTxt = case jField "error" v >>= jStr of
                Just e  -> Just e
                Nothing -> jField "reason" v >>= jStr
          in if st /= "checked"
               then mkUnchecked label base expectedSha (fromMaybe ("reviewer status: " <> st) errTxt)
               else case gotSha of
                 Just s | s /= expectedSha ->
                   mkUnchecked label base expectedSha "diff_sha256 mismatch between maur and aur-diff-check"
                 _ ->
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
                       mVerdict = case jField "decision" v >>= jStr of
                         Just d  -> Just d
                         Nothing -> jField "verdict" v >>= jStr
                   in ReviewAttestation
                        { raHook          = label
                        , raBase          = base
                        , raDiffSha256    = expectedSha
                        , raStatus        = "checked"
                        , raVerdict       = mVerdict
                        , raModel         = jField "model" v >>= jStr
                        , raPromptVersion = jField "prompt_version" v >>= jStr
                        , raResponseId    = jField "response_id" v >>= jStr
                        , raProbabilities = probs
                        , raConfidence    = mConf
                        , raWarnings      = warns
                        , raReason        = Nothing
                        , raCached        = False
                        }

mkUnchecked :: Text -> Text -> Text -> Text -> ReviewAttestation
mkUnchecked label base sha reason = ReviewAttestation
  { raHook          = label
  , raBase          = base
  , raDiffSha256    = sha
  , raStatus        = "not_checked"
  , raVerdict       = Nothing
  , raModel         = Nothing
  , raPromptVersion = Nothing
  , raResponseId    = Nothing
  , raProbabilities = Map.empty
  , raConfidence    = Nothing
  , raWarnings      = []
  , raReason        = Just reason
  , raCached        = False
  }

-- | Run all external reviewers declared in @config.kl@ (@reviewer@/@reviewers@)
-- against one changed 'ReviewBatchItem', reusing O(1) cached ledger attestations
-- when @(diff_sha256, model)@ matches.
runExternalReviewers :: MaurConfig -> ReviewBatchItem -> IO [ReviewAttestation]
runExternalReviewers cfg item
  | not (rbiChanged item) || BS.null (rbiDiffBytes item) = pure []
  | otherwise = mapM runOne (cfgReviewers cfg)
  where
    base    = rbiBase item
    diffSha = rbiDiffSha256 item

    extractModelFlag [] = Nothing
    extractModelFlag ("--model" : m : _) = Just m
    extractModelFlag (a : rest)
      | Just m <- T.stripPrefix "--model=" a = Just m
      | otherwise = extractModelFlag rest

    runOne [] = pure (mkUnchecked "reviewer" base diffSha "empty reviewer command")
    runOne (exeTxt : rawArgs) = do
      let exe   = T.unpack exeTxt
          label = T.pack (takeFileName exe)
          mMod  = extractModelFlag rawArgs
          cachedHit =
            [ c { raHook = label, raBase = base, raDiffSha256 = diffSha, raCached = True }
            | c <- rbiCachedAttestations item
            , raStatus c == "checked"
            , raDiffSha256 c == diffSha
            , case mMod of
                Nothing -> True
                Just m  -> raModel c == Just m || maybe False (m `T.isPrefixOf`) (raModel c)
            ]
      case cachedHit of
        (hit : _) -> pure hit
        [] -> do
          let hasLabel = any (\a -> a == "--label" || "--label=" `T.isPrefixOf` a) rawArgs
              args =
                if label == "aur-diff-check" && not hasLabel
                  then map T.unpack rawArgs ++ ["--label", T.unpack base]
                  else map T.unpack rawArgs
          baseEnv <- getEnvironment
          let prov = rbiProvenance item
              optEnv k = maybe [] (\v -> [(k, T.unpack v)])
              revEnv =
                [ ("MAUR_REVIEW_BASE", T.unpack base)
                , ("MAUR_DIFF_SHA256", T.unpack diffSha)
                , ("MAUR_REVIEW_KIND", T.unpack (rbiKind item))
                , ("MAUR_SOURCE_KIND", T.unpack (rpSourceKind prov))
                , ("MAUR_PKG_DIR",     T.unpack (rbiPkgDir item))
                , ("MAUR_OPERATION",   T.unpack (rpOperation prov))
                ]
                ++ optEnv "MAUR_REPO_DID" (rpRepoDid prov)
                ++ optEnv "MAUR_KNOT_HOST" (rpKnotHost prov)
                ++ optEnv "MAUR_OWNER_DID" (rpOwnerDid prov)
                ++ optEnv "MAUR_PROVENANCE_CLAIM" (rpProvenanceClaim prov)
                ++ baseEnv
              cp = (proc exe args)
                { std_in  = CreatePipe
                , std_out = CreatePipe
                , std_err = CreatePipe
                , env     = Just revEnv
                }
          eCreated <- try @IOException (createProcess cp)
          case eCreated of
            Left err ->
              pure (mkUnchecked label base diffSha ("cannot execute " <> label <> ": " <> T.pack (displayException err)))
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
                  _ <- try @IOException (BS.hPut hIn (rbiDiffBytes item) >> hClose hIn)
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
                let outTxt = either (const "") TE.decodeUtf8Lenient eOut
                    errTxt = either (const "") (T.strip . TE.decodeUtf8Lenient) eErr
                pure $ case ec of
                  ExitSuccess ->
                    parseExternalReviewerJson label base diffSha outTxt
                  ExitFailure c ->
                    let parsed = parseExternalReviewerJson label base diffSha outTxt
                    in if raStatus parsed == "not_checked" && not (T.null (T.strip outTxt))
                         then parsed
                         else mkUnchecked label base diffSha
                                (if T.null errTxt then label <> " exited with code " <> T.pack (show c) else errTxt)
            Right (_, _, _, ph) -> do
              void (try @IOException (terminateProcess ph))
              void (try @IOException (waitForProcess ph))
              pure (mkUnchecked label base diffSha "reviewer process missing stdio pipes")

-- ---------------------------------------------------------------------------
-- Native unified batch review rendering & fail-closed 3-tier prompt

-- | Compute the fail-closed confirmation tier for a batch review:
-- * Any @not_checked@ reviewer result -> 'TierProceedUnchecked'
-- * All changed diffs checked with @nothing > 50%@ AND zero @plan_delta@
--   capability widenings AND zero provenance/switch/owner/knot risks -> 'TierDefaultYes'
-- * Otherwise -> 'TierDefaultNo'
determineBatchPromptTier
  :: [ReviewBatchItem]
  -> Map Text [ReviewAttestation]
  -> BatchPromptTier
determineBatchPromptTier items attsByBase =
  let changed         = filter rbiChanged items
      changedWithDiff = [it | it <- changed, not (BS.null (rbiDiffBytes it))]
      anyCapWide      = any (hasPlanCapWidening . rbiPlanDelta) changed
      anyProvRisk     = any itemHasProvenanceRisk changed
      states          = map classifyItem changedWithDiff
  in if any (== ItemNotChecked) states
       then TierProceedUnchecked
       else if not (null changedWithDiff)
              && all (== ItemHighConfidence) states
              && not anyCapWide
              && not anyProvRisk
         then TierDefaultYes
         else TierDefaultNo
  where
    classifyItem it =
      let atts    = Map.findWithDefault [] (rbiBase it) attsByBase
          checked = [a | a <- atts, raStatus a == "checked"]
          failed  = [a | a <- atts, raStatus a == "not_checked"]
      in case reverse checked of
           (best : _) ->
             let pNothing = Map.findWithDefault 0.0 "no_obvious_red_flags" (raProbabilities best)
             in if pNothing > 0.5 then ItemHighConfidence else ItemLowOrManual
           []
             | not (null failed) -> ItemNotChecked
             | otherwise         -> ItemLowOrManual

itemHasProvenanceRisk :: ReviewBatchItem -> Bool
itemHasProvenanceRisk it =
  let prov = rbiProvenance it
      cs   = rbiChainSummary it
      unverifiedTangled =
        rpSourceKind prov == "tangled" && rpProvenanceClaim prov /= Just "verified"
      riskyOp =
        rpOperation prov `elem` ["provider_switch", "branch_switch", "provenance_drift"]
      ownerChanged = case (csLastOwnerDid cs, rpOwnerDid prov) of
        (Just prevO, Just curO) -> prevO /= curO
        _                       -> False
      knotChanged = case (csLastKnotHost cs, rpKnotHost prov) of
        (Just prevK, Just curK) -> prevK /= curK
        _                       -> False
  in unverifiedTangled || riskyOp || ownerChanged || knotChanged

data ItemClass = ItemHighConfidence | ItemLowOrManual | ItemNotChecked
  deriving (Eq)

renderBatchReviewDoc
  :: Bool
  -> [ReviewBatchItem]
  -> Map Text [ReviewAttestation]
  -> (Text, [Text])
renderBatchReviewDoc useColor items attsByBase =
  let changed = filter rbiChanged items
      (chunks, rows) = unzip (map renderOne changed)
      docTxt = T.unlines (concat chunks)
      summaryLines =
        if not (null rows) && any (\(_, _, _, _, st) -> st /= "manual") rows
          then
            [ paint "1" "--- Review summary ---"
            , "  " <> padRight 24 "PACKAGE BASE" <> " " <> padLeft 7 "SUSP" <> " " <> padLeft 7 "MANUAL" <> " " <> padLeft 8 "NOTHING" <> "  STATUS"
            ] ++
            [ "  " <> padRight 24 (sanitizeTerminalText b) <> " " <> padLeft 7 s <> " " <> padLeft 7 m <> " " <> padLeft 8 n <> "  " <> st
            | (b, s, m, n, st) <- rows
            ]
          else []
  in (docTxt, summaryLines)
  where
    paint code s = if useColor then "\ESC[" <> code <> "m" <> s <> "\ESC[0m" else s
    pct v = T.pack (showFFloat (Just 1) (v * 100.0) "%")
    padRight w s = s <> T.replicate (max 0 (w - T.length s)) " "
    padLeft  w s = T.replicate (max 0 (w - T.length s)) " " <> s

    renderOne it =
      let base = rbiBase it
          cs   = rbiChainSummary it
          atts = Map.findWithDefault [] base attsByBase
          checked = [a | a <- atts, raStatus a == "checked"]
          failed  = [a | a <- atts, raStatus a == "not_checked"]
          hdr = paint "1;36" ("=== " <> sanitizeTerminalText base <> " (" <> sanitizeTerminalText (rbiKind it) <> ") @ " <> T.take 12 (rbiHeadSha it) <> " ===")
          prov = rbiProvenance it
          provLs =
            if rpSourceKind prov /= "tangled"
              then []
              else
                let ownerDisp = fromMaybe (fromMaybe "?" (rpOwnerDid prov)) (rpOwnerHandle prov)
                    slugDisp  = fromMaybe "?" (rpSlug prov)
                    dirDisp   = if T.null (rbiPkgDir it) then "" else "//" <> rbiPkgDir it
                    claimDisp = fromMaybe "unverified" (rpProvenanceClaim prov)
                    claimCol  = if claimDisp == "verified" then "32" else "1;33"
                    baseLine  = "  " <> paint "36" ("[tangled] " <> sanitizeTerminalText (ownerDisp <> "/" <> slugDisp <> dirDisp)
                                  <> " (" <> sanitizeTerminalText (fromMaybe "?" (rpRepoDid prov)) <> " on " <> sanitizeTerminalText (fromMaybe "?" (rpKnotHost prov)) <> ")")
                                  <> "  claim=" <> paint claimCol (sanitizeTerminalText claimDisp)
                    warnLines =
                      [ "  " <> paint "1;33" ("! provenance risk: " <> w)
                      | w <-
                          [ "unverified ownership claim (" <> claimDisp <> ")" | claimDisp /= "verified" ]
                          ++ [ "operation: " <> rpOperation prov | rpOperation prov `elem` ["provider_switch", "branch_switch"] ]
                          ++ [ "owner_did changed since last approval"
                             | Just po <- [csLastOwnerDid cs], Just co <- [rpOwnerDid prov], po /= co ]
                          ++ [ "knot_host changed since last approval"
                             | Just pk <- [csLastKnotHost cs], Just ck <- [rpKnotHost prov], pk /= ck ]
                      ]
                in baseLine : warnLines
          chainCont = case csLastUpstreamCommit cs of
            Nothing -> True
            Just lc -> rbiPrevSha it == Just lc
          chainLs =
            if csChainLength cs <= 0
              then []
              else
                let mainL =
                      if not chainCont
                        then "  " <> paint "1;33" ("[ledger] CHAIN BREAK (" <> T.pack (show (csChainLength cs)) <> " prior approval(s); inspect maur review --from-anchor " <> sanitizeTerminalText base <> ")")
                        else "  " <> paint "36" ("[ledger] chain intact (" <> T.pack (show (csChainLength cs)) <> " prior approval(s)" <> (if csHasAnchor cs then ", anchored" else "") <> ")")
                    riskLs = ["  " <> paint "33" ("  chain note: " <> sanitizeTerminalText n) | n <- csRecentRisk cs]
                in mainL : riskLs
          hasDiff = not (BS.null (rbiDiffBytes it))
          (attLs, row) =
            if not hasDiff
              then ([], (base, "-", "-", "-", "metadata-only"))
              else case reverse checked of
                (best : _) ->
                  let pN = Map.findWithDefault 0.0 "no_obvious_red_flags" (raProbabilities best)
                      pM = Map.findWithDefault 0.0 "needs_manual_review" (raProbabilities best)
                      pS = Map.findWithDefault 0.0 "suspicious_behavior" (raProbabilities best)
                      ctag = if raCached best then " [cached]" else ""
                      mtag = maybe "" (\m -> " (" <> sanitizeTerminalText m <> ")") (raModel best)
                      badge =
                        "  [" <> sanitizeTerminalText (raHook best) <> "] "
                          <> paint "32" ("nothing: " <> pct pN) <> "  "
                          <> paint "33" ("manual: " <> pct pM) <> "  "
                          <> paint "31" ("suspicious: " <> pct pS)
                          <> mtag <> ctag
                      wLs = ["  " <> paint "33" ("warning: " <> sanitizeTerminalText w) | w <- raWarnings best]
                  in (badge : wLs, (base, pct pS, pct pM, pct pN, "checked" <> ctag))
                [] -> case reverse failed of
                  (bad : _) ->
                    let rsn = sanitizeTerminalText (fromMaybe "assessment failed" (raReason bad))
                        l   = "  " <> paint "1;33" ("[" <> sanitizeTerminalText (raHook bad) <> "] NOT CHECKED: " <> rsn)
                    in ([l], (base, "-", "-", "-", "NOT CHECKED"))
                  [] -> ([], (base, "-", "-", "-", "manual"))
          depLs =
            [ let sd = sanitizeTerminalText d
              in if "+" `T.isPrefixOf` sd then "  " <> paint "32" sd
                 else if "-" `T.isPrefixOf` sd then "  " <> paint "31" sd
                 else "  " <> sd
            | d <- rbiDepDelta it
            ]
          planLs =
            if null (rbiPlanDelta it)
              then []
              else ("  " <> paint "1;33" "--- Capability / plan.kl delta ---")
                : [ let sp = sanitizeTerminalText pd
                    in if "+" `T.isPrefixOf` sp then "  " <> paint "1;33" sp
                       else if "-" `T.isPrefixOf` sp then "  " <> paint "32" sp
                       else "  " <> paint "36" sp
                  | pd <- rbiPlanDelta it
                  ]
          diffLs =
            if not hasDiff
              then ["  (no changes outside .SRCINFO)"]
              else
                let rawTxt = TE.decodeUtf8Lenient (rbiDiffBytes it)
                in T.lines (if useColor then colorizeDiff rawTxt else sanitizeTerminalText rawTxt)
      in ([hdr] ++ provLs ++ chainLs ++ attLs ++ depLs ++ planLs ++ diffLs ++ [""], row)

-- | Display the unified batch diff + reviewer scores + @plan_delta@ in the
-- user's pager and run the fail-closed 3-tier approval prompt.
-- Returns 'True' ONLY on explicit human approval.
promptBatchReview
  :: MaurConfig
  -> PreparedBatchReview
  -> Map Text [ReviewAttestation]
  -> IO Bool
promptBatchReview cfg pbr attsByBase = do
  isTtyOut <- hIsTerminalDevice stdout
  isTtyIn  <- hIsTerminalDevice stdin
  let useColor   = shouldUseColor (cfgColor cfg) isTtyOut
      changed    = filter rbiChanged (pbrItems pbr)
      basesLabel = T.unwords (map rbiBase changed)
      (docTxt, summaryLs) = renderBatchReviewDoc useColor changed attsByBase
      tier       = determineBatchPromptTier changed attsByBase
      anyCapWide = any (hasPlanCapWidening . rbiPlanDelta) changed
      showView   = displayInPagerWith (cfgPager cfg) docTxt
  showView
  mapM_ TIO.putStrLn summaryLs
  if anyCapWide || any itemHasProvenanceRisk changed
    then TIO.putStrLn "  Note: capability widening or provenance/switch risk detected; defaulting to No."
    else pure ()
  if not isTtyIn
    then pure False
    else askLoop basesLabel tier showView
  where
    askLoop basesLabel tier showView = do
      let promptTxt = case tier of
            TierProceedUnchecked ->
              "Package(s) NOT CHECKED. Type 'proceed unchecked' to approve, d to re-view, or Enter to abort: "
            TierDefaultYes ->
              "Approve batch [" <> basesLabel <> "]? [Y/n/d(iff)] "
            TierDefaultNo ->
              "Approve batch [" <> basesLabel <> "]? [y/N/d(iff)] "
      TIO.putStr promptTxt
      hFlush stdout
      eof <- hIsEOF stdin
      if eof
        then TIO.putStrLn "" >> pure False
        else do
          ans <- T.toLower . T.strip <$> TIO.getLine
          case ans of
            "d"    -> showView >> askLoop basesLabel tier showView
            "diff" -> showView >> askLoop basesLabel tier showView
            _ -> case tier of
              TierProceedUnchecked -> pure (ans == "proceed unchecked")
              TierDefaultYes       -> pure (ans `elem` ["", "y", "yes"])
              TierDefaultNo        -> pure (ans `elem` ["y", "yes"])

-- | Commit one approved review packet per changed package onto
-- @refs/heads/pkg/\<base\>@ in @ledger.git@ (approve-only: never called on
-- rejections, aborts, tampering, or @--since@ replays).
recordBatchLedger
  :: MaurConfig
  -> Text                       -- ^ Mode label (@"batch"@ or @"interactive"@)
  -> PreparedBatchReview
  -> Map Text [ReviewAttestation]
  -> IO (Either Text ())
recordBatchLedger cfg modeLabel pbr attsByBase =
  go (filter rbiChanged (pbrItems pbr))
  where
    snapByBase = Map.fromList [(rsBase s, s) | s <- pbrSnapshots pbr]

    go [] = pure (Right ())
    go (it : rest) =
      case Map.lookup (rbiBase it) snapByBase of
        Nothing -> go rest
        Just snap -> do
          let inp = LedgerCommitInput
                { lciBase            = rbiBase it
                , lciKind            = rbiKind it
                , lciMode            = modeLabel
                , lciFromCommit      = rbiPrevSha it
                , lciToCommit        = rbiHeadSha it
                , lciToTreeSha256    = rsFingerprint snap
                , lciDirtyWorktree   = rbiDirtyWorktree it
                , lciDiffBytes       = rbiDiffBytes it
                , lciDiffSha256      = rbiDiffSha256 it
                , lciDepDelta        = rbiDepDelta it
                , lciPlanKl          = rbiPlanKl it
                , lciStepHashes      = rbiStepHashes it
                , lciTrackedFiles    = rbiTrackedFiles it
                , lciSnapshotFiles   = rbiSnapshotFiles it
                , lciSnapshotOmitted = rbiSnapshotOmitted it
                , lciAttestations    = Map.findWithDefault [] (rbiBase it) attsByBase
                , lciProvenance      = rbiProvenance it
                }
          eRes <- commitLedgerRecord cfg inp
          case eRes of
            Left err -> pure (Left err)
            Right _  -> go rest

verifyReviewSnapshots :: MaurConfig -> [ReviewSnapshot] -> IO (Either Text ())
verifyReviewSnapshots cfg snaps = go Set.empty snaps
  where
    go _ [] = pure (Right ())
    go seenDirs (s : rest)
      | Set.member (rsCanonDir s, rsPkgDir s) seenDirs =
          pure (Left ("duplicate canonical repository/subdir during verification: " <> T.pack (rsCanonDir s)))
      | otherwise = do
          eCanon <- try @IOException (canonicalizePath (rsOrigDir s))
          case eCanon of
            Left err ->
              pure (Left ("TOCTOU check failed for " <> rsBase s <> " (canonicalize): " <> T.pack (displayException err)))
            Right canonNow
              | canonNow /= rsCanonDir s ->
                  pure (Left ("TOCTOU repository path changed during review for " <> rsBase s))
              | otherwise -> do
                  prevNow <- readReviewedCommit cfg (rsBase s)
                  if prevNow /= rsPrevSeen s
                    then pure (Left ("TOCTOU review state changed externally during review for " <> rsBase s))
                    else do
                      eNow <- snapshotRepoAt (rsCanonDir s) (rsPkgDir s) False
                      case eNow of
                        Left err ->
                          pure (Left ("TOCTOU verification failed for " <> rsBase s <> ": " <> err))
                        Right now
                          | rsiHeadSha now /= rsHeadSha s ->
                              pure (Left ("TOCTOU git HEAD changed during review for " <> rsBase s))
                          | rsiFingerprint now /= rsFingerprint s ->
                              pure (Left ("TOCTOU tracked files modified during review for " <> rsBase s))
                          | otherwise ->
                              go (Set.insert (rsCanonDir s, rsPkgDir s) seenDirs) rest

commitReviewSnapshots :: MaurConfig -> [ReviewSnapshot] -> IO (Either Text ())
commitReviewSnapshots cfg snaps = do
  eVer <- verifyReviewSnapshots cfg snaps
  case eVer of
    Left err -> pure (Left err)
    Right () -> writeAll [] snaps
  where
    writeAll _ [] = pure (Right ())
    writeAll written (s : rest) = do
      eWr <- try @IOException (writeReviewedCommit cfg (rsBase s) (rsHeadSha s))
      case eWr of
        Right () ->
          writeAll ((rsBase s, rsPrevSeen s) : written) rest
        Left err -> do
          rollback written
          pure (Left ("failed writing reviewed marker for " <> rsBase s <> ": " <> T.pack (displayException err)))

    rollback = mapM_ $ \(base, mPrev) ->
      case mPrev of
        Just oldSha -> void (try @IOException (writeReviewedCommit cfg base oldSha))
        Nothing     -> void (try @IOException (removeFile (pkgReviewFile cfg base)))

-- ---------------------------------------------------------------------------
-- Single-package interactive review status

readGitSrcInfo :: FilePath -> Text -> IO (Maybe SrcInfo)
readGitSrcInfo workDir rev = do
  res <- safeReviewGitExit workDir Nothing BS.empty ["show", T.unpack rev <> ":.SRCINFO"]
  case res of
    Right (ExitSuccess, outBs, _) ->
      pure (either (const Nothing) Just (parseSrcInfo (TE.decodeUtf8Lenient outBs)))
    _ -> pure Nothing

computeReviewStatus :: FilePath -> Maybe Text -> IO (Either Text ReviewStatus)
computeReviewStatus workDir mOldSha = do
  eHead <- headCommit workDir
  case eHead of
    Left err     -> pure (Left err)
    Right newSha -> case mOldSha of
      Just oldSha | oldSha == newSha ->
        pure (Right (ReviewClean newSha))
      Just oldSha -> do
        if not (isValidGitSha oldSha)
          then buildInitialReview workDir newSha (Just (forcePushNote oldSha))
          else do
            resStat <- safeReviewGitExit workDir Nothing BS.empty
              [ "diff", "--no-ext-diff", "--no-textconv", "--no-renames", "--color=never"
              , "--stat", T.unpack oldSha, T.unpack newSha, "--", ".", ":(exclude).SRCINFO"
              ]
            resDiff <- safeReviewGitExit workDir Nothing BS.empty
              [ "diff", "--no-ext-diff", "--no-textconv", "--no-renames", "--full-index", "--color=never"
              , T.unpack oldSha, T.unpack newSha, "--", ".", ":(exclude).SRCINFO"
              ]
            case (resStat, resDiff) of
              (Right (ExitSuccess, outStatBs, _), Right (ExitSuccess, outDiffBs, _)) -> do
                mOldSi <- readGitSrcInfo workDir oldSha
                mNewSi <- readGitSrcInfo workDir newSha
                let depHeader = case (mOldSi, mNewSi) of
                      (Just o, Just n) ->
                        case computeSrcInfoDepDelta "x86_64" o n of
                          [] -> ""
                          ls -> "--- Dependency / key delta (.SRCINFO) ---\n" <> T.unlines ls <> "\n"
                      _ -> ""
                    statTxt = TE.decodeUtf8Lenient outStatBs
                    diffTxt = TE.decodeUtf8Lenient outDiffBs
                    bodyTxt
                      | T.null (T.strip diffTxt) =
                          "(no changes outside .SRCINFO between "
                            <> T.take 12 oldSha <> " and " <> T.take 12 newSha <> ")\n"
                      | otherwise =
                          statTxt <> "\n" <> diffTxt
                pure (Right (ReviewChanged oldSha newSha (depHeader <> bodyTxt)))
              _ ->
                buildInitialReview workDir newSha (Just (forcePushNote oldSha))
      Nothing ->
        buildInitialReview workDir newSha Nothing
  where
    forcePushNote oldSha =
      "WARNING: previous reviewed commit "
        <> T.take 12 oldSha
        <> " is missing from git history (force-push); reviewing full repository.\n\n"

buildInitialReview :: FilePath -> Text -> Maybe Text -> IO (Either Text ReviewStatus)
buildInitialReview workDir sha mBanner = do
  eOut <- safeReviewGit workDir Nothing BS.empty ["ls-files", "-z"]
  case eOut of
    Left err -> pure (Left err)
    Right outBs -> do
      let rawPaths = filter (not . BS.null) (BS.split 0 outBs)
          files    = [T.unpack t | p <- rawPaths, let t = TE.decodeUtf8Lenient p, t /= ".SRCINFO"]
      sections <- mapM (renderTrackedFile workDir) files
      let banner  = maybe "" id mBanner
          content = banner <> T.intercalate "\n" sections
      pure (Right (ReviewInitial sha files content))

renderTrackedFile :: FilePath -> FilePath -> IO Text
renderTrackedFile workDir rel = do
  let full = workDir </> rel
      hdr  = "=== " <> T.pack rel <> " ===\n"
  eSt <- try @IOException (getSymbolicLinkStatus full)
  case eSt of
    Left _ -> pure (hdr <> "(unreadable file)\n")
    Right st
      | isSymbolicLink st -> do
          eTgt <- try @IOException (readSymbolicLink full)
          pure $ case eTgt of
            Right tgt -> hdr <> "(symlink -> " <> T.pack tgt <> ")\n"
            Left _    -> hdr <> "(unreadable symlink)\n"
      | not (isRegularFile st) ->
          pure (hdr <> "(non-regular file)\n")
      | otherwise -> do
          eRead <- readRegularFileSafe full (T.pack rel) maxReviewTrackedBytes
          case eRead of
            Left err -> pure (hdr <> "(" <> err <> ")\n")
            Right (_, bs)
              | BS.elem 0 bs ->
                  pure (hdr <> "(binary file, " <> T.pack (show (BS.length bs)) <> " bytes)\n")
              | otherwise ->
                  let txt = TE.decodeUtf8Lenient bs
                  in pure (hdr <> txt <> if T.isSuffixOf "\n" txt then "" else "\n")

-- ---------------------------------------------------------------------------
-- Interactive prompt, colorization, terminal sanitization & pager helpers

parseReviewAnswer :: Text -> Maybe (Either () ReviewDecision)
parseReviewAnswer raw = case T.toLower (T.strip raw) of
  ""     -> Just (Right AbortAll)
  "n"    -> Just (Right AbortAll)
  "no"   -> Just (Right AbortAll)
  "y"    -> Just (Right Approve)
  "yes"  -> Just (Right Approve)
  "a"    -> Just (Right ApproveAll)
  "all"  -> Just (Right ApproveAll)
  "s"    -> Just (Right SkipPkg)
  "skip" -> Just (Right SkipPkg)
  "d"    -> Just (Left ())
  "diff" -> Just (Left ())
  _      -> Nothing

parseProceedAnswer :: Text -> Maybe Bool
parseProceedAnswer raw = case T.toLower (T.strip raw) of
  ""    -> Just True
  "y"   -> Just True
  "yes" -> Just True
  "n"   -> Just False
  "no"  -> Just False
  _     -> Nothing

shouldUseColor :: ColorMode -> Bool -> Bool
shouldUseColor ColorAlways _     = True
shouldUseColor ColorNever  _     = False
shouldUseColor ColorAuto   isTty = isTty

sanitizeTerminalText :: Text -> Text
sanitizeTerminalText = T.concatMap esc
  where
    esc '\n' = "\n"
    esc '\t' = "\t"
    esc c
      | isControl c || generalCategory c == Format || c == '\x2028' || c == '\x2029' =
          let h = showHex (ord c) ""
          in "\\u{" <> T.pack (replicate (max 0 (4 - length h)) '0' <> h) <> "}"
      | otherwise = T.singleton c

colorizeDiff :: Text -> Text
colorizeDiff raw =
  let hasTrailNl = T.isSuffixOf "\n" raw
      ls         = T.lines raw
      colored    = map colorLine ls
  in T.intercalate "\n" colored <> if hasTrailNl then "\n" else ""
  where
    rst       = "\ESC[0m"
    bold s    = "\ESC[1m" <> s <> rst
    boldYel s = "\ESC[1;33m" <> s <> rst
    boldCyn s = "\ESC[1;36m" <> s <> rst
    cyan s    = "\ESC[36m" <> s <> rst
    green s   = "\ESC[32m" <> s <> rst
    red s     = "\ESC[31m" <> s <> rst

    colorLine rawLine =
      let l = sanitizeTerminalText rawLine
      in case () of
           _ | "=== " `T.isPrefixOf` l                     -> boldCyn l
             | "--- Dependency / key delta" `T.isPrefixOf` l
                 || "--- Capability / plan.kl delta" `T.isPrefixOf` l -> boldYel l
             | "WARNING:" `T.isPrefixOf` l                 -> boldYel l
             | "diff --git " `T.isPrefixOf` l
                 || "index " `T.isPrefixOf` l
                 || "--- " `T.isPrefixOf` l
                 || "+++ " `T.isPrefixOf` l
                 || "new file mode " `T.isPrefixOf` l
                 || "deleted file mode " `T.isPrefixOf` l
                 || "old mode " `T.isPrefixOf` l
                 || "new mode " `T.isPrefixOf` l           -> bold l
             | "@@ " `T.isPrefixOf` l                      -> colorHunk l
             | "+" `T.isPrefixOf` l                        -> green l
             | "-" `T.isPrefixOf` l                        -> red l
             | "  + " `T.isPrefixOf` l                     -> green l
             | "  - " `T.isPrefixOf` l                     -> red l
             | otherwise                                   -> l

    colorHunk l =
      let afterOpen = T.drop 3 l
          (hdr, rest) = T.breakOn " @@" afterOpen
      in if T.null rest
           then cyan l
           else cyan ("@@ " <> hdr <> " @@") <> T.drop 3 rest

displayInPager :: Text -> IO ()
displayInPager = displayInPagerWith Nothing

displayInPagerWith :: Maybe Text -> Text -> IO ()
displayInPagerWith mCfgPager content = do
  isTty <- hIsTerminalDevice stdout
  if not isTty
    then TIO.putStr content >> hFlush stdout
    else do
      mEnv1 <- lookupEnv "MAUR_PAGER"
      mEnv2 <- lookupEnv "PAGER"
      let pagerCmd = case (mCfgPager, mEnv1, mEnv2) of
            (Just p, _, _) | not (T.null p) -> words (T.unpack p)
            (_, Just p, _) | not (null p)   -> words p
            (_, _, Just p) | not (null p)   -> words p
            _                               -> ["less", "-RX"]
      case pagerCmd of
        [] -> TIO.putStr content >> hFlush stdout
        (exe : args) -> do
          eProc <- try @IOException (createProcess (proc exe args) { std_in = CreatePipe })
          case eProc of
            Left _ -> TIO.putStr content >> hFlush stdout
            Right (Just hIn, _, _, ph) -> do
              _ <- try @IOException (TIO.hPutStr hIn content >> hClose hIn)
              _ <- try @IOException (waitForProcess ph)
              pure ()
            Right (_, _, _, ph) -> do
              _ <- try @IOException (waitForProcess ph)
              pure ()

promptReview :: Text -> ReviewStatus -> IO ReviewDecision
promptReview = promptReviewWith Nothing

promptReviewWith :: Maybe Text -> Text -> ReviewStatus -> IO ReviewDecision
promptReviewWith = promptReviewWithColor ColorAuto

promptReviewWithColor :: ColorMode -> Maybe Text -> Text -> ReviewStatus -> IO ReviewDecision
promptReviewWithColor _ _ _ (ReviewClean _) = pure Approve
promptReviewWithColor colorMode mPager pkgBase status = do
  isTty <- hIsTerminalDevice stdout
  let useColor = shouldUseColor colorMode isTty
      (summary, rawBody) = case status of
        ReviewInitial sha files content ->
          ( "initial review of " <> pkgBase <> " @ " <> T.take 12 sha
              <> " (" <> T.pack (show (length files)) <> " file(s), .SRCINFO hidden)"
          , content
          )
        ReviewChanged oldSha newSha diffTxt ->
          ( "diff for " <> pkgBase <> " (" <> T.take 12 oldSha <> ".." <> T.take 12 newSha <> ", .SRCINFO hidden)"
          , diffTxt
          )
      body = if useColor then colorizeDiff rawBody else sanitizeTerminalText rawBody
      showBody = do
        TIO.putStrLn ("==> " <> summary)
        displayInPagerWith mPager body
      askLoop = do
        TIO.putStr ("Approve " <> pkgBase <> "? [y/N/d(iff)/a(ll)/s(kip)] ")
        hFlush stdout
        eof <- hIsEOF stdin
        if eof
          then do
            TIO.putStrLn ""
            pure AbortAll
          else do
            ans <- TIO.getLine
            case parseReviewAnswer ans of
              Just (Right dec) -> pure dec
              Just (Left ())   -> showBody >> askLoop
              Nothing -> do
                TIO.putStrLn "Please enter y (yes), n (abort), d (show diff again), a (approve all), or s (skip package)."
                askLoop
  showBody
  askLoop

promptProceed :: Text -> IO Bool
promptProceed label = do
  isTty <- hIsTerminalDevice stdin
  if not isTty
    then pure True
    else askLoop
  where
    askLoop = do
      TIO.putStr (":: " <> label <> " [Y/n] ")
      hFlush stdout
      eof <- hIsEOF stdin
      if eof
        then TIO.putStrLn "" >> pure False
        else do
          ans <- TIO.getLine
          case parseProceedAnswer ans of
            Just b  -> pure b
            Nothing -> TIO.putStrLn "Please enter y or n." >> askLoop
