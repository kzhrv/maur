-- | Pure-Haskell stdio JSON bridge to the @maur-tangled@ companion binary
-- (@maur.tangled/v1@). Preserves @maur@'s zero-Hackage-dependency purity and
-- single-threaded GHC @-V0@ RTS while delegating ATProto OAuth, PLC/knot
-- resolution, Bobbin code search, and knot blob fetches to @maur-tangled@.
module Maur.Tangled
  ( TangledError (..)
  , renderTangledError
  , TangledCoverage (..)
  , TangledSearchHit (..)
  , TangledSearchResult (..)
  , TangledProvenance (..)
  , renderProvenance
  , parseProvenance
  , TangledStarCounts (..)
  , TangledResolvedRepo (..)
  , TangledBlob (..)
  , TangledPushToken (..)
  , TangledAccountEntry (..)
  , TangledAuthStatus (..)
  , TangledRemoteRecipe (..)
  , TangledVoteResult (..)
  , TangledFeedbackTicket (..)
  , TangledFeedbackHint (..)
  , TangledFeedbackResolve (..)
  , TangledFeedbackComment (..)
  , TangledFeedbackList (..)
  , TangledFeedbackPostResult (..)
  , TangledFeedbackSetupResult (..)
  , TangledCreatedRepo (..)
    -- * Pure JSON decoders (unit-tested)
  , decodeTangledError
  , decodeSearchResult
  , decodeResolvedRepo
  , decodeBlob
  , decodePushToken
  , decodeAuthStatus
  , decodeVoteResult
  , decodeFeedbackResolve
  , decodeFeedbackList
  , decodeFeedbackPost
  , decodeFeedbackSetup
  , decodeCreatedRepo
    -- * Companion binary discovery & invocations
  , findTangledHelper
  , tangledResolve
  , tangledSearch
  , tangledSearchMany
  , tangledBlob
  , tangledPushToken
  , tangledFetchToken
  , tangledAuthStatus
  , tangledAuthInteractive
  , tangledVote
  , tangledUnvote
  , tangledFeedbackResolve
  , tangledFeedbackList
  , tangledFeedbackPost
  , tangledFeedbackSetup
  , tangledRepoCreate
  , fetchTangledRemoteRecipe
  ) where

import Control.Exception (IOException, displayException, try)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.Process (createProcess, proc, readCreateProcessWithExitCode, waitForProcess)

import Kline.Frontend.Check (CheckedModule (..), checkModule)
import Kline.Frontend.Meta (metaText, metaTextList)
import Kline.Frontend.Parser (parseScript)
import Kline.Frontend.Span (formatDiag)

import Maur.Config (MaurConfig (..))
import Maur.Json (JVal (..), jArr, jBool, jField, jInt, jStr, jStrList, parseJson)
import Maur.SrcInfo
  ( DepSpec
  , SrcInfo (..)
  , effectiveCheckDepends
  , effectiveDepends
  , effectiveMakeDepends
  , fullVersion
  , parseDepSpec
  , parseSrcInfo
  , pkgNames
  )
import Maur.Xdata (XdataResult (..), checkDualRecipeParityMeta, parsePkgbuildXdata)

data TangledError
  = TangledErrMissingHelper !Text
  | TangledErrInvalid       !Text !(Maybe Text)
  | TangledErrAuth          !Text !(Maybe Text)
  | TangledErrNotFound      !Text !(Maybe Text)
  | TangledErrProvenance    !Text !(Maybe Text)
  | TangledErrForbidden     !Text !(Maybe Text)
  | TangledErrMaybeWritten  !Text !(Maybe Text)
  | TangledErrOther         !Text !(Maybe Text)
  deriving (Eq, Show)

renderTangledError :: TangledError -> Text
renderTangledError = \case
  TangledErrMissingHelper m   -> m
  TangledErrInvalid m h       -> withHint m h
  TangledErrAuth m h          -> withHint m h
  TangledErrNotFound m h      -> withHint m h
  TangledErrProvenance m h    -> withHint ("provenance failure: " <> m) h
  TangledErrForbidden m h     -> withHint ("forbidden: " <> m) h
  TangledErrMaybeWritten m h  -> withHint ("ambiguous remote write: " <> m) h
  TangledErrOther m h         -> withHint m h
  where
    withHint msg Nothing  = msg
    withHint msg (Just h) = msg <> "\n  hint: " <> h

data TangledCoverage
  = CovComplete
  | CovCapped
  | CovErrorPartial
  deriving (Eq, Show)

data TangledSearchHit = TangledSearchHit
  { tshRepoDid     :: !Text
  , tshOwnerDid    :: !Text
  , tshOwnerHandle :: !Text
  , tshSlug        :: !Text
  , tshPkgDir      :: !Text
  , tshRecipeFiles :: ![Text]
  , tshCommit      :: !Text
  , tshBranches    :: ![Text]
  , tshStars       :: !Int
  , tshDescription :: !(Maybe Text)
  }
  deriving (Eq, Show)

data TangledSearchResult = TangledSearchResult
  { tsrCoverage     :: !TangledCoverage
  , tsrNextCursor   :: !(Maybe Text)
  , tsrPagesFetched :: !Int
  , tsrHits         :: ![TangledSearchHit]
  }
  deriving (Eq, Show)

data TangledProvenance
  = ProvVerified
  | ProvUnclaimed
  | ProvPdsUnreachable
  deriving (Eq, Show)

renderProvenance :: TangledProvenance -> Text
renderProvenance ProvVerified       = "verified"
renderProvenance ProvUnclaimed      = "unclaimed"
renderProvenance ProvPdsUnreachable = "pds_unreachable"

parseProvenance :: Text -> Maybe TangledProvenance
parseProvenance = \case
  "verified"        -> Just ProvVerified
  "unclaimed"       -> Just ProvUnclaimed
  "pds_unreachable" -> Just ProvPdsUnreachable
  _                 -> Nothing

data TangledStarCounts = TangledStarCounts
  { tscDistinctAuthors :: !Int
  , tscRawCount        :: !Int
  }
  deriving (Eq, Show)

data TangledResolvedRepo = TangledResolvedRepo
  { trrRepoDid            :: !Text
  , trrPkgDir             :: !Text
  , trrKnotHost           :: !Text
  , trrKnotUrl            :: !Text
  , trrGitUrl             :: !Text
  , trrOwnerDid           :: !Text
  , trrOwnerHandle        :: !(Maybe Text)
  , trrSlug               :: !Text
  , trrDescription        :: !(Maybe Text)
  , trrWebsite            :: !(Maybe Text)
  , trrVisibility         :: !Text
  , trrContributionPolicy :: !(Maybe Text)
  , trrProvenance         :: !TangledProvenance
  , trrDefaultBranch      :: !(Maybe Text)
  , trrResolvedRef        :: !(Maybe Text)
  , trrCommitOid          :: !(Maybe Text)
  , trrStars              :: !(Maybe TangledStarCounts)
  }
  deriving (Eq, Show)

data TangledBlob = TangledBlob
  { tbRepoDid     :: !Text
  , tbCommit      :: !Text
  , tbPath        :: !Text
  , tbSize        :: !Int
  , tbSha256      :: !Text
  , tbContentB64  :: !Text
  , tbContentUtf8 :: !(Maybe Text)
  }
  deriving (Eq, Show)

data TangledPushToken = TangledPushToken
  { tptKnotHost     :: !Text
  , tptUsername     :: !Text
  , tptToken        :: !Text
  , tptExpiresAtUtc :: !(Maybe Int)
  }
  deriving (Eq, Show)

data TangledAccountEntry = TangledAccountEntry
  { taeDid     :: !Text
  , taeHandle  :: !Text
  , taePds     :: !Text
  , taeMethod  :: !Text
  , taeDefault :: !Bool
  , taeValid   :: !(Maybe Bool)
  , taeStatus  :: !(Maybe Text)
  }
  deriving (Eq, Show)

data TangledAuthStatus = TangledAuthStatus
  { tasStateDir   :: !Text
  , tasDefaultDid :: !(Maybe Text)
  , tasAccounts   :: ![TangledAccountEntry]
  }
  deriving (Eq, Show)

-- | Zero-execution metadata read from an authoritative Tangled knot via @blob@.
data TangledRemoteRecipe = TangledRemoteRecipe
  { trmResolved       :: !TangledResolvedRepo
  , trmKind           :: !Text          -- ^ @"KBUILD.kl"@, @"PKGBUILD"@, or @"PKGBUILD (missing .SRCINFO)"@
  , trmPkgBase        :: !Text
  , trmPkgNames       :: ![Text]
  , trmVersion        :: !Text
  , trmDesc           :: !Text
  , trmUrl            :: !(Maybe Text)
  , trmDepends        :: ![DepSpec]
  , trmMakeDepends    :: ![DepSpec]
  , trmCheckDepends   :: ![DepSpec]
  , trmOptDepends     :: ![Text]
  , trmProvides       :: ![Text]
  , trmHasSrcInfo     :: !Bool
  , trmHasKbuild      :: !Bool
  , trmFeedbackUri    :: !(Maybe Text)
  , trmParityWarnings :: ![Text]
  }
  deriving (Eq, Show)

data TangledVoteResult = TangledVoteResult
  { tvrAction           :: !Text
  , tvrRepoDid          :: !Text
  , tvrActingDid        :: !Text
  , tvrActingHandle     :: !Text
  , tvrUris             :: ![Text]
  , tvrDuplicateRecords :: !Bool
  , tvrDeletedCount     :: !Int
  , tvrSettlement       :: !(Maybe Text)
  }
  deriving (Eq, Show)

data TangledFeedbackTicket = TangledFeedbackTicket
  { tftUri       :: !Text
  , tftRkey      :: !Text
  , tftCid       :: !Text
  , tftTitle     :: !Text
  , tftState     :: !Text
  , tftCreatedAt :: !(Maybe Text)
  , tftVerified  :: !Bool
  }
  deriving (Eq, Show)

data TangledFeedbackHint = TangledFeedbackHint
  { tfhUri      :: !Text
  , tfhRkey     :: !Text
  , tfhTitle    :: !Text
  , tfhState    :: !Text
  , tfhVerified :: !Bool
  }
  deriving (Eq, Show)

data TangledFeedbackResolve = TangledFeedbackResolve
  { tfrRepoDid   :: !Text
  , tfrCanonical :: !(Maybe TangledFeedbackTicket)
  , tfrHints     :: ![TangledFeedbackHint]
  }
  deriving (Eq, Show)

data TangledFeedbackComment = TangledFeedbackComment
  { tfcUri         :: !Text
  , tfcRkey        :: !Text
  , tfcCid         :: !Text
  , tfcAuthorDid   :: !(Maybe Text)
  , tfcBody        :: !Text
  , tfcReplyToRkey :: !(Maybe Text)
  , tfcCreatedAt   :: !(Maybe Text)
  }
  deriving (Eq, Show)

data TangledFeedbackList = TangledFeedbackList
  { tflRepoDid    :: !Text
  , tflTicketRkey :: !Text
  , tflNextCursor :: !(Maybe Text)
  , tflComments   :: ![TangledFeedbackComment]
  }
  deriving (Eq, Show)

data TangledFeedbackPostResult = TangledFeedbackPostResult
  { tfpRepoDid   :: !Text
  , tfpTicketKey :: !Text
  , tfpUri       :: !Text
  , tfpRkey      :: !Text
  , tfpCid       :: !Text
  , tfpRetries   :: !Int
  , tfpRecovered :: !Bool
  }
  deriving (Eq, Show)

data TangledFeedbackSetupResult = TangledFeedbackSetupResult
  { tfsRepoDid    :: !Text
  , tfsTicketUri  :: !Text
  , tfsTicketRkey :: !Text
  , tfsTitle      :: !Text
  , tfsAdopted    :: !Bool
  , tfsResumed    :: !Bool
  }
  deriving (Eq, Show)

data TangledCreatedRepo = TangledCreatedRepo
  { tcrRepoDid       :: !Text
  , tcrKnotHost      :: !Text
  , tcrKnotUrl       :: !Text
  , tcrGitUrl        :: !Text
  , tcrWebUrl        :: !Text
  , tcrOwnerDid      :: !Text
  , tcrOwnerHandle   :: !Text
  , tcrSlug          :: !Text
  , tcrDefaultBranch :: !Text
  , tcrVisibility    :: !Text
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Pure JSON decoders (`maur.tangled/v1`)

checkEnvelope :: Text -> Either Text JVal
checkEnvelope raw = do
  root <- parseJson (T.strip raw)
  case jField "schema" root >>= jStr of
    Just "maur.tangled/v1" -> Right root
    Just other             -> Left ("unexpected maur-tangled schema: " <> other)
    Nothing                -> Left "maur-tangled response missing 'schema' field"

decodeTangledError :: Int -> Text -> Text -> TangledError
decodeTangledError exitCode rawOut rawErr =
  let (codeTxt, msgTxt, hintTxt) = case parseJson (T.strip rawOut) of
        Right root ->
          case jField "error" root of
            Just errObj ->
              ( fromMaybe "" (jField "code" errObj >>= jStr)
              , fromMaybe fallbackMsg (jField "message" errObj >>= jStr)
              , jField "hint" errObj >>= jStr
              )
            Nothing -> ("", fallbackMsg, Nothing)
        Left _ -> ("", fallbackMsg, Nothing)
      fallbackMsg =
        let e = T.strip rawErr
        in if T.null e
             then "maur-tangled exited with code " <> T.pack (show exitCode)
             else e
  in case (exitCode, codeTxt) of
       (2, _) -> TangledErrInvalid msgTxt hintTxt
       (_, "invalid_input") -> TangledErrInvalid msgTxt hintTxt
       (3, _) -> TangledErrAuth msgTxt hintTxt
       (_, "auth_required") -> TangledErrAuth msgTxt hintTxt
       (4, _) -> TangledErrNotFound msgTxt hintTxt
       (_, "not_found") -> TangledErrNotFound msgTxt hintTxt
       (6, _) -> TangledErrProvenance msgTxt hintTxt
       (_, "provenance_failed") -> TangledErrProvenance msgTxt hintTxt
       (7, _) -> TangledErrForbidden msgTxt hintTxt
       (_, "forbidden") -> TangledErrForbidden msgTxt hintTxt
       (8, _) -> TangledErrMaybeWritten msgTxt hintTxt
       (_, "maybe_written") -> TangledErrMaybeWritten msgTxt hintTxt
       _ -> TangledErrOther msgTxt hintTxt

decodeSearchResult :: Text -> Either Text TangledSearchResult
decodeSearchResult raw = do
  root <- checkEnvelope raw
  covStr <- reqStr root "coverage"
  cov <- case covStr of
    "complete"      -> Right CovComplete
    "capped"        -> Right CovCapped
    "error_partial" -> Right CovErrorPartial
    other           -> Left ("unknown search coverage: " <> other)
  let pages = fromMaybe 0 (jField "pages_fetched" root >>= jInt)
      nextC = jField "next_cursor" root >>= jStr
  hitsArr <- case jField "hits" root >>= jArr of
    Just xs -> Right xs
    Nothing -> Left "search response missing 'hits' array"
  hits <- traverse decodeHit hitsArr
  Right TangledSearchResult
    { tsrCoverage     = cov
    , tsrNextCursor   = nextC
    , tsrPagesFetched = pages
    , tsrHits         = hits
    }
  where
    decodeHit v = do
      rdid   <- reqStr v "repo_did"
      odid   <- reqStr v "owner_did"
      ohnd   <- reqStr v "owner_handle"
      slug   <- reqStr v "slug"
      commit <- reqStr v "commit"
      Right TangledSearchHit
        { tshRepoDid     = rdid
        , tshOwnerDid    = odid
        , tshOwnerHandle = ohnd
        , tshSlug        = slug
        , tshPkgDir      = fromMaybe "" (jField "pkg_dir" v >>= jStr)
        , tshRecipeFiles = fromMaybe [] (jField "recipe_files" v >>= jStrList)
        , tshCommit      = commit
        , tshBranches    = fromMaybe [] (jField "branches" v >>= jStrList)
        , tshStars       = fromMaybe 0 (jField "stars" v >>= jInt)
        , tshDescription = jField "description" v >>= jStr
        }

decodeResolvedRepo :: Text -> Either Text TangledResolvedRepo
decodeResolvedRepo raw = do
  root <- checkEnvelope raw
  rdid <- reqStr root "repo_did"
  khst <- reqStr root "knot_host"
  kurl <- reqStr root "knot_url"
  gurl <- reqStr root "git_url"
  odid <- reqStr root "owner_did"
  slug <- reqStr root "slug"
  provStr <- reqStr root "provenance_claim"
  prov <- case parseProvenance provStr of
    Just p  -> Right p
    Nothing -> Left ("unknown provenance_claim: " <> provStr)
  let stars = case jField "stars" root of
        Just sv ->
          TangledStarCounts
            <$> (jField "distinct_authors" sv >>= jInt)
            <*> (jField "raw_count" sv >>= jInt)
        Nothing -> Nothing
  Right TangledResolvedRepo
    { trrRepoDid            = rdid
    , trrPkgDir             = fromMaybe "" (jField "pkg_dir" root >>= jStr)
    , trrKnotHost           = khst
    , trrKnotUrl            = kurl
    , trrGitUrl             = gurl
    , trrOwnerDid           = odid
    , trrOwnerHandle        = jField "owner_handle" root >>= jStr
    , trrSlug               = slug
    , trrDescription        = jField "description" root >>= jStr
    , trrWebsite            = jField "website" root >>= jStr
    , trrVisibility         = fromMaybe "public" (jField "visibility" root >>= jStr)
    , trrContributionPolicy = jField "contribution_policy" root >>= jStr
    , trrProvenance         = prov
    , trrDefaultBranch      = jField "default_branch" root >>= jStr
    , trrResolvedRef        = jField "resolved_ref" root >>= jStr
    , trrCommitOid          = jField "commit_oid" root >>= jStr
    , trrStars              = stars
    }

decodeBlob :: Text -> Either Text TangledBlob
decodeBlob raw = do
  root <- checkEnvelope raw
  rdid <- reqStr root "repo_did"
  comm <- reqStr root "commit"
  pth  <- reqStr root "path"
  sha  <- reqStr root "sha256"
  b64  <- reqStr root "content"
  let sz = fromMaybe 0 (jField "size" root >>= jInt)
  Right TangledBlob
    { tbRepoDid     = rdid
    , tbCommit      = comm
    , tbPath        = pth
    , tbSize        = sz
    , tbSha256      = sha
    , tbContentB64  = b64
    , tbContentUtf8 = jField "content_utf8" root >>= jStr
    }

decodePushToken :: Text -> Either Text TangledPushToken
decodePushToken raw = do
  root <- checkEnvelope raw
  kh   <- reqStr root "knot_host"
  usr  <- reqStr root "username"
  tok  <- reqStr root "token"
  Right TangledPushToken
    { tptKnotHost     = kh
    , tptUsername     = usr
    , tptToken        = tok
    , tptExpiresAtUtc = jField "expires_at_utc" root >>= jInt
    }

decodeAuthStatus :: Text -> Either Text TangledAuthStatus
decodeAuthStatus raw = do
  root <- checkEnvelope raw
  sdir <- reqStr root "state_dir"
  accs <- case jField "accounts" root >>= jArr of
    Just xs -> traverse decodeAcc xs
    Nothing -> Left "auth status missing 'accounts' array"
  Right TangledAuthStatus
    { tasStateDir   = sdir
    , tasDefaultDid = jField "default_did" root >>= jStr
    , tasAccounts   = accs
    }
  where
    decodeAcc v = do
      did <- reqStr v "did"
      hnd <- reqStr v "handle"
      pds <- reqStr v "pds"
      mth <- reqStr v "method"
      Right TangledAccountEntry
        { taeDid     = did
        , taeHandle  = hnd
        , taePds     = pds
        , taeMethod  = mth
        , taeDefault = fromMaybe False (jField "default" v >>= jBool)
        , taeValid   = jField "valid" v >>= jBool
        , taeStatus  = jField "status" v >>= jStr
        }

reqStr :: JVal -> Text -> Either Text Text
reqStr v k = case jField k v >>= jStr of
  Just s  -> Right s
  Nothing -> Left ("maur-tangled JSON missing required string field '" <> k <> "'")

decodeVoteResult :: Text -> Either Text TangledVoteResult
decodeVoteResult raw = do
  root <- checkEnvelope raw
  act  <- reqStr root "action"
  rdid <- reqStr root "repo_did"
  adid <- reqStr root "acting_did"
  ahnd <- reqStr root "acting_handle"
  let settle = jField "settlement" root >>= \sv -> jField "status" sv >>= jStr
  Right TangledVoteResult
    { tvrAction           = act
    , tvrRepoDid          = rdid
    , tvrActingDid        = adid
    , tvrActingHandle     = ahnd
    , tvrUris             = fromMaybe [] (jField "uris" root >>= jStrList)
    , tvrDuplicateRecords = fromMaybe False (jField "duplicate_records" root >>= jBool)
    , tvrDeletedCount     = fromMaybe 0 (jField "deleted_count" root >>= jInt)
    , tvrSettlement       = settle
    }

decodeFeedbackResolve :: Text -> Either Text TangledFeedbackResolve
decodeFeedbackResolve raw = do
  root <- checkEnvelope raw
  rdid <- reqStr root "repo_did"
  mCan <- case jField "canonical" root of
    Just JNull -> Right Nothing
    Just cv    -> Just <$> decodeTicket cv
    Nothing    -> Right Nothing
  hints <- case jField "hints" root >>= jArr of
    Just xs -> traverse decodeHint xs
    Nothing -> Right []
  Right TangledFeedbackResolve
    { tfrRepoDid   = rdid
    , tfrCanonical = mCan
    , tfrHints     = hints
    }
  where
    decodeTicket v = do
      u <- reqStr v "uri"
      r <- reqStr v "rkey"
      c <- reqStr v "cid"
      t <- reqStr v "title"
      s <- reqStr v "state"
      Right TangledFeedbackTicket
        { tftUri       = u
        , tftRkey      = r
        , tftCid       = c
        , tftTitle     = t
        , tftState     = s
        , tftCreatedAt = jField "created_at" v >>= jStr
        , tftVerified  = fromMaybe False (jField "verified" v >>= jBool)
        }
    decodeHint v = do
      u <- reqStr v "uri"
      r <- reqStr v "rkey"
      t <- reqStr v "title"
      s <- reqStr v "state"
      Right TangledFeedbackHint
        { tfhUri      = u
        , tfhRkey     = r
        , tfhTitle    = t
        , tfhState    = s
        , tfhVerified = fromMaybe False (jField "verified" v >>= jBool)
        }

decodeFeedbackList :: Text -> Either Text TangledFeedbackList
decodeFeedbackList raw = do
  root <- checkEnvelope raw
  rdid <- reqStr root "repo_did"
  trky <- reqStr root "ticket_rkey"
  cs <- case jField "comments" root >>= jArr of
    Just xs -> traverse decodeComment xs
    Nothing -> Right []
  Right TangledFeedbackList
    { tflRepoDid    = rdid
    , tflTicketRkey = trky
    , tflNextCursor = jField "next_cursor" root >>= jStr
    , tflComments   = cs
    }
  where
    decodeComment v = do
      u <- reqStr v "uri"
      r <- reqStr v "rkey"
      c <- reqStr v "cid"
      b <- reqStr v "body"
      Right TangledFeedbackComment
        { tfcUri         = u
        , tfcRkey        = r
        , tfcCid         = c
        , tfcAuthorDid   = jField "author_did" v >>= jStr
        , tfcBody        = b
        , tfcReplyToRkey = jField "reply_to_rkey" v >>= jStr
        , tfcCreatedAt   = jField "created_at" v >>= jStr
        }

decodeFeedbackPost :: Text -> Either Text TangledFeedbackPostResult
decodeFeedbackPost raw = do
  root <- checkEnvelope raw
  rdid <- reqStr root "repo_did"
  trky <- reqStr root "ticket_rkey"
  u    <- reqStr root "uri"
  rk   <- reqStr root "rkey"
  c    <- reqStr root "cid"
  Right TangledFeedbackPostResult
    { tfpRepoDid   = rdid
    , tfpTicketKey = trky
    , tfpUri       = u
    , tfpRkey      = rk
    , tfpCid       = c
    , tfpRetries   = fromMaybe 0 (jField "retries" root >>= jInt)
    , tfpRecovered = fromMaybe False (jField "recovered_from_journal" root >>= jBool)
    }

decodeFeedbackSetup :: Text -> Either Text TangledFeedbackSetupResult
decodeFeedbackSetup raw = do
  root <- checkEnvelope raw
  rdid <- reqStr root "repo_did"
  u    <- reqStr root "ticket_uri"
  rk   <- reqStr root "ticket_rkey"
  t    <- reqStr root "title"
  Right TangledFeedbackSetupResult
    { tfsRepoDid    = rdid
    , tfsTicketUri  = u
    , tfsTicketRkey = rk
    , tfsTitle      = t
    , tfsAdopted    = fromMaybe False (jField "adopted" root >>= jBool)
    , tfsResumed    = fromMaybe False (jField "resumed" root >>= jBool)
    }

decodeCreatedRepo :: Text -> Either Text TangledCreatedRepo
decodeCreatedRepo raw = do
  root <- checkEnvelope raw
  rdid <- reqStr root "repo_did"
  kh   <- reqStr root "knot_host"
  ku   <- reqStr root "knot_url"
  gu   <- reqStr root "git_url"
  wu   <- reqStr root "web_url"
  od   <- reqStr root "owner_did"
  oh   <- reqStr root "owner_handle"
  sl   <- reqStr root "slug"
  br   <- reqStr root "default_branch"
  vis  <- reqStr root "visibility"
  Right TangledCreatedRepo
    { tcrRepoDid       = rdid
    , tcrKnotHost      = kh
    , tcrKnotUrl       = ku
    , tcrGitUrl        = gu
    , tcrWebUrl        = wu
    , tcrOwnerDid      = od
    , tcrOwnerHandle   = oh
    , tcrSlug          = sl
    , tcrDefaultBranch = br
    , tcrVisibility    = vis
    }

-- ---------------------------------------------------------------------------
-- Helper discovery & subprocess execution

findTangledHelper :: MaurConfig -> IO (Maybe FilePath)
findTangledHelper cfg =
  let bin = T.unpack (cfgTangledHelper cfg)
  in if '/' `elem` bin
       then do
         ok <- doesFileExist bin
         pure (if ok then Just bin else Nothing)
       else findExecutable bin

globalArgs :: MaurConfig -> [String]
globalArgs cfg =
  [ "--appview", T.unpack (cfgTangledAppview cfg)
  , "--knot",    T.unpack (cfgTangledKnot cfg)
  , "--plc",     T.unpack (cfgTangledPlc cfg)
  ]
  ++ maybe [] (\a -> ["--account", T.unpack a]) (cfgTangledAccount cfg)

runHelperJson :: MaurConfig -> [String] -> IO (Either TangledError Text)
runHelperJson cfg subArgs = runHelperJsonWithStdin cfg subArgs ""

runHelperJsonWithStdin :: MaurConfig -> [String] -> String -> IO (Either TangledError Text)
runHelperJsonWithStdin cfg subArgs stdinTxt = do
  mBin <- findTangledHelper cfg
  case mBin of
    Nothing ->
      pure $ Left $ TangledErrMissingHelper
        ("Tangled companion binary '" <> cfgTangledHelper cfg
          <> "' was not found on PATH (build `tangled/` or set `tangled_helper` in config.kl).")
    Just bin -> do
      let cp = proc bin (globalArgs cfg ++ subArgs)
      eRes <- try @IOException (readCreateProcessWithExitCode cp stdinTxt)
      pure $ case eRes of
        Left err ->
          Left (TangledErrOther ("failed executing " <> T.pack bin <> ": " <> T.pack (displayException err)) Nothing)
        Right (ExitSuccess, out, _) ->
          Right (T.pack out)
        Right (ExitFailure code, out, err) ->
          Left (decodeTangledError code (T.pack out) (T.pack err))

tangledResolve :: MaurConfig -> Text -> Maybe Text -> Maybe Text -> IO (Either TangledError TangledResolvedRepo)
tangledResolve cfg target mDir mRef = do
  let args =
        ["resolve", T.unpack target]
          ++ maybe [] (\d -> ["--dir", T.unpack d]) mDir
          ++ maybe [] (\r -> ["--ref", T.unpack r]) mRef
  eRaw <- runHelperJson cfg args
  pure $ case eRaw of
    Left err -> Left err
    Right raw ->
      case decodeResolvedRepo raw of
        Left decErr -> Left (TangledErrOther decErr Nothing)
        Right res   -> Right res

tangledSearch :: MaurConfig -> Text -> [Text] -> Int -> IO (Either TangledError TangledSearchResult)
tangledSearch cfg query fallbacks maxPages =
  tangledSearchMany cfg [query] fallbacks maxPages

tangledSearchMany :: MaurConfig -> [Text] -> [Text] -> Int -> IO (Either TangledError TangledSearchResult)
tangledSearchMany cfg queries fallbacks maxPages = do
  let args =
        ["search"]
        ++ concatMap (\q -> ["--query", T.unpack q]) queries
        ++ ["--max-pages", show (max 1 maxPages)]
        ++ concatMap (\fb -> ["--fallback-query", T.unpack fb]) fallbacks
  eRaw <- runHelperJson cfg args
  pure $ case eRaw of
    Left err -> Left err
    Right raw ->
      case decodeSearchResult raw of
        Left decErr -> Left (TangledErrOther decErr Nothing)
        Right res   -> Right res

tangledBlob :: MaurConfig -> Text -> Text -> Text -> Text -> IO (Either TangledError TangledBlob)
tangledBlob cfg knotUrl repoDid commit relPath = do
  let args =
        [ "blob"
        , "--knot-url", T.unpack knotUrl
        , "--repo-did", T.unpack repoDid
        , "--commit",   T.unpack commit
        , "--path",     T.unpack relPath
        ]
  eRaw <- runHelperJson cfg args
  pure $ case eRaw of
    Left err -> Left err
    Right raw ->
      case decodeBlob raw of
        Left decErr -> Left (TangledErrOther decErr Nothing)
        Right res   -> Right res

tangledPushToken :: MaurConfig -> Text -> IO (Either TangledError TangledPushToken)
tangledPushToken cfg knotHost = do
  eRaw <- runHelperJson cfg ["push-token", "--knot", T.unpack knotHost]
  pure $ case eRaw of
    Left err -> Left err
    Right raw ->
      case decodePushToken raw of
        Left decErr -> Left (TangledErrOther decErr Nothing)
        Right res   -> Right res

-- | Mint a strictly read-only knot fetch JWT (@org.tangled.git.uploadPack@)
-- for sealed-@memfd@ handoff into @fetchSandbox@ (cannot push).
tangledFetchToken :: MaurConfig -> Text -> IO (Either TangledError TangledPushToken)
tangledFetchToken cfg knotHost = do
  eRaw <- runHelperJson cfg ["push-token", "--knot", T.unpack knotHost, "--read-only"]
  pure $ case eRaw of
    Left err -> Left err
    Right raw ->
      case decodePushToken raw of
        Left decErr -> Left (TangledErrOther decErr Nothing)
        Right res   -> Right res

tangledAuthStatus :: MaurConfig -> Bool -> IO (Either TangledError TangledAuthStatus)
tangledAuthStatus cfg offline = do
  let args = ["auth", "status"] ++ ["--offline" | offline]
  eRaw <- runHelperJson cfg args
  pure $ case eRaw of
    Left err -> Left err
    Right raw ->
      case decodeAuthStatus raw of
        Left decErr -> Left (TangledErrOther decErr Nothing)
        Right res   -> Right res

-- | Execute an interactive @maur-tangled auth ...@ command inheriting TTY stdio.
tangledAuthInteractive :: MaurConfig -> [Text] -> IO Int
tangledAuthInteractive cfg authArgs = do
  mBin <- findTangledHelper cfg
  case mBin of
    Nothing -> pure 127
    Just bin -> do
      let cp = proc bin (globalArgs cfg ++ ("auth" : map T.unpack authArgs))
      eProc <- try @IOException (createProcess cp)
      case eProc of
        Left _ -> pure 1
        Right (_, _, _, ph) -> do
          ec <- waitForProcess ph
          pure $ case ec of
            ExitSuccess   -> 0
            ExitFailure c -> c

tangledVote :: MaurConfig -> Text -> Bool -> IO (Either TangledError TangledVoteResult)
tangledVote cfg repoDid dedup = do
  eRaw <- runHelperJson cfg (["vote", T.unpack repoDid] ++ ["--dedup" | dedup])
  pure $ eRaw >>= either (\e -> Left (TangledErrOther e Nothing)) Right . decodeVoteResult

tangledUnvote :: MaurConfig -> Text -> IO (Either TangledError TangledVoteResult)
tangledUnvote cfg repoDid = do
  eRaw <- runHelperJson cfg ["unvote", T.unpack repoDid]
  pure $ eRaw >>= either (\e -> Left (TangledErrOther e Nothing)) Right . decodeVoteResult

tangledFeedbackResolve
  :: MaurConfig
  -> Text
  -> Text
  -> Maybe Text
  -> Bool
  -> IO (Either TangledError TangledFeedbackResolve)
tangledFeedbackResolve cfg knotUrl repoDid mUri hints = do
  let args =
        [ "feedback", "resolve"
        , "--knot-url", T.unpack knotUrl
        , "--repo-did", T.unpack repoDid
        ]
        ++ maybe [] (\u -> ["--uri", T.unpack u]) mUri
        ++ ["--hints" | hints]
  eRaw <- runHelperJson cfg args
  pure $ eRaw >>= either (\e -> Left (TangledErrOther e Nothing)) Right . decodeFeedbackResolve

tangledFeedbackList
  :: MaurConfig
  -> Text
  -> Text
  -> Text
  -> Int
  -> IO (Either TangledError TangledFeedbackList)
tangledFeedbackList cfg knotUrl repoDid rkey limit = do
  let args =
        [ "feedback", "list"
        , "--knot-url", T.unpack knotUrl
        , "--repo-did", T.unpack repoDid
        , "--rkey",     T.unpack rkey
        , "--limit",    show (max 1 limit)
        ]
  eRaw <- runHelperJson cfg args
  pure $ eRaw >>= either (\e -> Left (TangledErrOther e Nothing)) Right . decodeFeedbackList

tangledFeedbackPost
  :: MaurConfig
  -> Text
  -> Text
  -> Text
  -> Text
  -> Maybe Text
  -> Bool
  -> IO (Either TangledError TangledFeedbackPostResult)
tangledFeedbackPost cfg knotUrl repoDid rkey body mReply resume = do
  let args =
        [ "feedback", "post"
        , "--knot-url", T.unpack knotUrl
        , "--repo-did", T.unpack repoDid
        , "--rkey",     T.unpack rkey
        , "--body-stdin"
        ]
        ++ maybe [] (\r -> ["--reply", T.unpack r]) mReply
        ++ ["--resume" | resume]
  eRaw <- runHelperJsonWithStdin cfg args (T.unpack body)
  pure $ eRaw >>= either (\e -> Left (TangledErrOther e Nothing)) Right . decodeFeedbackPost

tangledFeedbackSetup
  :: MaurConfig
  -> Text
  -> Text
  -> Text
  -> Maybe Text
  -> Bool
  -> IO (Either TangledError TangledFeedbackSetupResult)
tangledFeedbackSetup cfg knotUrl repoDid title mTicket resume = do
  let args =
        [ "feedback", "setup"
        , "--knot-url", T.unpack knotUrl
        , "--repo-did", T.unpack repoDid
        , "--title",    T.unpack title
        ]
        ++ maybe [] (\t -> ["--ticket", T.unpack t]) mTicket
        ++ ["--resume" | resume]
  eRaw <- runHelperJson cfg args
  pure $ eRaw >>= either (\e -> Left (TangledErrOther e Nothing)) Right . decodeFeedbackSetup

tangledRepoCreate
  :: MaurConfig
  -> Text
  -> Maybe Text
  -> Text
  -> Maybe Text
  -> Bool
  -> IO (Either TangledError TangledCreatedRepo)
tangledRepoCreate cfg slug mKnot defaultBranch mDesc isPrivate = do
  let args =
        [ "repo", "create"
        , "--name", T.unpack slug
        , "--default-branch", T.unpack defaultBranch
        ]
        ++ maybe [] (\k -> ["--knot", T.unpack k]) mKnot
        ++ maybe [] (\d -> ["--description", T.unpack d]) mDesc
        ++ ["--private" | isPrivate]
  eRaw <- runHelperJson cfg args
  pure $ eRaw >>= either (\e -> Left (TangledErrOther e Nothing)) Right . decodeCreatedRepo

-- ---------------------------------------------------------------------------
-- Zero-execution remote recipe inspection via authoritative knot blobs

joinRel :: Text -> Text -> Text
joinRel "" f   = f
joinRel dir f  = dir <> "/" <> f

-- | Fetch @KBUILD.kl@ and/or @.SRCINFO@ directly from the authoritative knot
-- at @commit_oid@ without cloning the repo or executing any shell code.
-- When both exist, also performs a zero-execution cross-recipe parity check.
fetchTangledRemoteRecipe :: MaurConfig -> TangledResolvedRepo -> IO (Either Text TangledRemoteRecipe)
fetchTangledRemoteRecipe cfg repo =
  case trrCommitOid repo of
    Nothing ->
      pure (Left ("cannot inspect recipe: repository " <> trrRepoDid repo <> " has no resolved commit OID"))
    Just oid -> do
      let kurl   = trrKnotUrl repo
          rdid   = trrRepoDid repo
          pkgDir = trrPkgDir repo
          arch   = cfgArch cfg
      eKbuild  <- tangledBlob cfg kurl rdid oid (joinRel pkgDir "KBUILD.kl")
      eSrcInfo <- tangledBlob cfg kurl rdid oid (joinRel pkgDir ".SRCINFO")
      ePkgb    <- tangledBlob cfg kurl rdid oid (joinRel pkgDir "PKGBUILD")
      let mKbuildTxt  = either (const Nothing) tbContentUtf8 eKbuild
          mSrcInfoTxt = either (const Nothing) tbContentUtf8 eSrcInfo
          mPkgbTxt    = either (const Nothing) tbContentUtf8 ePkgb
          mXdata      = parsePkgbuildXdata <$> mPkgbTxt
      let eParsedKb = case mKbuildTxt of
            Nothing  -> Right Nothing
            Just txt -> case parseScript (T.unpack (joinRel pkgDir "KBUILD.kl")) txt of
              Left diag -> Left ("KBUILD.kl parse error: " <> formatDiag diag)
              Right sc  -> case checkModule sc of
                Left diag -> Left ("KBUILD.kl check error: " <> formatDiag diag)
                Right cm  -> Right (Just cm)
          eParsedSi = case mSrcInfoTxt of
            Nothing  -> Right Nothing
            Just txt -> Just <$> parseSrcInfo txt
      case (eParsedKb, eParsedSi) of
        (Left err, _) -> pure (Left err)
        (_, Left err) -> pure (Left err)
        (Right (Just cm), Right mSi) -> do
          let m   = cmMeta cm
              nm  = fromMaybe (trrSlug repo) (metaText "name" m)
              ver = case (metaText "version" m, metaText "release" m) of
                (Just v, Just r) -> v <> "-" <> r
                (Just v, Nothing) -> v
                _ -> "0"
              deps  = map parseDepSpec (fromMaybe [] (metaTextList "depends" m))
              mdeps = map parseDepSpec (fromMaybe [] (metaTextList "makedepends" m))
              cdeps = map parseDepSpec (fromMaybe [] (metaTextList "checkdepends" m))
              odeps = fromMaybe [] (metaTextList "optdepends" m)
              provs = fromMaybe [] (metaTextList "provides" m)
              fbUri = case metaText "feedback_uri" m of
                Just u  -> Just u
                Nothing -> mXdata >>= xrFeedbackUri
              parityWarns =
                maybe [] xrWarnings mXdata
                  ++ maybe [] (\si -> checkDualRecipeParityMeta arch cm si mXdata) mSi
          pure $ Right TangledRemoteRecipe
            { trmResolved       = repo
            , trmKind           = if isJust mSi then "KBUILD.kl (+PKGBUILD/.SRCINFO)" else "KBUILD.kl"
            , trmPkgBase        = nm
            , trmPkgNames       = [nm]
            , trmVersion        = ver
            , trmDesc           = fromMaybe (fromMaybe "" (trrDescription repo)) (metaText "description" m)
            , trmUrl            = case metaText "url" m of
                Just u  -> Just u
                Nothing -> trrWebsite repo
            , trmDepends        = deps
            , trmMakeDepends    = mdeps
            , trmCheckDepends   = cdeps
            , trmOptDepends     = odeps
            , trmProvides       = provs
            , trmHasSrcInfo     = isJust mSi
            , trmHasKbuild      = True
            , trmFeedbackUri    = fbUri
            , trmParityWarnings = parityWarns
            }
        (Right Nothing, Right (Just si)) ->
          let pnames = case pkgNames si of
                [] -> [siPkgBase si]
                xs -> xs
          in pure $ Right TangledRemoteRecipe
            { trmResolved       = repo
            , trmKind           = "PKGBUILD"
            , trmPkgBase        = siPkgBase si
            , trmPkgNames       = pnames
            , trmVersion        = fullVersion si
            , trmDesc           = siPkgDesc si
            , trmUrl            = siUrl si
            , trmDepends        = effectiveDepends arch si
            , trmMakeDepends    = effectiveMakeDepends arch si
            , trmCheckDepends   = effectiveCheckDepends arch si
            , trmOptDepends     = siOptDepends si
            , trmProvides       = siProvides si
            , trmHasSrcInfo     = True
            , trmHasKbuild      = False
            , trmFeedbackUri    = mXdata >>= xrFeedbackUri
            , trmParityWarnings = maybe [] xrWarnings mXdata
            }
        (Right Nothing, Right Nothing) -> do
          -- Check honestly if PKGBUILD exists without .SRCINFO (never execute PKGBUILD!)
          case mPkgbTxt of
            Just _ ->
              pure $ Right TangledRemoteRecipe
                { trmResolved       = repo
                , trmKind           = "PKGBUILD (missing .SRCINFO)"
                , trmPkgBase        = if T.null pkgDir then trrSlug repo else pkgDir
                , trmPkgNames       = [if T.null pkgDir then trrSlug repo else pkgDir]
                , trmVersion        = "(unknown — .SRCINFO missing)"
                , trmDesc           = fromMaybe "" (trrDescription repo)
                , trmUrl            = trrWebsite repo
                , trmDepends        = []
                , trmMakeDepends    = []
                , trmCheckDepends   = []
                , trmOptDepends     = []
                , trmProvides       = []
                , trmHasSrcInfo     = False
                , trmHasKbuild      = False
                , trmFeedbackUri    = mXdata >>= xrFeedbackUri
                , trmParityWarnings = "metadata: missing (.SRCINFO not found; PKGBUILD will not be executed)" : maybe [] xrWarnings mXdata
                }
            Nothing ->
              pure (Left ("no KBUILD.kl, .SRCINFO, or PKGBUILD found in " <> trrRepoDid repo <> (if T.null pkgDir then "" else "//" <> pkgDir)))
