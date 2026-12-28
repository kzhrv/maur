-- | Persistent local package provenance bindings (@$XDG_STATE_HOME/maur/bindings.json@,
-- schema @maur.bindings/v1@), parsed and serialized via 'Maur.Json' with
-- advisory lock protection and atomic temp+rename updates.
--
-- Stored as JSON rather than @kline@ @meta { ... }@ so arbitrary Arch package
-- names containing @+@, @=@, @<@, or @>@ round-trip verbatim without requiring
-- quoted keys in @kline@.
module Maur.Bindings
  ( TrackingMode (..)
  , renderTrackingMode
  , parseTrackingMode
  , PkgBinding (..)
  , BindingsStore (..)
  , emptyBindingsStore
  , bindingSourceId
  , renderBindingsJson
  , parseBindingsJson
  , readBindings
  , writeBindings
  , modifyBindings
  , upsertBindings
  , removeBindings
  , ReconcileStatus (..)
  , reconcileBindings
  , detectProviderSwitch
  ) where

import Control.Exception (IOException, bracket, displayException, try)
import Data.Foldable qualified as F
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.ByteString qualified as BS
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath (takeDirectory)
import System.IO (SeekMode (AbsoluteSeek))
import System.Posix.IO
  ( LockRequest (WriteLock)
  , OpenFileFlags (..)
  , OpenMode (WriteOnly)
  , closeFd
  , defaultFileFlags
  , openFd
  , waitToSetLock
  )
import System.Posix.Process (getProcessID)

import Maur.Config (MaurConfig, bindingsJsonFile, bindingsLockFile)
import Maur.Json (JVal (..), jField, jStr, jStrList, parseJson, renderJsonStr)
import Maur.Source (SourceId (..))

data TrackingMode
  = TrackDefaultBranch
  | TrackBranch
  | TrackTag
  | TrackCommit
  deriving (Eq, Show)

renderTrackingMode :: TrackingMode -> Text
renderTrackingMode TrackDefaultBranch = "default_branch"
renderTrackingMode TrackBranch        = "branch"
renderTrackingMode TrackTag           = "tag"
renderTrackingMode TrackCommit        = "commit"

parseTrackingMode :: Text -> Maybe TrackingMode
parseTrackingMode raw = case T.toLower (T.strip raw) of
  "default_branch" -> Just TrackDefaultBranch
  "branch"         -> Just TrackBranch
  "tag"            -> Just TrackTag
  "commit"         -> Just TrackCommit
  _                -> Nothing

data PkgBinding = PkgBinding
  { pbSourceKind      :: !Text          -- ^ @"tangled"@, @"github"@, or @"aur"@
  , pbSourceKey       :: !Text          -- ^ Flat 'sourceKey' matching ledger/caps/reviewed
  , pbRepoDid         :: !(Maybe Text)  -- ^ Repository DID for Tangled packages
  , pbGithubRepoId    :: !(Maybe Text)  -- ^ Permanent numeric GitHub repository ID (detects repo swaps)
  , pbGithubOwnerId   :: !(Maybe Text)  -- ^ Permanent numeric GitHub owner ID (detects transfers)
  , pbPkgDir          :: !Text          -- ^ Normalized @pkg_dir@ (@""@ for repo root)
  , pbPkgBase         :: !Text          -- ^ Arch @pkgbase@
  , pbKnotHost        :: !(Maybe Text)
  , pbOwnerDid        :: !(Maybe Text)
  , pbOwnerHandle     :: !(Maybe Text)
  , pbSlug            :: !(Maybe Text)
  , pbTrackingMode    :: !TrackingMode
  , pbTrackedRef      :: !(Maybe Text)
  , pbInstalledCommit :: !(Maybe Text)
  , pbInstalledVer    :: !Text
  , pbSplitSiblings   :: ![Text]
  }
  deriving (Eq, Show)

newtype BindingsStore = BindingsStore
  { bsPackages :: Map Text PkgBinding
  }
  deriving (Eq, Show)

emptyBindingsStore :: BindingsStore
emptyBindingsStore = BindingsStore Map.empty

bindingSourceId :: PkgBinding -> Maybe SourceId
bindingSourceId b = case pbSourceKind b of
  "aur"     -> Just (AurSource (pbPkgBase b))
  "tangled" -> TangledSource <$> pbRepoDid b <*> pure (pbPkgDir b)
  "github"  -> GithubSource <$> pbOwnerHandle b <*> pbSlug b <*> pure (pbPkgDir b)
  _         -> Nothing

renderMaybeStr :: Maybe Text -> Text
renderMaybeStr = maybe "null" renderJsonStr

renderBindingJson :: PkgBinding -> Text
renderBindingJson b =
  "{"
    <> "\"source_kind\":"       <> renderJsonStr (pbSourceKind b)
    <> ",\"source_key\":"       <> renderJsonStr (pbSourceKey b)
    <> ",\"repo_did\":"         <> renderMaybeStr (pbRepoDid b)
    <> maybe "" (\rid -> ",\"github_repo_id\":" <> renderJsonStr rid) (pbGithubRepoId b)
    <> maybe "" (\oid -> ",\"github_owner_id\":" <> renderJsonStr oid) (pbGithubOwnerId b)
    <> ",\"pkg_dir\":"          <> renderJsonStr (pbPkgDir b)
    <> ",\"pkgbase\":"          <> renderJsonStr (pbPkgBase b)
    <> ",\"knot_host\":"        <> renderMaybeStr (pbKnotHost b)
    <> ",\"owner_did\":"        <> renderMaybeStr (pbOwnerDid b)
    <> ",\"owner_handle\":"     <> renderMaybeStr (pbOwnerHandle b)
    <> ",\"slug\":"             <> renderMaybeStr (pbSlug b)
    <> ",\"tracking_mode\":"    <> renderJsonStr (renderTrackingMode (pbTrackingMode b))
    <> ",\"tracked_ref\":"      <> renderMaybeStr (pbTrackedRef b)
    <> ",\"installed_commit\":" <> renderMaybeStr (pbInstalledCommit b)
    <> ",\"installed_ver\":"    <> renderJsonStr (pbInstalledVer b)
    <> ",\"split_siblings\":["  <> T.intercalate "," (map renderJsonStr (pbSplitSiblings b)) <> "]"
    <> "}"

renderBindingsJson :: BindingsStore -> Text
renderBindingsJson (BindingsStore pkgs) =
  let entries =
        [ "    " <> renderJsonStr nm <> ": " <> renderBindingJson b
        | (nm, b) <- Map.toAscList pkgs
        ]
      body = if null entries
        then "{}"
        else "{\n" <> T.intercalate ",\n" entries <> "\n  }"
  in "{\n"
       <> "  \"schema\": \"maur.bindings/v1\",\n"
       <> "  \"packages\": " <> body <> "\n"
       <> "}\n"

parseBindingsJson :: Text -> Either Text BindingsStore
parseBindingsJson raw = do
  root <- parseJson (T.strip raw)
  schema <- case jField "schema" root >>= jStr of
    Just s  -> Right s
    Nothing -> Left "bindings.json missing 'schema' field"
  if schema /= "maur.bindings/v1"
    then Left ("unsupported bindings.json schema: " <> schema)
    else case jField "packages" root of
      Just (JObj pm) -> do
        pairs <- traverse (\(k, v) -> (k,) <$> parseBindingVal k v) (Map.toAscList pm)
        Right (BindingsStore (Map.fromList pairs))
      _ -> Left "bindings.json missing 'packages' object"

parseBindingVal :: Text -> JVal -> Either Text PkgBinding
parseBindingVal pkgNm v = do
  kind <- reqStr "source_kind"
  skey <- reqStr "source_key"
  base <- reqStr "pkgbase"
  ver  <- reqStr "installed_ver"
  let tmode = fromMaybe TrackDefaultBranch (jField "tracking_mode" v >>= jStr >>= parseTrackingMode)
      sibs  = fromMaybe [pkgNm] (jField "split_siblings" v >>= jStrList)
  Right PkgBinding
    { pbSourceKind      = kind
    , pbSourceKey       = skey
    , pbRepoDid         = optStr "repo_did"
    , pbGithubRepoId    = optStr "github_repo_id"
    , pbGithubOwnerId   = optStr "github_owner_id"
    , pbPkgDir          = fromMaybe "" (optStr "pkg_dir")
    , pbPkgBase         = base
    , pbKnotHost        = optStr "knot_host"
    , pbOwnerDid        = optStr "owner_did"
    , pbOwnerHandle     = optStr "owner_handle"
    , pbSlug            = optStr "slug"
    , pbTrackingMode    = tmode
    , pbTrackedRef      = optStr "tracked_ref"
    , pbInstalledCommit = optStr "installed_commit"
    , pbInstalledVer    = ver
    , pbSplitSiblings   = sibs
    }
  where
    reqStr k = case jField k v >>= jStr of
      Just s  -> Right s
      Nothing -> Left ("bindings.json entry '" <> pkgNm <> "' missing '" <> k <> "'")
    optStr k = jField k v >>= jStr

withBindingsLock :: MaurConfig -> IO a -> IO a
withBindingsLock cfg action = do
  let lockPath = bindingsLockFile cfg
  createDirectoryIfMissing True (takeDirectory lockPath)
  bracket
    (openFd lockPath WriteOnly defaultFileFlags { creat = Just 0o600 })
    closeFd
    (\fd -> waitToSetLock fd (WriteLock, AbsoluteSeek, 0, 0) >> action)

readBindings :: MaurConfig -> IO (Either Text BindingsStore)
readBindings cfg = do
  let path = bindingsJsonFile cfg
  exists <- doesFileExist path
  if not exists
    then pure (Right emptyBindingsStore)
    else do
      eBytes <- try @IOException (BS.readFile path)
      pure $ case eBytes of
        Left err -> Left ("failed reading bindings.json: " <> T.pack (displayException err))
        Right bs -> parseBindingsJson (TE.decodeUtf8Lenient bs)

writeBindings :: MaurConfig -> BindingsStore -> IO (Either Text ())
writeBindings cfg store =
  withBindingsLock cfg (writeBindingsUnlocked cfg store)

writeBindingsUnlocked :: MaurConfig -> BindingsStore -> IO (Either Text ())
writeBindingsUnlocked cfg store = do
  let path = bindingsJsonFile cfg
  createDirectoryIfMissing True (takeDirectory path)
  pid <- getProcessID
  let tmp = path <> ".tmp." <> show pid
  eRes <- try @IOException $ do
    BS.writeFile tmp (TE.encodeUtf8 (renderBindingsJson store))
    renameFile tmp path
  case eRes of
    Right () -> pure (Right ())
    Left err -> do
      _ <- try @IOException (removeFile tmp)
      pure (Left ("failed writing bindings.json: " <> T.pack (displayException err)))

modifyBindings :: MaurConfig -> (BindingsStore -> BindingsStore) -> IO (Either Text BindingsStore)
modifyBindings cfg f =
  withBindingsLock cfg $ do
    eCur <- readBindings cfg
    case eCur of
      Left err -> pure (Left err)
      Right cur -> do
        let next = f cur
        eWr <- writeBindingsUnlocked cfg next
        pure (next <$ eWr)

upsertBindings :: MaurConfig -> [(Text, PkgBinding)] -> IO (Either Text BindingsStore)
upsertBindings cfg pairs =
  modifyBindings cfg (\(BindingsStore m) -> BindingsStore (F.foldl' (\acc (k, v) -> Map.insert k v acc) m pairs))

removeBindings :: MaurConfig -> [Text] -> IO (Either Text BindingsStore)
removeBindings cfg names =
  modifyBindings cfg (\(BindingsStore m) -> BindingsStore (F.foldl' (flip Map.delete) m names))

-- ---------------------------------------------------------------------------
-- Reconciliation against `pacman -Q` & provider-switch detection

data ReconcileStatus
  = BindOk
  | BindLocallyModified !Text   -- ^ Actual version reported by @pacman -Q@
  | BindExternallyRemoved       -- ^ Present in @bindings.json@, absent from @pacman -Q@
  deriving (Eq, Show)

reconcileBindings :: Map Text Text -> BindingsStore -> [(Text, PkgBinding, ReconcileStatus)]
reconcileBindings installed (BindingsStore pkgs) =
  [ (nm, b, statusFor nm b)
  | (nm, b) <- Map.toAscList pkgs
  ]
  where
    statusFor nm b = case Map.lookup nm installed of
      Nothing -> BindExternallyRemoved
      Just actualVer
        | actualVer == pbInstalledVer b -> BindOk
        | otherwise                     -> BindLocallyModified actualVer

-- | Check whether installing @pkgname@ from @newSrc@ switches away from an
-- already-bound different 'SourceId'.
detectProviderSwitch :: Text -> SourceId -> BindingsStore -> Maybe PkgBinding
detectProviderSwitch pkgNm newSrc (BindingsStore pkgs) =
  case Map.lookup pkgNm pkgs of
    Just existing
      | bindingSourceId existing /= Just newSrc -> Just existing
    _ -> Nothing
