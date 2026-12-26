-- | Unified package recipe abstraction supporting both legacy Arch
-- @PKGBUILD@/@.SRCINFO@ directories (primary on Day 1) and native
-- @KBUILD.kl@ multi-entry @kline@ recipes.
module Maur.Recipe
  ( Recipe (..)
  , loadRecipeDir
  , recipeDir
  , recipeBaseName
  , recipeVersion
  , recipeEpoch
  , recipeDesc
  , recipeUrl
  , recipeArch
  , recipeLicense
  , recipeGroups
  , recipeOptions
  , recipeBackup
  , recipeKindLabel
  , recipeDepends
  , recipeMakeDepends
  , recipeCheckDepends
  , recipeOptDepends
  , recipeProvides
  , recipeConflicts
  , recipeReplaces
  , recipeSources
  , recipeNoExtract
  , recipeSha256Sums
  , recipeValidPgpKeys
  , recipeHasEntry
  ) where

import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Kline.Backend.Verify (VerifySummary (..), verifyReport)
import Kline.Frontend.Check (CheckedModule (..), selectEntry)
import Kline.Frontend.Lower (lowerScript)
import Kline.Frontend.Meta (metaText, metaTextList)
import Kline.Frontend.Span (formatDiag)
import Kline.Hooks (loadModuleFile)

import Maur.SrcInfo
  ( DepSpec
  , SrcInfo (..)
  , effectiveCheckDepends
  , effectiveConflicts
  , effectiveDepends
  , effectiveMakeDepends
  , effectiveProvides
  , fullVersion
  , parseDepSpec
  , parseSrcInfo
  )

-- | A buildable package recipe located in a directory on disk.
data Recipe
  = LegacyPkgbuild !FilePath !SrcInfo
  | NativeKbuild   !FilePath !CheckedModule
  deriving (Eq, Show)

-- | Inspect a package directory with zero code execution:
-- prefers @KBUILD.kl@ when present, otherwise parses @.SRCINFO@ alongside @PKGBUILD@.
loadRecipeDir :: FilePath -> IO (Either Text Recipe)
loadRecipeDir dir = do
  let kbuildPath  = dir </> "KBUILD.kl"
      srcInfoPath = dir </> ".SRCINFO"
      pkgbuild    = dir </> "PKGBUILD"
  hasKbuild <- doesFileExist kbuildPath
  if hasKbuild
    then loadModuleFile kbuildPath >>= \case
      Left diag -> pure (Left (formatDiag diag))
      Right m ->
        case (metaText "name" (cmMeta m), metaText "version" (cmMeta m)) of
          (Just _, Just _) ->
            case selectEntry (Just "packagelist") m of
              Right pkgEntry -> case verifyReport (lowerScript pkgEntry) of
                Left errs ->
                  pure (Left (T.pack kbuildPath <> ": KBUILD.kl entry 'packagelist' verification failed: " <> T.intercalate "; " errs))
                Right s | vsHasUnboundedRepeat s ->
                  pure (Left (T.pack kbuildPath <> ": KBUILD.kl entry 'packagelist' must not contain an unbounded 'repeat' (specify 'max=N')"))
                Right _ -> pure (Right (NativeKbuild dir m))
              Left _ -> pure (Right (NativeKbuild dir m))
          _ -> pure (Left (T.pack kbuildPath <> ": KBUILD.kl meta { ... } requires 'name' and 'version'"))
    else do
      hasSrcInfo  <- doesFileExist srcInfoPath
      hasPkgbuild <- doesFileExist pkgbuild
      if not hasPkgbuild
        then pure (Left (T.pack dir <> ": missing PKGBUILD (and no KBUILD.kl found)"))
        else if not hasSrcInfo
          then pure (Left (T.pack dir <> ": missing .SRCINFO (generate with 'makepkg --printsrcinfo > .SRCINFO')"))
          else do
            txt <- TE.decodeUtf8Lenient <$> BS.readFile srcInfoPath
            pure (LegacyPkgbuild dir <$> parseSrcInfo txt)

recipeDir :: Recipe -> FilePath
recipeDir (LegacyPkgbuild d _) = d
recipeDir (NativeKbuild d _)   = d

recipeBaseName :: Recipe -> Text
recipeBaseName (LegacyPkgbuild _ si) = siPkgBase si
recipeBaseName (NativeKbuild _ m)    = fromMaybe "unknown" (metaText "name" (cmMeta m))

recipeVersion :: Recipe -> Text
recipeVersion (LegacyPkgbuild _ si) = fullVersion si
recipeVersion (NativeKbuild _ m) =
  let ver = fromMaybe "0" (metaText "version" (cmMeta m))
      base = case metaText "release" (cmMeta m) of
        Just rel -> ver <> "-" <> rel
        Nothing  -> ver
  in case metaText "epoch" (cmMeta m) of
       Just ep | not (T.null ep) -> ep <> ":" <> base
       _                         -> base

recipeEpoch :: Recipe -> Maybe Text
recipeEpoch (LegacyPkgbuild _ si) = siEpoch si
recipeEpoch (NativeKbuild _ m)    = metaText "epoch" (cmMeta m)

recipeGroups :: Recipe -> [Text]
recipeGroups (LegacyPkgbuild _ _) = []
recipeGroups (NativeKbuild _ m)   = fromMaybe [] (metaTextList "groups" (cmMeta m))

recipeOptions :: Recipe -> [Text]
recipeOptions (LegacyPkgbuild _ _) = []
recipeOptions (NativeKbuild _ m)   = fromMaybe [] (metaTextList "options" (cmMeta m))

recipeBackup :: Recipe -> [Text]
recipeBackup (LegacyPkgbuild _ _) = []
recipeBackup (NativeKbuild _ m)   = fromMaybe [] (metaTextList "backup" (cmMeta m))

-- | Whether a native @KBUILD.kl@ defines the named @entry \<name\>@.
recipeHasEntry :: Text -> Recipe -> Bool
recipeHasEntry _ (LegacyPkgbuild _ _) = False
recipeHasEntry nm (NativeKbuild _ m)  =
  either (const False) (const True) (selectEntry (Just nm) m)

recipeDesc :: Recipe -> Text
recipeDesc (LegacyPkgbuild _ si) = siPkgDesc si
recipeDesc (NativeKbuild _ m)    = fromMaybe "" (metaText "description" (cmMeta m))

recipeUrl :: Recipe -> Maybe Text
recipeUrl (LegacyPkgbuild _ si) = siUrl si
recipeUrl (NativeKbuild _ m)    = metaText "url" (cmMeta m)

recipeArch :: Recipe -> [Text]
recipeArch (LegacyPkgbuild _ si) = siArch si
recipeArch (NativeKbuild _ m)    = fromMaybe ["x86_64"] (metaTextList "arch" (cmMeta m))

recipeLicense :: Recipe -> [Text]
recipeLicense (LegacyPkgbuild _ si) = siLicense si
recipeLicense (NativeKbuild _ m)    = fromMaybe [] (metaTextList "license" (cmMeta m))

recipeKindLabel :: Recipe -> Text
recipeKindLabel LegacyPkgbuild {} = "PKGBUILD"
recipeKindLabel NativeKbuild {}   = "KBUILD.kl"

recipeDepends :: Text -> Recipe -> [DepSpec]
recipeDepends arch (LegacyPkgbuild _ si) = effectiveDepends arch si
recipeDepends _    (NativeKbuild _ m)    = map parseDepSpec (fromMaybe [] (metaTextList "depends" (cmMeta m)))

recipeMakeDepends :: Text -> Recipe -> [DepSpec]
recipeMakeDepends arch (LegacyPkgbuild _ si) = effectiveMakeDepends arch si
recipeMakeDepends _    (NativeKbuild _ m)    = map parseDepSpec (fromMaybe [] (metaTextList "makedepends" (cmMeta m)))

recipeCheckDepends :: Text -> Recipe -> [DepSpec]
recipeCheckDepends arch (LegacyPkgbuild _ si) = effectiveCheckDepends arch si
recipeCheckDepends _    (NativeKbuild _ m)    = map parseDepSpec (fromMaybe [] (metaTextList "checkdepends" (cmMeta m)))

recipeOptDepends :: Recipe -> [Text]
recipeOptDepends (LegacyPkgbuild _ si) = siOptDepends si
recipeOptDepends (NativeKbuild _ m)    = fromMaybe [] (metaTextList "optdepends" (cmMeta m))

recipeProvides :: Text -> Recipe -> [Text]
recipeProvides arch (LegacyPkgbuild _ si) = effectiveProvides arch si
recipeProvides _    (NativeKbuild _ m)    = fromMaybe [] (metaTextList "provides" (cmMeta m))

recipeConflicts :: Text -> Recipe -> [Text]
recipeConflicts arch (LegacyPkgbuild _ si) = effectiveConflicts arch si
recipeConflicts _    (NativeKbuild _ m)    = fromMaybe [] (metaTextList "conflicts" (cmMeta m))

recipeReplaces :: Recipe -> [Text]
recipeReplaces (LegacyPkgbuild _ si) = siReplaces si
recipeReplaces (NativeKbuild _ m)    = fromMaybe [] (metaTextList "replaces" (cmMeta m))

recipeSources :: Recipe -> [Text]
recipeSources (LegacyPkgbuild _ si) = siSources si
recipeSources (NativeKbuild _ m)    = fromMaybe [] (metaTextList "sources" (cmMeta m))

recipeNoExtract :: Recipe -> [Text]
recipeNoExtract (LegacyPkgbuild _ si) = siNoExtract si
recipeNoExtract (NativeKbuild _ m)    = fromMaybe [] (metaTextList "noextract" (cmMeta m))

recipeSha256Sums :: Recipe -> [Text]
recipeSha256Sums (LegacyPkgbuild _ _) = []
recipeSha256Sums (NativeKbuild _ m)   = fromMaybe [] (metaTextList "sha256sums" (cmMeta m))

recipeValidPgpKeys :: Recipe -> [Text]
recipeValidPgpKeys (LegacyPkgbuild _ si) = siValidPgpKeys si
recipeValidPgpKeys (NativeKbuild _ m)    = fromMaybe [] (metaTextList "validpgpkeys" (cmMeta m))
