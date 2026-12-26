-- | Zero-execution lexical @PKGBUILD@ @xdata@ parser & preservative writer,
-- static @KBUILD.kl@ @meta.feedback_uri@ reader/writer, dual-recipe scaffolding
-- templates, and cross-recipe parity verification.
module Maur.Xdata
  ( XdataResult (..)
  , parsePkgbuildXdata
  , upsertPkgbuildFeedbackXdata
  , readKbuildFeedbackMeta
  , upsertKbuildFeedbackMeta
  , extractFeedbackUriRepoDid
  , checkDualRecipeParityMeta
  , checkLocalDualRecipeParity
  , scaffoldKbuildTemplate
  , scaffoldPkgbuildTemplate
  , scaffoldSrcInfoTemplate
  ) where

import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isSpace)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Kline.Frontend.Check (CheckedModule (..))
import Kline.Frontend.Meta (metaText, metaTextList)
import Kline.Frontend.Parser (parseScript)
import Kline.Frontend.Span (formatDiag)
import Kline.Hooks (loadModuleFile)

import Maur.SrcInfo
  ( ChecksumAlgo (..)
  , SrcInfo (..)
  , effectiveConflicts
  , effectiveDepends
  , effectiveMakeDepends
  , effectiveProvides
  , fullVersion
  , parseDepSpec
  , parseSrcInfo
  )

data XdataResult = XdataResult
  { xrEntries       :: ![(Text, Text)]
  , xrFeedbackUri   :: !(Maybe Text)
  , xrFeedbackTitle :: !(Maybe Text)
  , xrWarnings      :: ![Text]
  }
  deriving (Eq, Show)

-- | Safely and lexically scan top-level @xdata=( ... )@ and @xdata+=( ... )@
-- arrays in a @PKGBUILD@ without ever executing shell code.
--
-- Accepts single-quoted literals, expansion-free double-quoted literals, and
-- simple barewords. Dynamic expressions (@$(...)@, @`...`@, @$VAR@) are NEVER
-- evaluated and are recorded as warnings.
parsePkgbuildXdata :: Text -> XdataResult
parsePkgbuildXdata src =
  let (entries, warns) = scanLines 0 False [] [] (T.lines src)
      revEntries = reverse entries
      lookupLast k = case [v | (ek, v) <- revEntries, ek == k] of
        [] -> Nothing
        xs -> Just (last xs)
  in XdataResult
       { xrEntries       = revEntries
       , xrFeedbackUri   = lookupLast "tangled.feedback.uri"
       , xrFeedbackTitle = lookupLast "tangled.feedback.title"
       , xrWarnings      = reverse warns
       }
  where
    scanLines :: Int -> Bool -> [(Text, Text)] -> [Text] -> [Text] -> ([(Text, Text)], [Text])
    scanLines _ _ accE accW [] = (accE, accW)
    scanLines depth inArr accE accW (rawLine : rest) =
      let line = stripUnquotedComment rawLine
          trimmed = T.strip line
      in if inArr
           then
             let (beforeClose, afterClose) = breakOutsideQuotes ')' trimmed
                 (es, ws) = parseArrayTokens beforeClose
                 accE' = reverse es ++ accE
                 accW' = reverse ws ++ accW
             in if T.null afterClose
                  then scanLines depth True accE' accW' rest
                  else scanLines depth False accE' accW' rest
           else
             let depth' = updateBraceDepth depth trimmed
             in if depth == 0 && (isXdataAssign trimmed)
                  then
                    let (_, afterEq) = T.breakOn "(" trimmed
                        inside0 = T.drop 1 afterEq
                        (beforeClose, afterClose) = breakOutsideQuotes ')' inside0
                        (es, ws) = parseArrayTokens beforeClose
                        accE' = reverse es ++ accE
                        accW' = reverse ws ++ accW
                    in if T.null afterClose
                         then scanLines depth' True accE' accW' rest
                         else scanLines depth' False accE' accW' rest
                  else scanLines depth' False accE accW rest

isXdataAssign :: Text -> Bool
isXdataAssign t =
  let s = T.stripStart t
  in case T.stripPrefix "xdata" s of
       Nothing -> False
       Just r0 ->
         let r1 = T.stripStart r0
         in ("=(" `T.isPrefixOf` r1) || ("+=(" `T.isPrefixOf` r1)

updateBraceDepth :: Int -> Text -> Int
updateBraceDepth d0 txt = go d0 False False (T.unpack txt)
  where
    go d _ _ [] = max 0 d
    go d True dq ('\'' : cs) = go d False dq cs
    go d True dq (_ : cs)    = go d True dq cs
    go d sq True ('\\' : _ : cs) = go d sq True cs
    go d sq True ('"' : cs)  = go d sq False cs
    go d sq True (_ : cs)    = go d sq True cs
    go d False False ('\'' : cs) = go d True False cs
    go d False False ('"' : cs)  = go d False True cs
    go d False False ('{' : cs)  = go (d + 1) False False cs
    go d False False ('}' : cs)  = go (max 0 (d - 1)) False False cs
    go d False False (_ : cs)    = go d False False cs

stripUnquotedComment :: Text -> Text
stripUnquotedComment txt = T.pack (go False False (T.unpack txt))
  where
    go _ _ [] = []
    go True dq ('\'' : cs)       = '\'' : go False dq cs
    go True dq (c : cs)          = c : go True dq cs
    go sq True ('\\' : c : cs)   = '\\' : c : go sq True cs
    go sq True ('"' : cs)        = '"' : go sq False cs
    go sq True (c : cs)          = c : go sq True cs
    go False False ('#' : _)     = []
    go False False ('\'' : cs)   = '\'' : go True False cs
    go False False ('"' : cs)    = '"' : go False True cs
    go False False (c : cs)      = c : go False False cs

breakOutsideQuotes :: Char -> Text -> (Text, Text)
breakOutsideQuotes target txt = go False False [] (T.unpack txt)
  where
    go _ _ acc [] = (T.pack (reverse acc), "")
    go True dq acc ('\'' : cs)     = go False dq ('\'' : acc) cs
    go True dq acc (c : cs)        = go True dq (c : acc) cs
    go sq True acc ('\\' : c : cs) = go sq True (c : '\\' : acc) cs
    go sq True acc ('"' : cs)      = go sq False ('"' : acc) cs
    go sq True acc (c : cs)        = go sq True (c : acc) cs
    go False False acc (c : cs)
      | c == target = (T.pack (reverse acc), T.pack (c : cs))
      | c == '\''   = go True False ('\'' : acc) cs
      | c == '"'    = go False True ('"' : acc) cs
      | otherwise   = go False False (c : acc) cs

parseArrayTokens :: Text -> ([(Text, Text)], [Text])
parseArrayTokens = go [] [] . T.unpack
  where
    go es ws [] = (reverse es, reverse ws)
    go es ws (c : cs)
      | isSpace c = go es ws cs
      | c == '\'' =
          let (litPart, rest) = break (== '\'') cs
          in case rest of
               ('\'' : after) ->
                 let tok = T.pack litPart
                 in case splitKv tok of
                      Just kv -> go (kv : es) ws after
                      Nothing -> go es (("ignoring malformed xdata entry: " <> tok) : ws) after
               _ -> (reverse es, reverse ("unterminated single-quoted xdata entry" : ws))
      | c == '"' =
          let (dqPart, rest) = takeDoubleQuoted [] cs
          in case rest of
               Just after ->
                 let tok = T.pack dqPart
                 in if hasShellExpansion tok
                      then go es (("refusing dynamic shell expansion in double-quoted xdata entry: " <> tok) : ws) after
                      else case splitKv tok of
                        Just kv -> go (kv : es) ws after
                        Nothing -> go es (("ignoring malformed xdata entry: " <> tok) : ws) after
               Nothing -> (reverse es, reverse ("unterminated double-quoted xdata entry" : ws))
      | otherwise =
          let (wordPart, rest) = break (\ch -> isSpace ch || ch == ')') (c : cs)
              tok = T.pack wordPart
          in if hasShellExpansion tok || not (isSafeBareword tok)
               then go es (("refusing dynamic/unsafe bare xdata entry: " <> tok) : ws) rest
               else case splitKv tok of
                 Just kv -> go (kv : es) ws rest
                 Nothing -> go es (("ignoring malformed bare xdata entry: " <> tok) : ws) rest

    takeDoubleQuoted acc [] = (reverse acc, Nothing)
    takeDoubleQuoted acc ('\\' : ch : cs) = takeDoubleQuoted (ch : '\\' : acc) cs
    takeDoubleQuoted acc ('"' : cs) = (reverse acc, Just cs)
    takeDoubleQuoted acc (ch : cs) = takeDoubleQuoted (ch : acc) cs

hasShellExpansion :: Text -> Bool
hasShellExpansion t =
  T.any (\c -> c == '$' || c == '`' || c == '\\' || c == '\n' || c == '\r') t

isSafeBareword :: Text -> Bool
isSafeBareword = T.all (\c -> isAlphaNum c || c `elem` ("._:/@=-+" :: String))

splitKv :: Text -> Maybe (Text, Text)
splitKv tok =
  let (k, rest) = T.breakOn "=" tok
  in case T.stripPrefix "=" rest of
       Just v | not (T.null (T.strip k)) -> Just (T.strip k, v)
       _ -> Nothing

-- | Preservatively update or insert @tangled.feedback.uri@ (and optional
-- @tangled.feedback.title@) in a @PKGBUILD@ without disturbing unrelated
-- @xdata@ entries (including @makepkg@'s reserved @pkgtype@) or executing shell.
upsertPkgbuildFeedbackXdata :: Text -> Text -> Maybe Text -> Text
upsertPkgbuildFeedbackXdata src uri mTitle =
  let existing = parsePkgbuildXdata src
      kept =
        [ (k, v)
        | (k, v) <- xrEntries existing
        , k /= "tangled.feedback.uri"
        , k /= "tangled.feedback.title"
        ]
      addTitle = maybe [] (\t -> [("tangled.feedback.title", t)]) mTitle
      updated = kept ++ addTitle ++ [("tangled.feedback.uri", uri)]
      renderedBlock =
        "xdata=(\n"
          <> T.unlines ["  '" <> escapeSingle k <> "=" <> escapeSingle v <> "'" | (k, v) <- updated]
          <> ")"
      ls = T.lines src
  in case replaceFirstXdataBlock ls renderedBlock of
       Just outLines -> T.unlines outLines
       Nothing ->
         let trimmedEnd = T.dropWhileEnd (== '\n') src
             sep = if T.null trimmedEnd then "" else "\n\n"
         in trimmedEnd <> sep <> renderedBlock <> "\n"
  where
    escapeSingle = T.replace "'" "'\\''"

replaceFirstXdataBlock :: [Text] -> Text -> Maybe [Text]
replaceFirstXdataBlock ls renderedBlock = go 0 [] ls
  where
    repLines = T.lines (T.dropWhileEnd (== '\n') renderedBlock)
    go _ _ [] = Nothing
    go depth acc (l : rest) =
      let clean = T.strip (stripUnquotedComment l)
          depth' = updateBraceDepth depth clean
      in if depth == 0 && isXdataAssign clean
           then
             let (_, afterParen) = T.breakOn "(" clean
                 (_, afterClose) = breakOutsideQuotes ')' (T.drop 1 afterParen)
                 tailRest = if T.null afterClose then dropUntilClose rest else rest
             in Just (reverse acc ++ repLines ++ tailRest)
           else go depth' (l : acc) rest

    dropUntilClose [] = []
    dropUntilClose (x : xs) =
      let (_, afterClose) = breakOutsideQuotes ')' (stripUnquotedComment x)
      in if T.null afterClose then dropUntilClose xs else xs

-- | Extract static @feedback_uri@ and @feedback_title@ from a checked @KBUILD.kl@.
readKbuildFeedbackMeta :: CheckedModule -> (Maybe Text, Maybe Text)
readKbuildFeedbackMeta cm =
  ( metaText "feedback_uri" (cmMeta cm)
  , metaText "feedback_title" (cmMeta cm)
  )

-- | Preservatively update or insert @feedback_uri@ (and optional @feedback_title@)
-- inside @KBUILD.kl@'s static @meta { ... }@ block and verify it still parses cleanly.
upsertKbuildFeedbackMeta :: Text -> Text -> Maybe Text -> Either Text Text
upsertKbuildFeedbackMeta src uri mTitle =
  let ls = T.lines src
      updated = updateMetaLines ls
  in case updated of
       Nothing -> Left "KBUILD.kl missing static `meta { ... }` block"
       Just newSrc ->
         case parseScript "KBUILD.kl" newSrc of
           Left diag -> Left ("updated KBUILD.kl failed syntax validation: " <> formatDiag diag)
           Right _   -> Right newSrc
  where
    uriLine   = "  feedback_uri = \"" <> escapeDq uri <> "\""
    titleLine = fmap (\t -> "  feedback_title = \"" <> escapeDq t <> "\"") mTitle
    escapeDq  = T.replace "\"" "\\\"" . T.replace "\\" "\\\\"

    updateMetaLines = findMeta []
    findMeta _ [] = Nothing
    findMeta pre (l : rest)
      | "meta" `T.isPrefixOf` T.stripStart l && "{" `T.isInfixOf` l =
          let (body, closingAndAfter) = span (\x -> T.strip x /= "}") rest
              filtered = filter (not . isFeedbackMetaLine) body
              inserted = filtered ++ maybe [] pure titleLine ++ [uriLine]
          in Just (T.unlines (reverse pre ++ [l] ++ inserted ++ closingAndAfter))
      | otherwise = findMeta (l : pre) rest

    isFeedbackMetaLine ln =
      let s = T.stripStart ln
      in "feedback_uri" `T.isPrefixOf` s || "feedback_title" `T.isPrefixOf` s

-- | Extract the Tangled repository DID from a canonical AT-URI
-- (@at://did:plc:.../org.tangled.track.ticket/<rkey>@).
extractFeedbackUriRepoDid :: Text -> Maybe Text
extractFeedbackUriRepoDid raw = do
  rest <- T.stripPrefix "at://" (T.strip raw)
  let (did, afterDid) = T.breakOn "/" rest
  if "did:" `T.isPrefixOf` did && "/org.tangled.track.ticket/" `T.isPrefixOf` afterDid
    then Just did
    else Nothing

-- | Pure zero-execution parity check comparing @KBUILD.kl@ @meta@ against
-- @.SRCINFO@ and lexical @PKGBUILD@ @xdata@.
checkDualRecipeParityMeta :: Text -> CheckedModule -> SrcInfo -> Maybe XdataResult -> [Text]
checkDualRecipeParityMeta arch cm si mXd =
  let m = cmMeta cm
      kbVer =
        let base = case (metaText "version" m, metaText "release" m) of
              (Just v, Just r) -> v <> "-" <> r
              (Just v, Nothing) -> v
              _ -> ""
        in case metaText "epoch" m of
             Just ep | not (T.null ep) && not (T.null base) -> ep <> ":" <> base
             _                                              -> base
      siVer    = fullVersion si
      kbArch   = fromMaybe ["x86_64"] (metaTextList "arch" m)
      kbDeps   = map parseDepSpec (fromMaybe [] (metaTextList "depends" m))
      kbMdeps  = map parseDepSpec (fromMaybe [] (metaTextList "makedepends" m))
      kbOdeps  = fromMaybe [] (metaTextList "optdepends" m)
      kbProvs  = fromMaybe [] (metaTextList "provides" m)
      kbConfs  = fromMaybe [] (metaTextList "conflicts" m)
      kbSrcs   = fromMaybe [] (metaTextList "sources" m)
      kbShas   = fromMaybe [] (metaTextList "sha256sums" m)
      kbFb     = metaText "feedback_uri" m
      pbFb     = mXd >>= xrFeedbackUri
      siDeps   = effectiveDepends arch si
      siMdeps  = effectiveMakeDepends arch si
      siProvs  = effectiveProvides arch si
      siConfs  = effectiveConflicts arch si
      siOdeps  = siOptDepends si
      siShas   = fromMaybe [] (Map.lookup ChkSha256 (siChecksums si))
  in [ "dual-recipe drift: KBUILD.kl version (" <> kbVer <> ") /= .SRCINFO (" <> siVer <> ")"
     | not (T.null kbVer) && kbVer /= siVer
     ]
     ++ [ "dual-recipe drift: KBUILD.kl arch (" <> T.unwords kbArch <> ") /= .SRCINFO (" <> T.unwords (siArch si) <> ")"
        | not (null (siArch si)) && kbArch /= siArch si
        ]
     ++ [ "dual-recipe drift: KBUILD.kl depends differ from .SRCINFO"
        | Set.fromList kbDeps /= Set.fromList siDeps
        ]
     ++ [ "dual-recipe drift: KBUILD.kl makedepends differ from .SRCINFO"
        | Set.fromList kbMdeps /= Set.fromList siMdeps
        ]
     ++ [ "dual-recipe drift: KBUILD.kl optdepends differ from .SRCINFO"
        | Set.fromList kbOdeps /= Set.fromList siOdeps
        ]
     ++ [ "dual-recipe drift: KBUILD.kl provides differ from .SRCINFO"
        | Set.fromList kbProvs /= Set.fromList siProvs
        ]
     ++ [ "dual-recipe drift: KBUILD.kl conflicts differ from .SRCINFO"
        | Set.fromList kbConfs /= Set.fromList siConfs
        ]
     ++ [ "dual-recipe drift: KBUILD.kl sources differ from .SRCINFO"
        | not (null kbSrcs) && not (null (siSources si)) && kbSrcs /= siSources si
        ]
     ++ [ "dual-recipe drift: KBUILD.kl sha256sums differ from .SRCINFO"
        | not (null kbShas) && not (null siShas) && kbShas /= siShas
        ]
     ++ [ "dual-recipe drift: KBUILD.kl feedback_uri (" <> fromMaybe "(none)" kbFb <> ") /= PKGBUILD xdata (" <> fromMaybe "(none)" pbFb <> ")"
        | kbFb /= pbFb && (kbFb /= Nothing || pbFb /= Nothing)
        ]

-- | Check a local recipe directory for dual-recipe parity drift (zero execution).
checkLocalDualRecipeParity :: Text -> FilePath -> IO [Text]
checkLocalDualRecipeParity arch dir = do
  let kbPath = dir </> "KBUILD.kl"
      siPath = dir </> ".SRCINFO"
      pbPath = dir </> "PKGBUILD"
  hasKb <- doesFileExist kbPath
  hasPb <- doesFileExist pbPath
  if not (hasKb && hasPb)
    then pure []
    else do
      hasSi <- doesFileExist siPath
      if not hasSi
        then pure ["dual-recipe drift: PKGBUILD exists alongside KBUILD.kl, but .SRCINFO is missing"]
        else do
          eCm <- loadModuleFile kbPath
          siRaw <- TE.decodeUtf8Lenient <$> BS.readFile siPath
          pbRaw <- TE.decodeUtf8Lenient <$> BS.readFile pbPath
          let xd = parsePkgbuildXdata pbRaw
          pure $ case (eCm, parseSrcInfo siRaw) of
            (Left diag, _) -> ["KBUILD.kl check failed: " <> formatDiag diag]
            (_, Left err)  -> [".SRCINFO parse failed: " <> err]
            (Right cm, Right si) ->
              xrWarnings xd ++ checkDualRecipeParityMeta arch cm si (Just xd)

-- ---------------------------------------------------------------------------
-- Dual-recipe scaffolding templates for `maur init`

scaffoldKbuildTemplate :: Text -> Text -> Maybe Text -> Text
scaffoldKbuildTemplate name desc mFeedbackUri =
  T.unlines $
    [ "# Native zero-bash kline recipe for maur (paired with PKGBUILD + .SRCINFO)"
    , "meta {"
    , "  name = \"" <> name <> "\""
    , "  version = \"0.1.0\""
    , "  release = \"1\""
    , "  description = \"" <> desc <> "\""
    , "  url = \"https://tangled.org\""
    , "  arch = [\"any\"]"
    , "  license = [\"MIT\"]"
    , "  depends = []"
    , "  makedepends = []"
    , "  sources = []"
    ]
    ++ maybe [] (\u -> ["  feedback_uri = \"" <> u <> "\""]) mFeedbackUri
    ++
    [ "}"
    , ""
    , "entry package {"
    , "  let {"
    , "    NAME   = meta.get name"
    , "    PKGDIR = env.get MAUR_PKGDIR"
    , "  }"
    , "  fs.mkdir \"$PKGDIR/usr/share/$NAME\""
    , "  fs.write \"$PKGDIR/usr/share/$NAME/README\" \"$NAME\\n\" mode=0644 atomic=true"
    , "}"
    ]

scaffoldPkgbuildTemplate :: Text -> Text -> Maybe Text -> Text
scaffoldPkgbuildTemplate name desc mFeedbackUri =
  T.unlines $
    [ "# Maintainer: Packaged with maur (paired with KBUILD.kl)"
    , "pkgname=" <> name
    , "pkgver=0.1.0"
    , "pkgrel=1"
    , "pkgdesc=\"" <> desc <> "\""
    , "arch=('any')"
    , "url=\"https://tangled.org\""
    , "license=('MIT')"
    , "depends=()"
    , "makedepends=()"
    , "source=()"
    , "sha256sums=()"
    ]
    ++ maybe [] (\u -> ["xdata=('tangled.feedback.uri=" <> u <> "')"]) mFeedbackUri
    ++
    [ ""
    , "package() {"
    , "  install -dm755 \"$pkgdir/usr/share/$pkgname\""
    , "  printf '%s\\n' \"$pkgname\" > \"$pkgdir/usr/share/$pkgname/README\""
    , "}"
    ]

scaffoldSrcInfoTemplate :: Text -> Text -> Text
scaffoldSrcInfoTemplate name desc =
  T.unlines
    [ "pkgbase = " <> name
    , "\tpkgdesc = " <> desc
    , "\tpkgver = 0.1.0"
    , "\tpkgrel = 1"
    , "\turl = https://tangled.org"
    , "\tarch = any"
    , "\tlicense = MIT"
    , ""
    , "pkgname = " <> name
    ]
