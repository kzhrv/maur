-- | Minimal zero-dependency RFC 8259 JSON parser for AUR RPC v5 responses.
module Maur.Json
  ( JVal (..)
  , parseJson
  , jField
  , jStr
  , jInt
  , jNum
  , jBool
  , jArr
  , jStrList
  , renderJsonStr
  ) where

import Data.Char (chr, digitToInt, isDigit, isHexDigit, ord)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)

data JVal
  = JNull
  | JBool !Bool
  | JInt  !Int
  | JNum  !Double
  | JStr  !Text
  | JArr  ![JVal]
  | JObj  !(Map Text JVal)
  deriving (Eq, Show)

jField :: Text -> JVal -> Maybe JVal
jField k (JObj m) = Map.lookup k m
jField _ _        = Nothing

jStr :: JVal -> Maybe Text
jStr (JStr s) = Just s
jStr _        = Nothing

jInt :: JVal -> Maybe Int
jInt (JInt n) = Just n
jInt _        = Nothing

jNum :: JVal -> Maybe Double
jNum (JNum d) = Just d
jNum (JInt n) = Just (fromIntegral n)
jNum _        = Nothing

-- | Encode a 'Text' value as an RFC 8259 quoted JSON string.
renderJsonStr :: Text -> Text
renderJsonStr s = "\"" <> T.concatMap escapeChar s <> "\""
  where
    escapeChar '"'  = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\b' = "\\b"
    escapeChar '\f' = "\\f"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c
      | ord c < 0x20 =
          let h = showHex (ord c) ""
          in "\\u" <> T.pack (replicate (4 - length h) '0' <> h)
      | otherwise = T.singleton c

jBool :: JVal -> Maybe Bool
jBool (JBool b) = Just b
jBool _         = Nothing

jArr :: JVal -> Maybe [JVal]
jArr (JArr xs) = Just xs
jArr _         = Nothing

jStrList :: JVal -> Maybe [Text]
jStrList (JArr xs) = traverse jStr xs
jStrList _         = Nothing

-- | Parse a complete JSON document.
parseJson :: Text -> Either Text JVal
parseJson input = do
  (v, rest) <- parseVal (skipWs input)
  let tailWs = skipWs rest
  if T.null tailWs
    then Right v
    else Left ("trailing JSON input near: " <> T.take 24 tailWs)

skipWs :: Text -> Text
skipWs = T.dropWhile (\c -> c == ' ' || c == '\t' || c == '\n' || c == '\r')

parseVal :: Text -> Either Text (JVal, Text)
parseVal s = case T.uncons s of
  Nothing -> Left "unexpected end of JSON input"
  Just ('{', r) -> parseObj (skipWs r)
  Just ('[', r) -> parseArr (skipWs r)
  Just ('"', r) -> do
    (str, r') <- parseStr r
    Right (JStr str, r')
  Just ('t', _) -> expectLit "true"  (JBool True) s
  Just ('f', _) -> expectLit "false" (JBool False) s
  Just ('n', _) -> expectLit "null"  JNull s
  Just (c, _)
    | c == '-' || isDigit c -> parseNum s
    | otherwise -> Left ("unexpected JSON character: " <> T.singleton c)

expectLit :: Text -> JVal -> Text -> Either Text (JVal, Text)
expectLit kw val s = case T.stripPrefix kw s of
  Just r  -> Right (val, r)
  Nothing -> Left ("expected '" <> kw <> "' near: " <> T.take 16 s)

parseObj :: Text -> Either Text (JVal, Text)
parseObj s0 = case T.uncons s0 of
  Just ('}', r) -> Right (JObj Map.empty, r)
  _             -> go Map.empty s0
  where
    go acc s = case T.uncons s of
      Just ('"', r) -> do
        (k, r1) <- parseStr r
        let r2 = skipWs r1
        r3 <- case T.uncons r2 of
          Just (':', x) -> Right (skipWs x)
          _             -> Left "expected ':' after JSON object key"
        (v, r4) <- parseVal r3
        let acc' = Map.insert k v acc
            r5   = skipWs r4
        case T.uncons r5 of
          Just (',', x) -> go acc' (skipWs x)
          Just ('}', x) -> Right (JObj acc', x)
          _             -> Left "expected ',' or '}' in JSON object"
      _ -> Left ("expected string key in JSON object near: " <> T.take 16 s)

parseArr :: Text -> Either Text (JVal, Text)
parseArr s0 = case T.uncons s0 of
  Just (']', r) -> Right (JArr [], r)
  _             -> go [] s0
  where
    go acc s = do
      (v, r1) <- parseVal s
      let r2 = skipWs r1
      case T.uncons r2 of
        Just (',', x) -> go (v : acc) (skipWs x)
        Just (']', x) -> Right (JArr (reverse (v : acc)), x)
        _             -> Left "expected ',' or ']' in JSON array"

parseStr :: Text -> Either Text (Text, Text)
parseStr = go []
  where
    go acc s =
      let (chunk, rest) = T.break (\c -> c == '"' || c == '\\') s
      in case T.uncons rest of
           Nothing -> Left "unterminated JSON string"
           Just ('"', r) -> Right (T.concat (reverse (chunk : acc)), r)
           Just ('\\', r) -> case T.uncons r of
             Nothing -> Left "unterminated escape in JSON string"
             Just ('"',  r1) -> go ("\"" : chunk : acc) r1
             Just ('\\', r1) -> go ("\\" : chunk : acc) r1
             Just ('/',  r1) -> go ("/"  : chunk : acc) r1
             Just ('b',  r1) -> go ("\b" : chunk : acc) r1
             Just ('f',  r1) -> go ("\f" : chunk : acc) r1
             Just ('n',  r1) -> go ("\n" : chunk : acc) r1
             Just ('r',  r1) -> go ("\r" : chunk : acc) r1
             Just ('t',  r1) -> go ("\t" : chunk : acc) r1
             Just ('u',  r1) ->
               let (hex, r2) = T.splitAt 4 r1
               in if T.length hex == 4 && T.all isHexDigit hex
                    then
                      let code = T.foldl' (\n c -> n * 16 + digitToInt c) 0 hex
                      in go (T.singleton (chr code) : chunk : acc) r2
                    else Left ("invalid \\u escape in JSON string: " <> hex)
             Just (other, _) -> Left ("invalid JSON escape: \\" <> T.singleton other)
           Just _ -> Left "unreachable JSON string state"

parseNum :: Text -> Either Text (JVal, Text)
parseNum s =
  let (tok, rest) = T.span isNumChar s
      isFloat = T.any (\c -> c == '.' || c == 'e' || c == 'E') tok
  in if isFloat
       then case reads (T.unpack tok) of
         [(d, "")] -> Right (JNum d, rest)
         _         -> Left ("invalid JSON number: " <> tok)
       else case reads (T.unpack tok) of
         [(n, "")] -> Right (JInt n, rest)
         _         -> Left ("invalid JSON integer: " <> tok)
  where
    isNumChar c = isDigit c || c == '-' || c == '+' || c == '.' || c == 'e' || c == 'E'
