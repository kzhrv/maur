-- | Zero-dependency FIPS 180-4 SHA-256 (re-exported from @kline@) and RFC 4648
-- Base64 encoder used by @Maur.Review@ for TOCTOU file fingerprinting and
-- byte-exact diff manifests.
module Maur.Crypto
  ( sha256Hex
  , encodeBase64
  ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as BSL
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)

import Kline.Backend.Plan (sha256Hex)

-- ---------------------------------------------------------------------------
-- RFC 4648 standard padded Base64

b64Alphabet :: ByteString
b64Alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

-- | Encode arbitrary raw bytes (including non-UTF-8) as standard RFC 4648
-- padded Base64 'Text'.
encodeBase64 :: ByteString -> Text
encodeBase64 bs =
  TE.decodeUtf8Lenient (BSL.toStrict (B.toLazyByteString (go 0)))
  where
    !len = BS.length bs
    eq   = fromIntegral (fromEnum '=') :: Word8

    go :: Int -> B.Builder
    go !i
      | i >= len = mempty
      | i + 2 < len =
          let a = fromIntegral (BS.index bs i)       :: Int
              b = fromIntegral (BS.index bs (i + 1)) :: Int
              c = fromIntegral (BS.index bs (i + 2)) :: Int
              n = (a `shiftL` 16) .|. (b `shiftL` 8) .|. c
              c0 = BS.index b64Alphabet ((n `shiftR` 18) .&. 63)
              c1 = BS.index b64Alphabet ((n `shiftR` 12) .&. 63)
              c2 = BS.index b64Alphabet ((n `shiftR` 6)  .&. 63)
              c3 = BS.index b64Alphabet (n .&. 63)
          in B.word8 c0 <> B.word8 c1 <> B.word8 c2 <> B.word8 c3 <> go (i + 3)
      | i + 1 < len =
          let a = fromIntegral (BS.index bs i)       :: Int
              b = fromIntegral (BS.index bs (i + 1)) :: Int
              n = (a `shiftL` 16) .|. (b `shiftL` 8)
              c0 = BS.index b64Alphabet ((n `shiftR` 18) .&. 63)
              c1 = BS.index b64Alphabet ((n `shiftR` 12) .&. 63)
              c2 = BS.index b64Alphabet ((n `shiftR` 6)  .&. 63)
          in B.word8 c0 <> B.word8 c1 <> B.word8 c2 <> B.word8 eq
      | otherwise =
          let a = fromIntegral (BS.index bs i) :: Int
              n = a `shiftL` 16
              c0 = BS.index b64Alphabet ((n `shiftR` 18) .&. 63)
              c1 = BS.index b64Alphabet ((n `shiftR` 12) .&. 63)
          in B.word8 c0 <> B.word8 c1 <> B.word8 eq <> B.word8 eq
