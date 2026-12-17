{- |
Module      : Provider.Cbor
Description : An independent reading of block bytes, by byte spans
License     : Apache-2.0

The tests do not trust the ledger decoder for what they check it
against. This module walks the CBOR of a block directly and returns the
exact bytes of every item, so a test can hash a transaction body as the
block carries it and put a transaction together from the pieces the
block holds.
-}
module Provider.Cbor
    ( Item
    , arrayItems
    , mapItems
    , unsignedValue
    , byteStringValue
    ) where

import Data.Bits (shiftL, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word64)

-- | The exact bytes of one CBOR item.
type Item = ByteString

-- | The argument of an item head: the value and the head length.
headArgument :: ByteString -> (Word64, Int)
headArgument bytes = case BS.uncons bytes of
    Nothing -> error "headArgument: empty"
    Just (b, rest)
        | additional < 24 -> (fromIntegral additional, 1)
        | additional == 24 -> (be (BS.take 1 rest), 2)
        | additional == 25 -> (be (BS.take 2 rest), 3)
        | additional == 26 -> (be (BS.take 4 rest), 5)
        | additional == 27 -> (be (BS.take 8 rest), 9)
        | otherwise -> (0, 1)
      where
        additional = b .&. 0x1f
  where
    be = BS.foldl' (\acc w -> (acc `shiftL` 8) + fromIntegral w) 0

majorType :: ByteString -> Int
majorType bytes = fromIntegral (BS.head bytes `div` 32)

isIndefinite :: ByteString -> Bool
isIndefinite bytes =
    BS.head bytes .&. 0x1f == 31 && majorType bytes `elem` [2, 3, 4, 5]

-- | The length of the first item of the bytes.
itemLength :: ByteString -> Int
itemLength bytes
    | isIndefinite bytes = 1 + chain (BS.drop 1 bytes) 0
    | otherwise = case majorType bytes of
        0 -> headLength
        1 -> headLength
        2 -> headLength + fromIntegral argument
        3 -> headLength + fromIntegral argument
        4 ->
            headLength
                + children (fromIntegral argument) (BS.drop headLength bytes)
        5 ->
            headLength
                + children (2 * fromIntegral argument) (BS.drop headLength bytes)
        6 -> headLength + itemLength (BS.drop headLength bytes)
        _ -> headLength
  where
    (argument, headLength) = headArgument bytes
    children :: Int -> ByteString -> Int
    children 0 _ = 0
    children n rest =
        let l = itemLength rest in l + children (n - 1) (BS.drop l rest)
    chain rest acc
        | BS.head rest == 0xff = acc + 1
        | otherwise =
            let l = itemLength rest in chain (BS.drop l rest) (acc + l)

-- | The items of an array.
arrayItems :: Item -> [Item]
arrayItems bytes
    | isIndefinite bytes = indefinite (BS.drop 1 bytes)
    | otherwise =
        definite (fromIntegral argument) (BS.drop headLength bytes)
  where
    (argument, headLength) = headArgument bytes
    definite :: Int -> ByteString -> [Item]
    definite 0 _ = []
    definite n rest =
        let l = itemLength rest
         in BS.take l rest : definite (n - 1) (BS.drop l rest)
    indefinite rest
        | BS.head rest == 0xff = []
        | otherwise =
            let l = itemLength rest
             in BS.take l rest : indefinite (BS.drop l rest)

-- | The key and value items of a map.
mapItems :: Item -> [(Item, Item)]
mapItems bytes = pairs (flatten bytes)
  where
    flatten b
        | isIndefinite b = indefinite (BS.drop 1 b)
        | otherwise =
            let (argument, headLength) = headArgument b
             in definite (2 * fromIntegral argument) (BS.drop headLength b)
    definite :: Int -> ByteString -> [Item]
    definite 0 _ = []
    definite n rest =
        let l = itemLength rest
         in BS.take l rest : definite (n - 1) (BS.drop l rest)
    indefinite rest
        | BS.head rest == 0xff = []
        | otherwise =
            let l = itemLength rest
             in BS.take l rest : indefinite (BS.drop l rest)
    pairs (k : v : rest) = (k, v) : pairs rest
    pairs _ = []

-- | The value of an unsigned integer item.
unsignedValue :: Item -> Word64
unsignedValue = fst . headArgument

-- | The content of a byte string item (definite or chunked).
byteStringValue :: Item -> ByteString
byteStringValue bytes
    | isIndefinite bytes = mconcat (go (BS.drop 1 bytes))
    | otherwise =
        let (argument, headLength) = headArgument bytes
         in BS.take (fromIntegral argument) (BS.drop headLength bytes)
  where
    go rest
        | BS.head rest == 0xff = []
        | otherwise =
            let l = itemLength rest
             in byteStringValue (BS.take l rest) : go (BS.drop l rest)
