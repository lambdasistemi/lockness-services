{- |
Module      : Lockness.Services.Provider.Material
Description : A transaction as its block carries it, cut into the seam's parts
License     : Apache-2.0

The index keeps each transaction as its block carries it: an array of
the body, the witness set, the validity flag from Alonzo on, and the
auxiliary data or null; a Byron transaction is the pair of the
transaction and its witnesses. This module cuts that array by byte
spans, so every part is the block's own bytes and nothing is decoded
into a ledger value and encoded again.

The same reading finds the outputs inside a transaction body and turns
an output reference into the input the seam names, and back.
-}
module Lockness.Services.Provider.Material
    ( splitTransaction
    , outputSlices
    , inputOfReference
    , referenceOfInput
    ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64, Word8)
import Lockness.Seam.Objects
    ( AuxiliaryData (..)
    , TransactionBody (..)
    , TxId (..)
    , TxInput (..)
    , TxMaterial (..)
    , WitnessSet (..)
    )

{- | The material of a stored transaction; the validity flag is the one
the block gave the transaction.
-}
splitTransaction :: Bool -> ByteString -> Either Text TxMaterial
splitTransaction valid bytes = do
    parts <- arrayItems bytes
    case parts of
        [body, witnesses] -> pure (material body witnesses Nothing)
        [body, witnesses, auxiliary] ->
            pure (material body witnesses (auxiliaryOf auxiliary))
        [body, witnesses, _flag, auxiliary] ->
            pure (material body witnesses (auxiliaryOf auxiliary))
        _ ->
            Left
                ( T.pack
                    ( "a transaction of "
                        <> show (length parts)
                        <> " parts"
                    )
                )
  where
    material body witnesses auxiliary =
        TxMaterial
            { txBody = TransactionBody body
            , txWitnesses = WitnessSet witnesses
            , txAuxiliary = auxiliary
            , txValid = valid
            }
    auxiliaryOf item
        | item == BS.singleton 0xf6 = Nothing
        | otherwise = Just (AuxiliaryData item)

{- | The outputs of a transaction body, each as the bytes it has in the
body, with its position among the outputs the transaction creates. The
collateral return of a transaction takes the position after the outputs.
-}
outputSlices :: ByteString -> Either Text [(Word64, ByteString)]
outputSlices body = case BS.uncons body of
    Just (initial, _)
        | majorOf initial == 5 -> do
            pairs <- mapPairs body
            listed <- case lookupKey 1 pairs of
                Nothing -> pure []
                Just outputs -> arrayItems outputs
            let created = zip [0 ..] listed
                returned =
                    [ (fromIntegral (length listed), output)
                    | Just output <- [lookupKey 16 pairs]
                    ]
            pure (created <> returned)
        | majorOf initial == 4 -> do
            parts <- arrayItems body
            case parts of
                _inputs : outputs : _ -> zip [0 ..] <$> arrayItems outputs
                _ -> Left "a transaction body of too few parts"
    _ -> Left "a transaction body that is neither a map nor an array"
  where
    lookupKey wanted pairs =
        case [v | (k, v) <- pairs, unsignedOf k == Just wanted] of
            v : _ -> Just v
            [] -> Nothing

{- | The input an output reference names: the CBOR pair of the
transaction identifier and the position.
-}
inputOfReference :: ByteString -> Either Text TxInput
inputOfReference reference = do
    parts <- arrayItems reference
    case parts of
        [identifier, position]
            | Just bytes <- byteStringOf identifier
            , BS.length bytes == 32
            , Just index <- unsignedOf position ->
                pure (TxInput (TxId bytes) index)
        _ ->
            Left
                "an output reference that is not a pair of an identifier and a position"

-- | The output reference of an input, as the store keys outputs by it.
referenceOfInput :: TxInput -> ByteString
referenceOfInput (TxInput (TxId identifier) index) =
    BS.concat
        [ BS.singleton 0x82
        , BS.pack [0x58, 0x20]
        , identifier
        , unsignedBytes index
        ]

-- | An unsigned integer in the shortest CBOR form.
unsignedBytes :: Word64 -> ByteString
unsignedBytes n
    | n < 24 = BS.singleton (fromIntegral n)
    | n <= 0xff = BS.pack [0x18, fromIntegral n]
    | n <= 0xffff = BS.pack (0x19 : bigEndian 2 n)
    | n <= 0xffffffff = BS.pack (0x1a : bigEndian 4 n)
    | otherwise = BS.pack (0x1b : bigEndian 8 n)
  where
    bigEndian :: Int -> Word64 -> [Word8]
    bigEndian width value =
        [ fromIntegral (value `shiftR` (8 * i))
        | i <- [width - 1, width - 2 .. 0]
        ]

-- Reading CBOR by spans --------------------------------------------------

majorOf :: Word8 -> Word8
majorOf initial = initial `shiftR` 5

infoOf :: Word8 -> Word8
infoOf initial = initial .&. 0x1f

{- | The value of the argument of an item and the bytes its head takes;
nothing for an indefinite length or a malformed head.
-}
argumentOf :: ByteString -> Either Text (Maybe Word64, Int)
argumentOf bytes = case BS.uncons bytes of
    Nothing -> Left "a cut item"
    Just (initial, rest) -> case infoOf initial of
        info
            | info < 24 -> pure (Just (fromIntegral info), 1)
            | info == 24 -> wide 1 rest
            | info == 25 -> wide 2 rest
            | info == 26 -> wide 4 rest
            | info == 27 -> wide 8 rest
            | info == 31 -> pure (Nothing, 1)
            | otherwise -> Left "a malformed item head"
  where
    wide width rest
        | BS.length rest < width = Left "a cut item"
        | otherwise =
            pure
                ( Just
                    ( BS.foldl'
                        (\acc b -> (acc `shiftL` 8) .|. fromIntegral b)
                        0
                        (BS.take width rest)
                    )
                , 1 + width
                )

-- | The size in bytes of the item at the start of the input.
itemSize :: ByteString -> Either Text Int
itemSize bytes = case BS.uncons bytes of
    Nothing -> Left "a cut item"
    Just (initial, _) -> do
        (argument, headSize) <- argumentOf bytes
        let after = BS.drop headSize bytes
        case majorOf initial of
            0 -> pure headSize
            1 -> pure headSize
            2 -> stringSize initial argument headSize after
            3 -> stringSize initial argument headSize after
            4 -> case argument of
                Just n -> (headSize +) <$> sequenceSize n after
                Nothing -> (headSize +) <$> untilBreak after
            5 -> case argument of
                Just n -> (headSize +) <$> sequenceSize (2 * n) after
                Nothing -> (headSize +) <$> untilBreak after
            6 -> (headSize +) <$> itemSize after
            _ -> case infoOf initial of
                31 -> Left "a break outside an indefinite item"
                _ -> pure headSize
  where
    stringSize initial argument headSize after = case argument of
        Just n
            | fromIntegral (BS.length after) >= n ->
                pure (headSize + fromIntegral n)
            | otherwise -> Left "a cut string"
        Nothing -> (headSize +) <$> chunks (majorOf initial) after
    chunks major rest = case BS.uncons rest of
        Nothing -> Left "a cut string"
        Just (0xff, _) -> pure 1
        Just (initial, _)
            | majorOf initial == major && infoOf initial /= 31 -> do
                size <- itemSize rest
                (size +) <$> chunks major (BS.drop size rest)
            | otherwise -> Left "a chunk of another kind in a string"

-- | The size of the next count items.
sequenceSize :: Word64 -> ByteString -> Either Text Int
sequenceSize = go 0
  where
    go acc 0 _ = pure acc
    go acc n rest = do
        size <- itemSize rest
        go (acc + size) (n - 1) (BS.drop size rest)

-- | The size of the items up to and including the break.
untilBreak :: ByteString -> Either Text Int
untilBreak = go 0
  where
    go acc rest = case BS.uncons rest of
        Nothing -> Left "a cut indefinite item"
        Just (0xff, _) -> pure (acc + 1)
        Just _ -> do
            size <- itemSize rest
            go (acc + size) (BS.drop size rest)

-- | The items of an array, each as its bytes.
arrayItems :: ByteString -> Either Text [ByteString]
arrayItems bytes = case BS.uncons bytes of
    Just (initial, _)
        | majorOf initial == 4 -> do
            (argument, headSize) <- argumentOf bytes
            let after = BS.drop headSize bytes
            case argument of
                Just n -> definite n after
                Nothing -> indefinite after
    _ -> Left "not an array"
  where
    definite :: Word64 -> ByteString -> Either Text [ByteString]
    definite 0 _ = pure []
    definite n rest = do
        size <- itemSize rest
        (BS.take size rest :)
            <$> definite (n - 1) (BS.drop size rest)
    indefinite rest = case BS.uncons rest of
        Nothing -> Left "a cut indefinite array"
        Just (0xff, _) -> pure []
        Just _ -> do
            size <- itemSize rest
            (BS.take size rest :) <$> indefinite (BS.drop size rest)

-- | The entries of a map, keys and values as their bytes.
mapPairs :: ByteString -> Either Text [(ByteString, ByteString)]
mapPairs bytes = case BS.uncons bytes of
    Just (initial, _)
        | majorOf initial == 5 -> do
            (argument, headSize) <- argumentOf bytes
            let after = BS.drop headSize bytes
            case argument of
                Just n -> definite n after
                Nothing -> indefinite after
    _ -> Left "not a map"
  where
    pair rest = do
        keySize <- itemSize rest
        let afterKey = BS.drop keySize rest
        valueSize <- itemSize afterKey
        pure
            ( (BS.take keySize rest, BS.take valueSize afterKey)
            , BS.drop valueSize afterKey
            )
    definite
        :: Word64 -> ByteString -> Either Text [(ByteString, ByteString)]
    definite 0 _ = pure []
    definite n rest = do
        (entry, remaining) <- pair rest
        (entry :) <$> definite (n - 1) remaining
    indefinite rest = case BS.uncons rest of
        Nothing -> Left "a cut indefinite map"
        Just (0xff, _) -> pure []
        Just _ -> do
            (entry, remaining) <- pair rest
            (entry :) <$> indefinite remaining

-- | The value of an unsigned integer item.
unsignedOf :: ByteString -> Maybe Word64
unsignedOf bytes = case BS.uncons bytes of
    Just (initial, _)
        | majorOf initial == 0 -> case argumentOf bytes of
            Right (Just n, size) | size == BS.length bytes -> Just n
            _ -> Nothing
    _ -> Nothing

-- | The content of a byte string item of definite length.
byteStringOf :: ByteString -> Maybe ByteString
byteStringOf bytes = case BS.uncons bytes of
    Just (initial, _)
        | majorOf initial == 2 -> case argumentOf bytes of
            Right (Just n, size)
                | size + fromIntegral n == BS.length bytes ->
                    Just (BS.drop size bytes)
            _ -> Nothing
    _ -> Nothing
