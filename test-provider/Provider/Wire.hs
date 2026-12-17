{- |
Module      : Provider.Wire
Description : The transactions a block carries, read from its bytes without the ledger
License     : Apache-2.0

The expected answers for the real blocks. A block arrives as a tagged
byte string holding an era tag and the block; this reads the
transactions of it by byte spans and never through the decoder under
test.
-}
module Provider.Wire
    ( Carried (..)
    , carriedFromWire
    , blake2b
    , bodyOf
    ) where

import Cardano.Crypto.Hash (Blake2b_256, Hash, hashToBytes, hashWith)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Word (Word32, Word64)
import Provider.Cbor

-- | A transaction as its block carries it.
data Carried = Carried
    { cdId :: ByteString
    , cdPosition :: Word32
    , cdValid :: Bool
    , cdBytes :: ByteString
    , cdBody :: ByteString
    -- ^ the body, a span of the block
    , cdWitnesses :: ByteString
    -- ^ the witness set, a span of the block
    , cdAuxiliary :: Maybe ByteString
    -- ^ the auxiliary data, a span of the block, when it has any
    }
    deriving stock (Eq, Show)

-- | The blake2b-256 hash of some bytes.
blake2b :: ByteString -> ByteString
blake2b bytes = hashToBytes (hashWith id bytes :: Hash Blake2b_256 ByteString)

{- | The body of a carried transaction: its first element, whatever the
era, since a transaction is an array that starts with its body.
-}
bodyOf :: ByteString -> ByteString
bodyOf transaction = case arrayItems transaction of
    (body : _) -> body
    [] -> error "bodyOf: an empty transaction"

{- | Read the wire encoding of a block: a tagged byte string holding the
era tag and the block.
-}
carriedFromWire :: ByteString -> [Carried]
carriedFromWire wire = case arrayItems inner of
    [eraItem, block] -> carriedIn (unsignedValue eraItem) block
    _ -> error "carriedFromWire: not an era and a block"
  where
    inner = byteStringValue (BS.drop 2 wire)

carriedIn :: Word64 -> Item -> [Carried]
carriedIn 0 _ = []
carriedIn 1 block = case arrayItems block of
    [_, body, _] -> case arrayItems body of
        (payload : _) ->
            [ Carried
                (blake2b (bodyOf wrapper))
                i
                True
                wrapper
                (bodyOf wrapper)
                (witnessesOf wrapper)
                Nothing
            | (i, wrapper) <- zip [0 ..] (arrayItems payload)
            ]
        _ -> []
    _ -> error "carriedIn: Byron block"
carriedIn era block = case arrayItems block of
    (_header : bodies : witnesses : aux : rest) ->
        let invalid = case rest of
                [indices] -> unsignedValue <$> arrayItems indices
                _ -> []
            auxPresent i =
                lookup i [(unsignedValue k, v) | (k, v) <- mapItems aux]
            auxOf i = fromMaybe (BS.pack [0xf6]) (auxPresent i)
         in [ Carried
                (blake2b body)
                (fromIntegral i)
                (valid i invalid)
                (assemble era (valid i invalid) body wit (auxOf i))
                body
                wit
                (auxPresent i)
            | (i, body, wit) <-
                zip3 [0 :: Word64 ..] (arrayItems bodies) (arrayItems witnesses)
            ]
    _ -> error "carriedIn: Shelley-family block"
  where
    valid i invalid = i `notElem` invalid

-- | The witnesses of a Byron transaction: the second of its pair.
witnessesOf :: ByteString -> ByteString
witnessesOf wrapper = case arrayItems wrapper of
    (_ : witnesses : _) -> witnesses
    _ -> error "witnessesOf: a Byron transaction without witnesses"

-- | A transaction put together from the pieces its block holds.
assemble :: Word64 -> Bool -> Item -> Item -> Item -> ByteString
assemble era valid body witnesses aux =
    BS.concat
        ( [BS.pack [if era >= 5 then 0x84 else 0x83], body, witnesses]
            <> [BS.pack [if valid then 0xf5 else 0xf4] | era >= 5]
            <> [aux]
        )
