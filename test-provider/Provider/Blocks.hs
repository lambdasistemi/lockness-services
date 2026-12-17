{-# LANGUAGE DataKinds #-}

{- |
Module      : Provider.Blocks
Description : Conway blocks written byte by byte for generated chains
License     : Apache-2.0

The blocks of a generated chain are real Conway blocks: the header of a
block from the fixtures, with its number, slot, previous hash and body
hash replaced, and bodies built here. They are decoded and read by the
same code as the blocks a node sends. Transaction identifiers, output
references and header hashes are computed here from the bytes, never
read back from the code under test.
-}
module Provider.Blocks
    ( -- * Parts of a transaction
      Body (..)
    , outputAt
    , addressBytes
    , referenceBytes

      -- * Blocks
    , HeaderTemplate
    , loadTemplate
    , Built (..)
    , builtTransactionId
    , buildBlock

      -- * CBOR
    , uintItem
    , bytesItem
    , arrayItem
    ) where

import Cardano.Crypto.Hash
    ( Blake2b_224
    , Hash
    , hashFromBytes
    , hashToBytes
    , hashWith
    )
import Cardano.Ledger.Address (Addr (..), serialiseAddr)
import Cardano.Ledger.Api.Tx.Out (mkBasicTxOut)
import Cardano.Ledger.Babbage.TxOut (BabbageTxOut)
import Cardano.Ledger.BaseTypes (Network (..))
import Cardano.Ledger.Binary (natVersion, serialize')
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Credential
    ( Credential (..)
    , StakeReference (..)
    )
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Keys (KeyHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset
    , PolicyID (..)
    , multiAssetFromList
    )
import Cardano.Node.Client.Types (Block)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Short qualified as SBS
import Data.Maybe (fromMaybe)
import Data.Word (Word64, Word8)
import Lockness.Services.Archive.Node (decodeBlock)
import Provider.Cbor (arrayItems, byteStringValue)
import Provider.Wire (blake2b)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

-- CBOR -------------------------------------------------------------

headItem :: Int -> Word64 -> ByteString
headItem major n
    | n < 24 = BS.singleton (tag + fromIntegral n)
    | n < 256 = BS.pack [tag + 24, fromIntegral n]
    | n < 65536 = BS.pack (tag + 25 : bigEndian 2)
    | n < 4294967296 = BS.pack (tag + 26 : bigEndian 4)
    | otherwise = BS.pack (tag + 27 : bigEndian 8)
  where
    tag = fromIntegral (major * 32)
    bigEndian :: Int -> [Word8]
    bigEndian size =
        [ fromIntegral (n `div` (256 ^ i))
        | i <- [size - 1, size - 2 .. 0]
        ]

-- | An unsigned integer item.
uintItem :: Word64 -> ByteString
uintItem = headItem 0

-- | A byte string item.
bytesItem :: ByteString -> ByteString
bytesItem bytes = headItem 2 (fromIntegral (BS.length bytes)) <> bytes

-- | A definite array of items.
arrayItem :: [ByteString] -> ByteString
arrayItem items =
    BS.concat (headItem 4 (fromIntegral (length items)) : items)

mapItem :: [(ByteString, ByteString)] -> ByteString
mapItem pairs =
    BS.concat
        ( headItem 5 (fromIntegral (length pairs))
            : concatMap (\(k, v) -> [k, v]) pairs
        )

-- Outputs ----------------------------------------------------------

keyHash28 :: String -> Hash Blake2b_224 ByteString
keyHash28 = hashWith id . BC.pack

address :: Int -> Addr
address n =
    Addr
        Testnet
        ( KeyHashObj
            (KeyHash (rehash (keyHash28 ("address " <> show n))))
        )
        StakeRefNull
  where
    rehash h =
        fromMaybe (error "address: a key hash is 28 bytes") $
            hashFromBytes (hashToBytes h)

-- | The serialized bytes of the address numbered @n@.
addressBytes :: Int -> ByteString
addressBytes = serialiseAddr . address

assets :: Maybe Int -> MultiAsset
assets Nothing = mempty
assets (Just n) =
    multiAssetFromList
        [
            ( PolicyID
                ( ScriptHash
                    ( fromMaybe (error "assets: a script hash is 28 bytes") $
                        hashFromBytes
                            (hashToBytes (keyHash28 "policy"))
                    )
                )
            , AssetName (SBS.toShort (BC.pack ("asset " <> show n)))
            , 1
            )
        ]

{- | A Conway output paying the address numbered @n@, carrying @coin@
lovelace and possibly one unit of a numbered asset.
-}
outputAt :: Int -> Integer -> Maybe Int -> ByteString
outputAt n coin asset =
    serialize'
        (natVersion @11)
        ( mkBasicTxOut (address n) (MaryValue (Coin coin) (assets asset))
            :: BabbageTxOut ConwayEra
        )

{- | An output reference as blocks and the store write it: the
transaction identifier and the index.
-}
referenceBytes :: ByteString -> Int -> ByteString
referenceBytes transaction index =
    arrayItem [bytesItem transaction, uintItem (fromIntegral index)]

-- Transactions and blocks ------------------------------------------

-- | What the body of a generated transaction says.
data Body = Body
    { bdInputs :: [ByteString]
    -- ^ output references
    , bdOutputs :: [ByteString]
    -- ^ outputs
    , bdFee :: Word64
    , bdValid :: Bool
    , bdCollateral :: [ByteString]
    , bdCollateralReturn :: Maybe ByteString
    }
    deriving stock (Eq, Show)

bodyBytes :: Body -> ByteString
bodyBytes body =
    mapItem $
        [ (uintItem 0, arrayItem (bdInputs body))
        , (uintItem 1, arrayItem (bdOutputs body))
        , (uintItem 2, uintItem (bdFee body))
        ]
            <> [ (uintItem 13, arrayItem (bdCollateral body))
               | not (null (bdCollateral body))
               ]
            <> [ (uintItem 16, out)
               | Just out <- [bdCollateralReturn body]
               ]

-- | The identifier of a transaction with this body.
builtTransactionId :: Body -> ByteString
builtTransactionId = blake2b . bodyBytes

-- | A header to write blocks with: the items of a real header.
data HeaderTemplate = HeaderTemplate
    { htBody :: [ByteString]
    , htSignature :: ByteString
    }

-- | The header of a Conway block of the fixtures.
loadTemplate :: IO HeaderTemplate
loadTemplate = do
    directory <-
        fromMaybe "test/fixtures" <$> lookupEnv "PROVIDER_FIXTURES"
    let path = directory </> "blocks" </> "conway-reference-inputs.bin"
    present <- doesFileExist path
    if present then pure () else fail ("no fixture file " <> path)
    wire <- BS.readFile path
    case arrayItems (byteStringValue (BS.drop 2 wire)) of
        [_era, block] -> case arrayItems block of
            (header : _) -> case arrayItems header of
                [body, signature] ->
                    pure (HeaderTemplate (arrayItems body) signature)
                _ -> fail "loadTemplate: not a header"
            [] -> fail "loadTemplate: an empty block"
        _ -> fail "loadTemplate: not an era and a block"

-- | A block as built here, with what the test knows about it.
data Built = Built
    { btBlock :: Block
    , btSlot :: Word64
    , btHash :: ByteString
    -- ^ header hash
    , btNumber :: Word64
    , btCarried :: [(ByteString, ByteString, Bool)]
    -- ^ identifier, the transaction as carried, and validity
    }

{- | A Conway block at a number and slot, after the block whose header
hash is given (or first of the chain), carrying the transactions.
-}
buildBlock
    :: HeaderTemplate
    -> Word64
    -> Word64
    -> Maybe ByteString
    -> [Body]
    -> Built
buildBlock template number slot previous bodies =
    Built
        { btBlock = block
        , btSlot = slot
        , btHash = blake2b header
        , btNumber = number
        , btCarried =
            [ (builtTransactionId b, carried b, bdValid b)
            | b <- bodies
            ]
        }
  where
    emptyMap = mapItem []
    carried b =
        arrayItem
            [ bodyBytes b
            , emptyMap
            , BS.singleton (if bdValid b then 0xf5 else 0xf4)
            , BS.singleton 0xf6
            ]
    bodyHash =
        blake2b
            (BS.concat (BC.pack (show (number, slot)) : fmap bodyBytes bodies))
    replaced =
        [ replacement i item
        | (i, item) <- zip [0 :: Int ..] (htBody template)
        ]
    replacement 0 _ = uintItem number
    replacement 1 _ = uintItem slot
    replacement 2 _ = maybe (BS.singleton 0xf6) bytesItem previous
    replacement 7 _ = bytesItem bodyHash
    replacement _ item = item
    header = arrayItem [arrayItem replaced, htSignature template]
    body =
        arrayItem
            [ header
            , arrayItem (bodyBytes <$> bodies)
            , arrayItem [emptyMap | _ <- bodies]
            , emptyMap
            , arrayItem
                [ uintItem i
                | (i, b) <- zip [0 ..] bodies
                , not (bdValid b)
                ]
            ]
    wire =
        BS.pack [0xd8, 0x18]
            <> bytesItem (arrayItem [uintItem 7, body])
    block =
        either (error . ("buildBlock: " <>)) id (decodeBlock 21600 wire)
