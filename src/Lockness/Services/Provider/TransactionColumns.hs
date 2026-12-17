{-# LANGUAGE GADTs #-}

{- |
Module      : Lockness.Services.Provider.TransactionColumns
Description : Columns of the transactions-by-identifier index
License     : Apache-2.0

The provider answers "which block carries this transaction?" by a
point lookup. This module defines the two columns that hold the answer
and their byte codecs:

* 'LocationCol': transaction identifier to the block point, the
  position in the block and the validity flag;
* 'BytesCol': transaction identifier to the transaction as the block
  carries it.

The columns are a set a caller composes into its own database: this
module opens no database and knows no other column.
-}
module Lockness.Services.Provider.TransactionColumns
    ( -- * Columns
      TransactionCols (..)
    , TransactionTx
    , transactionFamilies
    , transactionCodecs

      -- * Rows
    , TransactionLocation (..)
    , TransactionInverse (..)
    , transactionInversePrism
    ) where

import Control.Lens (Prism', prism')
import Data.Binary.Get
    ( Get
    , getByteString
    , getWord32be
    , getWord64be
    , getWord8
    , runGetOrFail
    )
import Data.Binary.Put
    ( Put
    , putByteString
    , putWord32be
    , putWord64be
    , putWord8
    , runPut
    )
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Default.Class (def)
import Data.Dependent.Map (DMap)
import Data.Dependent.Sum (DSum ((:=>)))
import Data.GADT.Compare (GCompare (..), GEq (..), GOrdering (..))
import Data.Type.Equality ((:~:) (Refl))
import Data.Word (Word32)
import Database.KV.Transaction
    ( Codecs (..)
    , KV
    , Transaction
    , fromPairList
    )
import Database.RocksDB (Config)
import Lockness.Services.Archive.Types (BlockPoint (..), TxId (..))

-- | A transaction over the transaction columns.
type TransactionTx m cf op = Transaction m cf TransactionCols op

-- | Where a block carries a transaction.
data TransactionLocation = TransactionLocation
    { tlBlock :: BlockPoint
    , tlPosition :: Word32
    , tlValid :: Bool
    }
    deriving stock (Eq, Show)

{- | What undoes one block: the identifiers it added. A block without
transactions has an empty inverse.
-}
newtype TransactionInverse = TransactionInverse
    { inverseTxIds :: [TxId]
    }
    deriving stock (Eq, Show)

instance Semigroup TransactionInverse where
    TransactionInverse a <> TransactionInverse b = TransactionInverse (a <> b)

instance Monoid TransactionInverse where
    mempty = TransactionInverse []

-- | The columns of the transaction index.
data TransactionCols c where
    LocationCol :: TransactionCols (KV TxId TransactionLocation)
    BytesCol :: TransactionCols (KV TxId ByteString)

instance GEq TransactionCols where
    geq LocationCol LocationCol = Just Refl
    geq BytesCol BytesCol = Just Refl
    geq _ _ = Nothing

instance GCompare TransactionCols where
    gcompare LocationCol LocationCol = GEQ
    gcompare BytesCol BytesCol = GEQ
    gcompare LocationCol BytesCol = GLT
    gcompare BytesCol LocationCol = GGT

{- | The column families, in the order of the columns: the pairing of
names and typed columns relies on it.
-}
transactionFamilies :: [(String, Config)]
transactionFamilies =
    [ ("provider.transaction_location", def)
    , ("provider.transaction_bytes", def)
    ]

-- | The codecs of every column.
transactionCodecs :: DMap TransactionCols Codecs
transactionCodecs =
    fromPairList
        [ LocationCol :=> Codecs txIdPrism locationPrism
        , BytesCol :=> Codecs txIdPrism bytesPrism
        ]

{- | Run a decoder that must consume the whole input. A truncated or
over-long row is refused rather than read as a shorter one.
-}
decodeAll :: Get a -> ByteString -> Maybe a
decodeAll get bytes =
    case runGetOrFail get (BL.fromStrict bytes) of
        Right (rest, _, a) | BL.null rest -> Just a
        _ -> Nothing

prismOf :: (a -> Put) -> Get a -> Prism' ByteString a
prismOf put get = prism' (BL.toStrict . runPut . put) (decodeAll get)

hashLength :: Int
hashLength = 32

putHash :: ByteString -> Put
putHash h
    | BS.length h == hashLength = putByteString h
    | otherwise = error "putHash: a hash is 32 bytes"

getHash :: Get ByteString
getHash = getByteString hashLength

txIdPrism :: Prism' ByteString TxId
txIdPrism = prismOf (putHash . unTxId) (TxId <$> getHash)

bytesPrism :: Prism' ByteString ByteString
bytesPrism = prism' id Just

{- | The inverse of one block as it is stored in the rollback record: the
identifiers, 32 bytes each, one after another.
-}
transactionInversePrism :: Prism' ByteString TransactionInverse
transactionInversePrism =
    prism' (BS.concat . fmap unTxId . inverseTxIds) decode
  where
    decode bytes
        | BS.length bytes `mod` 32 == 0 =
            Just (TransactionInverse (identifiers bytes))
        | otherwise = Nothing
    identifiers bytes
        | BS.null bytes = []
        | otherwise =
            let (first, rest) = BS.splitAt 32 bytes
             in TxId first : identifiers rest

{- | The slot, the header hash, the position and the validity flag, in
fixed width: 8, 32, 4 and 1 bytes.
-}
locationPrism :: Prism' ByteString TransactionLocation
locationPrism = prismOf put get
  where
    put (TransactionLocation (BlockPoint slot hash) position valid) = do
        putWord64be slot
        putHash hash
        putWord32be position
        putWord8 (if valid then 1 else 0)
    get = do
        point <- BlockPoint <$> getWord64be <*> getHash
        position <- getWord32be
        flag <- getWord8
        case flag of
            0 -> pure (TransactionLocation point position False)
            1 -> pure (TransactionLocation point position True)
            _ -> fail "a validity flag is 0 or 1"
