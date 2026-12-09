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
    ) where

import Control.Lens (prism')
import Data.ByteString (ByteString)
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
        [ LocationCol
            :=> Codecs
                (prism' unTxId (const Nothing))
                (prism' (const mempty) (const Nothing))
        , BytesCol :=> Codecs (prism' unTxId (const Nothing)) (prism' id Just)
        ]
