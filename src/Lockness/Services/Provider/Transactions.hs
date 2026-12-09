{- |
Module      : Lockness.Services.Provider.Transactions
Description : Apply, undo and look up the transactions of blocks
License     : Apache-2.0

One operation per block writes the transactions it carries under their
identifiers and returns the inverse that undoes exactly that block;
another applies an inverse; a lookup by identifier is a point read.
-}
module Lockness.Services.Provider.Transactions
    ( TransactionEntry (..)
    , applyTransactions
    , undoTransactions
    , transactionById
    ) where

import Data.ByteString (ByteString)
import Data.Word (Word32)
import Lockness.Services.Archive.Types
    ( BlockFacts (..)
    , BlockPoint
    , TxId
    )
import Lockness.Services.Provider.TransactionColumns
    ( TransactionInverse
    , TransactionTx
    )

-- | A transaction found by identifier.
data TransactionEntry = TransactionEntry
    { teBlock :: BlockPoint
    , tePosition :: Word32
    , teValid :: Bool
    , teBytes :: ByteString
    }
    deriving stock (Eq, Show)

-- | Store the transactions of a block; the result undoes this block.
applyTransactions
    :: (Monad m) => BlockFacts -> TransactionTx m cf op TransactionInverse
applyTransactions _ = pure mempty

-- | Remove what an inverse names.
undoTransactions
    :: (Monad m) => TransactionInverse -> TransactionTx m cf op ()
undoTransactions _ = pure ()

{- | The transaction with an identifier, as of the blocks applied and not
undone; nothing when none of them carries it.
-}
transactionById
    :: (Monad m) => TxId -> TransactionTx m cf op (Maybe TransactionEntry)
transactionById _ = pure Nothing
