{- |
Module      : Lockness.Services.Provider.Transactions
Description : Apply, undo and look up the transactions of blocks
License     : Apache-2.0

One operation per block writes the transactions it carries under their
identifiers and returns the inverse that undoes exactly that block;
another applies an inverse; a lookup by identifier is a point read.

A lookup answers 'Nothing' only when neither column holds the
identifier. A value that cannot be decoded, or a transaction located
but without its bytes (or the reverse), is an error: it is never read as
a transaction that is not there.
-}
module Lockness.Services.Provider.Transactions
    ( TransactionEntry (..)
    , applyTransactions
    , undoTransactions
    , transactionById
    ) where

import Control.Monad (forM_)
import Control.Monad.Trans.Class (lift)
import Data.ByteString (ByteString)
import Data.Word (Word32)
import Database.KV.Transaction (delete, insert, query)
import Lockness.Services.Archive.Types
    ( BlockFacts (..)
    , BlockPoint
    , TxFact (..)
    , TxId (..)
    )
import Lockness.Services.Provider.TransactionColumns
    ( TransactionCols (..)
    , TransactionInverse (..)
    , TransactionLocation (..)
    , TransactionTx
    )

-- | A transaction found by identifier.
data TransactionEntry = TransactionEntry
    { teBlock :: BlockPoint
    , tePosition :: Word32
    , teValid :: Bool
    , teBytes :: ByteString
    -- ^ The transaction as its block carries it.
    }
    deriving stock (Eq, Show)

{- | Store the transactions of a block under their identifiers. The result
undoes this block: the identifiers it added, none for a block without
transactions.
-}
applyTransactions
    :: (Monad m)
    => BlockFacts
    -> TransactionTx m cf op TransactionInverse
applyTransactions facts = do
    forM_ (bfTxs facts) $ \tx -> do
        insert
            LocationCol
            (tfId tx)
            (TransactionLocation (bfPoint facts) (tfPosition tx) (tfValid tx))
        insert BytesCol (tfId tx) (tfBytes tx)
    pure (TransactionInverse (tfId <$> bfTxs facts))

-- | Remove what an inverse names.
undoTransactions
    :: (Monad m) => TransactionInverse -> TransactionTx m cf op ()
undoTransactions (TransactionInverse ids) =
    forM_ ids $ \i -> do
        delete LocationCol i
        delete BytesCol i

{- | The transaction with an identifier, as of the blocks applied and not
undone. 'Nothing' means none of them carries it; it is not evidence
that no block ever did.
-}
transactionById
    :: (MonadFail m)
    => TxId
    -> TransactionTx m cf op (Maybe TransactionEntry)
transactionById i = do
    location <- query LocationCol i
    bytes <- query BytesCol i
    case (location, bytes) of
        (Nothing, Nothing) -> pure Nothing
        (Just (TransactionLocation point position valid), Just carried) ->
            pure (Just (TransactionEntry point position valid carried))
        (Just _, Nothing) -> lift (fail "a located transaction has no bytes")
        (Nothing, Just _) -> lift (fail "the bytes of a transaction have no location")
