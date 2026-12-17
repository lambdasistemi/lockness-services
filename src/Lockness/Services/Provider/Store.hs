{- |
Module      : Lockness.Services.Provider.Store
Description : The provider's store: the trees and the transaction index
License     : Apache-2.0

One RocksDB database holding the UTxO set, the address tree, the asset
tree and the transactions-by-identifier columns, written by one chain
follower one block per transaction, rolled back together, and read from
one snapshot.
-}
module Lockness.Services.Provider.Store
    ( ProviderStore
    , ProviderTx
    , providerColumns
    , withProviderStore
    , transactionsBackend
    , providerChain
    , Snapshot (..)
    , snapshotAt
    , readSnapshot
    ) where

import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedColumns (..)
    , EmbeddedStore (..)
    )
import Cardano.UTxOCSMT.Application.Run.Config (assetTreeOps)
import ChainFollower.Backend
    ( Following (..)
    , Init (..)
    , Restoring (..)
    )
import Control.Monad (forM)
import Data.ByteString (ByteString)
import Database.KV.Transaction (Transaction, mapColumns)
import Database.RocksDB (BatchOp, ColumnFamily)
import Lockness.Services.Archive.Extract (extractBlockFacts)
import Lockness.Services.Archive.Types
    ( BlockFacts
    , BlockPoint
    , TxId
    )
import Lockness.Services.Provider.Follower (ChainStore (..))
import Lockness.Services.Provider.TransactionColumns
    ( TransactionCols
    , TransactionInverse (..)
    , transactionCodecs
    , transactionFamilies
    , transactionInversePrism
    )
import Lockness.Services.Provider.Transactions
    ( TransactionEntry
    , applyTransactions
    , transactionById
    , undoTransactions
    )
import Lockness.Services.Provider.Trees
    ( AddressReads
    , AddressTreeNotBuilt
    , CallerColumns (..)
    , TreesStore
    , TreesTx
    , addressReads
    , tipPoint
    , treesBackend
    , withTreesStore
    )

-- | The provider's store.
type ProviderStore = TreesStore TransactionCols TransactionInverse

-- | A transaction over every column of the provider's store.
type ProviderTx = TreesTx TransactionCols TransactionInverse

-- | The transaction columns, as columns layered on the trees.
providerColumns :: CallerColumns TransactionCols TransactionInverse
providerColumns =
    CallerColumns
        { callerFamilies = fst <$> transactionFamilies
        , callerCodecs = transactionCodecs
        , callerInverse = transactionInversePrism
        }

-- | Open the provider's store at a directory, creating it if there is none.
withProviderStore :: FilePath -> (ProviderStore -> IO a) -> IO a
withProviderStore = withTreesStore providerColumns id

{- | The backend of the transaction columns: it receives a block's facts.
A block is indexed whether it is restored or followed; only a followed
block keeps the inverse that takes it back.
-}
transactionsBackend
    :: Init
        IO
        (Transaction IO ColumnFamily TransactionCols BatchOp)
        BlockFacts
        TransactionInverse
        ()
transactionsBackend = Init{start = pure restoring}
  where
    restoring =
        Restoring
            { restore = \facts -> restoring <$ applyTransactions facts
            , toFollowing = pure following
            }
    following =
        Following
            { follow = \facts -> do
                inverse <- applyTransactions facts
                pure (inverse, Nothing, following)
            , toRestoring = pure restoring
            , applyInverse = undoTransactions
            }

-- | What the follower writes into a provider's store.
providerChain
    :: ProviderStore
    -> ChainStore TransactionCols TransactionInverse BlockFacts
providerChain store =
    ChainStore
        { csStore = store
        , csBackend = treesBackend store assetTreeOps transactionsBackend
        , csPayload = extractBlockFacts
        }

-- | What one read answers: every part of it is the state at one point.
data Snapshot = Snapshot
    { snPoint :: Maybe BlockPoint
    , snAddress :: Either AddressTreeNotBuilt AddressReads
    , snTransactions :: [(TxId, Maybe TransactionEntry)]
    }
    deriving stock (Eq, Show)

{- | The outputs at an address with their proofs and the transactions with
the given identifiers, as one transaction.
-}
snapshotAt :: ByteString -> [TxId] -> ProviderTx Snapshot
snapshotAt address ids = do
    point <- tipPoint
    outputs <- addressReads address
    entries <- forM ids $ \identifier ->
        (identifier,)
            <$> mapColumns InCaller (transactionById identifier)
    pure
        Snapshot
            { snPoint = point
            , snAddress = outputs
            , snTransactions = entries
            }

-- | 'snapshotAt' against one snapshot of the store.
readSnapshot :: ProviderStore -> ByteString -> [TxId] -> IO Snapshot
readSnapshot store address ids = storeRead store (snapshotAt address ids)
