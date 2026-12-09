{-# HLINT ignore "Avoid lambda" #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

{- |
Module      : Provider.Harness
Description : Databases for the tests, and a way to reach under the transaction columns
License     : Apache-2.0

Two databases hold the columns: a pure one in memory, for many generated
cases, and one on disk in RocksDB, the engine the columns are built for.
The on-disk one also opens the same column families under a second
column set that holds bytes only, so a test can plant a stored value
the production codecs refuse.
-}
module Provider.Harness
    ( Runner (..)
    , RawRunner (..)
    , Raw (..)
    , withMemory
    , withDisk
    , columnKeys
    , rawKeys
    , plant
    , remove
    ) where

import Control.Lens (Prism', prism')
import Data.ByteString (ByteString)
import Data.Default.Class (def)
import Data.Dependent.Map (DMap)
import Data.Dependent.Sum (DSum ((:=>)))
import Data.GADT.Compare (GCompare (..), GEq (..), GOrdering (..))
import Data.Type.Equality ((:~:) (Refl))
import Database.KV.Cursor (Entry (..), firstEntry, nextEntry)
import Database.KV.Database (mkColumns)
import Database.KV.InMemory (mkInMemoryDatabase)
import Database.KV.RocksDB (mkRocksDBDatabase)
import Database.KV.Transaction
    ( Codecs (..)
    , KV
    , RunTransaction (..)
    , Transaction
    , delete
    , fromPairList
    , insert
    , iterating
    , newRunTransaction
    )
import Database.RocksDB (Config (..), withDBCF)
import Database.RocksDB qualified as RocksDB
import Lockness.Services.Archive.Types (TxId (..))
import Lockness.Services.Provider.TransactionColumns
    ( TransactionCols (..)
    , TransactionTx
    , transactionCodecs
    , transactionFamilies
    )
import System.IO.Temp (withSystemTempDirectory)

-- | Run a transaction over the transaction columns.
newtype Runner = Runner
    { runIn :: forall a. (forall cf op. TransactionTx IO cf op a) -> IO a
    }

-- | Run a transaction over the raw columns.
newtype RawRunner = RawRunner
    { runRaw :: forall a. (forall cf op. Transaction IO cf Raw op a) -> IO a
    }

-- | The columns of the same database as seen without codecs: keys and values are bytes.
data Raw c where
    RawLocation :: Raw (KV ByteString ByteString)
    RawBytes :: Raw (KV ByteString ByteString)

instance GEq Raw where
    geq RawLocation RawLocation = Just Refl
    geq RawBytes RawBytes = Just Refl
    geq _ _ = Nothing

instance GCompare Raw where
    gcompare RawLocation RawLocation = GEQ
    gcompare RawBytes RawBytes = GEQ
    gcompare RawLocation RawBytes = GLT
    gcompare RawBytes RawLocation = GGT

rawCodecs :: DMap Raw Codecs
rawCodecs =
    fromPairList
        [ RawLocation :=> Codecs bytes bytes
        , RawBytes :=> Codecs bytes bytes
        ]

bytes :: Prism' ByteString ByteString
bytes = prism' id Just

-- | Run an action over an empty database in memory.
withMemory :: (Runner -> IO a) -> IO a
withMemory action = do
    database <- mkInMemoryDatabase (mkColumns [0 ..] transactionCodecs)
    runner <- newRunTransaction database
    action (Runner (\tx -> runTransaction runner tx))

-- | Run an action over an empty database on disk, and a runner of the raw view of it.
withDisk :: (Runner -> RawRunner -> IO b) -> IO b
withDisk action =
    withSystemTempDirectory "provider-tests" $ \directory ->
        withDBCF
            directory
            def{createIfMissing = True}
            transactionFamilies
            $ \db -> do
                let families = RocksDB.columnFamilies db
                typed <-
                    newRunTransaction
                        ( mkRocksDBDatabase
                            db
                            (mkColumns families transactionCodecs)
                        )
                raw <-
                    newRunTransaction
                        ( mkRocksDBDatabase
                            db
                            (mkColumns families rawCodecs)
                        )
                action
                    (Runner (\tx -> runTransaction typed tx))
                    (RawRunner (\tx -> runTransaction raw tx))

-- | The keys of a transaction column, in key order.
columnKeys
    :: TransactionCols (KV TxId v) -> TransactionTx IO cf op [TxId]
columnKeys column = iterating column (firstEntry >>= go)
  where
    go Nothing = pure []
    go (Just Entry{entryKey = key}) = (key :) <$> (nextEntry >>= go)

-- | The stored key bytes of a raw column, in key order.
rawKeys
    :: Raw (KV ByteString ByteString)
    -> Transaction IO cf Raw op [ByteString]
rawKeys column = iterating column (firstEntry >>= go)
  where
    go Nothing = pure []
    go (Just Entry{entryKey = key}) = (key :) <$> (nextEntry >>= go)

-- | Overwrite a stored value, bypassing the codecs.
plant
    :: Raw (KV ByteString ByteString)
    -> ByteString
    -> ByteString
    -> Transaction IO cf Raw op ()
plant = insert

-- | Remove a stored entry, bypassing the codecs.
remove
    :: Raw (KV ByteString ByteString)
    -> ByteString
    -> Transaction IO cf Raw op ()
remove = delete
