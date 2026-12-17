{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

{- |
Module      : Provider.Driver
Description : Drives the follower as a node would and reads what it wrote
License     : Apache-2.0

The generated blocks go to the follower's own roll forward and roll
backward. A block is restored when the tip given with it is far ahead
and followed when the tip is its own slot. What the store holds is read
back column by column, and compared with roots built here from the
model alone, in a database in memory that never saw the store.
-}
module Provider.Driver
    ( -- * Driving
      Driver
    , window
    , newDriver
    , followBlock
    , restoreBlock
    , rollBackTo
    , rollBackToOrigin
    , runEvent
    , pointOf

      -- * What the store holds
    , StoreState (..)
    , Record
    , readState
    , referenceRoots
    , referenceAnswer
    , withStoreAt
    , withFreshStore
    ) where

import CSMT.Hashes (Hash, generateInclusionProof)
import CSMT.Interface (root)
import Cardano.Node.Client.N2C.ChainSync (Fetched (..), HeaderPoint)
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedColumns (..)
    , EmbeddedStore (..)
    , embeddedTip
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    , mkAssetTreeOps
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    , codecs
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( EmbeddedInverse
    , Meta
    , WithSentinel
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , CSMTOps (..)
    , mkCSMTOps
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( assetTreeOps
    , context
    , prisms
    )
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower
    ( Follower (..)
    , ProgressOrRewind (..)
    )
import ChainFollower.Rollbacks.Types (RollbackPoint)
import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Database.KV.Cursor (Entry (..), firstEntry, nextEntry)
import Database.KV.Database (mkColumns)
import Database.KV.InMemory (mkInMemoryDatabase)
import Database.KV.Transaction
    ( GCompare
    , KV
    , RunTransaction (..)
    , Transaction
    , iterating
    , mapColumns
    , newRunTransaction
    , query
    )
import Lockness.Services.Archive.Types (TxId)
import Lockness.Services.Provider.Follower
    ( ChainStore
    , Window (..)
    , storeFollower
    )
import Lockness.Services.Provider.Store
    ( ProviderStore
    , withProviderStore
    )
import Lockness.Services.Provider.TransactionColumns
    ( TransactionCols (..)
    , TransactionInverse
    , TransactionLocation
    )
import Lockness.Services.Provider.Trees (ProvenOutput (..))
import Ouroboros.Network.Block (SlotNo (..))
import Ouroboros.Network.Block qualified as Network
import Ouroboros.Network.Point (WithOrigin (..))
import Provider.Blocks (Built (..))
import Provider.Chain
    ( Event (..)
    , Model (..)
    , Unspent (..)
    , unspentAt
    )
import System.IO.Temp (withSystemTempDirectory)

newtype Driver
    = Driver (IORef (Follower HeaderPoint SlotNo Fetched))

-- | Blocks within ten slots of the tip are followed.
window :: Window
window = Window{wSlots = 10, wRecords = 1000}

newDriver
    :: (GCompare ext) => ChainStore ext inv payload -> IO Driver
newDriver chain = storeFollower chain window >>= fmap Driver . newIORef

pointOf :: Built -> HeaderPoint
pointOf = Network.castPoint . Network.blockPoint . btBlock

deliver :: Driver -> Built -> Word -> IO ()
deliver (Driver ref) built ahead = do
    follower <- readIORef ref
    let tip = SlotNo (btSlot built + fromIntegral ahead)
    next <-
        rollForward
            follower
            (Fetched (pointOf built) (btBlock built) tip)
            tip
    writeIORef ref next

followBlock :: Driver -> Built -> IO ()
followBlock driver built = deliver driver built 0

restoreBlock :: Driver -> Built -> IO ()
restoreBlock driver built = deliver driver built 1000

backward :: Driver -> HeaderPoint -> IO ()
backward (Driver ref) point = do
    follower <- readIORef ref
    rollBackward follower point >>= \case
        Progress next -> writeIORef ref next
        _ -> fail "the follower did not accept the rollback"

rollBackTo :: Driver -> Built -> IO ()
rollBackTo driver = backward driver . pointOf

rollBackToOrigin :: Driver -> IO ()
rollBackToOrigin driver = backward driver (Network.Point Origin)

runEvent :: Driver -> Event -> IO ()
runEvent driver = \case
    Applied True built -> restoreBlock driver built
    Applied False built -> followBlock driver built
    RolledBack target _ -> rollBackTo driver target

-- | A rollback record of the provider's store.
type Record =
    RollbackPoint
        ( EmbeddedInverse
            Hash
            LazyByteString
            LazyByteString
            TransactionInverse
        )
        (Meta Hash)

-- | Every column a block or a rollback writes, and both roots.
data StoreState = StoreState
    { ssLocations :: [(TxId, TransactionLocation)]
    , ssBytes :: [(TxId, ByteString)]
    , ssUtxo :: [(LazyByteString, LazyByteString)]
    , ssAddressRoot :: Maybe Hash
    , ssAssetRoot :: Maybe Hash
    , ssTip :: Maybe (WithSentinel Point)
    , ssHead :: Maybe (WithSentinel Point)
    , ssRecords :: [(WithSentinel Point, Record)]
    }
    deriving stock (Eq, Show)

entries
    :: (Monad m, GCompare t)
    => t (KV k v)
    -> Transaction m cf t op [(k, v)]
entries column = iterating column (firstEntry >>= go)
  where
    go Nothing = pure []
    go (Just Entry{entryKey, entryValue}) =
        ((entryKey, entryValue) :) <$> (nextEntry >>= go)

readState :: ProviderStore -> IO StoreState
readState store = storeRead store $ do
    ssLocations <- entries (InCaller LocationCol)
    ssBytes <- entries (InCaller BytesCol)
    ssUtxo <- entries (InUtxo KVCol)
    ssAddressRoot <-
        mapColumns InUtxo (root (hashing context) CSMTCol [])
    ssAssetRoot <- mapColumns InUtxo (assetRootHash assetTreeOps)
    ssTip <- embeddedTip
    ssHead <- query EmbeddedHead ()
    ssRecords <- entries EmbeddedRollbacks
    pure StoreState{..}

-- | The trees' columns, outside any store.
type TreeColumns = Columns Point Hash LazyByteString LazyByteString

{- | Read trees built in memory from the model's unspent outputs alone:
the address tree and the asset tree, never the store's.
-}
withReferenceTrees
    :: Model
    -> (forall cf op. Transaction IO cf TreeColumns op a)
    -> IO a
withReferenceTrees model reading = do
    database <- mkInMemoryDatabase (mkColumns [0 ..] (codecs prisms))
    runner <- newRunTransaction database
    let addressTree = mkCSMTOps (fromKV context) (hashing context)
        assetTree =
            mkAssetTreeOps (fromKV context) (hashing context) BL.toStrict
    runTransaction runner $ do
        forM_ (Map.toList (mUnspent model)) $ \(reference, unspent) -> do
            let key = BL.fromStrict reference
                value = BL.fromStrict (uBytes unspent)
            assetTreeInsert assetTree key value
            csmtInsert addressTree key value
        reading

{- | The roots of the address tree and the asset tree of the model's
unspent outputs.
-}
referenceRoots :: Model -> IO (Maybe Hash, Maybe Hash)
referenceRoots model =
    withReferenceTrees model $
        (,)
            <$> root (hashing context) CSMTCol []
            <*> assetRootHash
                ( mkAssetTreeOps
                    (fromKV context)
                    (hashing context)
                    BL.toStrict
                )

{- | The root and the proven outputs of an address as the engine proves
them over the model's outputs, without the follower or the store.
-}
referenceAnswer :: Model -> Int -> IO (Maybe Hash, [ProvenOutput])
referenceAnswer model address =
    withReferenceTrees model $ do
        top <- root (hashing context) CSMTCol []
        outputs <- forM (unspentAt address model) $ \(reference, bytes) -> do
            proven <-
                generateInclusionProof
                    (fromKV context)
                    KVCol
                    CSMTCol
                    (BL.fromStrict reference)
            pure (ProvenOutput reference bytes (snd <$> proven))
        pure (top, outputs)

withStoreAt :: FilePath -> (ProviderStore -> IO a) -> IO a
withStoreAt = withProviderStore

withFreshStore :: (ProviderStore -> IO a) -> IO a
withFreshStore action =
    withSystemTempDirectory "provider-store" (`withStoreAt` action)
