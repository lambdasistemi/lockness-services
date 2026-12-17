{- |
Module      : Lockness.Services.Provider.Follower
Description : Follows a node over node-to-client chain sync into a store
License     : Apache-2.0

Follows the chain of a node from its origin over node-to-client chain
sync and writes every block into the store: the trees and whatever
columns the caller layered on them.
-}
module Lockness.Services.Provider.Follower
    ( FollowerConfig (..)
    , ChainStore (..)
    , Window (..)
    , StoreHoldsBlocks (..)
    , RollbackRefused (..)
    , storeFollower
    , withFollower
    ) where

import Cardano.Chain.Slotting (EpochSlots)
import Cardano.Node.Client.N2C.ChainSync
    ( Fetched (..)
    , HeaderPoint
    , mkChainSyncN2C
    , runChainSyncN2C
    )
import Cardano.Node.Client.Types (Block)
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedColumns (..)
    , EmbeddedStore (..)
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( WithSentinel (..)
    )
import ChainFollower
    ( Follower (..)
    , Intersector (..)
    , ProgressOrRewind (..)
    )
import ChainFollower.Backend (Init (..))
import ChainFollower.Rollbacks.Store (RollbackResult (..))
import ChainFollower.Runner (Phase (..), processBlock)
import Control.Concurrent.Async (link, withAsync)
import Control.Exception (Exception (..), throwIO)
import Control.Monad (when)
import Control.Tracer (nullTracer)
import Data.GADT.Compare (GCompare)
import Data.Word (Word64)
import Lockness.Services.Provider.Trees
    ( ChainParameters (..)
    , GenesisFiles
    , TreesBackend
    , TreesStore
    , holdsBlocks
    , readChainParameters
    , seedGenesis
    , treesBlock
    )
import Ouroboros.Network.Block (blockPoint)
import Ouroboros.Network.Block qualified as Network
import Ouroboros.Network.Magic (NetworkMagic)
import Ouroboros.Network.Point (WithOrigin (At))
import Ouroboros.Network.Point qualified as Point

-- | Where the node is and how its chain is read.
data FollowerConfig = FollowerConfig
    { fcSocket :: FilePath
    -- ^ the node's local socket
    , fcNetworkMagic :: NetworkMagic
    -- ^ the network magic of the node
    , fcByronEpochSlots :: EpochSlots
    -- ^ the number of slots of a Byron epoch
    , fcGenesis :: GenesisFiles
    -- ^ the genesis files of the node's network
    }

-- | What the follower writes into, and what it writes of each block.
data ChainStore ext inv payload = ChainStore
    { csStore :: TreesStore ext inv
    , csBackend :: TreesBackend ext inv payload
    , csPayload :: Block -> payload
    }

-- | When blocks are followed and how many of them can be undone.
data Window = Window
    { wSlots :: Word64
    -- ^ a block this close to the tip, in slots, is followed
    , wRecords :: Int
    -- ^ the number of followed blocks a rollback can undo
    }

-- | The store holds blocks already; following does not resume.
data StoreHoldsBlocks = StoreHoldsBlocks
    deriving stock (Eq, Show)

instance Exception StoreHoldsBlocks where
    displayException StoreHoldsBlocks =
        "the store already holds blocks and following does not resume; \
        \start from an empty store"

-- | A rollback asked for blocks the store can no longer take back.
newtype RollbackRefused = RollbackRefused HeaderPoint
    deriving stock (Eq, Show)

instance Exception RollbackRefused where
    displayException (RollbackRefused point) =
        "the store cannot roll back to " <> show point

{- | The chain follower of a store: what it does with each block and each
rollback. Every block is one transaction over every column of the store;
a followed block leaves a record that one rollback undoes it with. A
rollback the store cannot carry out in full raises.
-}
storeFollower
    :: (GCompare ext)
    => ChainStore ext inv payload
    -> Window
    -> IO (Follower HeaderPoint Network.SlotNo Fetched)
storeFollower ChainStore{csStore, csBackend, csPayload} window = do
    resumed <- storeRead csStore holdsBlocks
    when resumed $ throwIO StoreHoldsBlocks
    restoring <- start csBackend
    pure (go (Network.Point Point.Origin) (InRestoration restoring))
  where
    -- the last point applied, and the phase of the chain follower
    go lastApplied phase =
        Follower
            { rollForward = \Fetched{fetchedPoint, fetchedBlock} tip -> do
                let slot = case Network.pointSlot fetchedPoint of
                        At s -> Network.unSlotNo s
                        Point.Origin -> 0
                    closeToTip =
                        slot + wSlots window >= Network.unSlotNo tip
                next <-
                    processBlock
                        nullTracer
                        closeToTip
                        (storeWrite csStore)
                        EmbeddedRollbacks
                        (wRecords window)
                        (Value (Network.castPoint (blockPoint fetchedBlock)))
                        (treesBlock csPayload fetchedBlock)
                        phase
                pure (go fetchedPoint next)
            , rollBackward = \point -> case phase of
                InFollowing count following -> do
                    (result, left) <-
                        storeRollbackTo
                            csStore
                            following
                            count
                            (Value (Network.castPoint point))
                    case result of
                        RollbackSucceeded _ ->
                            pure . Progress $
                                go point (InFollowing left following)
                        RollbackImpossible ->
                            throwIO (RollbackRefused point)
                -- restored blocks cannot be taken back: only the node's
                -- opening rollback to where the store already is passes
                InRestoration _
                    | point == lastApplied ->
                        pure (Progress (go lastApplied phase))
                    | otherwise -> throwIO (RollbackRefused point)
            }

{- | Seed the store from the network's genesis and follow the node into it
while the action runs.

If the connection to the node fails or ends, the exception is raised
in the thread running the action.
-}
withFollower
    :: (GCompare ext)
    => FollowerConfig
    -> ChainStore ext inv payload
    -> IO a
    -> IO a
withFollower config chain action = do
    parameters <- readChainParameters (fcGenesis config)
    seedGenesis (csStore chain) (cpOutputs parameters)
    follower <-
        storeFollower
            chain
            Window
                { wSlots = cpStabilityWindow parameters
                , wRecords = fromIntegral (cpSecurityParam parameters)
                }
    withAsync (follow config follower) $ \thread -> do
        link thread
        action

-- | Follow from the origin until the connection ends.
follow
    :: FollowerConfig
    -> Follower HeaderPoint Network.SlotNo Fetched
    -> IO ()
follow config follower = do
    result <-
        runChainSyncN2C
            (fcByronEpochSlots config)
            (fcNetworkMagic config)
            (fcSocket config)
            ( mkChainSyncN2C
                nullTracer
                nullTracer
                (intersector follower)
                [Network.Point Point.Origin]
            )
    either throwIO (const (ioError (userError "chain sync ended"))) result

intersector
    :: Follower HeaderPoint Network.SlotNo Fetched
    -> Intersector HeaderPoint Network.SlotNo Fetched
intersector follower =
    Intersector
        { intersectFound = \_ -> pure follower
        , intersectNotFound =
            ioError (userError "chain sync found no intersection")
        }
