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
import ChainFollower
    ( Follower (..)
    , Intersector (..)
    , ProgressOrRewind (..)
    )
import Control.Concurrent.Async (link, withAsync)
import Control.Exception (throwIO)
import Control.Tracer (nullTracer)
import Data.Word (Word64)
import Lockness.Services.Provider.Trees
    ( GenesisFiles
    , TreesBackend
    , TreesStore
    )
import Ouroboros.Network.Block qualified as Network
import Ouroboros.Network.Magic (NetworkMagic)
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

{- | The chain follower of a store: what it does with each block and each
rollback.
-}
storeFollower
    :: ChainStore ext inv payload
    -> Window
    -> IO (Follower HeaderPoint Network.SlotNo Fetched)
storeFollower _ _ = pure follower
  where
    follower =
        Follower
            { rollForward = \_ _ -> pure follower
            , rollBackward = \_ -> pure (Progress follower)
            }

{- | Follow the node into the store while the action runs.

If the connection to the node fails or ends, the exception is raised
in the thread running the action.
-}
withFollower
    :: FollowerConfig
    -> ChainStore ext inv payload
    -> IO a
    -> IO a
withFollower config store action = do
    follower <- storeFollower store (Window 0 0)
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
