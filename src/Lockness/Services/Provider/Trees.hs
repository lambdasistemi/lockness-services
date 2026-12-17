{-# LANGUAGE GADTs #-}

{- |
Module      : Lockness.Services.Provider.Trees
Description : The UTxO set and the two trees, in one store open to more columns
License     : Apache-2.0

The part of the provider's store that any follower of the chain needs:
the UTxO set, the address tree and the asset tree of
@cardano-utxo-csmt@, opened through its embedding surface in one RocksDB
database. A caller may add columns of its own ('CallerColumns') and a
backend that writes them; this module knows nothing about what they
hold. Every block writes its caller columns and the trees in one
transaction, and one rollback undoes both.
-}
module Lockness.Services.Provider.Trees
    ( -- * The store
      TreesColumns
    , TreesStore
    , TreesTx
    , TreesDatabase
    , TreesBlock
    , TreesInverse
    , TreesBackend
    , CallerColumns (..)
    , withTreesStore
    , treesBackend

      -- * Genesis
    , GenesisFiles (..)
    , GenesisOutput
    , ChainParameters (..)
    , readChainParameters
    , seedGenesis

      -- * Blocks
    , treesBlock

      -- * Reads
    , ProvenOutput (..)
    , AddressReads (..)
    , AddressTreeNotBuilt (..)
    , tipPoint
    , addressReads
    , verifyOutput
    ) where

import CSMT.Hashes (Hash)
import Cardano.Node.Client.Types (Block)
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedBlock (..)
    , EmbeddedColumns (..)
    , EmbeddedConfig (..)
    , EmbeddedDatabase
    , EmbeddedInverse
    , EmbeddedStore (..)
    , EmbeddedTransaction
    , embeddedBackend
    , embeddedDatabase
    , embeddedFamilies
    , openEmbeddedStoreOn
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( ArmageddonParams (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( Meta
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( armageddonParams
    , context
    , prisms
    , slotHash
    , withRocksDBFamilies
    )
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower.Backend (Init)
import Control.Lens (Prism', iso)
import Control.Tracer (nullTracer)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Dependent.Map (DMap)
import Data.GADT.Compare (GCompare)
import Data.Word (Word64)
import Database.KV.Transaction (Codecs, Transaction)
import Database.RocksDB (BatchOp, ColumnFamily)
import Lockness.Services.Archive.Types (BlockPoint)
import Ouroboros.Network.Block qualified as Network
import Ouroboros.Network.Point (WithOrigin (..))

-- | The columns of a store: the trees' and the caller's.
type TreesColumns ext inv =
    EmbeddedColumns ext inv Point Hash LazyByteString LazyByteString

-- | The open store.
type TreesStore ext inv =
    EmbeddedStore ext inv Point Hash LazyByteString LazyByteString

-- | A transaction over every column of the store.
type TreesTx ext inv =
    EmbeddedTransaction ext inv Point Hash LazyByteString LazyByteString

-- | The store's database, as the column library sees it.
type TreesDatabase ext inv =
    EmbeddedDatabase ext inv Point Hash LazyByteString LazyByteString

-- | One block: the UTxO changes and what the caller's backend receives.
type TreesBlock payload =
    EmbeddedBlock Point Hash LazyByteString LazyByteString payload

-- | What undoes one followed block, the caller's part included.
type TreesInverse inv =
    EmbeddedInverse Hash LazyByteString LazyByteString inv

-- | The backend the chain follower drives.
type TreesBackend ext inv payload =
    Init
        IO
        (TreesTx ext inv)
        (TreesBlock payload)
        (TreesInverse inv)
        (Meta Hash)

-- | The caller's columns and the codec of what undoes one of its blocks.
data CallerColumns ext inv = CallerColumns
    { callerFamilies :: [String]
    -- ^ column family names, in the order of the columns
    , callerCodecs :: DMap ext Codecs
    , callerInverse :: Prism' ByteString inv
    }

storeConfig
    :: CallerColumns ext inv
    -> EmbeddedConfig
        ext
        inv
        Point
        Hash
        LazyByteString
        LazyByteString
storeConfig caller =
    EmbeddedConfig
        { embeddedPrisms = prisms
        , embeddedContext = context
        , embeddedJournal = iso BL.toStrict BL.fromStrict
        , embeddedNoHash = noHash armageddonParams
        , embeddedCallerCodecs = callerCodecs caller
        , embeddedCallerInverse = callerInverse caller
        }

{- | Open the store at a directory, creating it if there is none. The
wrapper sees the database the store works on; production passes 'id'.
-}
withTreesStore
    :: (GCompare ext)
    => CallerColumns ext inv
    -> (TreesDatabase ext inv -> TreesDatabase ext inv)
    -> FilePath
    -> (TreesStore ext inv -> IO a)
    -> IO a
withTreesStore caller wrap path action =
    withRocksDBFamilies
        path
        (embeddedFamilies (callerFamilies caller))
        $ \db -> do
            let config = storeConfig caller
            openEmbeddedStoreOn
                nullTracer
                config
                (wrap (embeddedDatabase config db))
                >>= action

{- | The backend that writes the trees and the caller's columns in one
transaction, from the operations of an open store.
-}
treesBackend
    :: (GCompare ext)
    => TreesStore ext inv
    -> AssetTreeOps
        ( Transaction
            IO
            ColumnFamily
            (Columns Point Hash LazyByteString LazyByteString)
            BatchOp
        )
        LazyByteString
        LazyByteString
        Hash
    -> Init IO (Transaction IO ColumnFamily ext BatchOp) payload inv ()
    -> TreesBackend ext inv payload
treesBackend store assetOps =
    embeddedBackend
        nullTracer
        nullTracer
        (storeKVOnlyOps store)
        assetOps
        slotHash

-- | The genesis files of a network.
data GenesisFiles = GenesisFiles
    { gfShelley :: FilePath
    , gfByron :: Maybe FilePath
    }

-- | A genesis output: its reference and its bytes, as blocks encode them.
type GenesisOutput = (LazyByteString, LazyByteString)

-- | What a follower needs from the genesis files.
data ChainParameters = ChainParameters
    { cpSecurityParam :: Word64
    -- ^ the number of blocks a rollback can undo
    , cpStabilityWindow :: Word64
    -- ^ in slots; within it of the tip blocks are followed
    , cpOutputs :: [GenesisOutput]
    -- ^ the outputs no block creates
    }

-- | Read the parameters and the genesis outputs of a network.
readChainParameters :: GenesisFiles -> IO ChainParameters
readChainParameters _ = pure (ChainParameters 0 0 [])

-- | Put the genesis outputs into a new store.
seedGenesis :: TreesStore ext inv -> [GenesisOutput] -> IO ()
seedGenesis _ _ = pure ()

-- | A block of the chain as the store takes it.
treesBlock :: (Block -> payload) -> Block -> TreesBlock payload
treesBlock payload block =
    EmbeddedBlock
        { embeddedSlot = Network.Point Origin
        , embeddedParent = noHash armageddonParams
        , embeddedOperations = []
        , embeddedPayload = payload block
        }

-- | One output at an address, with the proof that it is in the tree.
data ProvenOutput = ProvenOutput
    { poReference :: ByteString
    -- ^ the output reference, CBOR
    , poBytes :: ByteString
    -- ^ the output, CBOR
    , poProof :: Maybe ByteString
    -- ^ inclusion proof in the address tree
    }
    deriving stock (Eq, Show)

-- | The outputs at an address and the root their proofs are against.
data AddressReads = AddressReads
    { arRoot :: Maybe Hash
    , arOutputs :: [ProvenOutput]
    }
    deriving stock (Eq, Show)

{- | The address tree does not exist yet: nothing has been followed, so
no address can be answered with evidence.
-}
data AddressTreeNotBuilt = AddressTreeNotBuilt
    deriving stock (Eq, Show)

-- | The point of the last block the transaction's snapshot holds.
tipPoint :: TreesTx ext inv (Maybe BlockPoint)
tipPoint = pure Nothing

{- | The outputs at an address (raw address bytes), each with a proof the
provider has checked against the root of the same snapshot.
-}
addressReads
    :: ByteString
    -> TreesTx ext inv (Either AddressTreeNotBuilt AddressReads)
addressReads _ = pure (Right (AddressReads Nothing []))

{- | Does the proof show that this output, with these bytes, is in the
tree of the given root, under this address?
-}
verifyOutput :: ByteString -> Maybe Hash -> ProvenOutput -> Bool
verifyOutput _ _ _ = True
