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
    , holdsBlocks

      -- * Blocks
    , treesBlock

      -- * Reads
    , ProvenOutput (..)
    , AddressReads (..)
    , AddressTreeNotBuilt (..)
    , tipPoint
    , storeHead
    , addressReads
    , verifyOutput
    , coversKey
    ) where

import CSMT.Hashes
    ( Hash (..)
    , generateInclusionProof
    , parseProof
    )
import CSMT.Interface (FromKV (..))
import CSMT.MTS (Ops (..))
import CSMT.Proof.Insertion
    ( InclusionProof (..)
    , ProofStep (..)
    , verifyInclusionProof
    )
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
    , embeddedTip
    , openEmbeddedStoreOn
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Armageddon
    ( ArmageddonParams (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Query
    ( getBaseCheckpoint
    , putBaseCheckpoint
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( Meta
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    , CSMTOps (..)
    , kvCommonToCSMTOps
    , queryByAddress
    , queryMerkleRoot
    )
import Cardano.UTxOCSMT.Application.Database.Interface
    ( Operation (..)
    , WithSentinel (..)
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( armageddonParams
    , assetTreeOps
    , context
    , decodePoint
    , encodePoint
    , hashAddressKey
    , prisms
    , slotHash
    , withRocksDBFamilies
    )
import Cardano.UTxOCSMT.Application.UTxOs (Change (..), uTxOs)
import Cardano.UTxOCSMT.Bootstrap.Genesis
    ( genesisSecurityParam
    , genesisStabilityWindow
    , genesisUtxoPairs
    , readByronGenesisUtxoPairs
    , readShelleyGenesis
    )
import Cardano.UTxOCSMT.Ouroboros.Types (Point)
import ChainFollower.Backend (Init)
import ChainFollower.Rollbacks.Types (RollbackPoint (..))
import Control.Lens (Prism', iso, view)
import Control.Monad (forM, forM_, unless)
import Control.Monad.Trans.Class (lift)
import Control.Tracer (nullTracer)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short (fromShort)
import Data.Dependent.Map (DMap)
import Data.Functor ((<&>))
import Data.GADT.Compare (GCompare)
import Data.List (isPrefixOf)
import Data.Maybe (isJust)
import Data.Word (Word64)
import Database.KV.Cursor (Entry (..), lastEntry)
import Database.KV.Transaction
    ( Codecs
    , Transaction
    , iterating
    , mapColumns
    , query
    )
import Database.RocksDB (BatchOp, ColumnFamily)
import Lockness.Services.Archive.Types (BlockPoint (..))
import Ouroboros.Consensus.Block
    ( ChainHash (..)
    , getHeader
    , headerPrevHash
    )
import Ouroboros.Consensus.HardFork.Combinator.AcrossEras
    ( OneEraHash (..)
    )
import Ouroboros.Network.Block qualified as Network
import Ouroboros.Network.Point (WithOrigin (..))
import Ouroboros.Network.Point qualified as Point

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
readChainParameters GenesisFiles{gfShelley, gfByron} = do
    genesis <- readShelleyGenesis gfShelley
    byron <- maybe (pure []) readByronGenesisUtxoPairs gfByron
    pure
        ChainParameters
            { cpSecurityParam = genesisSecurityParam genesis
            , cpStabilityWindow = genesisStabilityWindow genesis
            , cpOutputs = genesisUtxoPairs genesis <> byron
            }

-- | Has the store taken any block of the chain?
holdsBlocks :: (GCompare ext) => TreesTx ext inv Bool
holdsBlocks =
    embeddedTip <&> \case
        Just (Value _) -> True
        _ -> False

{- | Put the genesis outputs into a new store, in one transaction: the
UTxO set, the journal the address tree is built from, and the asset
tree, as the indexer service seeds its own store. A store that holds a
block, or was seeded before, is left as it is.
-}
seedGenesis
    :: (GCompare ext)
    => TreesStore ext inv
    -> [GenesisOutput]
    -> IO ()
seedGenesis store outputs = storeWrite store $ do
    followed <- holdsBlocks
    seeded <- mapColumns InUtxo (getBaseCheckpoint decodePoint)
    unless (followed || isJust seeded) $ mapColumns InUtxo $ do
        let operations =
                kvCommonToCSMTOps (kvCommon (storeKVOnlyOps store))
        forM_ outputs $ \(reference, output) -> do
            assetTreeInsert assetTreeOps reference output
            csmtInsert operations reference output
        putBaseCheckpoint
            decodePoint
            encodePoint
            (Network.Point Origin)

{- | A block of the chain as the store takes it: its point, the hash of
its parent, what it spends and creates, and the caller's payload.
-}
treesBlock :: (Block -> payload) -> Block -> TreesBlock payload
treesBlock payload block =
    EmbeddedBlock
        { embeddedSlot = Network.castPoint (Network.blockPoint block)
        , embeddedParent =
            case headerPrevHash (getHeader block) of
                GenesisHash -> noHash armageddonParams
                BlockHash (OneEraHash parent) -> Hash (fromShort parent)
        , embeddedOperations = operation <$> uTxOs block
        , embeddedPayload = payload block
        }
  where
    operation = \case
        Spend reference -> Delete reference
        Create reference output -> Insert reference output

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
tipPoint :: (GCompare ext) => TreesTx ext inv (Maybe BlockPoint)
tipPoint =
    embeddedTip <&> \case
        Just
            ( Value
                    (Network.Point (At (Point.Block slot (OneEraHash hash))))
                ) ->
                Just
                    (BlockPoint (Network.unSlotNo slot) (fromShort hash))
        _ -> Nothing

{- | The head of the store, which names the block it was last moved to: a
block followed or restored, or a rollback, moves it, and a seed does not.
A transaction sees the head as it has set it.
-}
storeHead
    :: (GCompare ext) => TreesTx ext inv (Maybe (WithSentinel Point))
storeHead = query EmbeddedHead ()

{- | Has the address tree been built? Restoring leaves the tree behind
and records no inverse; a followed block, the first of which builds the
tree, records one.
-}
addressTreeBuilt :: (GCompare ext) => TreesTx ext inv Bool
addressTreeBuilt =
    iterating EmbeddedRollbacks lastEntry <&> \case
        Just Entry{entryValue = RollbackPoint{rpInverses = _ : _}} -> True
        _ -> False

{- | The outputs at an address (raw address bytes), each with a proof the
provider has checked against the root of the same snapshot. An output
whose proof does not verify fails the read.
-}
addressReads
    :: (GCompare ext)
    => ByteString
    -> TreesTx ext inv (Either AddressTreeNotBuilt AddressReads)
addressReads address = do
    built <- addressTreeBuilt
    if built
        then Right <$> mapColumns InUtxo proven
        else pure (Left AddressTreeNotBuilt)
  where
    CSMTContext{fromKV, hashing} = context
    proven = do
        top <- queryMerkleRoot hashing
        found <- queryByAddress fromKV (hashAddressKey address)
        outputs <- forM found $ \(reference, bytes) -> do
            proof <-
                generateInclusionProof fromKV KVCol CSMTCol reference
            let output =
                    ProvenOutput
                        (BL.toStrict reference)
                        (BL.toStrict bytes)
                        (snd <$> proof)
            unless (verifyOutput address top output) $
                lift (fail "an output at the address has no valid proof")
            pure output
        pure (AddressReads top outputs)

{- | Do the steps of the proof take every bit of the key after the jump of
the root, each at least one, and no bit more? The tree library folds
the proof over the key it carries, drops the jump of the root without
comparing it, ignores bits no step takes and stops with an error on a
step that consumes no bit or finds no bit left. A proof that fails this is refused before it
is folded, so the path the root is computed from is the whole key.
-}
coversKey :: InclusionProof Hash -> Bool
coversKey InclusionProof{proofKey, proofSteps, proofRootJump} =
    go (length proofKey - length proofRootJump) proofSteps
  where
    -- each step against the bits still left, never a total that could wrap
    go left [] = left == 0
    go left (ProofStep{stepConsumed} : rest) =
        stepConsumed >= 1
            && stepConsumed <= left
            && go (left - stepConsumed) rest

{- | Does the proof show that this output, with these bytes, is in the
tree of the given root, under this address? A missing root or proof
shows nothing.
-}
verifyOutput :: ByteString -> Maybe Hash -> ProvenOutput -> Bool
verifyOutput address root ProvenOutput{poReference, poBytes, poProof} =
    case (root, parseProof =<< poProof) of
        ( Just trusted
            , Just proof@InclusionProof{proofKey, proofValue}
            ) ->
                coversKey proof
                    && proofRootJump proof `isPrefixOf` proofKey
                    && proofKey
                        == hashAddressKey address
                            <> view isoK (BL.fromStrict poReference)
                    && proofValue == fromV (BL.fromStrict poBytes)
                    && verifyInclusionProof hashing trusted proof
        _ -> False
  where
    CSMTContext{fromKV = FromKV{isoK, fromV}, hashing} = context
