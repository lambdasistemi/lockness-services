{-# LANGUAGE DataKinds #-}

{- |
Module      : Main
Description : The provider's follower and store against a devnet node
License     : Apache-2.0

Starts a cardano-node from the devnet genesis of the cardano-node-clients
devnet library, runs the provider's follower against its socket into the
provider's store, and reads the store. The genesis directory comes from
the environment variable E2E_GENESIS_DIR and the node program from the
PATH, as in that library.
-}
module Main (main) where

import Cardano.Chain.Slotting (EpochSlots (..))
import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address (serialiseAddr)
import Cardano.Ledger.Api
    ( coinTxOutL
    , feeTxBodyL
    , inputsTxBodyL
    , mkBasicTx
    , mkBasicTxBody
    , mkBasicTxOut
    , outputsTxBodyL
    , txIdTx
    )
import Cardano.Ledger.BaseTypes (TxIx (..))
import Cardano.Ledger.Binary (EncCBOR, natVersion, serialize')
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Hashes (extractHash)
import Cardano.Ledger.TxIn (TxId (..), TxIn (..))
import Cardano.Ledger.Val (inject)
import Cardano.Node.Client.E2E.Devnet (withCardanoNode)
import Cardano.Node.Client.E2E.Setup
    ( addKeyWitness
    , devnetMagic
    , enterpriseAddr
    , genesisAddr
    , genesisDir
    , genesisSignKey
    , keyHashFromSignKey
    , mkSignKey
    )
import Cardano.Node.Client.N2C.Connection
    ( newLSQChannel
    , newLTxSChannel
    , runNodeClient
    )
import Cardano.Node.Client.N2C.LocalStateQuery
    ( queryAcquiredLSQ
    , withAcquiredLSQ
    )
import Cardano.Node.Client.N2C.Provider (mkN2CProvider)
import Cardano.Node.Client.N2C.Submitter (mkN2CSubmitter)
import Cardano.Node.Client.Provider (queryUTxOs)
import Cardano.Node.Client.Submitter
    ( SubmitResult (..)
    , submitTx
    )
import Cardano.Node.Client.Types (Block)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.ByteString.Short qualified as SBS
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set qualified as Set
import Data.Word (Word64)
import Lens.Micro ((&), (.~), (^.))
import Lockness.Services.Archive.Types qualified as Archive
import Lockness.Services.Provider.Follower
    ( FollowerConfig (..)
    , withFollower
    )
import Lockness.Services.Provider.Store
    ( ProviderStore
    , Snapshot (..)
    , providerChain
    , readSnapshot
    , withProviderStore
    )
import Lockness.Services.Provider.Transactions
    ( TransactionEntry (..)
    )
import Lockness.Services.Provider.Trees
    ( AddressReads (..)
    , GenesisFiles (..)
    , ProvenOutput (..)
    , verifyOutput
    )
import Ouroboros.Consensus.HardFork.Combinator.AcrossEras
    ( getOneEraHash
    )
import Ouroboros.Consensus.Ledger.Query
    ( Query (GetChainBlockNo, GetChainPoint)
    )
import Ouroboros.Network.Block qualified as Network
import Ouroboros.Network.Point (WithOrigin (..))
import Ouroboros.Network.Point qualified as Point
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec
    ( aroundAll
    , aroundAllWith
    , describe
    , expectationFailure
    , hspec
    , it
    , shouldBe
    , shouldSatisfy
    )

-- | The tip of the node: its point and its block number.
data Tip = Tip
    { tipPoint :: Archive.BlockPoint
    , tipBlockNumber :: Word64
    }
    deriving stock (Eq, Show)

main :: IO ()
main =
    hspec $
        aroundAll withDevnetSocket $
            describe "The devnet" $
                do
                    it "starts a node from the genesis of the devnet library" $
                        queryTip >=> (`shouldSatisfy` (/= Nothing))
                    -- one follower and one store for what follows
                    aroundAllWith withFollowedStore $ do
                        it
                            "has the follower write blocks into the store \
                            \until the store's point is the node's tip, with \
                            \the address tree built, and keep up with it"
                            $ \(socket, store) -> do
                                seen <- newIORef (Nothing, Nothing)
                                first <-
                                    reach socket store seen warmUpBlocks
                                -- a follower that stopped applying after
                                -- some blocks has matched the tip once; it
                                -- cannot match it again after the node has
                                -- moved on
                                _ <-
                                    reach
                                        socket
                                        store
                                        seen
                                        (first + keepUpBlocks)
                                pure ()
                        it
                            "finds a submitted payment by its identifier \
                            \in that store and, in the same read, its output \
                            \at the paid address with a proof that verifies"
                            $ \(socket, store) -> do
                                seen <- newIORef (Nothing, Nothing)
                                _ <- reach socket store seen 1
                                payment <- pay socket
                                (snapshot, entry) <- untilFound store payment
                                teValid entry `shouldBe` True
                                snPoint snapshot
                                    `shouldSatisfy` maybe
                                        False
                                        ( (>= Archive.bpSlot (teBlock entry))
                                            . Archive.bpSlot
                                        )
                                answeredAt
                                    (pmAddress payment)
                                    snapshot
                                    [(pmReference payment, pmOutput payment)]
                                funds <- readFunds store
                                -- the genesis output is spent, the change
                                -- is there
                                answeredAt
                                    (serialiseAddr genesisAddr)
                                    funds
                                    [
                                        ( pmChangeReference payment
                                        , pmChange payment
                                        )
                                    ]

{- | The follower must match a tip that is already this many blocks long,
ten seconds of devnet, and then match it again after the node has added
the second number of blocks.
-}
warmUpBlocks, keepUpBlocks :: Word64
warmUpBlocks = 100
keepUpBlocks = 20

seconds :: Int
seconds = 1000000

-- | Run a test against the socket of a node started from the devnet genesis.
withDevnetSocket :: (FilePath -> IO ()) -> IO ()
withDevnetSocket action = do
    genesis <- genesisDir
    withCardanoNode genesis $ \socket _startTime -> action socket

-- | A new store, followed from the origin of the node's chain.
withProvider :: FilePath -> (ProviderStore -> IO a) -> IO a
withProvider socket action = do
    genesis <- genesisDir
    let config =
            FollowerConfig
                { fcSocket = socket
                , fcNetworkMagic = devnetMagic
                , fcByronEpochSlots = EpochSlots 42
                , fcGenesis =
                    GenesisFiles
                        { gfShelley = genesis </> "shelley-genesis.json"
                        , gfByron = Nothing
                        }
                }
    withSystemTempDirectory "devnet-store" $ \directory ->
        withProviderStore directory $ \store ->
            withFollower config (providerChain store) (action store)

{- | Query the node's tip over local state query, a protocol the follower
does not use. Nothing at the origin.
-}
queryTip :: FilePath -> IO (Maybe Tip)
queryTip socket = do
    lsq <- newLSQChannel 16
    ltxs <- newLTxSChannel 16
    withAsync (runNodeClient devnetMagic socket lsq ltxs) $ \_ ->
        withAcquiredLSQ lsq $ \acquired -> do
            point <-
                queryAcquiredLSQ
                    acquired
                    (GetChainPoint :: Query Block (Network.Point Block))
            number <- queryAcquiredLSQ acquired GetChainBlockNo
            pure $ case (point, number) of
                (Network.Point (At (Point.Block slot hash)), At blockNumber) ->
                    Just
                        Tip
                            { tipPoint =
                                Archive.BlockPoint
                                    (Network.unSlotNo slot)
                                    (SBS.fromShort (getOneEraHash hash))
                            , tipBlockNumber = Network.unBlockNo blockNumber
                            }
                _ -> Nothing

-- | A new store followed from the origin, next to the node's socket.
withFollowedStore
    :: ((FilePath, ProviderStore) -> IO ()) -> FilePath -> IO ()
withFollowedStore action socket =
    withProvider socket $ \store -> action (socket, store)

-- | One read of the store at the genesis funds' address.
readFunds :: ProviderStore -> IO Snapshot
readFunds store = readSnapshot store (serialiseAddr genesisAddr) []

{- | The point of a read that also answers the genesis address from a
built address tree: a root, at least one output, every proof verifying.
-}
provenPoint :: Snapshot -> Maybe Archive.BlockPoint
provenPoint snapshot = case snAddress snapshot of
    Right (AddressReads root@(Just _) outputs@(_ : _))
        | all (verifyOutput (serialiseAddr genesisAddr) root) outputs ->
            snPoint snapshot
    _ -> Nothing

{- | The node keeps producing blocks, a block every tenth of a second, so
the node's tip is read between two reads of the store, repeatedly, until
one of the two names the tip as its point with a proven answer and the
tip's block number is at least the given one. Returns that block number.
The last reads are kept for the failure message.
-}
reach
    :: FilePath
    -> ProviderStore
    -> IORef (Maybe (Maybe Archive.BlockPoint), Maybe Tip)
    -> Word64
    -> IO Word64
reach socket store seen minimumBlock =
    timeout (60 * seconds) go >>= maybe failure pure
  where
    go = do
        before <- readFunds store
        tip <- queryTip socket
        after <- readFunds store
        writeIORef seen (Just (snPoint after), tip)
        case tip of
            Just t
                | tipBlockNumber t >= minimumBlock
                , Just (tipPoint t)
                    `elem` [provenPoint before, provenPoint after] ->
                    pure (tipBlockNumber t)
            _ -> threadDelay 20000 >> go
    failure = do
        observed <- readIORef seen
        ioError $
            userError $
                "within a minute no read of the store named the node's tip \
                \with a proven answer; last seen (store point, node tip): "
                    <> show observed

-- | A payment from the genesis funds to an address nobody has used.
data Payment = Payment
    { pmId :: Archive.TxId
    , pmAddress :: ByteString
    , pmReference :: ByteString
    , pmOutput :: ByteString
    , pmChangeReference :: ByteString
    , pmChange :: ByteString
    }

-- | The bytes the ledger writes for a value.
encoded :: (EncCBOR a) => a -> ByteString
encoded = serialize' (natVersion @11)

-- | Submit the payment to the node.
pay :: FilePath -> IO Payment
pay socket = do
    lsq <- newLSQChannel 16
    ltxs <- newLTxSChannel 16
    withAsync (runNodeClient devnetMagic socket lsq ltxs) $ \_ -> do
        funds <- queryUTxOs (mkN2CProvider lsq) genesisAddr
        (spent, held) <- case funds of
            [only] -> pure only
            _ -> fail ("genesis holds " <> show (length funds) <> " outputs")
        let Coin total = held ^. coinTxOutL
            paid = 10000000
            fee = 1000000
            fresh =
                enterpriseAddr
                    ( keyHashFromSignKey
                        (mkSignKey "a payment target of the provider test ")
                    )
            output = mkBasicTxOut fresh (inject (Coin paid))
            change =
                mkBasicTxOut genesisAddr (inject (Coin (total - paid - fee)))
            body =
                mkBasicTxBody
                    & inputsTxBodyL .~ Set.singleton spent
                    & outputsTxBodyL .~ StrictSeq.fromList [output, change]
                    & feeTxBodyL .~ Coin fee
            tx = addKeyWitness genesisSignKey (mkBasicTx body)
            identifier@(TxId hash) = txIdTx tx
            reference index = encoded (TxIn identifier (TxIx index))
        submitTx (mkN2CSubmitter ltxs) tx >>= \case
            Submitted _ -> pure ()
            Rejected reason ->
                fail ("the node rejected the payment: " <> show reason)
        pure
            Payment
                { pmId = Archive.TxId (hashToBytes (extractHash hash))
                , pmAddress = serialiseAddr fresh
                , pmReference = reference 0
                , pmOutput = encoded output
                , pmChangeReference = reference 1
                , pmChange = encoded change
                }

-- | The first read that finds the payment's transaction.
untilFound
    :: ProviderStore -> Payment -> IO (Snapshot, TransactionEntry)
untilFound store payment =
    timeout (60 * seconds) go
        >>= maybe (fail "within a minute the payment was not found") pure
  where
    go = do
        snapshot <- readSnapshot store (pmAddress payment) [pmId payment]
        case snTransactions snapshot of
            [(_, Just entry)] -> pure (snapshot, entry)
            _ -> threadDelay 20000 >> go

-- | The read answers exactly these outputs at the address, each proven.
answeredAt
    :: ByteString -> Snapshot -> [(ByteString, ByteString)] -> IO ()
answeredAt address snapshot expected =
    case snAddress snapshot of
        Left refusal -> expectationFailure (show refusal)
        Right (AddressReads root outputs) -> do
            sort [(poReference o, poBytes o) | o <- outputs]
                `shouldBe` sort expected
            map (verifyOutput address root) outputs
                `shouldBe` map (const True) expected
