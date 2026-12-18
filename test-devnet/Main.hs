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

import CSMT.Hashes (Hash (..), parseProof)
import CSMT.Proof.Insertion (InclusionProof (..), ProofStep (..))
import Cardano.Chain.Slotting (EpochSlots (..))
import Cardano.Crypto.DSIGN
    ( Ed25519DSIGN
    , SignKeyDSIGN
    , deriveVerKeyDSIGN
    )
import Cardano.Crypto.Hash (hashToBytes)
import Cardano.Ledger.Address (serialiseAddr)
import Cardano.Ledger.Allegra.Scripts (mkRequireSignatureTimelock)
import Cardano.Ledger.Alonzo.Scripts (AlonzoScript (NativeScript))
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
import Cardano.Ledger.Api.Tx (witsTxL)
import Cardano.Ledger.Api.Tx.Body (mintTxBodyL)
import Cardano.Ledger.Api.Tx.Wits (scriptTxWitsL)
import Cardano.Ledger.BaseTypes (TxIx (..))
import Cardano.Ledger.Binary (EncCBOR, natVersion, serialize')
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Core (TxOut, hashScript)
import Cardano.Ledger.Hashes (ScriptHash (..), extractHash)
import Cardano.Ledger.Keys (VKey (..), hashKey)
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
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
import Cardano.Node.Client.Ledger (ConwayTx)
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
import Control.Monad (forM_, replicateM, when, (>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Short qualified as SBS
import Data.Char (isDigit)
import Data.IORef
    ( IORef
    , modifyIORef'
    , newIORef
    , readIORef
    , writeIORef
    )
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Sequence.Strict qualified as StrictSeq
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import Lens.Micro ((&), (.~), (^.))
import Lockness.Seam.Capability qualified as Capability
import Lockness.Seam.Objects qualified as Seam
import Lockness.Seam.Provider qualified as Seam (Provider (..))
import Lockness.Seam.Reader qualified as Reader
import Lockness.Seam.UniqueToken
    ( WalkAnswer (..)
    , WalkEnd (..)
    , WalkStart (..)
    , WalkStep (..)
    , walkUniqueToken
    )
import Lockness.Services.Archive.Types qualified as Archive
import Lockness.Services.Provider.Backend
    ( Backend (..)
    , newBackend
    )
import Lockness.Services.Provider.Evidence
    ( verifyOutputs
    , verifyOutputsAgainst
    )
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
    ( Spec
    , aroundAll
    , aroundAllWith
    , describe
    , expectationFailure
    , it
    , shouldBe
    , shouldSatisfy
    )
import Test.Hspec.Runner
    ( Summary (..)
    , evaluateSummary
    , hspecResult
    )

-- | The tip of the node: its point and its block number.
data Tip = Tip
    { tipPoint :: Archive.BlockPoint
    , tipBlockNumber :: Word64
    }
    deriving stock (Eq, Show)

{- | The examples of the suite. A suite that registered none of its cases
would pass, so the count is asserted.
-}
expectedExamples :: Int
expectedExamples = 4

main :: IO ()
main = do
    summary <- hspecResult spec
    when (summaryExamples summary /= expectedExamples) $
        ioError $
            userError $
                "the suite ran "
                    <> show (summaryExamples summary)
                    <> " examples, expected "
                    <> show expectedExamples
    evaluateSummary summary

spec :: Spec
spec =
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
                        $ \(socket, store, _) -> do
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
                        $ \(socket, store, _) -> do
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
                    it
                        "reads a unique token back through the seam: \
                        \the last holder's address at a held point with \
                        \proofs that verify, and the walk from the last \
                        \output to the mint, over the exact transactions \
                        \submitted, each fetched from the provider"
                        walksTokenToMint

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

{- | A new store, followed from the origin of the node's chain, and the
seam provider over it. The follower writes through the provider's own
store so that the provider notes each move of the chain.
-}
withFollowedProvider
    :: FilePath -> ((ProviderStore, Seam.Provider) -> IO a) -> IO a
withFollowedProvider socket action = do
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
        withProviderStore directory $ \store -> do
            network <- nodeNetwork
            backend <-
                newBackend network (round <$> getMonotonicTime) store
            withFollower
                config
                (providerChain (backendStore backend))
                (action (store, backendProvider backend))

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
    :: ((FilePath, ProviderStore, Seam.Provider) -> IO ())
    -> FilePath
    -> IO ()
withFollowedStore action socket =
    withFollowedProvider socket $ \(store, provider) ->
        action (socket, store, provider)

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

-- | What one read of the held point came to in the timing of the walk.
data Outcome
    = -- | the read was answered
      Answered
    | -- | the read was refused: the point was no longer the tip
      PointLeft
    deriving stock (Eq)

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

{- | The network the provider serves: the magic the node was started with,
read from the genesis the node was started from, as the seam names a
network by its magic.
-}
nodeNetwork :: IO Seam.Network
nodeNetwork = do
    genesis <- genesisDir
    text <- BS.readFile (genesis </> "shelley-genesis.json")
    let (_, rest) = BS.breakSubstring "\"networkMagic\"" text
        digits =
            BC.takeWhile isDigit $
                BC.dropWhile (not . isDigit) (BS.drop 14 rest)
    case BC.readInteger digits of
        Just (magic, _) -> pure (Seam.Network (fromInteger magic))
        Nothing -> fail "the genesis of the node names no network magic"

-- The unique token ----------------------------------------------------

-- | The keys that hold the token in turn after the genesis key minted it.
holderOne, holderTwo, holderThree :: SignKeyDSIGN Ed25519DSIGN
holderOne = mkSignKey "the first holder of the provider test token"
holderTwo = mkSignKey "the second holder of the provider test token"
holderThree = mkSignKey "the third holder of the provider test token"

-- | The policy: a native script that asks for the genesis key's signature.
tokenScript :: AlonzoScript ConwayEra
tokenScript =
    NativeScript
        ( mkRequireSignatureTimelock
            (hashKey (VKey (deriveVerKeyDSIGN genesisSignKey)))
        )

tokenPolicy :: PolicyID
tokenPolicy = PolicyID (hashScript @ConwayEra tokenScript)

tokenName :: AssetName
tokenName = AssetName (SBS.toShort (BC.pack "unique-token"))

-- | The token as the seam names it.
seamToken :: Seam.Asset
seamToken =
    Seam.Asset
        (Seam.PolicyId policyBytes)
        (Seam.AssetName (BC.pack "unique-token"))
  where
    PolicyID (ScriptHash policyHash) = tokenPolicy
    policyBytes = hashToBytes policyHash

-- | The one token and the lovelace that travels with it.
holding :: Integer -> MaryValue
holding lovelace =
    MaryValue
        (Coin lovelace)
        (MultiAsset (Map.singleton tokenPolicy (Map.singleton tokenName 1)))

-- | The output that holds the token at a holder's address.
tokenOutput :: SignKeyDSIGN Ed25519DSIGN -> Integer -> TxOut ConwayEra
tokenOutput holder lovelace =
    mkBasicTxOut
        (enterpriseAddr (keyHashFromSignKey holder))
        (holding lovelace)

-- | A transaction of the token's path and the output that holds it after.
data Link = Link
    { lkTx :: ConwayTx
    , lkId :: Seam.TxId
    , lkTxIn :: TxIn
    , lkInput :: Seam.TxInput
    , lkAddress :: ByteString
    , lkOutput :: ByteString
    }

-- | The link of a transaction whose first output holds the token.
linkOf
    :: ConwayTx -> SignKeyDSIGN Ed25519DSIGN -> Integer -> Link
linkOf tx holder lovelace =
    Link
        { lkTx = tx
        , lkId = identifier
        , lkTxIn = TxIn txId (TxIx 0)
        , lkInput = Seam.TxInput identifier 0
        , lkAddress =
            serialiseAddr (enterpriseAddr (keyHashFromSignKey holder))
        , lkOutput = encoded (tokenOutput holder lovelace)
        }
  where
    txId@(TxId hash) = txIdTx tx
    identifier = Seam.TxId (hashToBytes (extractHash hash))

pathFee, pathHeld :: Integer
pathFee = 1000000
pathHeld = 20000000

{- | The path of the token: the genesis key mints one into the first
holder's output, and each holder passes it on.
-}
tokenPath :: (TxIn, Integer) -> [Link]
tokenPath (funds, total) = [mint, firstPass, secondPass]
  where
    mint = linkOf mintTx holderOne pathHeld
    mintTx =
        addKeyWitness
            genesisSignKey
            ( mkBasicTx
                ( mkBasicTxBody
                    & inputsTxBodyL .~ Set.singleton funds
                    & outputsTxBodyL
                        .~ StrictSeq.fromList
                            [ tokenOutput holderOne pathHeld
                            , mkBasicTxOut
                                genesisAddr
                                ( MaryValue
                                    (Coin (total - pathHeld - pathFee))
                                    mempty
                                )
                            ]
                    & feeTxBodyL .~ Coin pathFee
                    & mintTxBodyL
                        .~ MultiAsset
                            (Map.singleton tokenPolicy (Map.singleton tokenName 1))
                )
                & witsTxL . scriptTxWitsL
                    .~ Map.singleton
                        (hashScript @ConwayEra tokenScript)
                        tokenScript
            )
    firstPass = passOn holderOne mint holderTwo (pathHeld - pathFee)
    secondPass =
        passOn holderTwo firstPass holderThree (pathHeld - 2 * pathFee)

-- | A holder passes the token on to another holder.
passOn
    :: SignKeyDSIGN Ed25519DSIGN
    -> Link
    -> SignKeyDSIGN Ed25519DSIGN
    -> Integer
    -> Link
passOn from previous to lovelace = linkOf tx to lovelace
  where
    tx =
        addKeyWitness
            from
            ( mkBasicTx
                ( mkBasicTxBody
                    & inputsTxBodyL .~ Set.singleton (lkTxIn previous)
                    & outputsTxBodyL
                        .~ StrictSeq.singleton (tokenOutput to lovelace)
                    & feeTxBodyL .~ Coin pathFee
                )
            )

-- | The genesis output the path spends, and its lovelace.
genesisFunds :: FilePath -> IO (TxIn, Integer)
genesisFunds socket = do
    lsq <- newLSQChannel 16
    ltxs <- newLTxSChannel 16
    withAsync (runNodeClient devnetMagic socket lsq ltxs) $ \_ -> do
        funds <- queryUTxOs (mkN2CProvider lsq) genesisAddr
        case funds of
            [(spent, held)] ->
                let Coin total = held ^. coinTxOutL in pure (spent, total)
            _ -> fail ("genesis holds " <> show (length funds) <> " outputs")

-- | Submit a transaction to the node.
submitOne :: FilePath -> ConwayTx -> IO ()
submitOne socket tx = do
    lsq <- newLSQChannel 16
    ltxs <- newLTxSChannel 16
    withAsync (runNodeClient devnetMagic socket lsq ltxs) $ \_ ->
        submitTx (mkN2CSubmitter ltxs) tx >>= \case
            Submitted _ -> pure ()
            Rejected reason ->
                fail ("the node rejected a transaction: " <> show reason)

-- | Wait until the reader is served the transaction. A refusal is no reason to wait.
untilServed :: Reader.Reader p -> Seam.TxId -> IO ()
untilServed reader identifier =
    timeout (60 * seconds) go
        >>= maybe (fail "within a minute a transaction was not served") pure
  where
    go =
        Reader.transactions reader (identifier :| []) >>= \case
            Right served -> case NE.toList (Seam.answerValue served) of
                [Seam.TransactionFound _] -> pure ()
                [Seam.TransactionNotFound] -> threadDelay 20000 >> go
                other -> fail ("one transaction asked, answered " <> show (length other))
            Left refusal -> fail ("the reader was refused: " <> show refusal)

{- | What the token's holders hold after each transaction of the path,
written here: the address of the holder and the lovelace that travels
with exactly one token. The path above is not read for it.
-}
heldAfterEach :: [(SignKeyDSIGN Ed25519DSIGN, Integer)]
heldAfterEach =
    [ (holderOne, 20000000)
    , (holderTwo, 19000000)
    , (holderThree, 18000000)
    ]

-- | The output a holder has after a transaction, with a token of quantity one.
expectedOutput :: SignKeyDSIGN Ed25519DSIGN -> Integer -> ByteString
expectedOutput holder lovelace =
    encoded
        ( mkBasicTxOut
            (enterpriseAddr (keyHashFromSignKey holder))
            ( MaryValue
                (Coin lovelace)
                (MultiAsset (Map.singleton tokenPolicy (Map.singleton tokenName 1)))
            )
            :: TxOut ConwayEra
        )

-- | The address of the last holder.
lastHolderAddress :: ByteString
lastHolderAddress =
    serialiseAddr (enterpriseAddr (keyHashFromSignKey holderThree))

{- | A proof with each step consuming no more bits than the key has left,
which is what a step that asks for more is read as: the same proof.
-}
normalised :: InclusionProof Hash -> InclusionProof Hash
normalised p =
    p
        { proofSteps =
            go (length (proofKey p) - length (proofRootJump p)) (proofSteps p)
        }
  where
    go _ [] = []
    go left (s : rest) =
        let taken = min (stepConsumed s) left
         in s{stepConsumed = taken} : go (left - taken) rest

{- | Every way to change one byte of the proof that leaves a proof that
still reads and says something else.
-}
changedProofs :: Seam.TreeEvidence -> [Seam.TreeEvidence]
changedProofs evidence =
    [ evidence{Seam.treeProof = Seam.Proof changed}
    | n <- [0 .. BS.length original - 1]
    , let changed =
            BS.take n original
                <> BS.singleton (BS.index original n + 1)
                <> BS.drop (n + 1) original
    , Just read' <- [parseProof changed]
    , Just first <- [parseProof original]
    , normalised read' /= normalised first
    ]
  where
    Seam.Proof original = Seam.treeProof evidence

{- | A token minted once and passed through two more holders is read back
through the seam's reader, which is also how everything that is waited
for is read: the last address at a held point, with proofs that verify
against a root accepted apart from them, and the whole path from the
last output to the mint, every transaction of it fetched from the
provider. What is expected comes from what was submitted and from the
holders written above, never from the path that was walked.
-}
walksTokenToMint :: (FilePath, ProviderStore, Seam.Provider) -> IO ()
walksTokenToMint (socket, store, provider) = do
    network <- nodeNetwork
    seen <- newIORef (Nothing, Nothing)
    _ <- reach socket store seen 1
    path <- tokenPath <$> genesisFunds socket
    submitted <- newIORef []
    asked <- newIORef []
    let counted =
            provider
                { Seam.providerTransactions = \request -> do
                    let Seam.TransactionsRequest _ ids = request
                    modifyIORef' asked (<> NE.toList ids)
                    Seam.providerTransactions provider request
                }
    outcome <-
        Reader.withProvider
            ( Capability.andEvidence
                Capability.SAddressMembership
                Capability.needSnapshot
            )
            network
            counted
            $ \reader -> do
                forM_ path $ \link -> do
                    submitOne socket (lkTx link)
                    modifyIORef' submitted (<> [lkId link])
                    untilServed reader (lkId link)
                ids <- readIORef submitted
                let named attempts = do
                        held <- Reader.points reader
                        point <- case held of
                            Right answer
                                | one : _ <- Seam.answerValue answer ->
                                    pure (Seam.heldPoint one)
                            other ->
                                fail
                                    ( "no held point: "
                                        <> either show (const "none") other
                                    )
                        answer <-
                            Reader.outputs
                                reader
                                (Reader.atPoint point)
                                ( Seam.QueryAddress
                                    (Seam.Address lastHolderAddress)
                                )
                        case answer of
                            Right got ->
                                pure
                                    ( point
                                    , Seam.answerAt got
                                    , Seam.answerValue got
                                    , fmap
                                        (fmap Capability.evidencePayload)
                                        (Seam.answerWitness got)
                                    )
                            -- the node adds a block every tenth of a
                            -- second: a read at a point that has just
                            -- been left is refused and tried again at
                            -- the point held now
                            Left (Reader.Refused (Seam.RefuseUnavailablePoint _))
                                | attempts > (0 :: Int) ->
                                    named (attempts - 1)
                            Left refusal -> fail (show refusal)
                read' <- named 50
                -- what the walk asks of the provider is counted from here
                writeIORef asked []
                walked <-
                    walkUniqueToken
                        reader
                        seamToken
                        (FromOutput (Seam.TxInput (last' ids) 0))
                        []
                -- A commit of the store waits for the reads of a point that
                -- are open when it asks, and for no others. The time of such
                -- reads is measured here while the node goes on adding a
                -- block every tenth of a second. Each outcome is recorded by
                -- its kind, and a kind that is not expected fails the test.
                outcomes <- replicateM 100 $ do
                    held <- Reader.points reader
                    point <- case held of
                        Right answer
                            | one : _ <- Seam.answerValue answer ->
                                pure (Seam.heldPoint one)
                        other ->
                            fail
                                ( "no held point: "
                                    <> either show (const "none") other
                                )
                    started <- getMonotonicTime
                    answer <-
                        Reader.outputs
                            reader
                            (Reader.atPoint point)
                            ( Seam.QueryAddress
                                (Seam.Address lastHolderAddress)
                            )
                    finished <- getMonotonicTime
                    kind <- case answer of
                        Right _ -> pure Answered
                        Left (Reader.Refused (Seam.RefuseUnavailablePoint _)) ->
                            pure PointLeft
                        Left other -> fail ("an unexpected refusal: " <> show other)
                    pure (kind, finished - started)
                let answeredTimes = [t | (Answered, t) <- outcomes]
                    leftTimes = [t | (PointLeft, t) <- outcomes]
                    milliseconds t =
                        show (fromIntegral (round (t * 10000) :: Integer) / 10 :: Double)
                            <> " ms"
                    median xs = sort xs !! (length xs `div` 2)
                    figure xs
                        | null xs = "none"
                        | otherwise =
                            "median "
                                <> milliseconds (median xs)
                                <> ", longest "
                                <> milliseconds (maximum xs)
                putStrLn $
                    "named reads of the held point: "
                        <> show (length outcomes)
                        <> " in all; "
                        <> show (length answeredTimes)
                        <> " answered ("
                        <> figure answeredTimes
                        <> "); "
                        <> show (length leftTimes)
                        <> " refused because the point was no longer the tip ("
                        <> figure leftTimes
                        <> "); no other outcome"
                answeredTimes `shouldSatisfy` (not . null)
                pure (ids, read', walked)
    (ids, (point, at, entries, witness), walked) <-
        either (fail . show) pure outcome
    -- the path was submitted whole: the mint and two transfers
    length ids `shouldBe` 3
    let created =
            [ Seam.OutputEntry (Seam.TxInput i 0) (Seam.Output (expectedOutput h l))
            | (i, (h, l)) <- zip ids heldAfterEach
            ]
    at `shouldBe` Seam.AtPoint point
    entries `shouldBe` [last' created]
    let address = Seam.Address lastHolderAddress
    -- the root is accepted apart from the proofs: the store's own, read
    -- once everything is served, and no block has changed it since
    held <- readSnapshot store lastHolderAddress []
    accepted <- case snAddress held of
        Right (AddressReads (Just (Hash root)) _) -> pure root
        _ -> fail "the store holds no address root"
    case witness of
        Just evidence -> do
            verifyOutputsAgainst accepted address entries witness
                `shouldBe` Right ()
            verifyOutputs address entries witness
                `shouldBe` Right (Just accepted)
            -- one changed proof, still well formed, is refused
            let changed = concatMap changedProofs (NE.toList evidence)
            changed `shouldSatisfy` (not . null)
            forM_ changed $ \one ->
                verifyOutputsAgainst
                    accepted
                    address
                    entries
                    (Just (one :| []))
                    `shouldSatisfy` (/= Right ())
        Nothing -> expectationFailure "outputs without a witness"
    case walked of
        Right WalkAnswer{walkEnd, walkSteps} -> do
            walkEnd `shouldBe` NoIntersection
            map stepTransaction walkSteps `shouldBe` ids
            map stepCreated walkSteps `shouldBe` map Just created
            -- the mint spent no token, each transfer the output before it
            map stepSpent walkSteps `shouldBe` Nothing : map Just (take 2 created)
        Left refusal -> expectationFailure (show refusal)
    requested <- readIORef asked
    ids `shouldSatisfy` all (`elem` requested)
  where
    last' xs = case reverse xs of
        x : _ -> x
        [] -> error "walksTokenToMint: nothing was submitted"
