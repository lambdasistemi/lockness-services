{- |
Module      : Provider.BackendSpec
Description : What the provider answers over its store, and what it refuses
License     : Apache-2.0

The seam's provider interface served in process over the provider's one
store. Each case reads through the provider, never under it, and compares
with the chain the generators know: the outputs at an address with their
proofs, the transactions by identifier, the point every answer names,
the operations the provider does not cover and the reader that consumes
the provider as a terminal would.
-}
module Provider.BackendSpec (spec) where

import CSMT.Hashes (Hash (..))
import Control.Exception (Exception, SomeException, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.IORef
    ( modifyIORef'
    , newIORef
    , readIORef
    , writeIORef
    )
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text qualified as T
import Lockness.Seam.Capability
    ( andEvidence
    , evidencePayload
    , needSnapshot
    )
import Lockness.Seam.Capability qualified as Capability
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Lockness.Seam.Reader
    ( ProfileRefusal (..)
    , ReadRefusal (..)
    , atPoint
    , atTip
    , outputs
    , points
    , transactions
    , withProvider
    )
import Lockness.Services.Archive.Types qualified as Archive
import Lockness.Services.Provider.Evidence
    ( verifyOutputs
    , verifyOutputsAgainst
    )
import Lockness.Services.Provider.Transactions (TransactionEntry (..))
import Provider.Blocks
import Provider.Cbor (arrayItems)
import Provider.Chain
import Provider.Driver
import Provider.Interleave
import Provider.Rig
import Provider.Wire (blake2b)
import Test.Hspec
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

-- | The generated chains every corpus case runs, the same in every run.
corpus :: [Script]
corpus = [unGen genScript (mkQCGen i) 30 | i <- [1 .. 40]]

spec :: Spec
spec = do
    template <- runIO loadTemplate
    describe "the provider over generated chains of blocks" $ do
        it "the generated chains reach every case the checks rest on" $
            nonVacuity template
        corpusCases template
    oneRead template
    pointBinding template
    refusals template
    profileAndCursor template
    transactionsAndLineage template
    readerOverTheProvider template

-- Generated chains ------------------------------------------------------

data Invariant
    = OutputsAsStore
    | EvidenceVerifies
    | AnswerNamesItsPoint
    | UnavailableUntilFollowing
    | NoAssetRootRefuses
    | TransactionsAsChain
    | ArchivePosition
    deriving stock (Eq, Show, Enum, Bounded)

data Violation = Violation Invariant String

-- | How often the chains reached each case the checks need.
data Tally = Tally
    { tAnswered :: Int
    , tSeveral :: Int
    , tEmpty :: Int
    , tUnavailable :: Int
    , tNoAssetRoot :: Int
    , tFound :: Int
    , tAbsent :: Int
    }

nonVacuity :: HeaderTemplate -> Expectation
nonVacuity template = do
    tallies <- mapM (runScriptOn template) (zip [1 ..] corpus)
    let total f = sum (f . snd <$> tallies)
        short :: [(String, Int, Int)]
        short =
            [ (name, total f, wanted)
            | (name, wanted, f) <-
                [ ("answers with outputs", 100, tAnswered)
                , ("answers with several outputs", 40, tSeveral)
                , ("answers with no output", 100, tEmpty)
                , ("refusals before the first followed block", 20, tUnavailable)
                , ("answers refused for want of an asset root", 5, tNoAssetRoot)
                , ("transactions found", 200, tFound)
                , ("transactions not found", 100, tAbsent)
                ]
            , total f < wanted
            ]
    -- each entry: the case, how often the chains reach it, the floor
    short `shouldBe` []

corpusCases :: HeaderTemplate -> Spec
corpusCases template =
    beforeAll
        ( concat <$> mapM (fmap fst . runScriptOn template) (zip [1 ..] corpus)
        )
        $ do
            let holds name invariant =
                    it name $ \violations -> do
                        let mine =
                                [ d
                                | Violation i d <- violations
                                , i == invariant
                                ]
                        unless (null mine) $
                            expectationFailure (unlines (take 5 mine))
            holds
                "the outputs answered at an address are exactly the outputs of the chain there, with their own bytes"
                OutputsAsStore
            holds
                "every answer's witness holds one proof for each output, against the address root and the asset root of the chain, and the checker accepts it"
                EvidenceVerifies
            holds
                "an answer names the point the chain is at, even when it holds no output"
                AnswerNamesItsPoint
            holds
                "an address is refused as unavailable until the first followed block has built its tree"
                UnavailableUntilFollowing
            holds
                "outputs that need evidence are refused as unavailable while the asset tree has no root"
                NoAssetRootRefuses
            holds
                "transactions come back one for each identifier asked, in the order asked, as the chain carries them, and an unknown identifier is not found"
                TransactionsAsChain
            holds
                "the archive position of a transactions answer is the point the chain is at"
                ArchivePosition

unknownId :: Archive.TxId
unknownId = Archive.TxId (blake2b "nobody applied this")

unusedAddress :: Int
unusedAddress = 99

runScriptOn
    :: HeaderTemplate -> (Int, Script) -> IO ([Violation], Tally)
runScriptOn template (index, script) = withRig $ \rig -> do
    rollBackToOrigin (rgDriver rig)
    found <- newIORef []
    tally <- newIORef (Tally 0 0 0 0 0 0 0)
    let Expanded events ids = expand template emptyModel script
    outcome <- try $ forM_ (zip [1 :: Int ..] events) $ \(n, (event, model)) -> do
        runEvent (rgDriver rig) event
        let report invariant detail =
                modifyIORef' found . (:) . Violation invariant $
                    "chain "
                        <> show index
                        <> ", event "
                        <> show n
                        <> ": "
                        <> detail
            following = case event of
                Applied restored _ -> not restored
                RolledBack{} -> True
        checkAddresses rig report (modifyIORef' tally) following model
        checkTransactions rig report (modifyIORef' tally) ids model
    seen <- readIORef tally
    case outcome of
        Left (e :: SomeException) ->
            pure
                ( [ Violation
                    invariant
                    ("chain " <> show index <> " stopped: " <> show e)
                  | invariant <- [minBound .. maxBound]
                  ]
                , seen
                )
        Right () -> (,seen) . reverse <$> readIORef found

type Report = Invariant -> String -> IO ()

type Count = (Tally -> Tally) -> IO ()

checkAddresses :: Rig -> Report -> Count -> Bool -> Model -> IO ()
checkAddresses rig report count following model = do
    (addressRoot, assetRoot) <- referenceRoots model
    forM_ (unusedAddress : addresses) $ \a -> do
        let expected =
                sort
                    [ (inputOfReference r, Output b)
                    | (r, b) <- unspentAt a model
                    ]
            named = "address " <> show a <> ": "
        answer <- readOutputs rig AtTip (addressQuery a)
        case answer of
            Left (RefuseUnavailable _)
                | not following -> count (\t -> t{tUnavailable = tUnavailable t + 1})
                | not (null expected) && isNothing assetRoot ->
                    count (\t -> t{tNoAssetRoot = tNoAssetRoot t + 1})
                | otherwise ->
                    forM_
                        [ UnavailableUntilFollowing
                        , OutputsAsStore
                        , EvidenceVerifies
                        , AnswerNamesItsPoint
                        ]
                        $ \i ->
                            report i (named <> "refused while following")
            Left refusal ->
                forM_ [OutputsAsStore, EvidenceVerifies, AnswerNamesItsPoint] $ \i ->
                    report i (named <> "refused: " <> show refusal)
            Right got
                | not following ->
                    report
                        UnavailableUntilFollowing
                        (named <> "answered before the tree was built")
                | not (null expected) && isNothing assetRoot ->
                    report NoAssetRootRefuses (named <> "answered without an asset root")
                | otherwise -> do
                    count $ \t ->
                        t
                            { tAnswered = tAnswered t + fromEnum (not (null expected))
                            , tSeveral = tSeveral t + fromEnum (length expected > 1)
                            , tEmpty = tEmpty t + fromEnum (null expected)
                            }
                    unless (answerAt got == chainPointOf (mPoint model)) $
                        report AnswerNamesItsPoint $
                            named
                                <> show (answerAt got)
                                <> " but the chain is at "
                                <> show (mPoint model)
                    unless (answerNetwork got == net) $
                        report AnswerNamesItsPoint (named <> "another network")
                    unless (sort (outputKey <$> answerValue got) == expected) $
                        report OutputsAsStore $
                            named
                                <> show (length (answerValue got))
                                <> " outputs answered, the chain holds "
                                <> show (length expected)
                    case (answerWitness got, null expected) of
                        (Nothing, True) -> pure ()
                        (Just _, True) ->
                            report EvidenceVerifies (named <> "a witness without outputs")
                        (Nothing, False) ->
                            report EvidenceVerifies (named <> "outputs without a witness")
                        (Just evidence, False) -> do
                            let address = Address (addressBytes a)
                                entries = answerValue got
                                rootBytes = (\(Hash h) -> h) <$> addressRoot
                            unless
                                ( verifyOutputs address entries (Just evidence)
                                    == Right rootBytes
                                )
                                $ report
                                    EvidenceVerifies
                                    (named <> "the proofs do not compute the chain's address root")
                            forM_ rootBytes $ \accepted ->
                                unless
                                    ( verifyOutputsAgainst accepted address entries (Just evidence)
                                        == Right ()
                                    )
                                    $ report
                                        EvidenceVerifies
                                        (named <> "the checker refuses the root of the chain")
                            unless
                                ( all
                                    ((== fmap (\(Hash h) -> h) assetRoot) . Just . treePartnerRoot)
                                    (NE.toList evidence)
                                )
                                $ report
                                    EvidenceVerifies
                                    (named <> "a partner root is not the chain's asset root")
                            unless (length evidence == length entries) $
                                report EvidenceVerifies (named <> "not one proof for each output")

checkTransactions
    :: Rig -> Report -> Count -> [Archive.TxId] -> Model -> IO ()
checkTransactions rig report count ids model = do
    let asked = unknownId :| ids
    answer <- transactionsOf rig (txIdOf <$> asked)
    case answer of
        Left refusal ->
            forM_ [TransactionsAsChain, ArchivePosition] $ \i ->
                report i ("refused: " <> show refusal)
        Right got -> do
            unless (answerAt got == chainPointOf (mPoint model)) $
                report ArchivePosition $
                    show (answerAt got) <> " but the chain is at " <> show (mPoint model)
            unless (NE.length (answerValue got) == NE.length asked) $
                report TransactionsAsChain "not one result for each identifier"
            forM_ (zip (NE.toList asked) (NE.toList (answerValue got))) $ \(i, result) ->
                case (Map.lookup (Archive.unTxId i) (mTxs model), result) of
                    (Nothing, TransactionNotFound) ->
                        count (\t -> t{tAbsent = tAbsent t + 1})
                    (Nothing, TransactionFound _) ->
                        report TransactionsAsChain "an unknown identifier was found"
                    (Just _, TransactionNotFound) ->
                        report TransactionsAsChain "an applied transaction was not found"
                    (Just entry, TransactionFound material) -> do
                        count (\t -> t{tFound = tFound t + 1})
                        unless (materialOf entry == Just material) $
                            report TransactionsAsChain $
                                "the material of " <> show i <> " is not the block's"

-- | A stored transaction cut into the parts the block carries, read here by byte spans.
materialOf :: TransactionEntry -> Maybe TxMaterial
materialOf entry = case arrayItems (teBytes entry) of
    [body, witnesses, _valid, aux] -> Just (material body witnesses aux)
    [body, witnesses, aux] -> Just (material body witnesses aux)
    _ -> Nothing
  where
    material body witnesses aux =
        TxMaterial
            { txBody = TransactionBody body
            , txWitnesses = WitnessSet witnesses
            , txAuxiliary =
                if aux == BS.pack [0xf6] then Nothing else Just (AuxiliaryData aux)
            , txValid = teValid entry
            }

-- One read, one snapshot ------------------------------------------------

oneRead :: HeaderTemplate -> Spec
oneRead template = describe "one read of the provider while the chain moves" $ do
    let chain = prepared template
        start rig = mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
        withHookedRig action = do
            hook <- newHook
            withRigHooked hook $ \rig -> start rig >> action hook rig
        ask rig = readOutputs rig AtTip (addressQuery 0)
        expectedAt model = do
            (addressRoot, assetRoot) <- referenceRoots model
            pure
                ( chainPointOf (mPoint model)
                , sort [(inputOfReference r, Output b) | (r, b) <- unspentAt 0 model]
                , (\(Hash h) -> h) <$> addressRoot
                , (\(Hash h) -> h) <$> assetRoot
                )
        -- the answer is wholly the model's: its point, its outputs, and a
        -- witness whose roots are the model's two roots
        wholly model got = do
            (at, entries, addressRoot, assetRoot) <- expectedAt model
            answerAt got `shouldBe` at
            sort (outputKey <$> answerValue got) `shouldBe` entries
            verifyOutputs
                (Address (addressBytes 0))
                (answerValue got)
                (answerWitness got)
                `shouldBe` Right addressRoot
            fmap (fmap treePartnerRoot . NE.toList) (answerWitness got)
                `shouldBe` Just (replicate (length entries) (fromMaybe BS.empty assetRoot))
    it
        "a block committed at any moment of a read is not in its answer, which is wholly the answer at the start"
        $ withHookedRig
        $ \hook rig -> do
            (accesses, first) <- counting hook (ask rig)
            atStart <- answered first
            wholly (prTipModel chain) atStart
            accesses `shouldSatisfy` (>= 6)
            forM_ [1 .. accesses] $ \at -> do
                during <-
                    writingDuring
                        hook
                        at
                        (followBlock (rgDriver rig) (prNext chain))
                        (ask rig)
                got <- answered during
                got `shouldBe` atStart
                ask rig
                    >>= either (expectationFailure . show) (wholly (prNextModel chain))
                rollBackTo (rgDriver rig) (prTip chain)
    it
        "a rollback committed at any moment of a read is not in its answer, which is wholly the answer at the start"
        $ withHookedRig
        $ \hook rig -> do
            followBlock (rgDriver rig) (prNext chain)
            (accesses, first) <- counting hook (ask rig)
            atStart <- answered first
            wholly (prNextModel chain) atStart
            accesses `shouldSatisfy` (>= 6)
            forM_ [1 .. accesses] $ \at -> do
                during <-
                    writingDuring
                        hook
                        at
                        (rollBackTo (rgDriver rig) (prTip chain))
                        (ask rig)
                got <- answered during
                got `shouldBe` atStart
                ask rig
                    >>= either (expectationFailure . show) (wholly (prTipModel chain))
                followBlock (rgDriver rig) (prNext chain)
    it
        "a read at a named point that the tip leaves before the read ends is refused, naming the point"
        $ withHookedRig
        $ \hook rig -> do
            let tipPoint =
                    chainPoint
                        (Archive.BlockPoint (btSlot (prTip chain)) (btHash (prTip chain)))
            (accesses, _) <- counting hook (ask rig)
            accesses `shouldSatisfy` (>= 6)
            forM_ [1 .. accesses] $ \at -> do
                during <-
                    writingDuring hook at (followBlock (rgDriver rig) (prNext chain)) $
                        readOutputs rig (AtPoint tipPoint) (addressQuery 0)
                during
                    `shouldBe` Left
                        ( RefuseUnavailablePoint
                            (UnavailablePointRefusal net tipPoint)
                        )
                rollBackTo (rgDriver rig) (prTip chain)
    it
        "the check of one snapshot refuses a point of one block over the data of another"
        $ withHookedRig
        $ \_ rig -> do
            got <- ask rig >>= answered
            wholly (prTipModel chain) got
            let nextPoint =
                    chainPoint
                        (Archive.BlockPoint (btSlot (prNext chain)) (btHash (prNext chain)))
                mixed = got{answerAt = AtPoint nextPoint}
            mixed `shouldNotBe` got
            wholly (prTipModel chain) mixed `shouldThrow` anyException
    it "two separate reads do see the block committed between them" $
        withHookedRig $ \_ rig -> do
            first <- ask rig >>= answered
            followBlock (rgDriver rig) (prNext chain)
            second <- ask rig >>= answered
            answerAt first `shouldNotBe` answerAt second

-- Named points ----------------------------------------------------------

pointBinding :: HeaderTemplate -> Spec
pointBinding template = describe "reads at the tip and at named points" $ do
    let chain = prepared template
        pointOfBuilt b = chainPoint (Archive.BlockPoint (btSlot b) (btHash b))
        tip = pointOfBuilt (prTip chain)
        next = pointOfBuilt (prNext chain)
        refusedAt p = Left (RefuseUnavailablePoint (UnavailablePointRefusal net p))
        withChain action = withRig $ \rig -> do
            mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
            action rig
        earlier =
            [ pointOfBuilt b
            | (Applied _ b, _) <- prBefore chain
            , pointOfBuilt b /= tip
            ]
    it
        "a read at the tip and a read at the tip's own point answer the same, naming that point"
        $ withChain
        $ \rig -> do
            atTip' <- readOutputs rig AtTip (addressQuery 0)
            named <- readOutputs rig (AtPoint tip) (addressQuery 0)
            fmap answerAt atTip' `shouldBe` Right (AtPoint tip)
            named `shouldBe` atTip'
    it
        "an address with no output, read at the tip or at its own point, still names the point"
        $ withChain
        $ \rig -> do
            forM_ [AtTip, AtPoint tip] $ \at -> do
                answer <- readOutputs rig at (addressQuery unusedAddress)
                fmap answerAt answer `shouldBe` Right (AtPoint tip)
                fmap answerValue answer `shouldBe` Right []
                fmap answerWitness answer `shouldBe` Right Nothing
    it
        "a read at an earlier point of the chain, a point never held, or a point of another slot or hash is refused naming exactly that point"
        $ withChain
        $ \rig -> do
            let ChainPoint slot (BlockHash hash) = tip
                variants =
                    earlier
                        <> [ ChainPoint (slot + 1000) (BlockHash hash)
                           , ChainPoint slot (BlockHash (BS.map (+ 1) hash))
                           , ChainPoint (slot + 1) (BlockHash hash)
                           , next
                           ]
            length earlier `shouldSatisfy` (>= 1)
            forM_ variants $ \p ->
                readOutputs rig (AtPoint p) (addressQuery 0)
                    `shouldReturn` refusedAt p
    it
        "the point the tip had before a rollback is refused after it, and the tip answers at the point it went back to"
        $ withChain
        $ \rig -> do
            followBlock (rgDriver rig) (prNext chain)
            readOutputs rig (AtPoint next) (addressQuery 0)
                >>= (fmap answerAt >>> (`shouldBe` Right (AtPoint next)))
            rollBackTo (rgDriver rig) (prTip chain)
            readOutputs rig (AtPoint next) (addressQuery 0)
                `shouldReturn` refusedAt next
            fmap answerAt <$> readOutputs rig AtTip (addressQuery 0)
                `shouldReturn` Right (AtPoint tip)
  where
    (>>>) f g = g . f

-- Refusals --------------------------------------------------------------

-- | Which constructor, for a closed list that must name every one.
queryNumber :: OutputQuery -> Int
queryNumber = \case
    QueryAddress _ -> 0
    QueryAsset _ -> 1
    QueryPolicy _ -> 2
    QueryInput _ -> 3
    QueryReferenceScript _ -> 4
    QueryAnyOf _ -> 5
    QueryAllOf _ -> 6

queries :: [(String, OutputQuery)]
queries =
    [ ("an address", address)
    , ("an asset", QueryAsset asset)
    , ("a policy", QueryPolicy (PolicyId (BS.replicate 28 7)))
    , ("an input", QueryInput (TxInput (TxId (BS.replicate 32 1)) 0))
    ,
        ( "a reference script"
        , QueryReferenceScript (ScriptHash (BS.replicate 28 9))
        )
    , ("any of several addresses", QueryAnyOf (address :| [addressQuery 1]))
    , ("all of several addresses", QueryAllOf (address :| [addressQuery 1]))
    ]
  where
    address = addressQuery 0
    asset = Asset (PolicyId (BS.replicate 28 7)) (AssetName "token")

-- | Every operation of the provider with a request on a network.
operations
    :: Provider -> Network -> [(OperationName, IO (Either Refusal ()))]
operations provider network =
    [
        ( OperationOutputs
        , void'
            ( providerOutputs
                provider
                (OutputsRequest network AtTip (addressQuery 0))
            )
        )
    ,
        ( OperationProtocolParameters
        , void'
            ( providerProtocolParameters
                provider
                (ProtocolParametersRequest network AtTip)
            )
        )
    ,
        ( OperationNetworkTime
        , void'
            (providerNetworkTime provider (NetworkTimeRequest network AtTip))
        )
    ,
        ( OperationScriptRegistered
        , void'
            ( providerScriptRegistered
                provider
                ( ScriptRegisteredRequest network AtTip (ScriptHash (BS.replicate 28 3))
                )
            )
        )
    ,
        ( OperationMintRecord
        , void'
            ( providerMintRecord
                provider
                ( MintRecordRequest
                    network
                    AtTip
                    (Asset (PolicyId (BS.replicate 28 7)) (AssetName "token"))
                )
            )
        )
    ,
        ( OperationHistory
        , void'
            ( providerHistory
                provider
                ( HistoryRequest
                    network
                    AtTip
                    (Asset (PolicyId (BS.replicate 28 7)) (AssetName "token"))
                    Nothing
                    Nothing
                )
            )
        )
    ,
        ( OperationInclusion
        , void'
            ( providerInclusion
                provider
                (InclusionRequest network AtTip (TxId (BS.replicate 32 1) :| []))
            )
        )
    ,
        ( OperationTransactions
        , void'
            ( providerTransactions
                provider
                (TransactionsRequest network (TxId (BS.replicate 32 1) :| []))
            )
        )
    ,
        ( OperationLineage
        , void'
            ( providerLineage
                provider
                (LineageRequest network (TxInput (TxId (BS.replicate 32 1)) 0) [])
            )
        )
    , (OperationTip, void' (providerTip provider (TipRequest network)))
    ,
        ( OperationServedNetwork
        , void' (providerServedNetwork provider (ServedNetworkRequest network))
        )
    ,
        ( OperationProfile
        , void' (providerProfile provider (ProfileRequest network))
        )
    ,
        ( OperationPoints
        , void' (providerPoints provider (PointsRequest network))
        )
    ]
  where
    void' = fmap void

notCovered :: [OperationName]
notCovered =
    [ OperationProtocolParameters
    , OperationNetworkTime
    , OperationScriptRegistered
    , OperationMintRecord
    , OperationHistory
    , OperationInclusion
    , OperationTip
    ]

data ReadFailed = ReadFailed
    deriving stock (Eq, Show)

instance Exception ReadFailed

refusals :: HeaderTemplate -> Spec
refusals template = describe "what the provider refuses" $ do
    let chain = prepared template
        withChain action = withRig $ \rig -> do
            mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
            action rig
    it "the operations listed are every operation of the seam, once" $
        withRig $ \rig ->
            sort (fst <$> operations (rgProvider rig) net)
                `shouldBe` [minBound .. maxBound]
    it
        "the queries listed are every constructor of the outputs query, once"
        $ sort (queryNumber . snd <$> queries) `shouldBe` [0 .. 6]
    it
        "an operation outside the provider's coverage is refused as not covered, naming it"
        $ withChain
        $ \rig ->
            forM_ (operations (rgProvider rig) net) $ \(name, ask) -> do
                answer <- ask
                if name `elem` notCovered
                    then
                        answer `shouldBe` Left (RefuseNotCovered (NotCoveredRefusal name))
                    else
                        answer `shouldNotBe` Left (RefuseNotCovered (NotCoveredRefusal name))
    it
        "every query but the address is refused as not covered, composites of addresses included, and the address is answered"
        $ withChain
        $ \rig ->
            forM_ queries $ \(name, query) -> do
                answer <- readOutputs rig AtTip query
                if queryNumber query == 0
                    then fmap answerNetwork answer `shouldBe` Right net
                    else
                        (name, answer)
                            `shouldBe` (name, Left (RefuseNotCovered (NotCoveredRefusal OperationOutputs)))
    it
        "a request naming another network is refused on every operation, covered or not, with both networks"
        $ withChain
        $ \rig ->
            forM_ (operations (rgProvider rig) otherNet) $ \(name, ask) -> do
                answer <- ask
                (name, answer)
                    `shouldBe` (name, Left (RefuseWrongNetwork (WrongNetworkRefusal otherNet net)))
    it
        "every query refused on another network names both networks, even one the provider does not cover"
        $ withChain
        $ \rig ->
            forM_ queries $ \(_, query) ->
                providerOutputs (rgProvider rig) (OutputsRequest otherNet AtTip query)
                    `shouldReturn` Left (RefuseWrongNetwork (WrongNetworkRefusal otherNet net))
    it
        "an address is refused as unavailable, with a reason, before any block has built its tree"
        $ withRig
        $ \rig -> do
            answer <- readOutputs rig AtTip (addressQuery 0)
            case answer of
                Left (RefuseUnavailable (UnavailableRefusal reason)) ->
                    reason `shouldSatisfy` (not . T.null)
                other -> expectationFailure (show other)
    it
        "an address is refused as unavailable, with a reason, when the store cannot be read at any moment of the read, and answered again once it can"
        $ do
            hook <- newHook
            withRigHooked hook $ \rig -> do
                mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
                (accesses, _) <-
                    counting hook (readOutputs rig AtTip (addressQuery 0))
                accesses `shouldSatisfy` (>= 6)
                forM_ [1 .. accesses] $ \at -> do
                    answer <- failingAt hook at (readOutputs rig AtTip (addressQuery 0))
                    case answer of
                        Left (RefuseUnavailable (UnavailableRefusal reason)) ->
                            reason `shouldSatisfy` (not . T.null)
                        other -> expectationFailure (show (at, other))
                readOutputs rig AtTip (addressQuery 0)
                    >>= (`shouldSatisfy` either (const False) (not . null . answerValue))
    it
        "transactions and points are refused as unavailable, with a reason, when the store cannot be read at any moment of the read"
        $ do
            hook <- newHook
            withRigHooked hook $ \rig -> do
                mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
                let known = firstId (prTip chain) :| []
                    asks =
                        [ ("transactions", fmap void (transactionsOf rig known))
                        ,
                            ( "points"
                            , fmap
                                void
                                (providerPoints (rgProvider rig) (PointsRequest net))
                            )
                        ]
                forM_ asks $ \(name, ask) -> do
                    (accesses, _) <- counting hook ask
                    accesses `shouldSatisfy` (>= 1)
                    forM_ [1 .. accesses] $ \at -> do
                        answer <- failingAt hook at ask
                        case answer of
                            Left (RefuseUnavailable (UnavailableRefusal reason)) ->
                                (name, T.null reason) `shouldBe` (name, False)
                            other -> expectationFailure (name <> ": " <> show other)
    it
        "an address holding an output is never answered empty: the unavailable and not-covered refusals are the only other answers"
        $ withChain
        $ \rig -> do
            got <- readOutputs rig AtTip (addressQuery 0) >>= answered
            answerValue got `shouldSatisfy` (not . null)

-- Profile, served network and the held cursor ---------------------------

profileAndCursor :: HeaderTemplate -> Spec
profileAndCursor template = describe "profile, served network and the held point" $ do
    let chain = prepared template
        tipPoint b = chainPoint (Archive.BlockPoint (btSlot b) (btHash b))
        pointsOf rig = providerPoints (rgProvider rig) (PointsRequest net)
        withChain action = withRig $ \rig -> do
            mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
            action rig
        held rig = do
            answer <- pointsOf rig >>= answered
            case answerValue answer of
                [one] -> pure one
                other -> fail ("held points: " <> show other)
    it
        "the profile binds points, lists address membership alone and walks no lineage, and names the tip"
        $ withRig
        $ \rig -> do
            answer <- providerProfile (rgProvider rig) (ProfileRequest net)
            fmap answerValue answer
                `shouldBe` Right
                    ( CapabilityProfile
                        { profileBindsPoints = True
                        , profileEvidence = [AddressMembership]
                        , profileWalksLineage = False
                        }
                    )
            fmap answerNetwork answer `shouldBe` Right net
            fmap answerAt answer `shouldBe` Right AtTip
    it
        "the served network is the one the provider was made for, and the answer says so"
        $ withRig
        $ \rig -> do
            answer <-
                providerServedNetwork (rgProvider rig) (ServedNetworkRequest net)
            fmap answerValue answer `shouldBe` Right net
            fmap answerNetwork answer `shouldBe` Right net
    it "an empty store holds no point" $
        withRig $ \rig -> do
            answer <- pointsOf rig
            fmap answerValue answer `shouldBe` Right []
    it
        "the held point is the store's tip, once, and its next move is one block at about twenty seconds"
        $ withChain
        $ \rig -> do
            one <- held rig
            heldPoint one `shouldBe` tipPoint (prTip chain)
            heldNextMove one `shouldBe` NextMove 1 20
    it
        "the seconds since the point moved count from the last block applied or rolled back, and nothing else resets them"
        $ withChain
        $ \rig -> do
            let at = writeIORef (rgClock rig)
            at 2000
            followBlock (rgDriver rig) (prNext chain)
            at 2007
            heldSinceMoved <$> held rig `shouldReturn` 7
            -- reads do not move it
            _ <- readOutputs rig AtTip (addressQuery 0)
            _ <- transactionsOf rig (TxId (BS.replicate 32 1) :| [])
            at 2011
            heldSinceMoved <$> held rig `shouldReturn` 11
            -- a rollback does
            rollBackTo (rgDriver rig) (prTip chain)
            at 2015
            heldSinceMoved <$> held rig `shouldReturn` 4
            -- a write that fails does not
            let tip = prTip chain
                (orphan, _) =
                    nextBlock
                        template
                        (btNumber tip + 2)
                        (btSlot tip + 2)
                        (Just (BS.replicate 32 5))
                        200000
                        []
                        (prTipModel chain)
            followBlock (rgDriver rig) orphan
            at 2020
            heldSinceMoved <$> held rig `shouldReturn` 0
            at 2024
            rollBackTo (rgDriver rig) (prTip chain) `shouldThrow` anyException
            at 2030
            heldSinceMoved <$> held rig `shouldReturn` 10

-- Transactions and lineage ----------------------------------------------

transactionsAndLineage :: HeaderTemplate -> Spec
transactionsAndLineage template = describe "transactions and lineage" $ do
    let chain = prepared template
        carried b = [TxId i | (i, _, _) <- btCarried b]
        everyone = carried (prTip chain)
        withChain action = withRig $ \rig -> do
            mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
            action rig
        absent = TxId (blake2b "never carried")
    it
        "a batch with repeats, unknown identifiers and one of a block not applied is answered in the order asked"
        $ withChain
        $ \rig -> do
            let notYet = carried (prNext chain)
                asked =
                    absent
                        :| reverse everyone
                        <> take 1 everyone
                        <> notYet
                        <> [absent]
                        <> everyone
            got <- transactionsOf rig asked >>= answered
            NE.length (answerValue got) `shouldBe` NE.length asked
            let found =
                    [ i
                    | (i, TransactionFound _) <-
                        zip (NE.toList asked) (NE.toList (answerValue got))
                    ]
            nub found `shouldMatchList` everyone
            [ i
                | (i, TransactionNotFound) <-
                    zip (NE.toList asked) (NE.toList (answerValue got))
                ]
                `shouldSatisfy` all (`elem` (absent : notYet))
            answerAt got
                `shouldBe` AtPoint
                    ( chainPoint
                        (Archive.BlockPoint (btSlot (prTip chain)) (btHash (prTip chain)))
                    )
            answerNetwork got `shouldBe` net
    it
        "the transactions of a block rolled back are not found, and are found again when the block is applied again"
        $ withChain
        $ \rig -> do
            let asked = NE.fromList (carried (prNext chain))
                foundCount =
                    either
                        (const (-1))
                        (length . filter isFound . NE.toList . answerValue)
                isFound = \case TransactionFound _ -> True; _ -> False
            transactionsOf rig asked >>= (`shouldSatisfy` ((== 0) . foundCount))
            followBlock (rgDriver rig) (prNext chain)
            transactionsOf rig asked
                >>= (`shouldSatisfy` ((== NE.length asked) . foundCount))
            rollBackTo (rgDriver rig) (prTip chain)
            transactionsOf rig asked >>= (`shouldSatisfy` ((== 0) . foundCount))
            followBlock (rgDriver rig) (prNext chain)
            transactionsOf rig asked
                >>= (`shouldSatisfy` ((== NE.length asked) . foundCount))
    it
        "the lineage of an output is its creating transaction alone, as the transactions answer has it, whatever the frontier"
        $ withChain
        $ \rig -> do
            let creator = everyone !! 0
                from = TxInput creator 0
            direct <- transactionsOf rig (creator :| []) >>= answered
            forM_ [[], [creator], [absent]] $ \frontier -> do
                got <- lineageOf rig from frontier >>= answered
                case (answerValue got, NE.toList (answerValue direct)) of
                    (LineageWalk [material], [TransactionFound same]) -> material `shouldBe` same
                    other -> expectationFailure (show other)
                answerNetwork got `shouldBe` net
                answerAt got `shouldBe` answerAt direct
    it
        "the lineage of an output whose creator the index does not hold is not found"
        $ withChain
        $ \rig -> do
            got <- lineageOf rig (TxInput absent 0) [] >>= answered
            answerValue got `shouldBe` LineageNotFound
            lineageOf rig (TxInput absent 0) [absent]
                >>= ( `shouldSatisfy`
                        either (const False) ((== LineageNotFound) . answerValue)
                    )

-- The reader as a terminal uses the provider -----------------------------

readerOverTheProvider :: HeaderTemplate -> Spec
readerOverTheProvider template = describe "the reader over the provider" $ do
    let chain = prepared template
        tipPoint =
            chainPoint
                (Archive.BlockPoint (btSlot (prTip chain)) (btHash (prTip chain)))
        required = andEvidence Capability.SAddressMembership needSnapshot
        withChain action = withRig $ \rig -> do
            mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
            action rig
    it
        "accepts the provider for named points and address membership, and every read it makes passes the reader's checks"
        $ withChain
        $ \rig -> do
            result <- withProvider required net (rgProvider rig) $ \reader -> do
                held <- points reader
                atTipRead <- outputs reader atTip (addressQuery 0)
                named <- outputs reader (atPoint tipPoint) (addressQuery 0)
                txs <- transactions reader (firstId (prTip chain) :| [])
                let plain =
                        fmap
                            ( \a ->
                                ( answerValue a
                                , fmap (fmap evidencePayload . NE.toList) (answerWitness a)
                                )
                            )
                pure
                    ( fmap (fmap heldPoint . answerValue) held
                    , plain atTipRead
                    , plain named
                    , fmap (NE.length . answerValue) txs
                    )
            case result of
                Right
                    ( Right heldPoints
                        , Right (tipEntries, _)
                        , Right (entries, witness)
                        , Right 1
                        ) -> do
                        heldPoints `shouldBe` [tipPoint]
                        length entries `shouldSatisfy` (> 1)
                        fmap length witness `shouldBe` Just (length entries)
                        tipEntries `shouldBe` entries
                other ->
                    expectationFailure (either show (const "a read was refused") other)
    it
        "refuses a provider whose profile lacks a capability the terminal requires, before any other request"
        $ withChain
        $ \rig -> do
            asked <- newIORef (0 :: Int)
            let weaker =
                    (rgProvider rig)
                        { providerProfile = \request -> do
                            modifyIORef' asked (+ 1)
                            fmap (\a -> a{answerValue = (answerValue a){profileEvidence = []}})
                                <$> providerProfile (rgProvider rig) request
                        , providerOutputs = \r -> modifyIORef' asked (+ 100) >> providerOutputs (rgProvider rig) r
                        }
            result <- withProvider required net weaker $ \_ -> pure ()
            case result of
                Left (MissingCapabilities _) -> pure ()
                other -> expectationFailure (show other)
            readIORef asked `shouldReturn` 1
    it
        "passes the provider's own refusal of a point the tip has left, naming the point"
        $ withChain
        $ \rig -> do
            followBlock (rgDriver rig) (prNext chain)
            result <- withProvider required net (rgProvider rig) $ \reader ->
                fmap answerValue
                    <$> outputs reader (atPoint tipPoint) (addressQuery 0)
            case result of
                Right (Left (Refused refusal)) ->
                    refusal
                        `shouldBe` RefuseUnavailablePoint (UnavailablePointRefusal net tipPoint)
                other ->
                    expectationFailure
                        (either show (either show (const "answered")) other)

-- | Ask with the read failing at its n-th access of the database, which it must have reached.
failingAt :: Hook -> Int -> IO a -> IO a
failingAt hook at ask = do
    writeIORef (hookCount hook) 0
    writeIORef (hookAt hook) (Just (at, throwIO ReadFailed))
    answer <- ask
    left <- readIORef (hookAt hook)
    writeIORef (hookAt hook) Nothing
    when (isJust left) $
        fail ("the read never reached its access " <> show at)
    pure answer
