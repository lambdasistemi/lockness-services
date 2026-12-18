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
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedColumns (..)
    , EmbeddedStore (..)
    )
import Control.Concurrent (forkIO, myThreadId, threadDelay, throwTo)
import Control.Concurrent.Async
    ( Async
    , async
    , asyncThreadId
    , cancel
    , wait
    , waitCatch
    , withAsync
    )
import Control.Concurrent.MVar
    ( newEmptyMVar
    , putMVar
    , readMVar
    , takeMVar
    )
import Control.Exception
    ( AsyncException (ThreadKilled)
    , Exception
    , SomeException
    , finally
    , throwIO
    , try
    )
import Control.Monad (forM_, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft, isRight)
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
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Database.KV.Transaction (delete, insert, mapColumns)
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
import Lockness.Services.Provider.Store (Snapshot (..), readSnapshot)
import Lockness.Services.Provider.TransactionColumns
    ( TransactionCols (..)
    )
import Lockness.Services.Provider.Transactions
    ( TransactionEntry (..)
    , transactionById
    )
import Lockness.Services.Provider.Trees
    ( AddressReads (..)
    , ProvenOutput (..)
    , seedGenesis
    )
import Lockness.Services.Provider.Trees qualified as Trees
import Provider.Blocks
import Provider.Cbor (arrayItems)
import Provider.Chain
import Provider.Driver
import Provider.Interleave
import Provider.Rig
import Provider.Wire (blake2b)
import System.Timeout (timeout)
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
    exclusion template
    refusals template
    profileAndCursor template
    transactionsAndLineage template
    blockBytes template
    batchesWhileTheChainMoves template
    brokenColumnPairs template
    anotherNetwork template
    readerOverTheProvider template

-- Generated chains ------------------------------------------------------

data Invariant
    = OutputsAsStore
    | EvidenceVerifies
    | AnswerNamesItsPoint
    | UnavailableUntilFollowing
    | NoAssetRootRefuses
    | ProofsAsStore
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
    , tProofs :: Int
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
                , ("proofs compared with the store's own", 150, tProofs)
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
                "every proof served is the very proof the store holds for that output, byte for byte"
                ProofsAsStore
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
    tally <- newIORef (Tally 0 0 0 0 0 0 0 0)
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
                            held <- readSnapshot (rgStore rig) (addressBytes a) []
                            case snAddress held of
                                Left _ ->
                                    report ProofsAsStore (named <> "the store holds no address tree")
                                Right AddressReads{arOutputs} ->
                                    do
                                        count (\t -> t{tProofs = tProofs t + length arOutputs})
                                        unless
                                            ( sort
                                                [ (inputOfReference (poReference o), poProof o)
                                                | o <- arOutputs
                                                ]
                                                == sort
                                                    [ (input, Just proof)
                                                    | (OutputEntry input _, TreeEvidence{treeProof = Proof proof}) <-
                                                        zip entries (NE.toList evidence)
                                                    ]
                                            )
                                            $ report
                                                ProofsAsStore
                                                (named <> "a proof differs from the store's own")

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

-- A named read and a commit ---------------------------------------------

exclusion :: HeaderTemplate -> Spec
exclusion template = describe "a read of the held point and a commit of the store" $ do
    let chain = prepared template
        pointOfBuilt b = chainPoint (Archive.BlockPoint (btSlot b) (btHash b))
        tip = pointOfBuilt (prTip chain)
        next = pointOfBuilt (prNext chain)
        leave rig = followBlock (rgDriver rig) (prNext chain)
        hold rig = rollBackTo (rgDriver rig) (prTip chain)
        asked rig = readOutputs rig (AtPoint tip) (addressQuery 0)
        -- the point the store holds, looked at while a read is open
        stored rig = fmap chainPoint <$> storeRead (rgStore rig) Trees.tipPoint
        atTipOf rig = fmap answerAt <$> readOutputs rig AtTip (addressQuery 0)
        withChain action = do
            hook <- newHook
            withRigHooked hook $ \rig -> do
                mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
                action hook rig
        held rig = do
            answer <-
                providerPoints (rgProvider rig) (PointsRequest net) >>= answered
            case answerValue answer of
                [one] -> pure one
                other -> fail ("held points: " <> show other)
        waitUntil flag = void . timeout 10000000 $ do
            let loop = readIORef flag >>= \done -> unless done (threadDelay 1000 >> loop)
            loop
        -- a read of the held point stopped inside its snapshot until it is released
        withOpenRead hook rig body = do
            inside <- newEmptyMVar
            release <- newEmptyMVar
            writeIORef (hookCount hook) 0
            writeIORef
                (hookAt hook)
                (Just (3, putMVar inside () >> takeMVar release))
            withAsync (asked rig) $ \reader -> do
                timeout 10000000 (takeMVar inside)
                    >>= maybe (fail "the read never opened") pure
                body reader (putMVar release ())
        stillWaiting :: String -> Async b -> IO ()
        stillWaiting what a =
            timeout settle (waitCatch a)
                >>= \r -> (what, isNothing r) `shouldBe` (what, True)
        finishedOk :: String -> Async (Either SomeException ()) -> IO ()
        finishedOk what a =
            timeout 10000000 (wait a)
                >>= \r -> (what, maybe False isRight r) `shouldBe` (what, True)
    it
        "a block committed at any moment of a read of the held point waits for the read, which answers the point it started at"
        $ withChain
        $ \hook rig -> do
            (accesses, first) <- counting hook (asked rig)
            atStart <- answered first
            answerAt atStart `shouldBe` AtPoint tip
            accesses `shouldSatisfy` (>= 6)
            forM_ [1 .. accesses] $ \at -> do
                Around during inside seen <-
                    writingAround hook at (leave rig) (stored rig) (asked rig)
                (at, inside) `shouldBe` (at, False)
                (at, during, seen)
                    `shouldBe` (at, Right atStart, Just tip)
                atTipOf rig `shouldReturn` Right (AtPoint next)
                hold rig
    it
        "a point left and held again during a read of it waits for the read, which answers the point it started at"
        $ withChain
        $ \hook rig -> do
            (accesses, first) <- counting hook (asked rig)
            atStart <- answered first
            forM_ [1 .. accesses] $ \at -> do
                Around during inside seen <-
                    writingAround
                        hook
                        at
                        (leave rig >> hold rig)
                        (stored rig)
                        (asked rig)
                (at, inside) `shouldBe` (at, False)
                (at, during, seen)
                    `shouldBe` (at, Right atStart, Just tip)
                atTipOf rig `shouldReturn` Right (AtPoint tip)
    it
        "a block whose publication is still to come when the read returns is not ahead of the read, and its age counts from its publication"
        $ withChain
        $ \hook rig -> do
            (accesses, first) <- counting hook (asked rig)
            atStart <- answered first
            forM_ [1 .. accesses] $ \at -> do
                released <- newIORef False
                writeIORef (rgClock rig) 1000
                writeIORef (rgGate rig) (waitUntil released)
                let finished = do
                        answer <- asked rig
                        writeIORef (rgClock rig) 1100
                        writeIORef released True
                        pure answer
                Around during inside seen <-
                    writingAround hook at (leave rig) (stored rig) finished
                (at, inside) `shouldBe` (at, False)
                (at, during, seen)
                    `shouldBe` (at, Right atStart, Just tip)
                writeIORef (rgClock rig) 1107
                one <- held rig
                (at, heldPoint one, heldSinceMoved one)
                    `shouldBe` (at, next, 7)
                writeIORef (rgGate rig) (pure ())
                hold rig
    it
        "a block whose clock fails is not committed, so the store is still at the point a read of it started at when the read returns"
        $ withChain
        $ \hook rig -> do
            (accesses, first) <- counting hook (asked rig)
            atStart <- answered first
            forM_ [1 .. accesses] $ \at -> do
                writeIORef (rgGate rig) (throwIO ReadFailed)
                Around during inside seen <-
                    writingAround
                        hook
                        at
                        (void (try @ReadFailed (leave rig)))
                        (stored rig)
                        (asked rig)
                writeIORef (rgGate rig) (pure ())
                (at, during, seen)
                    `shouldBe` (at, Right atStart, Just tip)
                (at, inside) `shouldBe` (at, True)
                hold rig
    it
        "a commit waits for a read of the held point that is open, and goes on once that read is cancelled"
        $ withChain
        $ \hook rig -> withOpenRead hook rig $ \reader _ -> do
            writer <- async (try @SomeException (leave rig))
            stillWaiting "the commit while the read is open" writer
            cancel reader
            finishedOk "the commit after the read was cancelled" writer
            atTipOf rig `shouldReturn` Right (AtPoint next)
    it
        "a commit waiting for an open read is not overtaken by the reads of the held point that come after it, nor held up by the reads at the tip"
        $ withChain
        $ \hook rig -> withOpenRead hook rig $ \reader release -> do
            writer <- async (try @SomeException (leave rig))
            stillWaiting "the commit while the read is open" writer
            timeout 10000000 (atTipOf rig)
                `shouldReturn` Just (Right (AtPoint tip))
            later <- async (asked rig)
            stillWaiting "a later read of the held point" later
            release
            first <- wait reader >>= answered
            answerAt first `shouldBe` AtPoint tip
            finishedOk "the commit after the read returned" writer
            timeout 10000000 (wait later)
                `shouldReturn` Just
                    ( Left
                        ( RefuseUnavailablePoint
                            (UnavailablePointRefusal net tip)
                        )
                    )
    it
        "a commit cancelled while it waits for an open read does not hold back the reads that come after"
        $ withChain
        $ \hook rig -> withOpenRead hook rig $ \reader release -> do
            writer <- async (try @SomeException (leave rig))
            stillWaiting "the commit while the read is open" writer
            cancel writer
            other <- timeout 10000000 (asked rig)
            fmap (fmap answerAt) other `shouldBe` Just (Right (AtPoint tip))
            release
            first <- wait reader >>= answered
            answerAt first `shouldBe` AtPoint tip
            atTipOf rig `shouldReturn` Right (AtPoint tip)
    it
        "the held point and its age come from one moment: a read of them while a commit is inside its exclusive section waits for the commit and its publication"
        $ withChain
        $ \hook rig -> do
            (accesses, _) <- counting hook (leave rig)
            hold rig
            writeIORef (rgClock rig) 1100
            inside <- newEmptyMVar
            release <- newEmptyMVar
            writeIORef (hookCount hook) 0
            writeIORef
                (hookAt hook)
                (Just (accesses, putMVar inside () >> takeMVar release))
            withAsync (try @SomeException (leave rig)) $ \writer -> do
                timeout 10000000 (takeMVar inside)
                    >>= maybe (fail "the commit never reached its last access") pure
                withAsync
                    (providerPoints (rgProvider rig) (PointsRequest net))
                    $ \asking -> do
                        stillWaiting
                            "the read of the held point during the commit"
                            asking
                        putMVar release ()
                        finishedOk "the commit" writer
                        answer <- wait asking >>= answered
                        fmap
                            (\one -> (heldPoint one, heldSinceMoved one))
                            (answerValue answer)
                            `shouldBe` [(next, 0)]
    it
        "a clock that waits while the held point is read does not hold up a commit"
        $ withChain
        $ \_ rig -> do
            blocked <- newEmptyMVar
            release <- newEmptyMVar
            readerId <- newEmptyMVar
            writeIORef (rgGate rig) $ do
                me <- myThreadId
                reading <- readMVar readerId
                when (me == reading) (putMVar blocked () >> takeMVar release)
            withAsync
                (providerPoints (rgProvider rig) (PointsRequest net))
                $ \reader -> do
                    putMVar readerId (asyncThreadId reader)
                    timeout 10000000 (takeMVar blocked)
                        >>= maybe (fail "the read never asked for the clock") pure
                    withAsync
                        (try @SomeException (leave rig))
                        (finishedOk "the commit while a read waits for the clock")
                        `finally` putMVar release ()
                    wait reader >>= void . answered
    it
        "a clock that waits while a commit is made does not hold up the reads"
        $ withChain
        $ \_ rig -> do
            blocked <- newEmptyMVar
            release <- newEmptyMVar
            writerId <- newEmptyMVar
            writeIORef (rgGate rig) $ do
                me <- myThreadId
                writing <- readMVar writerId
                when (me == writing) (putMVar blocked () >> takeMVar release)
            withAsync (try @SomeException (leave rig)) $ \writer -> do
                putMVar writerId (asyncThreadId writer)
                timeout 10000000 (takeMVar blocked)
                    >>= maybe (fail "the commit never asked for the clock") pure
                -- the commit waits for the clock beyond a cancellation: let it go
                ( do
                        named <- timeout 10000000 (asked rig)
                        fmap (fmap answerAt) named
                            `shouldBe` Just (Right (AtPoint tip))
                    )
                    `finally` putMVar release ()
                finishedOk "the commit" writer
    it "a clock that fails cannot leave a moved tip with the old time" $
        withChain $ \_ rig -> do
            writeIORef (rgClock rig) 1050
            writeIORef (rgGate rig) (throwIO ReadFailed)
            _ <- try @ReadFailed (leave rig)
            writeIORef (rgGate rig) (pure ())
            writeIORef (rgClock rig) 1060
            one <- held rig
            -- the block did not commit, or it commits with its time
            (heldPoint one, heldSinceMoved one)
                `shouldSatisfy` (`elem` [(tip, 60), (next, 10)])
    it
        "a clock whose reading fails only when it is evaluated stops a commit and a rollback before the store changes"
        $ withChain
        $ \_ rig -> do
            let broken = writeIORef (rgBroken rig)
                stays point = do
                    atTipOf rig `shouldReturn` Right (AtPoint point)
                    one <- held rig
                    (heldPoint one, heldSinceMoved one) `shouldBe` (point, 0)
            moves <- rgMoves rig
            broken True
            failed <- try @SomeException (leave rig)
            broken False
            (isLeft failed, ()) `shouldBe` (True, ())
            stays tip
            rgMoves rig `shouldReturn` moves
            leave rig
            moved <- rgMoves rig
            broken True
            failedBack <- try @SomeException (hold rig)
            broken False
            (isLeft failedBack, ()) `shouldBe` (True, ())
            stays next
            rgMoves rig `shouldReturn` moved
    it
        "the tip leaving the held point and coming back within a second is two moves, and a write that moves nothing is none"
        $ withChain
        $ \_ rig -> do
            start <- rgMoves rig
            leave rig
            hold rig
            end <- rgMoves rig
            end - start `shouldBe` 2
            _ <-
                try @SomeException
                    (rollBackTo (rgDriver rig) (prNext chain))
            rgMoves rig `shouldReturn` end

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
        -- where the three answers say they were bound
        boundAt rig = do
            profile <- providerProfile (rgProvider rig) (ProfileRequest net)
            served <-
                providerServedNetwork (rgProvider rig) (ServedNetworkRequest net)
            held' <- pointsOf rig
            pure
                ( fmap answerAt profile
                , fmap answerAt served
                , fmap answerAt held'
                )
    it
        "a rollback that fails and a seed of outputs that are not taken neither retire the held point, for a read of it at any moment, nor restart its age"
        $ do
            hook <- newHook
            withRigHooked hook $ \rig -> do
                mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
                let tip = tipPoint (prTip chain)
                    asked = readOutputs rig (AtPoint tip) (addressQuery 0)
                    failingRollback =
                        void . try @SomeException $
                            rollBackTo (rgDriver rig) (prNext chain)
                    lateSeed =
                        seedGenesis
                            (rgNoted rig)
                            [
                                ( BL.fromStrict (referenceBytes (blake2b "late") 0)
                                , BL.fromStrict (outputAt 0 1000000 Nothing)
                                )
                            ]
                (accesses, first) <- counting hook asked
                _ <- answered first
                accesses `shouldSatisfy` (>= 6)
                forM_
                    [ ("a failed rollback" :: String, failingRollback)
                    , ("a late seed", lateSeed)
                    ]
                    $ \(name, write) -> forM_ [1 .. accesses] $ \at -> do
                        Around during _ _ <- writingAround hook at write (pure ()) asked
                        (name, at, fmap answerAt during)
                            `shouldBe` (name, at, Right (AtPoint tip))
                -- and the age of the point goes on from the block
                writeIORef (rgClock rig) 1005
                lateSeed
                writeIORef (rgClock rig) 1010
                heldSinceMoved <$> held rig `shouldReturn` 10
    it
        "a move whose write is met by a cancellation is dated by the clock as its write began, not by the move before it"
        $ do
            hook <- newHook
            withRigHooked hook $ \rig -> do
                mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
                let leave = followBlock (rgDriver rig) (prNext chain)
                    hold = rollBackTo (rgDriver rig) (prTip chain)
                (accesses, _) <- counting hook leave
                writeIORef (rgClock rig) 1000
                hold
                counter <- newIORef (0 :: Int)
                let spin = forM_ [1 .. 3000000 :: Int] $ \_ -> modifyIORef' counter (+ 1)
                    next = tipPoint (prNext chain)
                forM_ [1 .. accesses] $ \at -> do
                    inside <- newEmptyMVar
                    done <- newEmptyMVar
                    writeIORef (rgClock rig) 900
                    _ <- try @SomeException hold
                    writeIORef (rgClock rig) 1000
                    writeIORef (hookCount hook) 0
                    writeIORef (hookAt hook) (Just (at, putMVar inside () >> spin))
                    writer <-
                        forkIO $
                            try @SomeException leave >>= putMVar done
                    takeMVar inside
                    writeIORef (rgClock rig) 1100
                    throwTo writer ThreadKilled
                    _ <- timeout 10000000 (takeMVar done)
                    writeIORef (hookAt hook) Nothing
                    writeIORef (rgClock rig) 1110
                    one <- held rig
                    -- a block that was applied is dated by the clock as its write
                    -- began, not by the move before it
                    when (heldPoint one == next) $
                        (at, heldSinceMoved one) `shouldBe` (at, 110)
    it
        "the profile binds points, lists address membership alone and walks no lineage"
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
            fmap answerNetwork answer `shouldBe` Right net
    it
        "the profile, the served network and the held point each state the point the store is at, and the tip before it holds any block"
        $ withRig
        $ \rig -> do
            boundAt rig `shouldReturn` (Right AtTip, Right AtTip, Right AtTip)
            mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
            let at b = Right (AtPoint (tipPoint b))
            boundAt rig
                `shouldReturn` (at (prTip chain), at (prTip chain), at (prTip chain))
            followBlock (rgDriver rig) (prNext chain)
            boundAt rig
                `shouldReturn` (at (prNext chain), at (prNext chain), at (prNext chain))
            rollBackTo (rgDriver rig) (prTip chain)
            boundAt rig
                `shouldReturn` (at (prTip chain), at (prTip chain), at (prTip chain))
    it
        "the held point is the store's tip, once, its answer names the network and the point, and its next move is one block at about twenty seconds"
        $ withChain
        $ \rig -> do
            answer <- pointsOf rig >>= answered
            answerNetwork answer `shouldBe` net
            answerAt answer `shouldBe` AtPoint (tipPoint (prTip chain))
            one <- held rig
            heldPoint one `shouldBe` tipPoint (prTip chain)
            heldNextMove one `shouldBe` NextMove 1 20
    it
        "the seconds since the point moved count from the last block applied or rolled back, and nothing else resets them"
        $ withChain
        $ \rig -> do
            -- the oracle: the clock now, less the clock at the last write that succeeded
            lastMoved <- readIORef (rgClock rig) >>= newIORef
            let at = writeIORef (rgClock rig)
                succeeding t write = at t >> write >> writeIORef lastMoved t
                age = do
                    now <- readIORef (rgClock rig)
                    since <- readIORef lastMoved
                    seen <- heldSinceMoved <$> held rig
                    seen `shouldBe` now - since
                    pure seen
                tip = prTip chain
                (orphan, _) =
                    nextBlock
                        template
                        (btNumber tip + 2)
                        (btSlot tip + 2)
                        (Just (BS.replicate 32 5))
                        200000
                        []
                        (prTipModel chain)
            first <-
                succeeding 2000 (followBlock (rgDriver rig) (prNext chain))
                    >> at 2007
                    >> age
            -- reads do not move it
            _ <- readOutputs rig AtTip (addressQuery 0)
            _ <- transactionsOf rig (TxId (BS.replicate 32 1) :| [])
            second <- at 2011 >> age
            -- a rollback does
            succeeding 2011 (rollBackTo (rgDriver rig) (prTip chain))
            third <- at 2015 >> age
            -- a block applied does
            succeeding 2020 (followBlock (rgDriver rig) orphan)
            fourth <- age
            -- a write that fails does not
            at 2024
            rollBackTo (rgDriver rig) (prTip chain) `shouldThrow` anyException
            fifth <- at 2030 >> age
            [first, second, third, fourth, fifth] `shouldBe` [7, 11, 4, 0, 10]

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

-- Outputs whose bytes are not their block's ------------------------------

{- | The same output with its length written in the longer form a block
may carry: a ledger reads it and writes it again in the shorter form.
-}
widen :: ByteString -> ByteString
widen bytes = case BS.uncons bytes of
    Just (h, rest)
        | h >= 0x80 && h < 0x98 -> BS.pack [0x98, h - 0x80] <> rest
        | h >= 0xa0 && h < 0xb8 -> BS.pack [0xb8, h - 0xa0] <> rest
    _ ->
        error "widen: an output starts with the length of an array or a map"

hexText :: ByteString -> Text
hexText = T.pack . concatMap digits . BS.unpack
  where
    digits w = [digit (w `div` 16), digit (w `mod` 16)]
    digit n = "0123456789abcdef" !! fromIntegral n

-- | The input a refusal must name, as the reason writes it.
inputNamed :: ByteString -> Word64 -> Text
inputNamed identifier index = hexText identifier <> "#" <> T.pack (show index)

unavailableWith :: Either Refusal a -> Maybe Text
unavailableWith = \case
    Left (RefuseUnavailable (UnavailableRefusal reason)) -> Just reason
    _ -> Nothing

blockBytes :: HeaderTemplate -> Spec
blockBytes template =
    describe
        "an output is served only as the block that created it carries it"
        $ do
            -- every output carries an asset, so the asset tree has a root and no
            -- refusal below can be for want of one
            let plain = outputAt 0 2000000 (Just 0)
                written = outputAt 0 4000000 (Just 0)
                widened = widen written
                elsewhere = outputAt 1 3000000 (Just 0)
                body fee spent outs =
                    Body
                        { bdInputs = spent
                        , bdOutputs = outs
                        , bdFee = fee
                        , bdValid = True
                        , bdCollateral = []
                        , bdCollateralReturn = Nothing
                        }
                mixed = body 1 [] [plain, widened, elsewhere]
                mixedId = builtTransactionId mixed
                first = buildBlock template 0 1 Nothing [mixed]
                spendsWidened =
                    body 2 [referenceBytes mixedId 1] [outputAt 1 1000000 (Just 0)]
                second =
                    buildBlock template 1 2 (Just (btHash first)) [spendsWidened]
                tipOf b = chainPoint (Archive.BlockPoint (btSlot b) (btHash b))
                input = TxInput (TxId mixedId)
                accepted rig address expected = do
                    got <- readOutputs rig AtTip (addressQuery address) >>= answered
                    answerValue got `shouldBe` expected
                    verifyOutputs
                        (Address (addressBytes address))
                        (answerValue got)
                        (answerWitness got)
                        `shouldSatisfy` either (const False) isJust
            it
                "an output the ledger would write shorter than its block does is stored as the shorter bytes, so the two differ"
                $ withRig
                $ \rig -> do
                    widened `shouldNotBe` written
                    followBlock (rgDriver rig) first
                    held <- snAddress <$> readSnapshot (rgStore rig) (addressBytes 0) []
                    case held of
                        Right AddressReads{arOutputs} ->
                            sort [(poReference o, poBytes o) | o <- arOutputs]
                                `shouldBe` sort
                                    [ (referenceBytes mixedId 0, plain)
                                    , (referenceBytes mixedId 1, written)
                                    ]
                        Left refusal -> expectationFailure (show refusal)
            it
                "with an asset tree that has a root, an address whose outputs are the block's own is answered with the block's bytes and proofs that verify"
                $ withRig
                $ \rig -> do
                    let own = buildBlock template 0 1 Nothing [body 1 [] [plain, elsewhere]]
                        ownId = builtTransactionId (body 1 [] [plain, elsewhere])
                    followBlock (rgDriver rig) own
                    accepted
                        rig
                        0
                        [OutputEntry (TxInput (TxId ownId) 0) (Output plain)]
                    accepted
                        rig
                        1
                        [OutputEntry (TxInput (TxId ownId) 1) (Output elsewhere)]
            it
                "an address holding an output stored in another form than its block carries it is refused whole as unavailable, naming that output alone: no output is dropped and the stored bytes are not served"
                $ withRig
                $ \rig -> do
                    followBlock (rgDriver rig) first
                    forM_ [AtTip, AtPoint (tipOf first)] $ \at -> do
                        answer <- readOutputs rig at (addressQuery 0)
                        case unavailableWith answer of
                            Just reason -> do
                                reason `shouldSatisfy` T.isInfixOf (inputNamed mixedId 1)
                                reason `shouldNotSatisfy` T.isInfixOf (inputNamed mixedId 0)
                            Nothing -> expectationFailure (show answer)
            it
                "an address of the same transaction whose outputs are all the block's own is answered beside the refused one"
                $ withRig
                $ \rig -> do
                    followBlock (rgDriver rig) first
                    accepted
                        rig
                        1
                        [OutputEntry (input 2) (Output elsewhere)]
            it
                "the address is answered again, with the bytes of the block, once the output stored in another form is spent"
                $ withRig
                $ \rig -> do
                    followBlock (rgDriver rig) first
                    followBlock (rgDriver rig) second
                    accepted rig 0 [OutputEntry (input 0) (Output plain)]
            describe "an output no transaction of the index created" $ do
                let genesisId = blake2b "genesis"
                    genesisOutput = outputAt 0 1000000 (Just 0)
                    seeds =
                        [
                            ( BL.fromStrict (referenceBytes genesisId 0)
                            , BL.fromStrict genesisOutput
                            )
                        ]
                    own = body 1 [] [plain]
                    ownId = builtTransactionId own
                    opening = buildBlock template 0 1 Nothing [own]
                    spendsSeed = body 2 [referenceBytes genesisId 0] [elsewhere]
                    closing =
                        buildBlock template 1 2 (Just (btHash opening)) [spendsSeed]
                it
                    "an address holding a genesis output beside an output of a block is refused whole, naming the genesis output and dropping neither"
                    $ withRig
                    $ \rig -> do
                        seedGenesis (rgStore rig) seeds
                        followBlock (rgDriver rig) opening
                        answer <- readOutputs rig AtTip (addressQuery 0)
                        case unavailableWith answer of
                            Just reason -> do
                                reason `shouldSatisfy` T.isInfixOf (inputNamed genesisId 0)
                                reason `shouldNotSatisfy` T.isInfixOf (inputNamed ownId 0)
                            Nothing -> expectationFailure (show answer)
                it
                    "the address is answered with the output of the block alone once a block spends the genesis output"
                    $ withRig
                    $ \rig -> do
                        seedGenesis (rgStore rig) seeds
                        followBlock (rgDriver rig) opening
                        followBlock (rgDriver rig) closing
                        accepted rig 0 [OutputEntry (TxInput (TxId ownId) 0) (Output plain)]
            describe "a chain none of whose outputs carries an asset" $ do
                let bare = outputAt 0 2000000 Nothing
                    bareBody = body 1 [] [bare]
                    bareId = builtTransactionId bareBody
                    opening = buildBlock template 0 1 Nothing [bareBody]
                it
                    "an address holding an output is refused whole as unavailable for want of an asset root, naming no output"
                    $ withRig
                    $ \rig -> do
                        followBlock (rgDriver rig) opening
                        answer <- readOutputs rig AtTip (addressQuery 0)
                        case unavailableWith answer of
                            Just reason -> do
                                reason `shouldSatisfy` T.isInfixOf "asset"
                                reason `shouldNotSatisfy` T.isInfixOf (hexText bareId)
                            Nothing -> expectationFailure (show answer)
                it
                    "an address holding none is answered empty, with no witness, since it has nothing to prove"
                    $ withRig
                    $ \rig -> do
                        followBlock (rgDriver rig) opening
                        answer <-
                            readOutputs rig AtTip (addressQuery unusedAddress) >>= answered
                        answerValue answer `shouldBe` []
                        answerWitness answer `shouldBe` Nothing

-- Transactions and the held point while the chain moves -------------------

batchesWhileTheChainMoves :: HeaderTemplate -> Spec
batchesWhileTheChainMoves template =
    describe
        "one read of a batch of transactions, or of the held point, while the chain moves"
        $ do
            let chain = prepared template
                start rig = mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
                withHookedRig action = do
                    hook <- newHook
                    withRigHooked hook $ \rig -> start rig >> action hook rig
                carried b = [TxId i | (i, _, _) <- btCarried b]
                earlier =
                    [ TxId i
                    | (Applied _ b, _) <- prBefore chain
                    , (i, _, _) <- btCarried b
                    ]
                batch =
                    NE.fromList
                        ( carried (prNext chain)
                            <> reverse earlier
                            <> [TxId (blake2b "never carried")]
                        )
                ask rig = transactionsOf rig batch
                found = \case
                    TransactionFound _ -> True
                    TransactionNotFound -> False
                foundIn = map found . NE.toList . answerValue
                tipPointOf b = chainPoint (Archive.BlockPoint (btSlot b) (btHash b))
            it
                "a block committed at any moment of a read is not in its answer, which is wholly the answer at the start: the same position, the same results"
                $ withHookedRig
                $ \hook rig -> do
                    (accesses, first) <- counting hook (ask rig)
                    atStart <- answered first
                    answerAt atStart `shouldBe` AtPoint (tipPointOf (prTip chain))
                    foundIn atStart
                        `shouldBe` ( replicate (length (carried (prNext chain))) False
                                        <> replicate (length earlier) True
                                        <> [False]
                                   )
                    accesses `shouldSatisfy` (>= NE.length batch)
                    forM_ [1 .. accesses] $ \at -> do
                        during <-
                            writingDuring
                                hook
                                at
                                (followBlock (rgDriver rig) (prNext chain))
                                (ask rig)
                        during `shouldBe` Right atStart
                        moved <- ask rig >>= answered
                        answerAt moved `shouldBe` AtPoint (tipPointOf (prNext chain))
                        foundIn moved
                            `shouldBe` ( replicate (length (carried (prNext chain))) True
                                            <> replicate (length earlier) True
                                            <> [False]
                                       )
                        rollBackTo (rgDriver rig) (prTip chain)
            it
                "a rollback committed at any moment of a read is not in its answer either"
                $ withHookedRig
                $ \hook rig -> do
                    followBlock (rgDriver rig) (prNext chain)
                    (accesses, first) <- counting hook (ask rig)
                    atStart <- answered first
                    answerAt atStart `shouldBe` AtPoint (tipPointOf (prNext chain))
                    accesses `shouldSatisfy` (>= NE.length batch)
                    forM_ [1 .. accesses] $ \at -> do
                        during <-
                            writingDuring
                                hook
                                at
                                (rollBackTo (rgDriver rig) (prTip chain))
                                (ask rig)
                        during `shouldBe` Right atStart
                        followBlock (rgDriver rig) (prNext chain)
            it
                "the held point and the seconds since it moved are of one moment: a block committed at any moment of the read waits for it, and the read gives the point and age before the block"
                $ do
                    -- one rig for each moment, since a write moves the age
                    hook <- newHook
                    accesses <- withRigHooked hook $ \rig -> do
                        start rig
                        writeIORef (rgClock rig) 1050
                        fst
                            <$> counting hook (providerPoints (rgProvider rig) (PointsRequest net))
                    accesses `shouldSatisfy` (>= 1)
                    forM_ [1 .. accesses] $ \at -> do
                        hooked' <- newHook
                        withRigHooked hooked' $ \rig -> do
                            start rig
                            writeIORef (rgClock rig) 1050
                            Around during _ _ <-
                                writingAround
                                    hooked'
                                    at
                                    (followBlock (rgDriver rig) (prNext chain))
                                    (pure ())
                                    (providerPoints (rgProvider rig) (PointsRequest net))
                            got <- answered during
                            let seen = [(heldPoint p, heldSinceMoved p) | p <- answerValue got]
                            -- the clock reads 1050 throughout; the chain was applied at 1000, and the block waits
                            seen
                                `shouldBe` [(tipPointOf (prTip chain), 50)]
                            case seen of
                                [(point, _)] -> answerAt got `shouldBe` AtPoint point
                                _ -> expectationFailure (show seen)

-- Transactions whose two halves do not agree -----------------------------

brokenColumnPairs :: HeaderTemplate -> Spec
brokenColumnPairs template =
    describe "a transaction whose location and bytes do not agree" $ do
        let chain = prepared template
            identifiers =
                [ i
                | (Applied _ b, _) <- prBefore chain
                , (i, _, _) <- btCarried b
                ]
            withChain action = withRig $ \rig -> do
                mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
                action rig
            batch = NE.fromList (TxId <$> identifiers)
            removeBytes rig i =
                void $
                    storeWrite
                        (rgStore rig)
                        (mapColumns InCaller (delete BytesCol (Archive.TxId i)))
            removeLocation rig i =
                void $
                    storeWrite
                        (rgStore rig)
                        (mapColumns InCaller (delete LocationCol (Archive.TxId i)))
            refused = maybe False (not . T.null) . unavailableWith
            allFound = either (const False) (all isFoundResult . NE.toList . answerValue)
            isFoundResult = \case TransactionFound _ -> True; TransactionNotFound -> False
        it "the transactions of the chain are all found before any is damaged" $
            withChain $ \rig -> do
                length identifiers `shouldSatisfy` (>= 3)
                transactionsOf rig batch >>= (`shouldSatisfy` allFound)
        it
            "a complete pair of columns that holds the bytes of another transaction is refused as unavailable naming the transaction, in a batch, alone and as the lineage of its output, and the others are served"
            $ forM_ (zip3 [0 :: Int ..] identifiers (drop 1 (cycle identifiers)))
            $ \(place, damaged, donor) -> withChain $ \rig -> do
                held' <-
                    storeRead
                        (rgStore rig)
                        (mapColumns InCaller (transactionById (Archive.TxId donor)))
                carried <- maybe (fail "the donor is not held") pure held'
                _ <-
                    storeWrite
                        (rgStore rig)
                        ( mapColumns
                            InCaller
                            (insert BytesCol (Archive.TxId damaged) (teBytes carried))
                        )
                let namesIt answer =
                        maybe False (T.isInfixOf (hexText damaged)) (unavailableWith answer)
                answer <- transactionsOf rig batch
                (place, namesIt answer) `shouldBe` (place, True)
                transactionsOf rig (TxId damaged :| [])
                    >>= (`shouldSatisfy` namesIt)
                lineageOf rig (TxInput (TxId damaged) 0) []
                    >>= (`shouldSatisfy` namesIt)
                forM_ (filter (/= damaged) identifiers) $ \other ->
                    transactionsOf rig (TxId other :| [])
                        >>= (`shouldSatisfy` allFound)
        forM_
            [ ("only the location is held", removeBytes)
            , ("only the bytes are held", removeLocation)
            ]
            $ \(what, damage) ->
                it
                    ( "a batch holding a transaction of which "
                        <> what
                        <> ", at any place of the batch, is refused as unavailable and neither answered as not found nor cut to a prefix"
                    )
                    $ forM_ (zip [0 :: Int ..] identifiers)
                    $ \(place, broken) -> withChain $ \rig -> do
                        damage rig broken
                        answer <- transactionsOf rig batch
                        (place, refused answer) `shouldBe` (place, True)
                        -- the transaction alone, and the lineage of its output, say the same
                        transactionsOf rig (TxId broken :| [])
                            >>= (`shouldSatisfy` refused)
                        lineageOf rig (TxInput (TxId broken) 0) []
                            >>= (`shouldSatisfy` refused)
                        -- the others are served, alone and together
                        forM_ (filter (/= broken) identifiers) $ \other ->
                            transactionsOf rig (TxId other :| [])
                                >>= (`shouldSatisfy` allFound)
                        transactionsOf
                            rig
                            (NE.fromList (TxId <$> filter (/= broken) identifiers))
                            >>= (`shouldSatisfy` allFound)

-- A provider made for another network -------------------------------------

anotherNetwork :: HeaderTemplate -> Spec
anotherNetwork template =
    describe
        "a provider made for a network other than the one the rest of the cases use"
        $ do
            let chain = prepared template
                mine = Network 7
                withMine action = do
                    hook <- newHook
                    withRigOn mine hook $ \rig -> do
                        mapM_ (runEvent (rgDriver rig) . fst) (prBefore chain)
                        action rig
            it "serves the network it was made for, and every answer names it" $
                withMine $ \rig -> do
                    let provider = rgProvider rig
                    served <- providerServedNetwork provider (ServedNetworkRequest mine)
                    fmap answerValue served `shouldBe` Right mine
                    fmap answerNetwork served `shouldBe` Right mine
                    profile <- providerProfile provider (ProfileRequest mine)
                    fmap answerNetwork profile `shouldBe` Right mine
                    held <- providerPoints provider (PointsRequest mine)
                    fmap answerNetwork held `shouldBe` Right mine
                    outputsAnswer <- readOutputs rig AtTip (addressQuery 0) >>= answered
                    answerNetwork outputsAnswer `shouldBe` mine
                    answerValue outputsAnswer `shouldSatisfy` (not . null)
                    transactionsAnswer <-
                        transactionsOf rig (firstId (prTip chain) :| []) >>= answered
                    answerNetwork transactionsAnswer `shouldBe` mine
            it
                "refuses every operation asked for the network of the other cases, naming both, and none asked for its own"
                $ withMine
                $ \rig -> do
                    forM_ (operations (rgProvider rig) net) $ \(name, ask) -> do
                        answer <- ask
                        (name, answer)
                            `shouldBe` (name, Left (RefuseWrongNetwork (WrongNetworkRefusal net mine)))
                    forM_ (operations (rgProvider rig) mine) $ \(name, ask) -> do
                        answer <- ask
                        (name, isWrongNetwork answer) `shouldBe` (name, False)
  where
    isWrongNetwork = \case
        Left (RefuseWrongNetwork _) -> True
        _ -> False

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
    let weakened rig weakening run = do
            asked <- newIORef (0 :: Int)
            let weaker =
                    (rgProvider rig)
                        { providerProfile = \request -> do
                            modifyIORef' asked (+ 1)
                            fmap weakening
                                <$> providerProfile (rgProvider rig) request
                        , providerOutputs = \r -> modifyIORef' asked (+ 100) >> providerOutputs (rgProvider rig) r
                        }
            result <- run weaker
            (result,) <$> readIORef asked
    it
        "refuses a provider whose profile does not serve address membership, which the terminal requires, naming that capability alone and before any other request"
        $ withChain
        $ \rig ->
            weakened
                rig
                (\a -> a{answerValue = (answerValue a){profileEvidence = []}})
                (\weaker -> withProvider required net weaker $ \_ -> pure ())
                `shouldReturn` ( Left
                                    ( MissingCapabilities
                                        (Capability.EvidenceNotDeclared AddressMembership :| [])
                                    )
                               , 1
                               )
    it
        "refuses a provider whose profile does not bind points, which a terminal that reads named points requires, naming that capability alone and before any other request"
        $ withChain
        $ \rig ->
            weakened
                rig
                ( \a ->
                    a
                        { answerValue =
                            (answerValue a){profileBindsPoints = False, profileEvidence = []}
                        , answerAt = AtTip
                        }
                )
                (\weaker -> withProvider needSnapshot net weaker $ \_ -> pure ())
                `shouldReturn` ( Left (MissingCapabilities (Capability.SnapshotNotDeclared :| []))
                               , 1
                               )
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
