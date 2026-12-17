{-# LANGUAGE RankNTypes #-}

{- |
Module      : Provider.ComposedSpec
Description : One store for the UTxO set, the trees and the transaction index
License     : Apache-2.0

What the provider promises of its one store, shown on generated chains
of Conway blocks delivered to the follower's own roll forward and roll
backward: a block is written whole or not at all, one rollback takes
back every part of it, one read answers from one point, every output
answered comes with a proof that verifies, and the transaction index
keeps what it promised. Each generated chain is run once and checked
after every block and every rollback against a model computed from the
generator's own choices.
-}
module Provider.ComposedSpec (spec) where

import CSMT.Hashes (Hash)
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedColumns (..)
    , EmbeddedStore (..)
    , MissingRollbackRecord (..)
    , embeddedFamilies
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Columns
    ( Columns (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.RollbackPoint
    ( EmbeddedInverse (..)
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( assetTreeOps
    , withRocksDBFamilies
    )
import ChainFollower.Backend
    ( Following (..)
    , Init (..)
    , Restoring (..)
    )
import ChainFollower.Rollbacks.Types (RollbackPoint (..))
import Control.Concurrent.Async (wait, withAsync)
import Control.Exception
    ( Exception
    , SomeException
    , throwIO
    , try
    )
import Control.Monad (forM, forM_, unless, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IORef
    ( IORef
    , atomicModifyIORef'
    , modifyIORef'
    , newIORef
    , readIORef
    , writeIORef
    )
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Database.KV.Database (Database (..), mkColumns)
import Database.KV.RocksDB (mkRocksDBDatabase)
import Database.KV.Transaction
    ( KV
    , RunTransaction (..)
    , Transaction
    , insert
    , newRunTransaction
    , query
    )
import Database.RocksDB qualified as RocksDB
import Lockness.Services.Archive.Extract (extractBlockFacts)
import Lockness.Services.Archive.Types
    ( BlockFacts
    , BlockPoint (..)
    , TxId (..)
    )
import Lockness.Services.Provider.Follower (ChainStore (..))
import Lockness.Services.Provider.Store
import Lockness.Services.Provider.TransactionColumns
    ( TransactionCols
    , TransactionInverse (..)
    , transactionFamilies
    )
import Lockness.Services.Provider.Transactions
    ( TransactionEntry (..)
    )
import Lockness.Services.Provider.Trees
    ( AddressReads (..)
    , AddressTreeNotBuilt (..)
    , ProvenOutput (..)
    , seedGenesis
    , treesBackend
    , verifyOutput
    , withTreesStore
    )
import Provider.Blocks
import Provider.Chain
import Provider.Driver
import Provider.Harness
import Provider.Wire (blake2b, bodyOf)
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

-- | The generated chains every case below runs, the same in every run.
corpus :: [Script]
corpus = [unGen genScript (mkQCGen i) 30 | i <- [1 .. 40]]

spec :: Spec
spec = do
    template <- runIO loadTemplate
    describe "one store under generated chains of blocks" $ do
        it "the generated chains reach every case the checks rest on" $
            nonVacuity template
        chainCases template
    oneBatch template
    oneRollback template
    samePoint template
    proofs template
    indexWhileRestoring template
    decodeFailures template
    genesisOutputs template

nonVacuity :: HeaderTemplate -> Expectation
nonVacuity template = do
    let total f = sum (f . reached template <$> corpus)
        short =
            [ (name, total f, wanted)
            | (name, wanted, f) <- thresholds
            , total f < wanted
            ]
    -- each entry: the case, how often the chains reach it, the floor
    short `shouldBe` []
  where
    thresholds :: [(String, Int, Reached -> Int)]
    thresholds =
        [ ("blocks", 200, rcBlocks)
        , ("empty blocks", 20, rcEmptyBlocks)
        ,
            ( "invalid transactions taking collateral"
            , 20
            , rcInvalidWithCollateral
            )
        , ("collateral returns", 10, rcCollateralReturns)
        ,
            ( "spends of an output created in the same block"
            , 5
            , rcSpendsSameBlock
            )
        , ("outputs holding assets", 50, rcAssetOutputs)
        , ("rollbacks", 40, rcRollbacks)
        , ("rollbacks of two or more blocks", 10, rcDeepRollbacks)
        , ("forks after a rollback", 10, rcForks)
        , ("blocks applied again", 10, rcReapplied)
        , ("restored blocks", 30, rcRestored)
        , ("addresses holding several outputs", 100, rcSharedAddress)
        ]

-- Checks over every generated chain ------------------------------------

data Invariant
    = OneRollback
    | UtxoAsModel
    | RootsAsReference
    | AddressProofVerifies
    | TxFoundAfterApply
    | TxBytesHashToId
    | TxAbsentAfterRollback
    | TxFoundAfterReapply
    | UnknownIdNotFound
    | ValidityFlagKept
    | InverseForEveryBlock
    | PointNamed
    deriving stock (Eq, Show, Enum, Bounded)

data Violation = Violation
    { vInvariant :: Invariant
    , vDetail :: String
    }

chainCases :: HeaderTemplate -> Spec
chainCases template =
    beforeAll
        (concat <$> mapM (runCorpusScript template) (zip [1 ..] corpus))
        $ do
            let holds name invariant =
                    it name $ \violations -> do
                        let mine =
                                [ vDetail v
                                | v <- violations
                                , vInvariant v == invariant
                                ]
                        unless (null mine) $
                            expectationFailure (unlines (take 5 mine))
            holds
                "one-rollback: after a rollback every column, both roots, the tip and the rollback records are as they were when the target was the tip"
                OneRollback
            holds
                "utxo-as-model: the UTxO set holds exactly the unspent outputs of the chain"
                UtxoAsModel
            holds
                "roots-as-reference: once following, the address root and the asset root are those of the chain's unspent outputs"
                RootsAsReference
            holds
                "address-proof-verifies: an address answers its outputs and no others, each with a proof against the root of the same read"
                AddressProofVerifies
            holds
                "tx-found-after-apply: an applied transaction is found with its block and position"
                TxFoundAfterApply
            holds
                "tx-bytes-hash-to-id: the bytes returned are the carried transaction and their body hashes to the identifier"
                TxBytesHashToId
            holds
                "tx-absent-after-rollback: a rolled back transaction is not found and the prefix that survives still is"
                TxAbsentAfterRollback
            holds
                "tx-found-after-reapply: a block applied again is found again with the same block, position, validity and bytes"
                TxFoundAfterReapply
            holds
                "unknown-id-not-found: an identifier that was never applied reads as not found"
                UnknownIdNotFound
            holds
                "validity-flag-kept: a transaction marked invalid is stored and returned as invalid"
                ValidityFlagKept
            holds
                "inverse-for-every-block: every followed block, empty ones included, records the inverse that removes exactly its entries"
                InverseForEveryBlock
            holds
                "same-point-reads: the point a read names is the tip of the chain"
                PointNamed

unknownId :: TxId
unknownId = TxId (blake2b "nobody applied this")

unusedAddress :: Int
unusedAddress = 99

runCorpusScript :: HeaderTemplate -> (Int, Script) -> IO [Violation]
runCorpusScript template (index, script) =
    withFreshStore $ \store -> do
        driver <- newDriver (providerChain store)
        rollBackToOrigin driver
        found <- newIORef []
        saved <- newIORef Map.empty
        previous <- newIORef Nothing
        let Expanded events ids = expand template emptyModel script
        outcome <- try $ forM_ (zip [1 :: Int ..] events) $ \(n, (event, model)) -> do
            runEvent driver event
            let report invariant detail =
                    modifyIORef' found
                        . (:)
                        $ Violation invariant
                        $ "chain "
                            <> show index
                            <> ", event "
                            <> show n
                            <> ": "
                            <> detail
            checkEvent store saved previous report ids event model
        case outcome of
            Left (e :: SomeException) ->
                pure
                    [ Violation
                        invariant
                        ("chain " <> show index <> " stopped: " <> show e)
                    | invariant <- [minBound .. maxBound]
                    ]
            Right () -> reverse <$> readIORef found

checkEvent
    :: ProviderStore
    -> IORef (Map ByteString StoreState)
    -> IORef (Maybe StoreState)
    -> (Invariant -> String -> IO ())
    -> [TxId]
    -> Event
    -> Model
    -> IO ()
checkEvent store saved previous report ids event model = do
    state <- readState store
    earlier <- readIORef previous
    writeIORef previous (Just state)
    applied <- readIORef saved
    let following = case event of
            Applied restored _ -> not restored
            RolledBack{} -> True
        utxo =
            sort
                [ (BL.fromStrict r, BL.fromStrict (uBytes u))
                | (r, u) <- Map.toList (mUnspent model)
                ]
    unless (sort (ssUtxo state) == utxo) $
        report UtxoAsModel "the UTxO column differs from the model"
    reference <- referenceRoots model
    when following $
        unless ((ssAddressRoot state, ssAssetRoot state) == reference) $
            report RootsAsReference $
                "roots "
                    <> show (ssAddressRoot state, ssAssetRoot state)
                    <> " but the model's are "
                    <> show reference
    case event of
        Applied False built -> do
            modifyIORef' saved (Map.insert (btHash built) state)
            checkInverse report state built
        Applied True _ -> pure ()
        RolledBack target _ -> do
            let atTarget = Map.lookup (btHash target) applied
            when (earlier == Just state) $
                report OneRollback "the rollback changed nothing"
            unless (atTarget == Just state) $
                report OneRollback $
                    "the store differs from what it held at the target: "
                        <> maybe "no state saved" (differences state) atTarget
    let blame = case event of
            RolledBack{} -> TxAbsentAfterRollback
            Applied _ built
                | Map.member (btHash built) applied -> TxFoundAfterReapply
                | otherwise -> TxFoundAfterApply
    checkTransactions store report ids blame model
    checkAddresses store report following (fst reference) model

differences :: StoreState -> StoreState -> String
differences a b =
    unwords $
        ["locations" | ssLocations a /= ssLocations b]
            <> ["bytes" | ssBytes a /= ssBytes b]
            <> ["utxo" | ssUtxo a /= ssUtxo b]
            <> ["address-root" | ssAddressRoot a /= ssAddressRoot b]
            <> ["asset-root" | ssAssetRoot a /= ssAssetRoot b]
            <> ["tip" | ssTip a /= ssTip b]
            <> ["head" | ssHead a /= ssHead b]
            <> ["records" | ssRecords a /= ssRecords b]

checkInverse
    :: (Invariant -> String -> IO ())
    -> StoreState
    -> Built
    -> IO ()
checkInverse report state built =
    case reverse (ssRecords state) of
        ((_, RollbackPoint{rpInverses = [inverse]}) : _)
            | inverseTxIds (inverseCaller inverse) == carried -> pure ()
        _ ->
            report InverseForEveryBlock $
                "the tip record does not invert the "
                    <> show (length carried)
                    <> " transactions of the block"
  where
    carried = [TxId i | (i, _, _) <- btCarried built]

checkTransactions
    :: ProviderStore
    -> (Invariant -> String -> IO ())
    -> [TxId]
    -> Invariant
    -> Model
    -> IO ()
checkTransactions store report ids blame model = do
    answered <-
        snTransactions
            <$> readSnapshot store (addressBytes 0) (unknownId : ids)
    unless (map fst answered == unknownId : ids) $
        report blame "not every identifier was answered"
    when (not (Map.null (mTxs model)) && all (isNothing . snd) answered) $
        report
            UnknownIdNotFound
            "nothing at all is found, so a miss says nothing"
    forM_ answered $ \(identifier, entry) -> do
        let expected = Map.lookup (unTxId identifier) (mTxs model)
        when (identifier == unknownId && isJust entry) $
            report UnknownIdNotFound "an unknown identifier was found"
        forM_ entry $ \e ->
            unless (blake2b (bodyOf (teBytes e)) == unTxId identifier) $
                report TxBytesHashToId "the body does not hash to its identifier"
        forM_ expected $ \_ ->
            unless
                ( fmap (blake2b . bodyOf . teBytes) entry
                    == Just (unTxId identifier)
                )
                $ report TxBytesHashToId "an applied transaction has no bytes"
        unless (entry == expected) $ do
            let detail =
                    "answered "
                        <> show entry
                        <> " but the chain says "
                        <> show expected
            report blame detail
            when (fmap teValid expected == Just False) $
                report ValidityFlagKept detail

checkAddresses
    :: ProviderStore
    -> (Invariant -> String -> IO ())
    -> Bool
    -> Maybe Hash
    -> Model
    -> IO ()
checkAddresses store report following expectedRoot model = do
    point <- snPoint <$> readSnapshot store (addressBytes 0) []
    unless (point == mPoint model) $
        report PointNamed $
            "a read names "
                <> show point
                <> ", the chain is at "
                <> show (mPoint model)
    forM_ (unusedAddress : addresses) $ \a -> do
        let bytes = addressBytes a
        answer <- snAddress <$> readSnapshot store bytes []
        case answer of
            Left AddressTreeNotBuilt ->
                when following $
                    report AddressProofVerifies "refused while following"
            Right AddressReads{arRoot, arOutputs} -> do
                unless following $
                    report
                        AddressProofVerifies
                        "answered before the tree was built"
                let answered =
                        sort [(poReference o, poBytes o) | o <- arOutputs]
                unless (answered == sort (unspentAt a model)) $
                    report AddressProofVerifies $
                        "address "
                            <> show a
                            <> " answered "
                            <> show (length answered)
                            <> " outputs, the chain holds "
                            <> show (length (unspentAt a model))
                unless (arRoot == expectedRoot) $
                    report AddressProofVerifies "the answer's root is wrong"
                forM_ arOutputs $ \o ->
                    unless (verifyOutput bytes arRoot o) $
                        report AddressProofVerifies "a proof does not verify"

-- A block is written whole or not at all --------------------------------

data Injected = Injected
    deriving stock (Eq, Show)

instance Exception Injected

boom :: (MonadIO m) => IORef Bool -> m ()
boom armed = liftIO $ do
    now <- readIORef armed
    when now (throwIO Injected)

-- | The caller's backend, failing after it has written a followed block.
failingCaller
    :: (MonadIO txm)
    => IORef Bool
    -> Init IO txm facts inverse ()
    -> Init IO txm facts inverse ()
failingCaller armed (Init begin) = Init (restoring <$> begin)
  where
    restoring r =
        Restoring
            { restore = fmap restoring . restore r
            , toFollowing = following <$> toFollowing r
            }
    following f =
        Following
            { follow = \facts -> do
                (inverse, meta, next) <- follow f facts
                boom armed
                pure (inverse, meta, following next)
            , toRestoring = restoring <$> toRestoring f
            , applyInverse = applyInverse f
            }

-- | The trees' operations, failing after the asset tree has been written.
failingAssets
    :: (MonadIO m)
    => IORef Bool
    -> AssetTreeOps m key value hash
    -> AssetTreeOps m key value hash
failingAssets armed operations =
    operations
        { assetTreeInsert = \key value -> do
            assetTreeInsert operations key value
            boom armed
        }

failingChain
    :: IORef Bool
    -> IORef Bool
    -> ProviderStore
    -> ChainStore TransactionCols TransactionInverse BlockFacts
failingChain inCaller inTrees store =
    ChainStore
        { csStore = store
        , csBackend =
            treesBackend
                store
                (failingAssets inTrees assetTreeOps)
                (failingCaller inCaller transactionsBackend)
        , csPayload = extractBlockFacts
        }

{- | The chain the whole-block and same-point cases start from: one block
restored, two followed, and the block that comes next, which changes
every part of the store.
-}
data Prepared = Prepared
    { prBefore :: [(Event, Model)]
    , prTip :: Built
    , prTipModel :: Model
    , prNext :: Built
    , prNextModel :: Model
    }

prepared :: HeaderTemplate -> Prepared
prepared template =
    Prepared events tip model next nextModel
  where
    opening =
        [ TxSeed [] [OutputSeed 0 Nothing, OutputSeed 1 (Just 0)] True 0 Nothing
        , TxSeed
            []
            [OutputSeed 0 (Just 1), OutputSeed 2 Nothing, OutputSeed 0 Nothing]
            True
            0
            Nothing
        ]
    script =
        Script
            1
            [ Apply opening
            , Apply [TxSeed [0] [OutputSeed 0 Nothing] True 0 Nothing]
            , Apply [TxSeed [1] [OutputSeed 1 (Just 1)] True 0 Nothing]
            ]
    Expanded events _ = expand template emptyModel script
    (tip, model) = case reverse events of
        ((Applied _ b, m) : _) -> (b, m)
        _ -> error "prepared: the script ends with a block"
    (next, nextModel) =
        nextBlock
            template
            (btNumber tip + 1)
            (btSlot tip + 1)
            (Just (btHash tip))
            100000
            [ TxSeed
                [0, 1]
                [OutputSeed 0 (Just 0), OutputSeed 2 (Just 1)]
                True
                0
                Nothing
            , TxSeed [] [OutputSeed 1 Nothing] False 1 (Just (OutputSeed 2 Nothing))
            ]
            model

oneBatch :: HeaderTemplate -> Spec
oneBatch template = describe "a block that fails part way" $ do
    let chain = prepared template
        check partName pick =
            it
                ( "one-batch-per-block: a failure in "
                    <> partName
                    <> " leaves every column as before, and applying the block again gives the same store"
                )
                $ do
                    (untouched, retried) <- withFreshStore $ \store -> do
                        inCaller <- newIORef False
                        inTrees <- newIORef False
                        driver <-
                            newDriver (failingChain inCaller inTrees store)
                        mapM_ (runEvent driver . fst) (prBefore chain)
                        start <- readState store
                        let armed = pick (inCaller, inTrees)
                        writeIORef armed True
                        followBlock driver (prNext chain)
                            `shouldThrow` (== Injected)
                        readState store `shouldReturn` start
                        writeIORef armed False
                        followBlock driver (prNext chain)
                        (start,) <$> readState store
                    (cleanBefore, cleanAfter) <- withFreshStore $ \store -> do
                        driver <- newDriver (providerChain store)
                        mapM_ (runEvent driver . fst) (prBefore chain)
                        start <- readState store
                        followBlock driver (prNext chain)
                        (start,) <$> readState store
                    untouched `shouldBe` cleanBefore
                    retried `shouldBe` cleanAfter
                    -- the block changes every part of the store
                    let differ field =
                            field cleanBefore /= field cleanAfter
                    [ differ ssLocations
                        , differ ssBytes
                        , differ ssUtxo
                        , differ ssAddressRoot
                        , differ ssAssetRoot
                        , differ ssTip
                        , differ ssHead
                        , differ ssRecords
                        ]
                        `shouldBe` replicate 8 True
    check "the transaction columns' part, after its writes" fst
    check "the trees' part" snd

-- One rollback ----------------------------------------------------------

oneRollback :: HeaderTemplate -> Spec
oneRollback template = describe "rollback records" $ do
    let chain = prepared template
    it
        "one-rollback: a rollback across a missing record is refused and takes nothing back"
        $ withFreshStore
        $ \store -> do
            driver <- newDriver (providerChain store)
            mapM_ (runEvent driver . fst) (prBefore chain)
            let tip = prTip chain
                -- built on a block that was never delivered
                (orphan, _) =
                    nextBlock
                        template
                        (btNumber tip + 2)
                        (btSlot tip + 2)
                        (Just (btHash (prNext chain)))
                        200000
                        []
                        (prTipModel chain)
            followBlock driver orphan
            start <- readState store
            rollBackTo driver tip `shouldThrow` (== MissingRollbackRecord)
            readState store `shouldReturn` start

-- One read, one point ---------------------------------------------------

{- | A database that runs an action just before its n-th read of a value or
opening of an iterator.
-}
data Hook = Hook
    { hookCount :: IORef Int
    , hookAt :: IORef (Maybe (Int, IO ()))
    }

newHook :: IO Hook
newHook = Hook <$> newIORef 0 <*> newIORef Nothing

tick :: Hook -> IO ()
tick Hook{hookCount, hookAt} = do
    n <- atomicModifyIORef' hookCount (\k -> (k + 1, k + 1))
    planned <- readIORef hookAt
    forM_ planned $ \(at, action) ->
        when (n == at) $ do
            writeIORef hookAt Nothing
            action

hooked :: Hook -> Database IO cf t op -> Database IO cf t op
hooked hook db@Database{valueAt, newIterator, withSnapshot} =
    db
        { valueAt = \cf key -> tick hook >> valueAt cf key
        , newIterator = \cf -> tick hook >> newIterator cf
        , withSnapshot = \action -> withSnapshot (action . hooked hook)
        }

-- | Run the action and count the database accesses it made.
counting :: Hook -> IO a -> IO (Int, a)
counting Hook{hookCount} action = do
    writeIORef hookCount 0
    result <- action
    n <- readIORef hookCount
    pure (n, result)

{- | Run the read with the write made just before its n-th access. The
write runs on its own thread and must commit while the read is open: a
writer made to wait for the reader fails here and does not hang.
-}
writingDuring :: Hook -> Int -> IO () -> IO a -> IO a
writingDuring Hook{hookCount, hookAt} at write action = do
    writeIORef hookCount 0
    writeIORef hookAt (Just (at, bounded))
    result <- action
    left <- readIORef hookAt
    when (isJust left) $ fail "the read never reached the write"
    pure result
  where
    bounded =
        withAsync write $ \writer ->
            timeout 10000000 (wait writer)
                >>= maybe
                    (fail "the write did not commit while the read was open")
                    pure

{- | The answer is the model's: its point with the slot, the outputs of the
address with the root of the model's tree and proofs that verify against
it, and every identifier as the model has it.
-}
answersFrom :: Model -> [TxId] -> Snapshot -> Expectation
answersFrom model identifiers snapshot = do
    snPoint snapshot `shouldBe` mPoint model
    (modelRoot, _) <- referenceAnswer model 0
    case snAddress snapshot of
        Left refusal -> expectationFailure (show refusal)
        Right (AddressReads top outputs) -> do
            top `shouldBe` modelRoot
            sort [(poReference o, poBytes o) | o <- outputs]
                `shouldBe` sort (unspentAt 0 model)
            map (verifyOutput (addressBytes 0) top) outputs
                `shouldBe` map (const True) outputs
    snTransactions snapshot
        `shouldBe` [ (i, Map.lookup (unTxId i) (mTxs model))
                   | i <- identifiers
                   ]

{- | A read made while the chain moved answers, in every part, what the
read at its start answered, and that is the model's.
-}
heldThrough :: Model -> [TxId] -> Snapshot -> Snapshot -> Expectation
heldThrough model identifiers start during = do
    during `shouldBe` start
    answersFrom model identifiers during

-- | The answer a store holding exactly the model would give.
answerOf :: Model -> [TxId] -> IO Snapshot
answerOf model identifiers = do
    (top, outputs) <- referenceAnswer model 0
    pure
        Snapshot
            { snPoint = mPoint model
            , snAddress = Right (AddressReads top outputs)
            , snTransactions =
                [ (i, Map.lookup (unTxId i) (mTxs model))
                | i <- identifiers
                ]
            }

samePoint :: HeaderTemplate -> Spec
samePoint template = describe "one read while the chain moves" $ do
    let chain = prepared template
        identifiers =
            [ TxId i
            | b <- [prTip chain, prNext chain]
            , (i, _, _) <- btCarried b
            ]
        withHooked action =
            withSystemTempDirectory "provider-hooked" $ \directory -> do
                hook <- newHook
                withTreesStore providerColumns (hooked hook) directory $
                    \store -> do
                        driver <- newDriver (providerChain store)
                        mapM_ (runEvent driver . fst) (prBefore chain)
                        action hook store driver
        answer store = readSnapshot store (addressBytes 0) identifiers
        atTip = answersFrom (prTipModel chain) identifiers
        atNext = answersFrom (prNextModel chain) identifiers
        duringAtTip = heldThrough (prTipModel chain) identifiers
        duringAtNext = heldThrough (prNextModel chain) identifiers
    it
        "same-point-reads: a block committed at any moment of a read is not in its answer"
        $ withHooked
        $ \hook store driver -> do
            (accesses, start) <- counting hook (answer store)
            atTip start
            accesses `shouldSatisfy` (>= 6)
            forM_ [1 .. accesses] $ \at -> do
                during <-
                    writingDuring
                        hook
                        at
                        (followBlock driver (prNext chain))
                        (answer store)
                duringAtTip start during
                answer store >>= atNext
                rollBackTo driver (prTip chain)
    it
        "same-point-reads: a rollback committed at any moment of a read is not in its answer"
        $ withHooked
        $ \hook store driver -> do
            followBlock driver (prNext chain)
            (accesses, start) <- counting hook (answer store)
            atNext start
            accesses `shouldSatisfy` (>= 6)
            forM_ [1 .. accesses] $ \at -> do
                during <-
                    writingDuring
                        hook
                        at
                        (rollBackTo driver (prTip chain))
                        (answer store)
                duringAtNext start during
                answer store >>= atTip
                followBlock driver (prNext chain)
    it
        "same-point-reads: the check refuses a read naming the new block's slot over the old block's data"
        $ do
            start <- answerOf (prTipModel chain) identifiers
            duringAtTip start start
            let newSlot point =
                    point{bpSlot = btSlot (prNext chain)}
                mixed = start{snPoint = newSlot <$> snPoint start}
            mixed `shouldNotBe` start
            duringAtTip start mixed `shouldThrow` anyException
    it
        "same-point-reads: the check refuses a root of another tree even with proofs that verify against it"
        $ do
            start <- answerOf (prTipModel chain) identifiers
            -- the same outputs at the address, proven in a tree that
            -- holds no other address
            let alone =
                    (prTipModel chain)
                        { mUnspent =
                            Map.filter
                                ((== 0) . uAddress)
                                (mUnspent (prTipModel chain))
                        }
            (otherTop, otherOutputs) <- referenceAnswer alone 0
            map (verifyOutput (addressBytes 0) otherTop) otherOutputs
                `shouldBe` map (const True) otherOutputs
            let mixed =
                    start
                        { snAddress =
                            Right (AddressReads otherTop otherOutputs)
                        }
            mixed `shouldNotBe` start
            duringAtTip start mixed `shouldThrow` anyException
    it
        "same-point-reads: two separate reads do see the block committed between them"
        $ withHooked
        $ \_ store driver -> do
            first <- snPoint <$> answer store
            followBlock driver (prNext chain)
            second <- snPoint <$> answer store
            (first, second) `shouldSatisfy` uncurry (/=)

-- Proofs ----------------------------------------------------------------

proofs :: HeaderTemplate -> Spec
proofs template = describe "proofs of the outputs at an address" $ do
    let chain = prepared template
        follower action =
            withFreshStore $ \store -> do
                driver <- newDriver (providerChain store)
                mapM_ (runEvent driver . fst) (prBefore chain)
                action store driver
        at a store = do
            answer <- snAddress <$> readSnapshot store (addressBytes a) []
            case answer of
                Right addressAnswer -> pure addressAnswer
                Left refusal -> fail (show refusal)
    it
        "address-proof-verifies: several outputs at one address, one address apart, and an address with none"
        $ follower
        $ \store _ -> do
            forM_ [0, 1, unusedAddress] $ \a -> do
                AddressReads root outputs <- at a store
                sort [(poReference o, poBytes o) | o <- outputs]
                    `shouldBe` sort (unspentAt a (prTipModel chain))
                forM_ outputs $ \o ->
                    verifyOutput (addressBytes a) root o `shouldBe` True
            length (unspentAt 0 (prTipModel chain)) `shouldSatisfy` (> 1)
            unspentAt 1 (prTipModel chain) `shouldNotBe` []
    it
        "tampered-proof-fails: a proof does not verify for another address, reference, output or root, and a missing proof or root is refused"
        $ follower
        $ \store _ -> do
            (top, outputs) <- referenceAnswer (prTipModel chain) 0
            (later, _) <- referenceAnswer (prNextModel chain) 0
            later `shouldNotBe` top
            -- on proofs built from the model alone, then on the answer
            refusesTampering top later outputs
            AddressReads answeredTop answered <- at 0 store
            refusesTampering answeredTop later answered
    it
        "address-proof-verifies: an output whose stored bytes no longer match the tree is an error, not an answer"
        $ follower
        $ \store _ -> do
            (reference, _) <- case unspentAt 0 (prTipModel chain) of
                (x : _) -> pure x
                [] -> fail "the address holds nothing"
            storeWrite store $
                insert
                    (InUtxo KVCol)
                    (BL.fromStrict reference)
                    (BL.fromStrict (outputAt 0 7 Nothing))
            answered <- try (at 0 store)
            case answered of
                Left (_ :: SomeException) -> pure ()
                Right r ->
                    expectationFailure ("answered " <> show r)

{- | The first output verifies, and stops verifying when any one thing it
is checked against is changed or missing.
-}
refusesTampering
    :: Maybe Hash -> Maybe Hash -> [ProvenOutput] -> Expectation
refusesTampering top otherTop = \case
    (one : other : _) -> do
        verifyOutput (addressBytes 0) top one `shouldBe` True
        verifyOutput (addressBytes 1) top one `shouldBe` False
        verifyOutput
            (addressBytes 0)
            top
            one{poReference = poReference other}
            `shouldBe` False
        verifyOutput
            (addressBytes 0)
            top
            one{poBytes = outputAt 0 2000001 Nothing}
            `shouldBe` False
        verifyOutput (addressBytes 0) otherTop one `shouldBe` False
        verifyOutput (addressBytes 0) top one{poProof = Nothing}
            `shouldBe` False
        verifyOutput (addressBytes 0) Nothing one `shouldBe` False
    _ -> expectationFailure "the address holds fewer than two outputs"

-- The index while restoring ---------------------------------------------

indexWhileRestoring :: HeaderTemplate -> Spec
indexWhileRestoring template = describe "blocks applied while restoring" $ do
    let chain = prepared template
    it
        "tx-index-complete: transactions of restored blocks are found, and no address is answered before the tree is built"
        $ withFreshStore
        $ \store -> do
            driver <- newDriver (providerChain store)
            rollBackToOrigin driver
            let (restored, model) = case prBefore chain of
                    ((Applied True b, m) : _) -> (b, m)
                    _ -> error "the prepared chain starts restored"
            restoreBlock driver restored
            snapshot <-
                readSnapshot
                    store
                    (addressBytes 0)
                    [TxId i | (i, _, _) <- btCarried restored]
            btCarried restored `shouldSatisfy` (not . null)
            forM_ (snTransactions snapshot) $ \(identifier, entry) ->
                entry `shouldBe` Map.lookup (unTxId identifier) (mTxs model)
            fmap bpHash (snPoint snapshot) `shouldBe` Just (btHash restored)
            snAddress snapshot `shouldBe` Left AddressTreeNotBuilt
    it
        "one-rollback: while restoring, a rollback that would take back a block is refused"
        $ withFreshStore
        $ \store -> do
            driver <- newDriver (providerChain store)
            forM_ (take 1 (prBefore chain)) (runEvent driver . fst)
            start <- readState store
            rollBackToOrigin driver `shouldThrow` anyException
            readState store `shouldReturn` start

-- Stored values that cannot be read -------------------------------------

{- | Run a transaction on the transaction columns of a closed store,
without their codecs. They are the families just before the two of the
rollback records.
-}
underStore
    :: FilePath
    -> (forall cf op. Transaction IO cf Raw op a)
    -> IO a
underStore directory damage =
    withRocksDBFamilies
        directory
        (embeddedFamilies (fst <$> transactionFamilies))
        $ \db -> do
            let families = RocksDB.columnFamilies db
                own = length transactionFamilies
                callers =
                    take own (drop (length families - own - 2) families)
            raw <-
                newRunTransaction
                    (mkRocksDBDatabase db (mkColumns callers rawCodecs))
            runTransaction raw damage

decodeFailures :: HeaderTemplate -> Spec
decodeFailures template = describe "stored values that cannot be read" $ do
    let chain = prepared template
        identifiers =
            [ TxId i
            | (Applied _ b, _) <- prBefore chain
            , (i, _, _) <- btCarried b
            ]
        broken
            :: String
            -> Raw (KV ByteString ByteString)
            -> (forall cf op. Transaction IO cf Raw op ())
            -> Spec
        broken name column damage =
            it
                ( "no-absence-from-decode-failure: "
                    <> name
                    <> " is an error of the one read, not a missing transaction"
                )
                $ withSystemTempDirectory "provider-broken"
                $ \directory -> do
                    let readEach store =
                            forM identifiers $ \i ->
                                try
                                    ( readSnapshot
                                        store
                                        (addressBytes 0)
                                        [i]
                                    )
                        found =
                            either
                                (\(_ :: SomeException) -> Nothing)
                                (Just . map (isJust . snd) . snTransactions)
                    whole <- withStoreAt directory $ \store -> do
                        driver <- newDriver (providerChain store)
                        mapM_ (runEvent driver . fst) (prBefore chain)
                        map found <$> readEach store
                    held <- underStore directory $ do
                        value <- query column target
                        damage
                        pure value
                    outcomes <-
                        withStoreAt directory $
                            fmap (map found) . readEach
                    -- exactly the damaged identifier fails, the rest
                    -- are still found
                    outcomes
                        `shouldBe` (Nothing : drop 1 (Just [True] <$ identifiers))
                    -- and before the damage all were found, with the
                    -- damaged column holding the entry
                    whole `shouldBe` (Just [True] <$ identifiers)
                    held `shouldSatisfy` isJust
        -- one identifier among several
        target = BS.concat [unTxId i | i <- take 1 identifiers]
    broken "a location that cannot be decoded" RawLocation $
        plant RawLocation target (BS.pack [1])
    broken "a location whose transaction bytes are gone" RawBytes $
        remove RawBytes target
    broken "transaction bytes whose location is gone" RawLocation $
        remove RawLocation target

-- Genesis outputs -------------------------------------------------------

genesisOutputs :: HeaderTemplate -> Spec
genesisOutputs template = describe "outputs the genesis files create" $ do
    let outputs =
            [ ( referenceBytes (blake2b "genesis") n
              , Unspent 0 (outputAt 0 (1000000 + fromIntegral n) Nothing) Nothing
              )
            | n <- [0, 1]
            ]
        seeds =
            [ (BL.fromStrict r, BL.fromStrict (uBytes u))
            | (r, u) <- outputs
            ]
        model = seededModel outputs
        (first, firstModel) =
            nextBlock template 0 1 Nothing 1 [] model
        (spending, spendingModel) =
            nextBlock
                template
                1
                2
                (Just (btHash first))
                100
                [TxSeed [0] [OutputSeed 1 Nothing] True 0 Nothing]
                firstModel
        answeredAt store = do
            answer <- snAddress <$> readSnapshot store (addressBytes 0) []
            case answer of
                Left refusal -> fail (show refusal)
                Right (AddressReads root found) -> do
                    forM_ found $ \o ->
                        verifyOutput (addressBytes 0) root o `shouldBe` True
                    pure (sort [(poReference o, poBytes o) | o <- found])
    it
        "a seeded output is spent by a block, comes back with its proof on rollback, and a reopened store is not seeded again"
        $ withSystemTempDirectory "provider-seeded"
        $ \directory -> do
            withStoreAt directory $ \store -> do
                seedGenesis store seeds
                driver <- newDriver (providerChain store)
                followBlock driver first
                answeredAt store `shouldReturn` sort (unspentAt 0 model)
                reference <- referenceRoots model
                state <- readState store
                (ssAddressRoot state, ssAssetRoot state) `shouldBe` reference
                followBlock driver spending
                answeredAt store
                    `shouldReturn` sort (unspentAt 0 spendingModel)
                length (unspentAt 0 spendingModel) `shouldBe` 1
                rollBackTo driver first
                answeredAt store `shouldReturn` sort (unspentAt 0 model)
                followBlock driver spending
            withStoreAt directory $ \store -> do
                start <- readState store
                seedGenesis store seeds
                readState store `shouldReturn` start
                answeredAt store
                    `shouldReturn` sort (unspentAt 0 spendingModel)
    it
        "a store that was not seeded refuses the block that spends a genesis output"
        $ withFreshStore
        $ \store -> do
            driver <- newDriver (providerChain store)
            followBlock driver first
            followBlock driver spending `shouldThrow` anyException
    it
        "a store that already holds blocks is not followed from the origin again"
        $ withSystemTempDirectory "provider-again"
        $ \directory -> do
            withStoreAt directory $ \store -> do
                driver <- newDriver (providerChain store)
                followBlock driver first
            withStoreAt directory $ \store ->
                newDriver (providerChain store)
                    `shouldThrow` anyException
