{- |
Module      : Provider.TransactionsSpec
Description : The transactions-by-identifier index against what blocks say
License     : Apache-2.0

Three kinds of evidence: generated chains of blocks with rollbacks,
checked against a pure model, one property for each invariant; the real
blocks of every era the fixtures hold (Byron to Conway), checked against an independent
reading of their bytes; and stored values the codecs refuse, which must
raise an error and never read as a transaction that is not there.
-}
module Provider.TransactionsSpec (spec) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as BC
import Data.List (nub)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Word (Word64)
import Lockness.Services.Archive.Extract (extractBlockFacts)
import Lockness.Services.Archive.Node (decodeBlock)
import Lockness.Services.Archive.Types
    ( BlockFacts
    , BlockPoint (..)
    , TxId (..)
    )
import Lockness.Services.Provider.TransactionColumns
    ( TransactionInverse (..)
    )
import Lockness.Services.Provider.Transactions
    ( TransactionEntry (..)
    , applyTransactions
    , transactionById
    , undoTransactions
    )
import Provider.Harness
import Provider.Model
import Provider.Wire
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Test.Hspec
import Test.QuickCheck
    ( Property
    , checkCoverage
    , counterexample
    , cover
    , forAll
    , forAllShrink
    , ioProperty
    , withMaxSuccess
    )

spec :: Spec
spec = do
    generatedChains
    onDisk
    realBlocks
    undecodableValues

-- Generated chains -----------------------------------------------------

-- | A property about one invariant over generated scripts on a database in memory.
about :: Invariant -> Property
about invariant =
    checkCoverage $
        forAllShrink genScript shrinkScript $ \script ->
            foldr
                (\(label, holds, percent) -> cover (fromIntegral percent) holds label)
                ( ioProperty $ do
                    violations <- withMemory (`runScript` script)
                    let mine = [v | v <- violations, vInvariant v == invariant]
                    pure $
                        counterexample
                            (unlines (vDetail <$> take 5 mine))
                            (null mine)
                )
                (classes script)

generatedChains :: Spec
generatedChains = describe "generated chains of blocks" $ do
    it
        "tx-found-after-apply: an applied transaction is found with its block and position until a rollback passes its block"
        $ about TxFoundAfterApply
    it
        "tx-bytes-hash-to-id: the bytes returned are the carried transaction and their body hashes to the identifier"
        $ about TxBytesHashToId
    it
        "tx-absent-after-rollback: a rolled back transaction is not found and the prefix that survives still is"
        $ about TxAbsentAfterRollback
    it
        "tx-found-after-reapply: a block applied again is found again with the same block, position, validity and bytes"
        $ about TxFoundAfterReapply
    it
        "unknown-id-not-found: an identifier that was never applied reads as not found, while other entries exist"
        $ about UnknownIdNotFound
    it
        "validity-flag-kept: a transaction marked invalid is stored and returned as invalid"
        $ about ValidityFlagKept
    it
        "inverse-for-every-block: every block, empty ones included, returns the inverse that removes exactly its entries"
        $ about InverseForEveryBlock

onDisk :: Spec
onDisk = describe "generated chains on a RocksDB database" $
    it "every invariant holds when the columns live in RocksDB" $
        withMaxSuccess 15 $
            forAll genScript $ \script ->
                ioProperty $ do
                    violations <- withDisk (\runner _ -> runScript runner script)
                    pure $
                        counterexample
                            (unlines (vDetail <$> take 5 violations))
                            (null violations)

-- Real blocks ----------------------------------------------------------

data Fixture = Fixture
    { fxName :: String
    , fxPoint :: BlockPoint
    , fxFacts :: BlockFacts
    , fxCarried :: [Carried]
    }

byronEpochSlots :: Word64
byronEpochSlots = 21600

loadFixtures :: IO [Fixture]
loadFixtures = do
    directory <-
        fromMaybe "test/fixtures" <$> lookupEnv "PROVIDER_FIXTURES"
    index <- BC.readFile (directory </> "blocks.tsv")
    mapM (loadOne directory) (drop 1 (BC.lines index))

loadOne :: FilePath -> ByteString -> IO Fixture
loadOne directory line = do
    let fields = BC.split '\t' line
        name = BC.unpack (fields !! 0)
        hexOf =
            either (error . ("fixture hash: " <>)) id
                . Base16.decode
                . (fields !!)
        point = BlockPoint (read (BC.unpack (fields !! 4))) (hexOf 5)
        path = directory </> "blocks" </> name <> ".bin"
    present <- doesFileExist path
    unless present (fail ("no fixture file " <> path))
    wire <- BS.readFile path
    block <- case decodeBlock byronEpochSlots wire of
        Right b -> pure b
        Left err -> fail ("fixture " <> name <> ": " <> err)
    pure
        (Fixture name point (extractBlockFacts block) (carriedFromWire wire))

expectedOf :: Fixture -> Carried -> TransactionEntry
expectedOf fx c =
    TransactionEntry (fxPoint fx) (cdPosition c) (cdValid c) (cdBytes c)

realBlocks :: Spec
realBlocks = describe "real blocks, Byron to Conway" $ do
    fixtures <- runIO loadFixtures
    it
        "the fixtures hold blocks of several eras with transactions, valid and invalid"
        $ do
            length fixtures `shouldSatisfy` (>= 20)
            length (filter (not . null . fxCarried) fixtures)
                `shouldSatisfy` (>= 15)
            let everyTx = concatMap fxCarried fixtures
            length everyTx `shouldSatisfy` (>= 50)
            length (filter (not . cdValid) everyTx) `shouldSatisfy` (>= 2)
            let ids = cdId <$> everyTx
            length (nub ids) `shouldBe` length ids
    forM_ fixtures $ \fx ->
        it
            ("finds, forgets and finds again the transactions of " <> fxName fx)
            $ withMemory
            $ \runner -> do
                inverse <- runIn runner (applyTransactions (fxFacts fx))
                inverseTxIds inverse
                    `shouldBe` (TxId . cdId <$> fxCarried fx)
                let everyFound = do
                        forM_ (fxCarried fx) $ \c -> do
                            found <- runIn runner (transactionById (TxId (cdId c)))
                            found `shouldBe` Just (expectedOf fx c)
                            forM_ found $ \e ->
                                blake2b (bodyOf (teBytes e)) `shouldBe` cdId c
                everyFound
                runIn runner (undoTransactions inverse)
                forM_ (fxCarried fx) $ \c ->
                    runIn runner (transactionById (TxId (cdId c)))
                        `shouldReturn` Nothing
                again <- runIn runner (applyTransactions (fxFacts fx))
                again `shouldBe` inverse
                everyFound
    it
        "holds every fixture block at once and gives each back on rollback, newest first"
        $ withMemory
        $ \runner -> do
            inverses <-
                mapM (\fx -> runIn runner (applyTransactions (fxFacts fx))) fixtures
            forM_ fixtures $ \fx ->
                forM_ (fxCarried fx) $ \c ->
                    runIn runner (transactionById (TxId (cdId c)))
                        `shouldReturn` Just (expectedOf fx c)
            let newestFirst = reverse (zip3 [0 :: Int ..] fixtures inverses)
            forM_ newestFirst $ \(k, fx, inverse) -> do
                runIn runner (undoTransactions inverse)
                forM_ (fxCarried fx) $ \c ->
                    runIn runner (transactionById (TxId (cdId c)))
                        `shouldReturn` Nothing
                forM_ (take k fixtures) $ \older ->
                    forM_ (fxCarried older) $ \c ->
                        runIn runner (transactionById (TxId (cdId c)))
                            `shouldReturn` Just (expectedOf older c)

-- Values the codecs refuse ----------------------------------------------

garbage :: [(String, ByteString)]
garbage =
    [ ("an empty value", BS.empty)
    , ("a single byte", BS.pack [1])
    , ("a value one byte too long", BS.replicate 46 0)
    ,
        ( "a value with a validity flag that is neither 0 nor 1"
        , BS.replicate 44 0 <> BS.pack [2]
        )
    ]

-- | What a lookup gave: an error, a miss or a transaction.
type Outcome = Either SomeException (Maybe TransactionEntry)

isError :: Outcome -> Bool
isError = either (const True) (const False)

isMiss :: Outcome -> Bool
isMiss = either (const False) isNothing

isFound :: Outcome -> Bool
isFound = either (const False) isJust

undecodableValues :: Spec
undecodableValues = describe "stored values that cannot be read" $ do
    let block =
            mkBlock
                1
                [ Seed (BS.pack [1]) (BS.pack [2]) True
                , Seed (BS.pack [3]) BS.empty True
                ]
        ids = txId <$> bkTxs block
        unknown = TxId (blake2b "nobody applied this")
        lookupAll runner = do
            carried <- mapM (\i -> try (runIn runner (transactionById i))) ids
            missing <- try (runIn runner (transactionById unknown))
            pure (carried, missing)
        oneBroken (carried, missing) = do
            length (filter isError carried) `shouldBe` 1
            length (filter isFound carried) `shouldBe` 1
            missing `shouldSatisfy` isMiss
    forM_ garbage $ \(label, value) ->
        it
            ( "no-absence-from-decode-failure: "
                <> label
                <> " is an error, not a missing transaction"
            )
            $ withDisk
            $ \runner raw -> do
                _ <- runIn runner (applyTransactions (blockFacts block))
                keys <- runRaw raw (rawKeys RawLocation)
                length keys `shouldBe` 2
                forM_ (take 1 keys) $ \key -> runRaw raw (plant RawLocation key value)
                lookupAll runner >>= oneBroken
    it
        "no-absence-from-decode-failure: a located transaction without its bytes is an error, not a missing transaction"
        $ withDisk
        $ \runner raw -> do
            _ <- runIn runner (applyTransactions (blockFacts block))
            stored <- runRaw raw (rawKeys RawBytes)
            length stored `shouldBe` 2
            forM_ (take 1 stored) $ \key -> runRaw raw (remove RawBytes key)
            lookupAll runner >>= oneBroken
    it
        "no-absence-from-decode-failure: the bytes of a transaction without its location are an error, not a missing transaction"
        $ withDisk
        $ \runner raw -> do
            _ <- runIn runner (applyTransactions (blockFacts block))
            located <- runRaw raw (rawKeys RawLocation)
            length located `shouldBe` 2
            forM_ (take 1 located) $ \key -> runRaw raw (remove RawLocation key)
            lookupAll runner >>= oneBroken
