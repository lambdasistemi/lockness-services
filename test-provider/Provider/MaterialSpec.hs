{- |
Module      : Provider.MaterialSpec
Description : The transactions of real blocks come back as their blocks carry them
License     : Apache-2.0

The real blocks of every era the fixtures hold are indexed as the
provider's store indexes them, and asked for through the provider. The
expected parts are cut from the block's own bytes by a reader that does
not decode, so a provider that decoded and encoded again would differ
on a block whose encoding is not the one the encoder writes.
-}
module Provider.MaterialSpec (spec) where

import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedColumns (..)
    , EmbeddedStore (..)
    )
import Control.Monad (forM_, void)
import Data.ByteString qualified as BS
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Database.KV.Transaction (mapColumns)
import Lockness.Seam.Objects
import Lockness.Services.Provider.Store (ProviderStore)
import Lockness.Services.Provider.Transactions (applyTransactions)
import Provider.Fixtures
import Provider.Rig
import Provider.Wire
import Test.Hspec

-- | Index the transactions of a block, as a followed block does.
index :: ProviderStore -> Fixture -> IO ()
index store fx =
    void $
        storeWrite
            store
            (mapColumns InCaller (applyTransactions (fxFacts fx)))

expectedMaterial :: Carried -> TxMaterial
expectedMaterial c =
    TxMaterial
        { txBody = TransactionBody (cdBody c)
        , txWitnesses = WitnessSet (cdWitnesses c)
        , txAuxiliary = AuxiliaryData <$> cdAuxiliary c
        , txValid = cdValid c
        }

spec :: Spec
spec = describe "transactions of real blocks, Byron to Conway" $ do
    fixtures <- runIO loadFixtures
    let everyone = concatMap fxCarried fixtures
    it
        "the fixtures hold transactions with and without auxiliary data, valid and invalid"
        $ do
            length everyone `shouldSatisfy` (>= 50)
            length [() | c <- everyone, Just _ <- [cdAuxiliary c]]
                `shouldSatisfy` (>= 1)
            length [() | c <- everyone, Nothing <- [cdAuxiliary c]]
                `shouldSatisfy` (>= 1)
            length (filter (not . cdValid) everyone) `shouldSatisfy` (>= 2)
    it
        "every transaction comes back with the body, witness set and auxiliary data of its block, hashing to its identifier, in the order asked and with its validity"
        $ withRig
        $ \rig -> do
            mapM_ (index (rgStore rig)) fixtures
            let asked = TxId (blake2b "unknown") :| [TxId (cdId c) | c <- reverse everyone]
            got <- transactionsOf rig asked >>= answered
            NE.length (answerValue got) `shouldBe` NE.length asked
            forM_ (zip (NE.toList asked) (NE.toList (answerValue got))) $ \(TxId i, result) ->
                case [c | c <- everyone, cdId c == i] of
                    [] -> result `shouldBe` TransactionNotFound
                    (c : _) -> do
                        result `shouldBe` TransactionFound (expectedMaterial c)
                        case result of
                            TransactionFound m ->
                                let TransactionBody b = txBody m in blake2b b `shouldBe` i
                            TransactionNotFound -> pure ()
    it
        "some body of the fixtures is written with a length-less map or array, which a decoder writes again with its length"
        $ length
            [ () | c <- everyone, BS.take 1 (cdBody c) `elem` [BS.singleton 0xbf, BS.singleton 0x9f]
            ]
            `shouldSatisfy` (>= 1)
