{- |
Module      : Provider.EvidenceSpec
Description : The checker of an outputs answer refuses what was changed
License     : Apache-2.0

The checker needs the requested address, the answer and its witness and
nothing from the store. Its control is an answer built from the model of
the chain alone, in trees that never saw the store, so a checker that
accepted everything would fail the cases that change one thing.
-}
module Provider.EvidenceSpec (spec) where

import CSMT.Hashes (Hash (..))
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Lockness.Seam.Objects
import Lockness.Services.Provider.Evidence
import Lockness.Services.Provider.Trees (ProvenOutput (..))
import Provider.Blocks (addressBytes, loadTemplate)
import Provider.Chain
import Provider.Driver (referenceAnswer, referenceRoots)
import Provider.Interleave (Prepared (..), prepared)
import Provider.Rig (inputOfReference)
import Test.Hspec

-- | An answer: the outputs and the witness a terminal receives.
data Claimed = Claimed
    { anAddress :: Address
    , anEntries :: [OutputEntry]
    , anEvidence :: [TreeEvidence]
    }

rootBytes :: Maybe Hash -> ByteString
rootBytes = maybe BS.empty (\(Hash h) -> h)

-- | The answer for an address of a model, built in trees made from the model alone.
fromModel :: Model -> Int -> IO (ByteString, ByteString, Claimed)
fromModel model a = do
    (addressRoot, proven) <- referenceAnswer model a
    (_, assetRoot) <- referenceRoots model
    let sorted = sortOn poReference proven
    pure
        ( rootBytes addressRoot
        , rootBytes assetRoot
        , Claimed
            { anAddress = Address (addressBytes a)
            , anEntries =
                [ OutputEntry (inputOfReference (poReference p)) (Output (poBytes p))
                | p <- sorted
                ]
            , anEvidence =
                [ TreeEvidence
                    TreeAddressMembership
                    (rootBytes assetRoot)
                    (Proof (fromMaybe BS.empty (poProof p)))
                | p <- sorted
                ]
            }
        )

check :: Claimed -> Either EvidenceFault (Maybe ByteString)
check Claimed{anAddress, anEntries, anEvidence} =
    verifyOutputs anAddress anEntries (NE.nonEmpty anEvidence)

checkAgainst :: ByteString -> Claimed -> Either EvidenceFault ()
checkAgainst root Claimed{anAddress, anEntries, anEvidence} =
    verifyOutputsAgainst root anAddress anEntries (NE.nonEmpty anEvidence)

at :: Int -> (a -> a) -> [a] -> [a]
at n f xs = [if i == n then f x else x | (i, x) <- zip [0 ..] xs]

spec :: Spec
spec = do
    template <- runIO loadTemplate
    describe "the checker of an outputs answer" $ do
        let model = prTipModel (prepared template)
            other =
                model
                    { mUnspent =
                        Map.filter ((== 0) . uAddress) (mUnspent model)
                    }
        it
            "accepts the answer built from the model, and computes the root of the model's address tree"
            $ do
                (root, _, answer) <- fromModel model 0
                length (anEntries answer) `shouldSatisfy` (>= 2)
                check answer `shouldBe` Right (Just root)
                checkAgainst root answer `shouldBe` Right ()
        it "refuses the root of another tree, naming both roots" $ do
            (root, _, answer) <- fromModel model 0
            (rootOfOther, _, _) <- fromModel other 0
            rootOfOther `shouldNotBe` root
            checkAgainst rootOfOther answer
                `shouldBe` Left (RootNotAccepted rootOfOther root)
        it "refuses the same answer for another address, at its first entry" $ do
            (_, _, answer) <- fromModel model 0
            check answer{anAddress = Address (addressBytes 1)}
                `shouldBe` Left (EntryRefused 0 KeyMismatch)
        it "refuses an entry whose input was changed, at that entry" $ do
            (root, _, answer) <- fromModel model 0
            let changed =
                    answer
                        { anEntries =
                            at
                                1
                                (\(OutputEntry (TxInput t i) o) -> OutputEntry (TxInput t (i + 1)) o)
                                (anEntries answer)
                        }
            check changed `shouldBe` Left (EntryRefused 1 KeyMismatch)
            checkAgainst root changed `shouldBe` Left (EntryRefused 1 KeyMismatch)
        it "refuses an entry whose output bytes were changed, at that entry" $ do
            (root, _, answer) <- fromModel model 0
            let flipLast (Output b) =
                    let (front, rest) = BS.splitAt (BS.length b - 1) b
                     in Output (front <> BS.map (+ 1) rest)
                changed =
                    answer
                        { anEntries =
                            at
                                1
                                (\(OutputEntry i o) -> OutputEntry i (flipLast o))
                                (anEntries answer)
                        }
            check changed `shouldBe` Left (EntryRefused 1 ValueMismatch)
            checkAgainst root changed
                `shouldBe` Left (EntryRefused 1 ValueMismatch)
        it
            "refuses a proof changed in any one byte, against the root of the snapshot"
            $ do
                (root, _, answer) <- fromModel model 0
                let Proof original = treeProof (anEvidence answer !! 1)
                    flipAt n =
                        answer
                            { anEvidence =
                                at
                                    1
                                    ( \e ->
                                        e
                                            { treeProof =
                                                Proof
                                                    ( BS.take n original
                                                        <> BS.singleton (BS.index original n + 1)
                                                        <> BS.drop (n + 1) original
                                                    )
                                            }
                                    )
                                    (anEvidence answer)
                            }
                BS.length original `shouldSatisfy` (> 32)
                checkAgainst root answer `shouldBe` Right ()
                forM_ [0 .. BS.length original - 1] $ \n ->
                    (n, checkAgainst root (flipAt n) /= Right ()) `shouldBe` (n, True)
        it
            "refuses a proof of an entry that computes a root the others do not, without any accepted root"
            $ do
                (_, _, answer) <- fromModel model 0
                (_, _, stranger) <- fromModel other 0
                let mixed =
                        answer
                            { anEvidence =
                                at 1 (const (anEvidence stranger !! 1)) (anEvidence answer)
                            }
                check mixed `shouldBe` Left (EntryRefused 1 RootsDisagree)
        it
            "refuses a witness that is missing, longer, shorter, reordered, of another kind, malformed or with unlike partner roots"
            $ do
                (_, _, answer) <- fromModel model 0
                let entries = anEntries answer
                    evidence = anEvidence answer
                    n = length entries
                verifyOutputs (anAddress answer) entries Nothing
                    `shouldBe` Left WitnessMissing
                check answer{anEvidence = evidence <> take 1 evidence}
                    `shouldBe` Left (WitnessCount n (n + 1))
                check answer{anEvidence = take (n - 1) evidence}
                    `shouldBe` Left (WitnessCount n (n - 1))
                check
                    answer
                        { anEvidence =
                            at 0 (const (evidence !! 1)) (at 1 (const (evidence !! 0)) evidence)
                        }
                    `shouldBe` Left (EntryRefused 0 KeyMismatch)
                check
                    answer
                        { anEvidence = at 1 (\e -> e{treeKind = TreeAssetMembership}) evidence
                        }
                    `shouldBe` Left (EntryRefused 1 NotAddressMembership)
                check
                    answer
                        { anEvidence =
                            at
                                1
                                ( \e -> e{treeProof = Proof (BS.take 5 (let Proof p = treeProof e in p))}
                                )
                                evidence
                        }
                    `shouldBe` Left (EntryRefused 1 MalformedProof)
                check
                    answer
                        { anEvidence =
                            at
                                1
                                (\e -> e{treePartnerRoot = BS.take 31 (treePartnerRoot e)})
                                evidence
                        }
                    `shouldBe` Left (EntryRefused 1 PartnerRootNotAHash)
                check
                    answer
                        { anEvidence =
                            at
                                1
                                (\e -> e{treePartnerRoot = BS.map (+ 1) (treePartnerRoot e)})
                                evidence
                        }
                    `shouldBe` Left (EntryRefused 1 PartnersDisagree)
        it "proves nothing for an answer without outputs" $ do
            let nothing = Claimed (Address (addressBytes 99)) [] []
            check nothing `shouldBe` Right Nothing
            checkAgainst (BS.replicate 32 0) nothing `shouldBe` Left NothingProved
            verifyOutputs
                (anAddress nothing)
                []
                ( Just
                    ( TreeEvidence TreeAddressMembership (BS.replicate 32 0) (Proof "")
                        :| []
                    )
                )
                `shouldBe` Left (WitnessCount 0 1)
