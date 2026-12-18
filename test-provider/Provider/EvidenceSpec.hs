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

import CSMT.Hashes (Hash (..), parseProof, renderProof)
import CSMT.Proof.Insertion (InclusionProof (..), ProofStep (..))
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Lockness.Seam.Objects
import Lockness.Services.Provider.Evidence
import Lockness.Services.Provider.Material (referenceOfInput)
import Lockness.Services.Provider.Trees
    ( ProvenOutput (..)
    , verifyOutput
    )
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

{- | A proof with each step consuming no more bits than the key has left,
which is what a step that asks for more is read as.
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

-- | The one element of a list that must have exactly one.
only :: [a] -> IO a
only [x] = pure x
only xs = fail ("one expected, found " <> show (length xs))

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
        it
            "refuses an entry whose input was changed in its transaction identifier alone, or in its index alone, at that entry"
            $ do
                (root, _, answer) <- fromModel model 0
                let changing f =
                        answer
                            { anEntries =
                                at
                                    1
                                    (\(OutputEntry input o) -> OutputEntry (f input) o)
                                    (anEntries answer)
                            }
                    otherIdentifier (TxInput (TxId t) i) =
                        TxInput (TxId (BS.map (+ 1) (BS.take 1 t) <> BS.drop 1 t)) i
                    otherIndex (TxInput t i) = TxInput t (i + 1)
                forM_ [otherIdentifier, otherIndex] $ \f -> do
                    anEntries (changing f) `shouldNotBe` anEntries answer
                    check (changing f) `shouldBe` Left (EntryRefused 1 KeyMismatch)
                    checkAgainst root (changing f)
                        `shouldBe` Left (EntryRefused 1 KeyMismatch)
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
                -- a byte that changes nothing the proof says (another way to
                -- write the same proof, or a step that consumes more bits than
                -- the key has left, which takes what is left) is the same
                -- proof; every other byte is refused, and nearly every byte
                -- is of the second kind
                let positions = [0 .. BS.length original - 1]
                    flipped n = case anEvidence (flipAt n) of
                        _ : changed : _ ->
                            let Proof p = treeProof changed in normalised <$> parseProof p
                        _ -> Nothing
                    changesProof n = flipped n /= (normalised <$> parseProof original)
                forM_ (filter changesProof positions) $ \n ->
                    (n, checkAgainst root (flipAt n) /= Right ()) `shouldBe` (n, True)
                length (filter changesProof positions)
                    `shouldSatisfy` (>= (BS.length original * 9) `div` 10)
        it
            "refuses a proof of an entry that computes a root the others do not, without any accepted root"
            $ do
                (_, _, answer) <- fromModel model 0
                (rootOfOther, _, stranger) <- fromModel other 0
                -- the same output, key and value, proved in another tree: the
                -- kind, the partner root and the proof's form are the answer's own
                let foreignProof = treeProof (anEvidence stranger !! 1)
                    mixed =
                        answer
                            { anEvidence =
                                at
                                    1
                                    (\e -> e{treeProof = foreignProof})
                                    (anEvidence answer)
                            }
                    alone =
                        answer
                            { anEntries = [anEntries answer !! 1]
                            , anEvidence = [anEvidence mixed !! 1]
                            }
                -- the entries of both are the same, so only the roots differ
                anEntries stranger `shouldBe` anEntries answer
                foreignProof `shouldNotBe` treeProof (anEvidence answer !! 1)
                check alone `shouldBe` Right (Just rootOfOther)
                check mixed `shouldBe` Left (EntryRefused 1 RootsDisagree)
        it
            "refuses the proof of another leaf written under the requested key, even against the root of the tree that holds that other leaf"
            $ do
                let carrying =
                        Map.filter (isJust . uAsset) (mUnspent model)
                    soloOf k =
                        let held = take 1 (drop k (Map.toList carrying))
                         in ( model{mUnspent = Map.fromList held}
                            , [uAddress u | (_, u) <- held]
                            )
                Map.size carrying `shouldSatisfy` (>= 2)
                let (modelX, addressesX) = soloOf 0
                    (modelY, addressesY) = soloOf 1
                (rootX, _, answerX) <- fromModel modelX (sum addressesX)
                (_, _, answerY) <- fromModel modelY (sum addressesY)
                OutputEntry _ outputX <- only (anEntries answerX)
                OutputEntry inputY _ <- only (anEntries answerY)
                evidenceX <- only (anEvidence answerX)
                evidenceY <- only (anEvidence answerY)
                let Proof renderedX = treeProof evidenceX
                    Proof renderedY = treeProof evidenceY
                    parsed rendered =
                        fromMaybe (error "the proof does not read") (parseProof rendered)
                    proofX = parsed renderedX
                    proofY = parsed renderedY
                    -- the leaf of the first, claimed under the key of the second:
                    -- no step, the jump of the root still the first's key
                    forgedProof = proofX{proofKey = proofKey proofY}
                    forged =
                        answerX
                            { anAddress = anAddress answerY
                            , anEntries = [OutputEntry inputY outputX]
                            , anEvidence =
                                [evidenceX{treeProof = Proof (renderProof forgedProof)}]
                            }
                checkAgainst rootX answerX `shouldBe` Right ()
                proofSteps proofX `shouldBe` []
                proofRootJump forgedProof
                    `shouldNotBe` take (length (proofRootJump forgedProof)) (proofKey forgedProof)
                check forged `shouldBe` Left (EntryRefused 0 KeyMismatch)
                checkAgainst rootX forged
                    `shouldBe` Left (EntryRefused 0 KeyMismatch)
                -- the check the store makes of its own outputs refuses it too
                let Output bytesX = outputX
                    Address addressX = anAddress answerX
                    Address addressY = anAddress answerY
                    ownOutput input bytes rendered =
                        ProvenOutput (referenceOfInput input) bytes (Just rendered)
                inputX <- case anEntries answerX of
                    OutputEntry input _ : _ -> pure input
                    [] -> fail "no entry"
                verifyOutput
                    addressX
                    (Just (Hash rootX))
                    (ownOutput inputX bytesX renderedX)
                    `shouldBe` True
                verifyOutput
                    addressY
                    (Just (Hash rootX))
                    (ownOutput inputY bytesX (renderProof forgedProof))
                    `shouldBe` False
        it
            "names the first entry that fails, in entry order, whatever a later entry is"
            $ do
                (_, _, answer) <- fromModel model 0
                (_, _, stranger) <- fromModel other 0
                first <- only (take 1 (anEvidence answer))
                let evidence = anEvidence answer
                    foreignProof = treeProof (anEvidence stranger !! 1)
                    -- a third entry that is badly formed, after one that is
                    -- well formed but computes another root
                    changed =
                        answer
                            { anEntries = anEntries answer <> take 1 (anEntries answer)
                            , anEvidence =
                                at 1 (\e -> e{treeProof = foreignProof}) evidence
                                    <> [first{treeKind = TreeAssetMembership}]
                            }
                check changed `shouldBe` Left (EntryRefused 1 RootsDisagree)
        it
            "refuses a proof whose step counts add up to the bits left only by wrapping around, as malformed and without an error"
            $ do
                (root, _, answer) <- fromModel model 0
                evidence <- only (take 1 (anEvidence answer))
                entryProof <- only (take 1 (anEntries answer))
                let Proof rendered = treeProof evidence
                    proof =
                        fromMaybe (error "the proof does not read") (parseProof rendered)
                sibling <- case proofSteps proof of
                    ProofStep{stepSibling} : _ -> pure stepSibling
                    [] -> fail "the proof has no step"
                let bitsLeft = length (proofKey proof) - length (proofRootJump proof)
                    -- two counts that fill an Int and one that completes the key
                    -- after the total has wrapped around to the bits left
                    crafted =
                        proof
                            { proofSteps =
                                [ ProofStep maxBound sibling
                                , ProofStep maxBound sibling
                                , ProofStep (bitsLeft + 2) sibling
                                ]
                            }
                    wrapped =
                        answer
                            { anEvidence =
                                at
                                    0
                                    (\e -> e{treeProof = Proof (renderProof crafted)})
                                    (anEvidence answer)
                            }
                    OutputEntry input (Output bytes) = entryProof
                -- the control: the same proof as served is accepted
                checkAgainst root answer `shouldBe` Right ()
                check wrapped `shouldBe` Left (EntryRefused 0 MalformedProof)
                checkAgainst root wrapped
                    `shouldBe` Left (EntryRefused 0 MalformedProof)
                let Address address = anAddress answer
                verifyOutput
                    address
                    (Just (Hash root))
                    ( ProvenOutput
                        (referenceOfInput input)
                        bytes
                        (Just (renderProof crafted))
                    )
                    `shouldBe` False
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
