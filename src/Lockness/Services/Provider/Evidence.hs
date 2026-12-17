{- |
Module      : Lockness.Services.Provider.Evidence
Description : What a terminal checks of an outputs answer, without the store
License     : Apache-2.0

An outputs answer at an address carries one address-membership proof
for each of its entries. The two forms below check them from the
requested address, the answer and its witness alone: the first computes
the address root the proofs agree on, the second also requires that
root to be the one the terminal accepted. How the address root and the
partner root of the witness make the anchor is not decided here.

A proof arrives from a provider that may be hostile, so a proof that the
tree library cannot fold is refused as malformed instead of being
folded.
-}
module Lockness.Services.Provider.Evidence
    ( EvidenceFault (..)
    , EntryFault (..)
    , verifyOutputs
    , verifyOutputsAgainst
    ) where

import CSMT.Hashes (Hash (..), parseProof)
import CSMT.Interface (FromKV (..))
import CSMT.Proof.Insertion
    ( InclusionProof (..)
    , computeRootHash
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.Transaction
    ( CSMTContext (..)
    )
import Cardano.UTxOCSMT.Application.Run.Config
    ( context
    , hashAddressKey
    )
import Control.Lens (view)
import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Lockness.Seam.Objects
    ( Address (..)
    , Output (..)
    , OutputEntry (..)
    , Proof (..)
    , TreeEvidence (..)
    , TreeEvidenceKind (..)
    )
import Lockness.Services.Provider.Material (referenceOfInput)
import Lockness.Services.Provider.Trees (coversKey)

-- | Why an answer's evidence is refused.
data EvidenceFault
    = -- | entries without a witness
      WitnessMissing
    | -- | a witness without entries, or of another length: entries, proofs
      WitnessCount Int Int
    | -- | the first entry that fails, from zero, and why
      EntryRefused Int EntryFault
    | -- | the accepted root and the root the proofs compute
      RootNotAccepted ByteString ByteString
    | -- | an answer with no entries proves nothing
      NothingProved
    deriving stock (Eq, Show)

-- | Why one entry fails.
data EntryFault
    = -- | the proof is of another kind
      NotAddressMembership
    | -- | the partner root is not 32 bytes
      PartnerRootNotAHash
    | -- | the partner root is not the one of the first entry
      PartnersDisagree
    | -- | the proof does not parse, or cannot be folded
      MalformedProof
    | -- | the proof is for another address or another input
      KeyMismatch
    | -- | the proof is for other output bytes
      ValueMismatch
    | -- | the proof computes another root than the first entry's
      RootsDisagree
    deriving stock (Eq, Show)

{- | The address root the proofs of the answer compute; nothing for an
empty answer, which has no witness.
-}
verifyOutputs
    :: Address
    -> [OutputEntry]
    -> Maybe (NonEmpty TreeEvidence)
    -> Either EvidenceFault (Maybe ByteString)
verifyOutputs address entries witness = case (entries, witness) of
    ([], Nothing) -> pure Nothing
    ([], Just proofs) -> Left (WitnessCount 0 (NE.length proofs))
    (_, Nothing) -> Left WitnessMissing
    (_, Just proofs)
        | length entries /= NE.length proofs ->
            Left (WitnessCount (length entries) (NE.length proofs))
        | otherwise -> do
            let list = NE.toList proofs
                firstPartner = treePartnerRoot (NE.head proofs)
            foldM
                (agreeing address firstPartner)
                Nothing
                (zip [0 ..] (zip entries list))

-- | The same, and the root must be the accepted one.
verifyOutputsAgainst
    :: ByteString
    -> Address
    -> [OutputEntry]
    -> Maybe (NonEmpty TreeEvidence)
    -> Either EvidenceFault ()
verifyOutputsAgainst accepted address entries witness =
    verifyOutputs address entries witness >>= \case
        Nothing -> Left NothingProved
        Just root
            | root == accepted -> pure ()
            | otherwise -> Left (RootNotAccepted accepted root)

{- | The next entry, in entry order: it must be well formed and must compute
the root the entries before it computed, so the first entry that fails is
the one named.
-}
agreeing
    :: Address
    -> ByteString
    -> Maybe ByteString
    -> (Int, (OutputEntry, TreeEvidence))
    -> Either EvidenceFault (Maybe ByteString)
agreeing address firstPartner earlier (index, pair) = do
    root <- entry address firstPartner index pair
    case earlier of
        Just first
            | first /= root -> Left (EntryRefused index RootsDisagree)
        _ -> pure (Just root)

-- | One entry against its proof: the root it computes.
entry
    :: Address
    -> ByteString
    -> Int
    -> (OutputEntry, TreeEvidence)
    -> Either EvidenceFault ByteString
entry (Address address) firstPartner index (OutputEntry input (Output bytes), evidence) =
    first (EntryRefused index) $ do
        check
            (treeKind evidence == TreeAddressMembership)
            NotAddressMembership
        check (BS.length (treePartnerRoot evidence) == 32) PartnerRootNotAHash
        check (treePartnerRoot evidence == firstPartner) PartnersDisagree
        let Proof rendered = treeProof evidence
        proof <- maybe (Left MalformedProof) pure (parseProof rendered)
        check (coversKey proof) MalformedProof
        check
            ( proofKey proof
                == hashAddressKey address
                    <> view isoK (BL.fromStrict (referenceOfInput input))
            )
            KeyMismatch
        check (proofRootJump proof `isPrefixOf` proofKey proof) KeyMismatch
        check (proofValue proof == fromV (BL.fromStrict bytes)) ValueMismatch
        let Hash root = computeRootHash hashing proof
        pure root
  where
    CSMTContext{fromKV = FromKV{isoK, fromV}, hashing} = context
    check holds fault = if holds then Right () else Left fault
    first f = either (Left . f) Right
