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
-}
module Lockness.Services.Provider.Evidence
    ( EvidenceFault (..)
    , EntryFault (..)
    , verifyOutputs
    , verifyOutputsAgainst
    ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Lockness.Seam.Objects
    ( Address
    , OutputEntry
    , TreeEvidence
    )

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
    = NotAddressMembership
    | PartnerRootNotAHash
    | PartnersDisagree
    | MalformedProof
    | KeyMismatch
    | ValueMismatch
    | RootsDisagree
    deriving stock (Eq, Show)

-- | The address root the proofs of the answer compute; nothing for an empty answer.
verifyOutputs
    :: Address
    -> [OutputEntry]
    -> Maybe (NonEmpty TreeEvidence)
    -> Either EvidenceFault (Maybe ByteString)
verifyOutputs _ _ _ = Left WitnessMissing

-- | The same, and the root must be the accepted one.
verifyOutputsAgainst
    :: ByteString
    -> Address
    -> [OutputEntry]
    -> Maybe (NonEmpty TreeEvidence)
    -> Either EvidenceFault ()
verifyOutputsAgainst _ _ _ _ = Left WitnessMissing
