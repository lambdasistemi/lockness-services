{- |
Module      : Lockness.Services.Provider.Material
Description : A transaction as its block carries it, cut into the seam's parts
License     : Apache-2.0

The index keeps each transaction as its block carries it: an array of
the body, the witness set, the validity flag from Alonzo on, and the
auxiliary data or null; a Byron transaction is the pair of the
transaction and its witnesses. This module cuts that array by byte
spans, so every part is the block's own bytes and nothing is decoded
into a ledger value and encoded again.
-}
module Lockness.Services.Provider.Material
    ( splitTransaction
    , outputSlices
    ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word64)
import Lockness.Seam.Objects (TxMaterial)

-- | The material of a stored transaction; the flag is the block's.
splitTransaction :: Bool -> ByteString -> Either Text TxMaterial
splitTransaction _ _ = Left "not yet"

-- | The outputs of a transaction body, each as the bytes it has in the body.
outputSlices :: ByteString -> Either Text [(Word64, ByteString)]
outputSlices _ = Left "not yet"
