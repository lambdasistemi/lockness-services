{- |
Module      : Provider.Rig
Description : A provider over a fresh store, a driver beside it and the requests it is asked
License     : Apache-2.0

What the provider's own cases share: a store on disk whose follower
writes through the backend, a clock the cases move by hand, and the
requests of the seam as the cases make them.
-}
module Provider.Rig
    ( -- * The rig
      Rig (..)
    , net
    , otherNet
    , withRig
    , withRigHooked
    , withRigOn

      -- * Requests
    , addressQuery
    , readOutputs
    , transactionsOf
    , lineageOf

      -- * Reading what the generators know
    , chainPoint
    , chainPointOf
    , inputOfReference
    , outputKey
    , txIdOf
    , firstId
    , answered
    ) where

import Control.Monad (join)
import Data.ByteString (ByteString)
import Data.IORef (IORef, newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty)
import Data.Word (Word64)
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Lockness.Services.Archive.Types qualified as Archive
import Lockness.Services.Provider.Backend
    ( Backend (..)
    , newBackend
    )
import Lockness.Services.Provider.Store
    ( ProviderStore
    , providerChain
    , providerColumns
    )
import Lockness.Services.Provider.Trees (withTreesStore)
import Provider.Blocks (Built (..), addressBytes)
import Provider.Cbor (arrayItems, byteStringValue, unsignedValue)
import Provider.Driver (Driver, newDriver)
import Provider.Interleave (Hook, hooked, newHook)
import System.IO.Temp (withSystemTempDirectory)

-- | A provider over its own store, the driver that feeds the store, and the clock.
data Rig = Rig
    { rgStore :: ProviderStore
    , rgNoted :: ProviderStore
    -- ^ the store as the follower writes it through the provider: the one that notes the moves of the chain
    , rgProvider :: Provider
    , rgDriver :: Driver
    , rgNetwork :: Network
    -- ^ the network the provider was made for
    , rgClock :: IORef Word64
    -- ^ the seconds the provider's cursor reads
    , rgMoves :: IO Word64
    -- ^ how many times the provider counts the tip of the store to have moved
    , rgBroken :: IORef Bool
    -- ^ whether the clock answers a reading that fails only when it is evaluated
    , rgGate :: IORef (IO ())
    -- ^ what runs each time the provider reads the clock, before it reads it; nothing, unless a case sets it
    }

-- | The network the rig serves, and another.
net, otherNet :: Network
net = Network 42
otherNet = Network 43

-- | A rig over an empty store.
withRig :: (Rig -> IO a) -> IO a
withRig action = newHook >>= \hook -> withRigHooked hook action

-- | A rig whose database runs the hook's action before an access.
withRigHooked :: Hook -> (Rig -> IO a) -> IO a
withRigHooked = withRigOn net

-- | A rig made for a network, whose database runs the hook's action before an access.
withRigOn :: Network -> Hook -> (Rig -> IO a) -> IO a
withRigOn network hook action =
    withSystemTempDirectory "provider-backend" $ \directory ->
        withTreesStore providerColumns (hooked hook) directory $ \store -> do
            clock <- newIORef 1000
            gate <- newIORef (pure ())
            broken <- newIORef False
            let reading = do
                    join (readIORef gate)
                    readIORef broken >>= \case
                        True -> pure (error "the reading of the clock fails")
                        False -> readIORef clock
            backend <- newBackend network reading store
            driver <- newDriver (providerChain (backendStore backend))
            action
                Rig
                    { rgStore = store
                    , rgNoted = backendStore backend
                    , rgProvider = backendProvider backend
                    , rgDriver = driver
                    , rgNetwork = network
                    , rgClock = clock
                    , rgMoves = backendMoves backend
                    , rgBroken = broken
                    , rgGate = gate
                    }

-- | The outputs at an address of the generated chains.
addressQuery :: Int -> OutputQuery
addressQuery = QueryAddress . Address . addressBytes

-- | An outputs request on the rig's network.
readOutputs
    :: Rig
    -> ReadAt
    -> OutputQuery
    -> IO (Either Refusal OutputsAnswer)
readOutputs rig at query =
    providerOutputs
        (rgProvider rig)
        (OutputsRequest (rgNetwork rig) at query)

-- | A transactions request on the rig's network.
transactionsOf
    :: Rig -> NonEmpty TxId -> IO (Either Refusal TransactionsAnswer)
transactionsOf rig ids =
    providerTransactions
        (rgProvider rig)
        (TransactionsRequest (rgNetwork rig) ids)

-- | A lineage request on the rig's network.
lineageOf
    :: Rig -> TxInput -> [TxId] -> IO (Either Refusal LineageAnswer)
lineageOf rig from frontier =
    providerLineage
        (rgProvider rig)
        (LineageRequest (rgNetwork rig) from frontier)

-- | A block point as the seam names it.
chainPoint :: Archive.BlockPoint -> ChainPoint
chainPoint (Archive.BlockPoint slot hash) = ChainPoint slot (BlockHash hash)

-- | Where a read stands when it is at the point the model is at.
chainPointOf :: Maybe Archive.BlockPoint -> ReadAt
chainPointOf = maybe AtTip (AtPoint . chainPoint)

{- | The output reference the generators write, read back as the seam's
input: an array of the transaction's hash and the index.
-}
inputOfReference :: ByteString -> TxInput
inputOfReference reference = case arrayItems reference of
    [hash, index] ->
        TxInput
            (TxId (byteStringValue hash))
            (unsignedValue index)
    _ -> error "inputOfReference: not a reference"

-- | What identifies an entry whatever its position in the answer.
outputKey :: OutputEntry -> (TxInput, Output)
outputKey (OutputEntry input output) = (input, output)

-- | The answer of a read, or the refusal that stopped the test.
answered :: (Show r) => Either r a -> IO a
answered = either (\r -> fail ("refused: " <> show r)) pure

-- | The first transaction a block carries.
firstId :: Built -> TxId
firstId built = case btCarried built of
    ((i, _, _) : _) -> TxId i
    [] -> error "firstId: a block without transactions"

-- | The seam's name of an archive identifier.
txIdOf :: Archive.TxId -> TxId
txIdOf = TxId . Archive.unTxId
