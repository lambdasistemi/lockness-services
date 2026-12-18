{- |
Module      : Lockness.Services.Provider.Backend
Description : The seam's provider interface served in process over the store
License     : Apache-2.0

One function for each operation of the seam; each answers from one read
of the provider's store or refuses.

What it serves: the outputs at an address with the proofs that anchor
them, the transactions by identifier as their blocks carry them, the
direct lineage of an output, the profile, the served network and the
held point. Everything else is refused by name, and a request for
another network is refused first, on every operation.

An output is served only if the bytes the store keeps (and proves) equal
the bytes of that output inside the transaction that created it, which
the transaction index holds as the block carried it. If one entry
differs, or has no creating transaction in the index, the whole read is
refused as unavailable naming the input: no entry is dropped and the
stored bytes are never served in place of the block's.

A read at a named point holds the store against commits from before its
snapshot until it returns, so a point that was held when the read began
is held when it ends. It is refused, naming the point, if the tip was not
that point when the read began. A commit waits for the reads of a named
point and of the held point that are open, and for no others; the
held point and the seconds since it moved are read while no commit runs.
A read at the tip takes no part in this and is answered from its
snapshot, never refused for its point.
-}
module Lockness.Services.Provider.Backend
    ( Backend (..)
    , newBackend
    ) where

import CSMT.Hashes (Hash (..))
import Cardano.Crypto.Hash qualified as Crypto
import Cardano.UTxOCSMT.Application.Database.Embed
    ( EmbeddedColumns (..)
    , EmbeddedStore (..)
    )
import Cardano.UTxOCSMT.Application.Database.Implementation.AssetTree
    ( AssetTreeOps (..)
    )
import Cardano.UTxOCSMT.Application.Run.Config (assetTreeOps)
import ChainFollower.Rollbacks.Store (RollbackResult (..))
import Control.Exception
    ( SomeAsyncException
    , SomeException
    , displayException
    , evaluate
    , fromException
    , mask_
    , throwIO
    , try
    , uninterruptibleMask_
    )
import Control.Monad (forM, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef
    ( IORef
    , atomicModifyIORef'
    , newIORef
    , readIORef
    )
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Database.KV.Transaction (mapColumns)
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Lockness.Services.Archive.Types qualified as Archive
import Lockness.Services.Provider.Exclusion
    ( Exclusion
    , exclusively
    , newExclusion
    , sharing
    )
import Lockness.Services.Provider.Material
    ( inputOfReference
    , outputSlices
    , splitTransaction
    )
import Lockness.Services.Provider.Store
    ( ProviderStore
    , ProviderTx
    )
import Lockness.Services.Provider.Transactions
    ( TransactionEntry (..)
    , transactionById
    )
import Lockness.Services.Provider.Trees
    ( AddressReads (..)
    , AddressTreeNotBuilt (..)
    , ProvenOutput (..)
    , addressReads
    , storeHead
    , tipPoint
    )

-- | The provider and the store the follower must write through.
data Backend = Backend
    { backendStore :: ProviderStore
    -- ^ the store as the follower writes it: the moves of the chain are noted
    , backendProvider :: Provider
    -- ^ the seam's provider interface over that store
    , backendMoves :: IO Word64
    -- ^ how many times the tip of the store has moved through the handed-out store
    }

{- | A backend over a store for a network; the clock gives seconds.

The store it hands out writes as the given one does, holds each write
alone against the reads of a named point, and notes each write that
moved the tip of the store: the clock as the write began, for the age of
the held point, and the count of the moves.
A write that left the tip where it was, a rollback that failed or a
seed that was not taken, notes nothing. The follower must write
through it.
-}
newBackend :: Network -> IO Word64 -> ProviderStore -> IO Backend
newBackend network seconds store = do
    -- a reading is a plain number before anything is done with it: one that
    -- fails when evaluated stops what asked for it, before the store changes
    let clock = seconds >>= evaluate
    start <- clock
    cursor <- newIORef (Cursor 0 start)
    lock <- newExclusion
    let
        -- a move of the tip, counted and dated in one step
        publish now =
            atomicModifyIORef' cursor $ \(Cursor moves _) ->
                (Cursor (moves + 1) now, ())
        -- A commit, alone against the reads of the held point. The clock is
        -- read before the lock is asked for, so that nothing the caller
        -- supplies runs under it. The head of the store is looked at inside
        -- the write itself, before and after, and the move is published,
        -- once the write has returned, with nothing that can fail in
        -- between. The write runs masked, which delivers a cancellation
        -- only where the write waits, and the publication not at all.
        noted =
            store
                { storeWrite = \transaction -> do
                    now <- clock
                    exclusively lock $ mask_ $ do
                        (result, moved) <- storeWrite store $ do
                            before <- storeHead
                            value <- transaction
                            after <- storeHead
                            pure (value, before /= after)
                        uninterruptibleMask_ (when moved (publish now))
                        pure result
                , storeRollbackTo = \following count target -> do
                    now <- clock
                    exclusively lock $ mask_ $ do
                        before <- storeRead store storeHead
                        result <-
                            storeRollbackTo store following count target
                        uninterruptibleMask_ $ case result of
                            (RollbackSucceeded _, _)
                                | before /= Just target -> publish now
                            _ -> pure ()
                        pure result
                }
    pure
        Backend
            { backendStore = noted
            , backendProvider = provider network clock store cursor lock
            , backendMoves = (\(Cursor moves _) -> moves) <$> readIORef cursor
            }

{- | How many times a write moved the tip of the store, and when the last did,
kept in one cell so that a read has both or neither of a move.
-}
data Cursor
    = Cursor
        !Word64
        -- ^ the moves so far
        !Word64
        -- ^ the instant of the last

provider
    :: Network
    -> IO Word64
    -> ProviderStore
    -> IORef Cursor
    -> Exclusion
    -> Provider
provider network clock store cursor lock =
    Provider
        { providerOutputs = outputs
        , providerProtocolParameters =
            covered OperationProtocolParameters protocolParametersNetwork
        , providerNetworkTime =
            covered OperationNetworkTime networkTimeNetwork
        , providerScriptRegistered =
            covered OperationScriptRegistered scriptRegisteredNetwork
        , providerMintRecord =
            covered OperationMintRecord mintRecordNetwork
        , providerHistory = covered OperationHistory historyNetwork
        , providerInclusion = covered OperationInclusion inclusionNetwork
        , providerTransactions = transactions
        , providerLineage = lineage
        , providerTip = covered OperationTip tipRequestNetwork
        , providerServedNetwork = served
        , providerProfile = profile
        , providerPoints = points
        }
  where
    guarded
        :: Network
        -> IO (Either Refusal a)
        -> IO (Either Refusal a)
    guarded asked action
        | asked == network = action
        | otherwise =
            pure . Left . RefuseWrongNetwork $
                WrongNetworkRefusal asked network

    covered
        :: OperationName
        -> (request -> Network)
        -> request
        -> IO (Either Refusal a)
    covered operation networkOf request =
        guarded (networkOf request) $
            pure . Left . RefuseNotCovered $
                NotCoveredRefusal operation

    answer at value =
        OperationAnswer
            { answerNetwork = network
            , answerAt = at
            , answerValue = value
            , answerWitness = ()
            }

    -- where an answer of the archive stands: the tip of the store
    standing = maybe AtTip (AtPoint . chainPoint)

    -- the profile and the served network state the point the store is at
    stating network' value request =
        guarded network' $
            readStore store tipPoint >>= \case
                Left refusal -> pure (Left refusal)
                Right point -> pure (Right (answer (standing point) (value request)))

    served request =
        stating (servedNetworkNetwork request) (const network) request

    profile request =
        stating
            (profileRequestNetwork request)
            ( const
                CapabilityProfile
                    { profileBindsPoints = True
                    , profileEvidence = [AddressMembership]
                    , profileWalksLineage = False
                    }
            )
            request

    -- the point and the seconds since it moved are of one moment: no
    -- commit runs while they are read. The clock is read before the
    -- lock is asked for; an instant a move has passed since is no age.
    points request =
        guarded (pointsRequestNetwork request) $ do
            now <- clock
            sharing lock $ do
                tip <- readStore store tipPoint
                Cursor _ since <- readIORef cursor
                pure $ case tip of
                    Left refusal -> Left refusal
                    Right Nothing -> Right (answer AtTip [])
                    Right (Just point) ->
                        Right . answer (standing (Just point)) $
                            [ HeldPoint
                                { heldPoint = chainPoint point
                                , heldSinceMoved =
                                    if now >= since then now - since else 0
                                , heldNextMove = NextMove 1 secondsPerBlock
                                }
                            ]

    transactions request =
        guarded (transactionsNetwork request) $
            readStore store (archived (NE.toList ids)) >>= \case
                Left refusal -> pure (Left refusal)
                Right (point, entries) ->
                    case traverse result (zip (NE.toList ids) entries) of
                        Left reason -> pure (unavailable reason)
                        Right results ->
                            pure . Right . answer (standing point) $
                                NE.fromList results
      where
        ids = transactionsTxIds request
        result (TxId identifier, found) = case found of
            Nothing -> Right TransactionNotFound
            Just entry ->
                TransactionFound <$> materialOf identifier entry

    lineage request =
        guarded (lineageNetwork request) $
            readStore store (archived [creator]) >>= \case
                Left refusal -> pure (Left refusal)
                Right (point, entries) -> case entries of
                    [Just entry] -> case materialOf identifier entry of
                        Left reason -> pure (unavailable reason)
                        Right material ->
                            pure . Right . answer (standing point) $
                                LineageWalk [material]
                    _ ->
                        pure . Right . answer (standing point) $
                            LineageNotFound
      where
        creator@(TxId identifier) = inputTxId (lineageFrom request)

    outputs request =
        guarded (outputsNetwork request) $
            case outputsQuery request of
                QueryAddress (Address address) ->
                    readAddress (outputsAt request) address
                _ ->
                    pure . Left . RefuseNotCovered $
                        NotCoveredRefusal OperationOutputs

    -- a read of a named point holds off the commits of the store from
    -- before its snapshot until it returns: the point held when it began
    -- is held when it ends, and is the tip its snapshot reads
    readAddress at address = case at of
        AtTip -> reading Nothing
        AtPoint named -> sharing lock (reading (Just named))
      where
        reading named =
            readStore store (outputsRead address) >>= \case
                Left refusal -> pure (Left refusal)
                Right (point, built, assetRoot, creators)
                    | Just asked <- named
                    , fmap chainPoint point /= Just asked ->
                        pure . Left . RefuseUnavailablePoint $
                            UnavailablePointRefusal network asked
                    | otherwise -> case built of
                        Left AddressTreeNotBuilt ->
                            pure $
                                unavailable
                                    "the address tree is not built: no block has been followed yet"
                        Right AddressReads{arOutputs} -> case point of
                            Nothing ->
                                pure (unavailable "the store holds no block")
                            Just held ->
                                case traverse evidenced (zip arOutputs creators) of
                                    Left reason -> pure (unavailable reason)
                                    Right proven ->
                                        pure (served' held assetRoot proven)

    served' held assetRoot proven =
        case (proven, assetRoot) of
            ([], _) ->
                Right (answerOutputs held [] Nothing)
            (_, Nothing) ->
                unavailable
                    "the asset tree is empty, so it has no root to be the partner of a proof"
            (_, Just (Hash partner)) ->
                Right $
                    answerOutputs
                        held
                        [entry | (entry, _) <- proven]
                        ( NE.nonEmpty
                            [ TreeEvidence
                                TreeAddressMembership
                                partner
                                (Proof proof)
                            | (_, proof) <- proven
                            ]
                        )

    answerOutputs held entries witness =
        OperationAnswer
            { answerNetwork = network
            , answerAt = AtPoint (chainPoint held)
            , answerValue = entries
            , answerWitness = witness
            }

-- | What a read of the outputs at an address sees in one snapshot.
type OutputsRead =
    ( Maybe Archive.BlockPoint
    , Either AddressTreeNotBuilt AddressReads
    , Maybe Hash
    , [Maybe TransactionEntry]
    )

{- | The tip, the outputs at the address with their proofs, the root of the
asset tree and, for each output, the transaction that created it: one
transaction over one snapshot.
-}
outputsRead :: ByteString -> ProviderTx OutputsRead
outputsRead address = do
    point <- tipPoint
    built <- addressReads address
    assetRoot <- mapColumns InUtxo (assetRootHash assetTreeOps)
    creators <- case built of
        Left AddressTreeNotBuilt -> pure []
        Right AddressReads{arOutputs} -> forM arOutputs $ \output ->
            case inputOfReference (poReference output) of
                Right (TxInput (TxId creator) _) ->
                    mapColumns InCaller (transactionById (Archive.TxId creator))
                Left _ -> pure Nothing
    pure (point, built, assetRoot, creators)

-- | The tip and the transactions with the given identifiers, in one snapshot.
archived
    :: [TxId]
    -> ProviderTx (Maybe Archive.BlockPoint, [Maybe TransactionEntry])
archived ids = do
    point <- tipPoint
    found <- forM ids $ \(TxId identifier) ->
        mapColumns InCaller (transactionById (Archive.TxId identifier))
    pure (point, found)

{- | An output as it is served: its input and the bytes of the block, with
the proof of the stored output, once the two are known to be the same.
-}
evidenced
    :: (ProvenOutput, Maybe TransactionEntry)
    -> Either Text (OutputEntry, ByteString)
evidenced (output, creator) = do
    input <- inputOfReference (poReference output)
    let named = renderInput input
    entry <-
        maybe
            (Left (named <> " has no creating transaction in the index"))
            Right
            creator
    let TxInput (TxId identifier) index = input
    material <- materialOf identifier entry
    let TransactionBody body = txBody material
    slices <-
        either
            (\reason -> Left (named <> ": " <> reason))
            Right
            (outputSlices body)
    slice <-
        maybe
            ( Left
                (named <> " is not among the outputs of its creating transaction")
            )
            Right
            (lookup index slices)
    if slice /= poBytes output
        then
            Left
                ( named
                    <> " is stored as other bytes than those inside its creating transaction"
                )
        else do
            proof <-
                maybe (Left (named <> " has no proof")) Right (poProof output)
            pure (OutputEntry input (Output slice), proof)

-- | The material of a stored transaction, or why it cannot be cut.
materialOf :: ByteString -> TransactionEntry -> Either Text TxMaterial
materialOf identifier entry =
    case splitTransaction (teValid entry) (teBytes entry) of
        Right material
            | bodyHash material == identifier -> Right material
            | otherwise ->
                Left
                    ( "the bytes stored for the transaction "
                        <> hex identifier
                        <> " are of another transaction"
                    )
        Left reason ->
            Left
                ( "the transaction "
                    <> hex identifier
                    <> " as stored cannot be cut into its parts: "
                    <> reason
                )
  where
    bodyHash material =
        let TransactionBody body = txBody material
         in Crypto.hashToBytes
                (Crypto.hashWith id body :: Crypto.Hash Crypto.Blake2b_256 ByteString)

{- | Read the store, once; a store that cannot be read refuses as
unavailable, and an exception that is not about the read goes on.
-}
readStore :: ProviderStore -> ProviderTx a -> IO (Either Refusal a)
readStore store transaction =
    try (storeRead store transaction) >>= \case
        Right value -> pure (Right value)
        Left (failure :: SomeException)
            | Just (_ :: SomeAsyncException) <- fromException failure ->
                throwIO failure
            | otherwise ->
                pure . unavailableRefusal $
                    "the store cannot be read: "
                        <> T.pack (displayException failure)

unavailable :: Text -> Either Refusal a
unavailable = unavailableRefusal

unavailableRefusal :: Text -> Either Refusal a
unavailableRefusal =
    Left . RefuseUnavailable . UnavailableRefusal

chainPoint :: Archive.BlockPoint -> ChainPoint
chainPoint (Archive.BlockPoint slot hash) =
    ChainPoint slot (BlockHash hash)

-- | The seconds a block is expected to take: the devnet and the testnets.
secondsPerBlock :: Word64
secondsPerBlock = 20

renderInput :: TxInput -> Text
renderInput (TxInput (TxId identifier) index) =
    hex identifier <> "#" <> T.pack (show index)

hex :: ByteString -> Text
hex = T.pack . concatMap digits . BS.unpack
  where
    digits byte =
        [ digit (byte `div` 16)
        , digit (byte `mod` 16)
        ]
    digit n = "0123456789abcdef" !! fromIntegral n
