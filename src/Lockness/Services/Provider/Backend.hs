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

A read at a named point is answered from the snapshot taken when the
point was the tip. It is refused, naming the point, if the tip is not
that point or has moved by the time the read finishes; a read at the tip
is answered from its snapshot and never refused for its point.
-}
module Lockness.Services.Provider.Backend
    ( Backend (..)
    , newBackend

      -- * The window of a write
    , Window
    , newWindow
    , windowOpen
    , inWindow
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
import Control.Exception
    ( SomeAsyncException
    , SomeException
    , bracket_
    , displayException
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
    , tipPoint
    )

-- | The provider and the store the follower must write through.
data Backend = Backend
    { backendStore :: ProviderStore
    -- ^ the store as the follower writes it: the moves of the chain are noted
    , backendProvider :: Provider
    -- ^ the seam's provider interface over that store
    }

{- | A backend over a store for a network; the clock gives seconds.

The store it hands out writes as the given one does, and notes each
write that moved the tip of the store: the instant, for the age of the
held point. A write that left the tip where it was, a rollback that
failed or a seed that was not taken, notes nothing. The follower must
write through it.
-}
newBackend :: Network -> IO Word64 -> ProviderStore -> IO Backend
newBackend network clock store = do
    start <- clock
    cursor <- newIORef (Cursor 0 start)
    -- odd while a write runs
    window <- newWindow
    let tipNow = storeRead store tipPoint
        -- A write. Its commit, the look at the tip after it and the
        -- publication of the move are not to be cut apart by a
        -- cancellation: the write runs masked, which delivers a cancellation
        -- only where the write waits, and what follows it not at all.
        writing :: IO a -> IO a
        writing write = inWindow (pure ()) window $ mask_ $ do
            before <- tipNow
            result <- write
            uninterruptibleMask_ $ do
                after <- tipNow
                when (before /= after) $ do
                    now <- clock
                    atomicModifyIORef' cursor $ \(Cursor moves _) ->
                        (Cursor (moves + 1) now, ())
            pure result
        noted =
            store
                { storeWrite = writing . storeWrite store
                , storeRollbackTo = \following count target ->
                    writing (storeRollbackTo store following count target)
                }
    pure
        Backend
            { backendStore = noted
            , backendProvider = provider network clock store cursor window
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

{- | Whether a write is running, as a count that changes when one begins
and when it ends: odd while a write runs. A read that sees the same even
count before and after was made with no write running.
-}
newtype Window = Window (IORef Word64)

-- | A window with no write running.
newWindow :: IO Window
newWindow = Window <$> newIORef 0

-- | The count of the window.
windowCount :: Window -> IO Word64
windowCount (Window count) = readIORef count

-- | Is a write running?
windowOpen :: Window -> IO Bool
windowOpen window = odd <$> windowCount window

{- | Run an action with the window open. The action given first runs right
after the window opens, before the write. Opening and closing are
installed together, so an exception thrown to the thread after the
window opened, or while the opening action runs and does not wait, leaves
the window shut. An opening action that waits can be cancelled before the
window is open, and then the count is as it was found.
-}
inWindow :: IO () -> Window -> IO a -> IO a
inWindow opened (Window count) =
    bracket_ (bump >> opened) bump
  where
    bump = atomicModifyIORef' count (\n -> (n + 1, ()))

provider
    :: Network
    -> IO Word64
    -> ProviderStore
    -> IORef Cursor
    -> Window
    -> Provider
provider network clock store cursor epoch =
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

    -- the point and the seconds since it moved are of one moment: when a
    -- write ran during the read, the read is made again
    points request =
        guarded (pointsRequestNetwork request) (stable (50 :: Int))
      where
        stable 0 =
            pure $
                unavailable "the tip moved all through the read of the held point"
        stable tries = do
            before <- windowCount epoch
            tip <- readStore store tipPoint
            now <- clock
            Cursor _ since <- readIORef cursor
            after <- windowCount epoch
            if not (even before && before == after)
                then stable (tries - 1)
                else pure $ case tip of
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

    readAddress at address = do
        -- the moves of the tip before the read and after it: the tip was
        -- held all through the read only if none was made, and no write is
        -- still running whose move is not yet counted
        Cursor before _ <- readIORef cursor
        read' <- readStore store (outputsRead address)
        Cursor after _ <- readIORef cursor
        running <- windowOpen epoch
        case read' of
            Left refusal -> pure (Left refusal)
            Right (point, built, assetRoot, creators)
                | Just named <- namedPoint at
                , not (stoodStill point (before == after && not running) named) ->
                    pure . Left . RefuseUnavailablePoint $
                        UnavailablePointRefusal network named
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

    namedPoint = \case
        AtPoint named -> Just named
        AtTip -> Nothing

    -- the tip was the named point when the read began, and was not moved
    stoodStill point held named =
        held && fmap chainPoint point == Just named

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
