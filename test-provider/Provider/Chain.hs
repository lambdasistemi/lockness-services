{- |
Module      : Provider.Chain
Description : Generated chains of Conway blocks and what they must leave
License     : Apache-2.0

A script is a list of steps: apply a new block, roll back some blocks,
apply again the block rolled back last. Its expansion is a list of
events, each with the model of the chain after it: the unspent outputs
and the transactions found by identifier. The model is computed here,
from the seeds, and never read back from the store.

The first blocks of a script may be restored rather than followed;
they cannot be rolled back.
-}
module Provider.Chain
    ( -- * Scripts
      Script (..)
    , Step (..)
    , TxSeed (..)
    , OutputSeed (..)
    , genScript
    , genTxSeed
    , shrinkScript

      -- * The model
    , Model (..)
    , Unspent (..)
    , emptyModel
    , seededModel
    , unspentAt
    , knownIds

      -- * Expansion
    , Event (..)
    , Expanded (..)
    , expand
    , nextBlock

      -- * Cases reached
    , Reached (..)
    , reached
    , addresses
    ) where

import Data.ByteString (ByteString)
import Data.List (inits, nub, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Word (Word32, Word64)
import Lockness.Services.Archive.Types (BlockPoint (..), TxId (..))
import Lockness.Services.Provider.Transactions (TransactionEntry (..))
import Provider.Blocks
import Test.QuickCheck
    ( Gen
    , chooseInt
    , elements
    , frequency
    , shrinkList
    , vectorOf
    )

-- | The addresses generated outputs pay.
addresses :: [Int]
addresses = [0, 1, 2]

data OutputSeed = OutputSeed
    { osAddress :: Int
    , osAsset :: Maybe Int
    }
    deriving stock (Eq, Show)

-- | A transaction before the chain says what it can spend.
data TxSeed = TxSeed
    { tsSpends :: [Int]
    -- ^ picks among the unspent outputs
    , tsOutputs :: [OutputSeed]
    , tsValid :: Bool
    , tsCollateral :: Int
    -- ^ pick of the collateral of an invalid transaction
    , tsReturn :: Maybe OutputSeed
    }
    deriving stock (Eq, Show)

data Step
    = Apply [TxSeed]
    | Rollback Int
    | Reapply
    deriving stock (Eq, Show)

data Script = Script
    { scRestored :: Int
    -- ^ how many of the first blocks are restored, not followed
    , scSteps :: [Step]
    }
    deriving stock (Eq, Show)

-- | An unspent output of the model.
data Unspent = Unspent
    { uAddress :: Int
    , uBytes :: ByteString
    , uAsset :: Maybe Int
    }
    deriving stock (Eq, Show)

-- | What the index must answer for a transaction.
type Entry = TransactionEntry

data Model = Model
    { mUnspent :: Map ByteString Unspent
    -- ^ by output reference
    , mTxs :: Map ByteString Entry
    -- ^ by transaction identifier
    , mPoint :: Maybe BlockPoint
    }
    deriving stock (Eq, Show)

emptyModel :: Model
emptyModel = Model Map.empty Map.empty Nothing

-- | A model of a store holding these outputs before any block.
seededModel :: [(ByteString, Unspent)] -> Model
seededModel outputs = emptyModel{mUnspent = Map.fromList outputs}

unspentAt :: Int -> Model -> [(ByteString, ByteString)]
unspentAt a model =
    [ (reference, uBytes u)
    | (reference, u) <- Map.toList (mUnspent model)
    , uAddress u == a
    ]

-- | What happens to the chain.
data Event
    = -- | A block applied; restored when the flag is set.
      Applied Bool Built
    | -- | A rollback to a block applied before.
      RolledBack Built Int

data Expanded = Expanded
    { exEvents :: [(Event, Model)]
    -- ^ each event with the model after it
    , exIds :: [TxId]
    -- ^ every identifier any block carried
    }

-- | A block on the chain, with the model after it.
data OnChain = OnChain
    { ocBuilt :: Built
    , ocAfter :: Model
    , ocFollowed :: Bool
    }

data Walk = Walk
    { wChain :: [OnChain]
    -- ^ the tip first
    , wUndone :: [OnChain]
    -- ^ the block to apply again first
    , wSlot :: Word64
    , wFee :: Word64
    , wRestore :: Int
    }

knownIds :: Expanded -> [TxId]
knownIds = exIds

modelOf :: Model -> [OnChain] -> Model
modelOf base = \case
    [] -> base
    (tip : _) -> ocAfter tip

{- | The next block on the chain of a model: resolve the seeds against
what is unspent, including what earlier transactions of the same block
create.
-}
nextBlock
    :: HeaderTemplate
    -> Word64
    -- ^ number
    -> Word64
    -- ^ slot
    -> Maybe ByteString
    -- ^ previous header hash
    -> Word64
    -- ^ fee of the first transaction, unique over the chain
    -> [TxSeed]
    -> Model
    -> (Built, Model)
nextBlock template number slot previous fee seeds model =
    ( built
    , after{mTxs = mTxs after <> Map.fromList entries, mPoint = Just point}
    )
  where
    (after, bodies) = foldl step (model, []) (zip [0 ..] seeds)
    built = buildBlock template number slot previous (reverse bodies)
    point = BlockPoint slot (btHash built)
    entries =
        [ (i, TransactionEntry point position valid carried)
        | (position, (i, carried, valid)) <-
            zip [0 :: Word32 ..] (btCarried built)
        ]
    step (current, done) (i, seed) =
        (apply current, body : done)
      where
        references = Map.keys (mUnspent current)
        pick n = references !! (n `mod` length references)
        picked
            | null references = []
            | otherwise = nub (pick <$> tsSpends seed)
        collateral
            | null references || tsValid seed = []
            | otherwise = [pick (tsCollateral seed)]
        body =
            Body
                { bdInputs = picked
                , bdOutputs = output <$> tsOutputs seed
                , bdFee = fee + i
                , bdValid = tsValid seed
                , bdCollateral = collateral
                , bdCollateralReturn =
                    if tsValid seed then Nothing else output <$> tsReturn seed
                }
        output (OutputSeed a asset) = outputAt a 2000000 asset
        transaction = builtTransactionId body
        created index (OutputSeed a asset) =
            ( referenceBytes transaction index
            , Unspent a (output (OutputSeed a asset)) asset
            )
        apply m
            | tsValid seed =
                m
                    { mUnspent =
                        foldr Map.delete (mUnspent m) picked
                            <> Map.fromList
                                (zipWith created [0 ..] (tsOutputs seed))
                    }
            | otherwise =
                m
                    { mUnspent =
                        foldr Map.delete (mUnspent m) collateral
                            <> Map.fromList
                                [ created (length (tsOutputs seed)) o
                                | Just o <- [tsReturn seed]
                                ]
                    }

-- | The events of a script on top of a model.
expand :: HeaderTemplate -> Model -> Script -> Expanded
expand template base (Script restored steps) =
    go (Walk [] [] 1 1000 restored) [] [] steps
  where
    go _ events ids [] = Expanded (reverse events) (nub ids)
    go walk events ids (s : rest) = case s of
        Apply seeds ->
            let tip = wChain walk
                previous = btHash . ocBuilt <$> firstOf tip
                (built, after) =
                    nextBlock
                        template
                        (fromIntegral (length tip))
                        (wSlot walk)
                        previous
                        (wFee walk)
                        seeds
                        (modelOf base tip)
                restoring = wRestore walk > 0
                walk' =
                    walk
                        { wChain =
                            OnChain built after (not restoring) : tip
                        , wUndone = []
                        , wSlot = wSlot walk + 1
                        , wFee = wFee walk + 100
                        , wRestore = wRestore walk - 1
                        }
             in go
                    walk'
                    ((Applied restoring built, after) : events)
                    (ids <> blockIds built)
                    rest
        Rollback depth ->
            -- only a followed block has a record to roll back to
            let followed = takeWhile ocFollowed (wChain walk)
                d = min depth (length followed - 1)
                (removed, kept) = splitAt d (wChain walk)
             in case kept of
                    (target : _)
                        | d > 0 ->
                            go
                                walk
                                    { wChain = kept
                                    , wUndone =
                                        reverse removed <> wUndone walk
                                    }
                                ( (RolledBack (ocBuilt target) d, ocAfter target)
                                    : events
                                )
                                ids
                                rest
                    _ -> go walk events ids rest
        Reapply -> case wUndone walk of
            (block : more) ->
                go
                    walk{wChain = block : wChain walk, wUndone = more}
                    ((Applied False (ocBuilt block), ocAfter block) : events)
                    ids
                    rest
            [] -> go walk events ids rest
    firstOf = \case [] -> Nothing; (x : _) -> Just x
    blockIds built = [TxId i | (i, _, _) <- btCarried built]

genOutput :: Gen OutputSeed
genOutput =
    OutputSeed
        <$> elements addresses
        <*> frequency
            [(2, pure Nothing), (1, Just <$> elements [0, 1])]

genTxSeed :: Gen TxSeed
genTxSeed = do
    spends <- chooseInt (0, 2)
    creates <- chooseInt (1, 3)
    TxSeed
        <$> vectorOf spends (chooseInt (0, 20))
        <*> vectorOf creates genOutput
        <*> frequency [(4, pure True), (1, pure False)]
        <*> chooseInt (0, 20)
        <*> frequency [(1, pure Nothing), (2, Just <$> genOutput)]

genSeeds :: Gen [TxSeed]
genSeeds = do
    n <- frequency [(2, pure 0), (3, pure 1), (5, chooseInt (2, 4))]
    vectorOf n genTxSeed

genScript :: Gen Script
genScript = do
    restored <- frequency [(2, pure 0), (3, chooseInt (1, 3))]
    opening <- vectorOf restored (Apply <$> genSeeds)
    following <-
        chooseInt (2, 3) >>= \k -> vectorOf k (Apply <$> genSeeds)
    n <- chooseInt (2, 10)
    rest <- vectorOf n genStep
    pure (Script restored (opening <> following <> rest))
  where
    genStep =
        frequency
            [ (5, Apply <$> genSeeds)
            , (3, Rollback <$> chooseInt (1, 3))
            , (3, pure Reapply)
            ]

shrinkScript :: Script -> [Script]
shrinkScript (Script restored steps) =
    [Script restored s | s <- shrinkList shrinkStep steps]
        <> [Script (restored - 1) steps | restored > 0]
  where
    shrinkStep = \case
        Apply seeds -> Apply <$> shrinkList (const []) seeds
        Rollback d -> [Rollback (d - 1) | d > 1]
        Reapply -> []

-- | Cases the generated chains must reach.
data Reached = Reached
    { rcBlocks :: Int
    , rcEmptyBlocks :: Int
    , rcInvalidWithCollateral :: Int
    , rcCollateralReturns :: Int
    , rcSpendsSameBlock :: Int
    , rcAssetOutputs :: Int
    , rcRollbacks :: Int
    , rcDeepRollbacks :: Int
    , rcForks :: Int
    , rcReapplied :: Int
    , rcRestored :: Int
    , rcSharedAddress :: Int
    }
    deriving stock (Eq, Show)

-- | Count the cases one script reaches.
reached :: HeaderTemplate -> Script -> Reached
reached template script =
    Reached
        { rcBlocks = length applied
        , rcEmptyBlocks = length [() | b <- blocks, null (btCarried b)]
        , rcInvalidWithCollateral =
            length
                [ ()
                | (b, before) <- withBefore
                , not (Map.null (mUnspent before))
                , (_, _, False) <- btCarried b
                ]
        , rcCollateralReturns =
            length
                [ ()
                | Apply seeds <- scSteps script
                , s <- seeds
                , not (tsValid s)
                , Just _ <- [tsReturn s]
                ]
        , rcSpendsSameBlock = sameBlock
        , rcAssetOutputs =
            length
                [ ()
                | (_, m) <- events
                , u <- Map.elems (mUnspent m)
                , Just _ <- [uAsset u]
                ]
        , rcRollbacks = length [() | (RolledBack{}, _) <- events]
        , rcDeepRollbacks =
            length [() | (RolledBack _ d, _) <- events, d >= 2]
        , rcForks = forks
        , rcReapplied = length hashes - Set.size (Set.fromList hashes)
        , rcRestored = length [() | (Applied True _, _) <- events]
        , rcSharedAddress =
            length
                [ ()
                | (_, m) <- events
                , a <- addresses
                , length (unspentAt a m) > 1
                ]
        }
  where
    Expanded events _ = expand template emptyModel script
    applied = [(b, m) | (Applied _ b, m) <- events]
    blocks = fst <$> applied
    hashes = btHash <$> blocks
    befores = emptyModel : (snd <$> events)
    withBefore =
        [ (b, before)
        | ((Applied _ b, _), before) <- zip events befores
        ]
    -- a block whose transactions leave fewer new outputs than they create
    sameBlock =
        length
            [ ()
            | ((Applied _ b, after), before) <- zip events befores
            , let createdIds = [i | (i, _, True) <- btCarried b]
            , i <- createdIds
            , referenceBytes i 0
                `notElem` Map.keys (mUnspent after <> mUnspent before)
            ]
    -- a rollback followed by a block the chain never held: applying the
    -- undone block again is not a fork
    forks =
        length
            [ ()
            | (earlier, (RolledBack{}, _) : (Applied _ b, _) : _) <-
                zip (inits events) (tails events)
            , btHash b `notElem` [btHash x | (Applied _ x, _) <- earlier]
            ]
