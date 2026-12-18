{- |
Module      : Provider.Interleave
Description : A chain prepared for reads that a writer interrupts
License     : Apache-2.0

The database wrapper that runs an action just before the n-th access of
a read, so a block or a rollback can be committed while the read is
open, and the small chain such cases start from: one block restored,
two followed, and the block that comes next.
-}
module Provider.Interleave
    ( Hook (..)
    , newHook
    , hooked
    , counting
    , writingDuring
    , Around (..)
    , writingAround
    , settle
    , Prepared (..)
    , prepared
    ) where

import Control.Concurrent.Async
    ( async
    , wait
    , waitCatch
    , withAsync
    )
import Control.Monad (forM_, when)
import Data.IORef
    ( IORef
    , atomicModifyIORef'
    , newIORef
    , readIORef
    , writeIORef
    )
import Data.Maybe (isJust)
import Database.KV.Database (Database (..))
import Provider.Blocks
import Provider.Chain
import System.Timeout (timeout)

{- | The chain the whole-block and same-point cases start from: one block
restored, two followed, and the block that comes next, which changes
every part of the store.
-}
data Prepared = Prepared
    { prBefore :: [(Event, Model)]
    , prTip :: Built
    , prTipModel :: Model
    , prNext :: Built
    , prNextModel :: Model
    }

prepared :: HeaderTemplate -> Prepared
prepared template =
    Prepared events tip model next nextModel
  where
    opening =
        [ TxSeed [] [OutputSeed 0 Nothing, OutputSeed 1 (Just 0)] True 0 Nothing
        , TxSeed
            []
            [OutputSeed 0 (Just 1), OutputSeed 2 Nothing, OutputSeed 0 Nothing]
            True
            0
            Nothing
        ]
    script =
        Script
            1
            [ Apply opening
            , Apply [TxSeed [0] [OutputSeed 0 Nothing] True 0 Nothing]
            , Apply [TxSeed [1] [OutputSeed 1 (Just 1)] True 0 Nothing]
            ]
    Expanded events _ = expand template emptyModel script
    (tip, model) = case reverse events of
        ((Applied _ b, m) : _) -> (b, m)
        _ -> error "prepared: the script ends with a block"
    (next, nextModel) =
        nextBlock
            template
            (btNumber tip + 1)
            (btSlot tip + 1)
            (Just (btHash tip))
            100000
            [ TxSeed
                [0, 1]
                [OutputSeed 0 (Just 0), OutputSeed 2 (Just 1)]
                True
                0
                Nothing
            , TxSeed [] [OutputSeed 1 Nothing] False 1 (Just (OutputSeed 2 Nothing))
            ]
            model

{- | A database that runs an action just before its n-th read of a value or
opening of an iterator.
-}
data Hook = Hook
    { hookCount :: IORef Int
    , hookAt :: IORef (Maybe (Int, IO ()))
    }

newHook :: IO Hook
newHook = Hook <$> newIORef 0 <*> newIORef Nothing

tick :: Hook -> IO ()
tick Hook{hookCount, hookAt} = do
    n <- atomicModifyIORef' hookCount (\k -> (k + 1, k + 1))
    planned <- readIORef hookAt
    forM_ planned $ \(at, action) ->
        when (n == at) $ do
            writeIORef hookAt Nothing
            action

hooked :: Hook -> Database IO cf t op -> Database IO cf t op
hooked hook db@Database{valueAt, newIterator, withSnapshot} =
    db
        { valueAt = \cf key -> tick hook >> valueAt cf key
        , newIterator = \cf -> tick hook >> newIterator cf
        , withSnapshot = \action -> withSnapshot (action . hooked hook)
        }

-- | Run the action and count the database accesses it made.
counting :: Hook -> IO a -> IO (Int, a)
counting Hook{hookCount} action = do
    writeIORef hookCount 0
    result <- action
    n <- readIORef hookCount
    pure (n, result)

{- | Run the read with the write made just before its n-th access. The
write runs on its own thread and must commit while the read is open: a
writer made to wait for the reader fails here and does not hang.
-}
writingDuring :: Hook -> Int -> IO () -> IO a -> IO a
writingDuring Hook{hookCount, hookAt} at write action = do
    writeIORef hookCount 0
    writeIORef hookAt (Just (at, bounded))
    result <- action
    left <- readIORef hookAt
    when (isJust left) $ fail "the read never reached the write"
    pure result
  where
    bounded =
        withAsync write $ \writer ->
            timeout 10000000 (wait writer)
                >>= maybe
                    (fail "the write did not commit while the read was open")
                    pure

{- | What a read did with a write scheduled inside it: the answer of the
read, whether the write had finished and what the store showed when the
read had given the write its moment, both as the read itself saw them.
-}
data Around a s = Around
    { arRead :: a
    , arFinishedInRead :: Bool
    , arSeen :: s
    }

-- | The microseconds a read gives a write it may be holding up, to end.
settle :: Int
settle = 200000

{- | Run the read with the write started on its own thread just before its
n-th access. The read waits a moment ('settle') for the write to end and
goes on whether it ended or not, and notes there, inside the read, which,
and what the given observation of the store shows then. The write is
waited for after the read has returned, and what it throws is thrown
here. Nothing is observed after the read returns.
-}
writingAround
    :: Hook -> Int -> IO () -> IO s -> IO a -> IO (Around a s)
writingAround Hook{hookCount, hookAt} at write observe action = do
    writeIORef hookCount 0
    started <- newIORef Nothing
    finishedInRead <- newIORef False
    seen <- newIORef Nothing
    writeIORef hookAt . Just . (,) at $ do
        writer <- async write
        writeIORef started (Just writer)
        timeout settle (waitCatch writer)
            >>= writeIORef finishedInRead . isJust
        observe >>= writeIORef seen . Just
    result <- action
    left <- readIORef hookAt
    when (isJust left) $ fail "the read never reached the write"
    writer <-
        readIORef started
            >>= maybe (fail "the write was never started") pure
    timeout 10000000 (wait writer)
        >>= maybe (fail "the write did not end after the read returned") pure
    finished <- readIORef finishedInRead
    readIORef seen
        >>= maybe
            (fail "the store was not observed inside the read")
            (pure . Around result finished)
