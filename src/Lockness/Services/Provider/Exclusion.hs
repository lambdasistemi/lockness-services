{- |
Module      : Lockness.Services.Provider.Exclusion
Description : Reads that share, and a writer that excludes them
License     : Apache-2.0

A lock between the reads of a held point and the commits of the store.
Any number of reads share it; a commit holds it alone. A commit that
is waiting is let in before the reads that come after it, so it waits
for the reads already open and for no others.

A thread cancelled while it waits leaves the lock as it found it, and a
thread cancelled while it holds it releases it. The lock is not
reentrant: a thread that holds it must not ask for it again.
-}
module Lockness.Services.Provider.Exclusion
    ( Exclusion
    , newExclusion
    , sharing
    , exclusively
    ) where

import Control.Concurrent.STM
    ( TVar
    , atomically
    , modifyTVar'
    , newTVarIO
    , readTVar
    , retry
    , writeTVar
    )
import Control.Exception (bracket_, finally, mask, onException)
import Control.Monad (when)

-- | Who holds the lock and who waits for it.
data State = State
    { readers :: !Int
    -- ^ the reads that hold it
    , writers :: !Int
    -- ^ the commits that hold it or wait for it
    , running :: !Bool
    -- ^ a commit holds it
    }

-- | The lock.
newtype Exclusion = Exclusion (TVar State)

-- | A lock nobody holds.
newExclusion :: IO Exclusion
newExclusion = Exclusion <$> newTVarIO (State 0 0 False)

{- | Run an action holding the lock with the other reads, once no commit
holds it or waits for it.
-}
sharing :: Exclusion -> IO a -> IO a
sharing (Exclusion state) = bracket_ enter leave
  where
    enter = atomically $ do
        now <- readTVar state
        when (writers now > 0) retry
        writeTVar state now{readers = readers now + 1}
    leave =
        atomically . modifyTVar' state $ \now ->
            now{readers = readers now - 1}

{- | Run an action holding the lock alone, once the reads that hold it
have returned. The action runs as it would outside the lock.
-}
exclusively :: Exclusion -> IO a -> IO a
exclusively (Exclusion state) action = mask $ \restore -> do
    atomically . modifyTVar' state $ \now ->
        now{writers = writers now + 1}
    atomically
        ( do
            now <- readTVar state
            when (readers now > 0 || running now) retry
            writeTVar state now{running = True}
        )
        `onException` leave False
    restore action `finally` leave True
  where
    leave held =
        atomically . modifyTVar' state $ \now ->
            now
                { writers = writers now - 1
                , running = running now && not held
                }
