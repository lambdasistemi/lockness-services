{- |
Module      : Provider.Fixtures
Description : The real blocks of every era the fixtures hold
License     : Apache-2.0

Each fixture is a block of a real network, with the facts the provider
extracts from it and the transactions it carries read from its bytes
without the ledger.
-}
module Provider.Fixtures
    ( Fixture (..)
    , loadFixtures
    ) where

import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (fromMaybe)
import Data.Word (Word64)
import Lockness.Services.Archive.Extract (extractBlockFacts)
import Lockness.Services.Archive.Node (decodeBlock)
import Lockness.Services.Archive.Types
    ( BlockFacts
    , BlockPoint (..)
    )
import Provider.Wire (Carried, carriedFromWire)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

data Fixture = Fixture
    { fxName :: String
    , fxPoint :: BlockPoint
    , fxFacts :: BlockFacts
    , fxCarried :: [Carried]
    }

byronEpochSlots :: Word64
byronEpochSlots = 21600

loadFixtures :: IO [Fixture]
loadFixtures = do
    directory <-
        fromMaybe "test/fixtures" <$> lookupEnv "PROVIDER_FIXTURES"
    index <- BC.readFile (directory </> "blocks.tsv")
    mapM (loadOne directory) (drop 1 (BC.lines index))

loadOne :: FilePath -> ByteString -> IO Fixture
loadOne directory line = do
    let fields = BC.split '\t' line
        name = BC.unpack (fields !! 0)
        hexOf =
            either (error . ("fixture hash: " <>)) id
                . Base16.decode
                . (fields !!)
        point = BlockPoint (read (BC.unpack (fields !! 4))) (hexOf 5)
        path = directory </> "blocks" </> name <> ".bin"
    present <- doesFileExist path
    unless present (fail ("no fixture file " <> path))
    wire <- BS.readFile path
    block <- case decodeBlock byronEpochSlots wire of
        Right b -> pure b
        Left err -> fail ("fixture " <> name <> ": " <> err)
    pure
        (Fixture name point (extractBlockFacts block) (carriedFromWire wire))
