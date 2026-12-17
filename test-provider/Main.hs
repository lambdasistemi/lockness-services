module Main (main) where

import Provider.ComposedSpec qualified as Composed
import Provider.TransactionsSpec qualified as Transactions
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
    Transactions.spec
    Composed.spec
