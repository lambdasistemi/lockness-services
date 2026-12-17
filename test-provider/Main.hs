module Main (main) where

import Provider.TransactionsSpec qualified as Transactions
import Test.Hspec (hspec)

main :: IO ()
main = hspec Transactions.spec
