module Main (main) where

import Control.Monad (when)
import Provider.BackendSpec qualified as Backend
import Provider.ComposedSpec qualified as Composed
import Provider.EvidenceSpec qualified as Evidence
import Provider.MaterialSpec qualified as Material
import Provider.TransactionsSpec qualified as Transactions
import Test.Hspec (Spec)
import Test.Hspec.Runner
    ( Summary (..)
    , evaluateSummary
    , hspecResult
    )

{- | The examples of the suite. A suite that registered none of its cases
passes, so the count is asserted: a case that is not registered, or a
module that is left out of the list below, changes it.
-}
expectedExamples :: Int
expectedExamples = 142

spec :: Spec
spec = do
    Transactions.spec
    Composed.spec
    Evidence.spec
    Material.spec
    Backend.spec

main :: IO ()
main = do
    summary <- hspecResult spec
    when (summaryExamples summary /= expectedExamples) $
        ioError $
            userError $
                "the suite ran "
                    <> show (summaryExamples summary)
                    <> " examples, expected "
                    <> show expectedExamples
    evaluateSummary summary
