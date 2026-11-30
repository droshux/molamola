module Main (main) where

import Semantics.Test qualified
import Syntax.Test qualified
import Test.QuickCheck qualified as QC

main :: IO ()
main = QC.quickCheck $ QC.conjoin [Syntax.Test.properties, Semantics.Test.properties]
