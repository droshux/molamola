module Semantics.Shape (Shape (..), Semantics.Shape.lcm, rank, getList, shape) where

import Control.Monad ((>=>))
import GHC.Natural (Natural)
import Syntax.Abstract (AST (..), value)
import Syntax.Rank (Rank (..))

data Shape = Zilde | Shape [Natural] deriving (Show)

lcm :: Shape -> Shape -> Maybe Shape
lcm Semantics.Shape.Zilde _ = Nothing
lcm _ Semantics.Shape.Zilde = Nothing
lcm (Shape s0) (Shape s1) =
  let maxLen = max (length s0) (length s1)
      prepend s = replicate (maxLen - length s) 1 ++ s
   in Just $ Shape $ zipWith Prelude.lcm (prepend s0) (prepend s1)

rank :: Shape -> Rank
rank Semantics.Shape.Zilde = Syntax.Rank.Zilde
rank (Shape s) = Nat $ fromIntegral $ length s

getList :: Shape -> Maybe [Natural]
getList (Shape s) = Just s
getList _ = Nothing

instance Eq Shape where
  (==) Semantics.Shape.Zilde Semantics.Shape.Zilde = True
  (==) (Shape s0) (Shape s1) = s0 == s1
  (==) _ _ = False

shape :: AST -> Maybe Shape
shape = value >=> valueShape
  where
    valueShape :: AST -> Maybe Shape
    valueShape (Cat lhs rhs) = do
      sl <- valueShape lhs
      sr <- valueShape rhs
      case (sl, sr) of
        (Shape (hl : tl), Shape (hr : t2)) | tl == t2 -> return $ Shape (hl + hr : tl)
        _ -> Nothing
    valueShape (Fix ast) =
      valueShape ast >>= \case
        Semantics.Shape.Zilde -> Nothing
        Shape s -> return $ Shape (1 : s)
    valueShape Syntax.Abstract.Zilde = return Semantics.Shape.Zilde
    valueShape _ = return $ Shape []
