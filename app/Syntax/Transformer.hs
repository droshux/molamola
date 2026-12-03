module Syntax.Transformer (transform) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Syntax.Abstract (AST (..))
import Syntax.Abstract qualified as A
import Syntax.Concrete (BinOp (..), CST (..), CompleteRankCtx, Function (..), RankNotFound (..), UnaryOp (..), emptyCompleteRankCtx, getDeBrujin, lowerCtx, rank, withinComplete)
import Syntax.Concrete qualified as C
import Syntax.Rank (Rank (..))

transform :: CST -> Either RankNotFound AST
transform = transform' emptyCompleteRankCtx

transform' :: CompleteRankCtx -> CST -> Either RankNotFound AST
transform' ctx (V var) = Index <$> getDeBrujin ctx var
transform' _ (F f) = Right $ Flt f
transform' ctx (U op cst) = do
  r <- rank (lowerCtx ctx) cst
  -- Unless we know the argument is scalar in advance: wrap with a lambda to
  -- allow rank polymorphism
  let wrapper = if r == Just (Nat 0) then id else wrapLambda
  wrapper (unary op) <$> transform' ctx cst
  where
    -- Wrap unary operator with lambda, to allow rank polymorphism
    wrapLambda o = A.App (Lambda (Nat 0) (o (Index 0)))
-- Special case for infix application: don't wrap with lambdas
transform' ctx (B InfixApp lhs rhs) = A.App <$> transform' ctx lhs <*> transform' ctx rhs
transform' ctx (B op lhs rhs) = do
  lr <- rank (lowerCtx ctx) lhs
  rr <- rank (lowerCtx ctx) rhs
  let wrapped = case (lr, rr) of
        -- If we know both args are scalar: use the operator directly
        (Just (Nat 0), Just (Nat 0)) -> binary op
        -- otherwise : we need to wrap with two lambdas to allow rank polymorphism
        _ -> \l ->
          let fn = Lambda (Nat 0) (Lambda (Nat 0) (binary op (Index 1) (Index 0)))
           in A.App (A.App fn l)
  wrapped <$> transform' ctx lhs <*> transform' ctx rhs
transform' ctx (Fun f@(Function _ cst)) =
  let (recursive, r :| rs, newCtx) = withinComplete f ctx
      first = if recursive then Recurse r else Lambda r
      abstractions = first . lambdas rs
   in abstractions <$> transform' newCtx cst
  where
    lambdas :: [Rank] -> AST -> AST
    lambdas [] = id
    lambdas (r : rs) = Lambda r . lambdas rs
transform' ctx (C.App lhs rhs) = A.App <$> transform' ctx lhs <*> transform' ctx rhs
transform' _ C.Zilde = Right A.Zilde
transform' ctx (Tie lhs rhs) =
  let lhs' = transform' ctx lhs
      rhs' = transform' ctx rhs
      ctx' = lowerCtx ctx
   in case (rank ctx' lhs, rank ctx' rhs) of
        (Right (Just rl), Right (Just rr))
          -- If ranks are equal: treat as cat, fixing if both are scalars
          | rl == rr -> if rl == Nat 0 then (Cat . A.Fix <$> lhs') <*> (A.Fix <$> rhs') else Cat <$> lhs' <*> rhs'
          -- If one rank is less than the other: fix one before concating
          | rl + 1 == rr -> (Cat . A.Fix <$> lhs') <*> rhs'
          | rl == rr + 1 -> Cat <$> lhs' <*> (A.Fix <$> rhs')
          -- If they don't match up, throw an error
          | otherwise -> Left TieMismatch {lhsRank = rl, rhsRank = rr}
        -- If neither rank can be determined: treat as cat
        (Right _, Right _) -> Cat <$> lhs' <*> rhs'
        (Left err, _) -> Left err
        (_, Left err) -> Left err
transform' ctx (C.Fix cst) = A.Fix <$> transform' ctx cst
transform' ctx (C.Ite b lhs rhs) = A.Ite <$> transform' ctx b <*> transform' ctx lhs <*> transform' ctx rhs

unary :: UnaryOp -> AST -> AST
unary C.Not = A.Not
unary C.Floor = A.Floor
unary C.Ceil = A.Ceil
unary C.Neg = \case
  (Flt f) -> Flt $ -f
  other -> A.Sub (Flt 0) other

binary :: BinOp -> AST -> AST -> AST
binary C.Add = A.Add
binary C.Sub = A.Sub
binary C.Mul = A.Mul
binary C.Div = A.Div
binary C.Min = A.Min
binary C.Max = A.Max
binary C.Eq = A.Eq
binary C.NEq = A.NEq
binary C.LEq = A.LEq
binary C.GEq = A.GEq
binary C.Gt = A.Gt
binary C.Lt = A.Lt
binary C.InfixApp = A.App -- Technically not needed
