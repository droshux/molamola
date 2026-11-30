-- This module is heavily based off examples given by Sean Moss

module Semantics.DeBrujin (applyLambda, applyRecurse) where

import GHC.Natural (Natural)
import Syntax.Abstract (AST (..))
import Syntax.Rank (Rank)

fixAndShiftBy :: Natural -> (Natural -> Natural) -> AST -> AST
fixAndShiftBy m f (Index n)
  | m <= n = Index (f n)
  | otherwise = Index n
fixAndShiftBy m f (Lambda r t) = Lambda r $ fixAndShiftBy (m + 1) f t
fixAndShiftBy m f (Recurse r t) = Recurse r $ fixAndShiftBy (m + 2) f t
fixAndShiftBy m f (App lhs rhs) = App (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Cat lhs rhs) = Cat (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Fix t) = Fix $ fixAndShiftBy m f t
fixAndShiftBy m f (Add lhs rhs) = Add (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy _ _ Zilde = Zilde
fixAndShiftBy _ _ (Flt a) = Flt a

shiftUp :: AST -> AST
shiftUp = fixAndShiftBy 0 (+ 1)

shiftDown :: AST -> AST
shiftDown = fixAndShiftBy 0 (\x -> x - 1)

subst :: AST -> Natural -> AST -> AST
subst (Index n) i t
  | n == i = t
  | otherwise = Index n
subst (Lambda r s) i t = Lambda r $ subst s (i + 1) (shiftUp t)
subst (Recurse r s) i t = Recurse r $ subst s (i + 2) (shiftUp $ shiftUp t)
subst (App lhs rhs) i t = App (subst lhs i t) (subst rhs i t)
subst (Cat lhs rhs) i t = Cat (subst lhs i t) (subst rhs i t)
subst (Fix s) i t = Fix $ subst s i t
subst (Add lhs rhs) i t = Add (subst lhs i t) (subst rhs i t)
subst Zilde _ _ = Zilde
subst (Flt a) _ _ = Flt a

applyLambda :: AST -> AST -> AST
applyLambda m = shiftDown . subst m 0 . shiftUp

applyRecurse :: Rank -> AST -> AST -> AST
applyRecurse r m v =
  let selfCall = shiftUp $ shiftUp $ Recurse r m
      argument = shiftUp $ shiftUp v
   in shiftDown $ shiftDown $ subst (subst m 0 selfCall) 1 argument
