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
fixAndShiftBy m f (Sub lhs rhs) = Sub (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Mul lhs rhs) = Mul (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Div lhs rhs) = Div (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Floor a) = Floor (fixAndShiftBy m f a)
fixAndShiftBy m f (Ceil a) = Ceil (fixAndShiftBy m f a)
fixAndShiftBy m f (Eq lhs rhs) = Eq (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (NEq lhs rhs) = NEq (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Gt lhs rhs) = Gt (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Lt lhs rhs) = Lt (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (GEq lhs rhs) = GEq (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (LEq lhs rhs) = LEq (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Min lhs rhs) = Min (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Max lhs rhs) = Max (fixAndShiftBy m f lhs) (fixAndShiftBy m f rhs)
fixAndShiftBy m f (Not t) = Not (fixAndShiftBy m f t)
fixAndShiftBy m f (Ite b t0 t1) = Ite (fixAndShiftBy m f b) (fixAndShiftBy m f t0) (fixAndShiftBy m f t1)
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
subst (Sub lhs rhs) i t = Sub (subst lhs i t) (subst rhs i t)
subst (Mul lhs rhs) i t = Mul (subst lhs i t) (subst rhs i t)
subst (Div lhs rhs) i t = Div (subst lhs i t) (subst rhs i t)
subst (Floor a) i t = Floor (subst a i t)
subst (Ceil a) i t = Ceil (subst a i t)
subst (Eq lhs rhs) i t = Eq (subst lhs i t) (subst rhs i t)
subst (NEq lhs rhs) i t = NEq (subst lhs i t) (subst rhs i t)
subst (Gt lhs rhs) i t = Gt (subst lhs i t) (subst rhs i t)
subst (Lt lhs rhs) i t = Lt (subst lhs i t) (subst rhs i t)
subst (GEq lhs rhs) i t = GEq (subst lhs i t) (subst rhs i t)
subst (LEq lhs rhs) i t = LEq (subst lhs i t) (subst rhs i t)
subst (Min lhs rhs) i t = Min (subst lhs i t) (subst rhs i t)
subst (Max lhs rhs) i t = Max (subst lhs i t) (subst rhs i t)
subst (Not m) i t = Not (subst m i t)
subst (Ite b t0 t1) i t = Ite (subst b i t) (subst t0 i t) (subst t1 i t)
subst Zilde _ _ = Zilde
subst (Flt a) _ _ = Flt a

applyLambda :: AST -> AST -> AST
applyLambda m = shiftDown . subst m 0 . shiftUp

applyRecurse :: Rank -> AST -> AST -> AST
applyRecurse r m v =
  let selfCall = shiftUp $ shiftUp $ Recurse r m
      argument = shiftUp $ shiftUp v
   in shiftDown $ shiftDown $ subst (subst m 0 selfCall) 1 argument
