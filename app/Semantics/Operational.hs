module Semantics.Operational (bigStep, runBigStep, Error (..), reshape, rpoly, rpolyZ) where

import Control.Monad (when)
import Control.Monad.Except
import Control.Parallel qualified as P
import Control.Parallel.Strategies qualified as P
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified
import GHC.Natural (Natural)
import Semantics.DeBrujin (applyLambda, applyRecurse)
import Semantics.Shape (Shape (..), getList, lcm, rank)
import Syntax.Abstract (AST (..), ErrorNoExpectedRank, expectedRank, rows, unrows)
import Syntax.Rank (Rank (..))

data Error
  = NoIndex Natural
  | NonFloatArgs {operator :: String, lhs :: AST, rhs :: AST, issueWithRHS :: Bool}
  | NonFloatArg {ast :: AST}
  | NonBoolArg {ast :: AST}
  | CatScalar
      { lhs :: AST,
        rhs :: AST,
        scalar :: AST,
        issueWithRHS :: Bool
      }
  | CatShapeMismatch
      { lhsShape :: [Natural],
        rhsShape :: [Natural],
        lhs :: AST,
        lhsVal :: AST,
        rhs :: AST,
        rhsVal :: AST
      }
  | ApplyingNonApplicable AST
  | RankSmallerThanExpected {expected :: Rank, argument :: AST}
  | InvalidExpectedRank {err :: ErrorNoExpectedRank, argument :: AST}
  deriving (Show, Eq)

runBigStep :: ExceptT Error P.Eval a -> Either Error a
runBigStep = P.runEval . runExceptT

bigStep :: AST -> ExceptT Error P.Eval (AST, Shape)
-- Rules for constructing values and simplifying terms with zilde
bigStep m@(Flt _) = return (m, Shape []) -- FLT
bigStep m@(Lambda _ _) = return (m, Shape []) -- BOX
bigStep m@(Recurse _ _) = return (m, Shape []) -- BRX
bigStep Syntax.Abstract.Zilde = return (Syntax.Abstract.Zilde, Semantics.Shape.Zilde) -- ZIN
bigStep (Fix m) = do
  (v', shp) <- bigStep m
  return $ case shp of
    Shape s -> (Fix v', Shape (1 : s)) -- FIX
    Semantics.Shape.Zilde -> (Syntax.Abstract.Zilde, Semantics.Shape.Zilde) -- ZUF
bigStep (Cat m0 m1) =
  let mkCatScalarErr = CatScalar m0 m1
   in bigStep m0 >>= \case
        (_, Semantics.Shape.Zilde) -> bigStep m1 -- ZEL
        (v, Shape []) -> throwError $ mkCatScalarErr v False
        ev0@(v'0, Shape s0@(h0 : t0)) ->
          bigStep m1 >>= \case
            (_, Semantics.Shape.Zilde) -> return ev0 -- ZER
            (v, Shape []) -> throwError $ mkCatScalarErr v True
            (v'1, Shape s1@(h1 : t1)) ->
              if t0 == t1
                then return (Cat v'0 v'1, Shape $ (h0 + h1) : t0) -- CAT
                else
                  throwError $
                    CatShapeMismatch
                      { lhsShape = s0,
                        rhsShape = s1,
                        lhsVal = v'0,
                        rhsVal = v'1,
                        lhs = m0,
                        rhs = m1
                      }
-- Rules for applying terms to eachother
bigStep (App m0 m1) = do
  ev1@(v0, s0) <- bigStep m1
  bigStep m0 >>= \case
    (Syntax.Abstract.Zilde, _) -> throwError $ ApplyingNonApplicable m0
    (Lambda r m2, Shape []) | r == rank s0 -> bigStep $ applyLambda m2 v0 -- APL
    (Recurse r m2, Shape []) | r == rank s0 -> bigStep $ applyRecurse r m2 v0 -- APR
    ev0@(v, _) -> do
      -- APP
      er <- case expectedRank v of
        Left err -> throwError InvalidExpectedRank {err = err, argument = m0}
        Right er -> return er
      when (rank s0 < er) $
        throwError RankSmallerThanExpected {expected = er, argument = m1}
      if rank s0 == Syntax.Rank.Zilde
        && er == Syntax.Rank.Zilde
        then bigStep $ rpolyZ v -- APZ
        else throwMaybe (ApplyingNonApplicable m0) (rpoly er ev0 ev1) >>= bigStep -- APP
bigStep (Ite mb m0 m1) =
  bigStep mb >>= \case
    (Flt b, Shape []) | b == 0 || b == 1 -> if b == 1 then bigStep m0 else bigStep m1
    _ -> throwError NonBoolArg {ast = mb}
-- Rules for primitive floating point operators
bigStep (Add m0 m1) = primitiveFloat (+) "+" m0 m1
bigStep (Sub m0 m1) = primitiveFloat (-) "-" m0 m1
bigStep (Mul m0 m1) = primitiveFloat (*) "*" m0 m1
bigStep (Div m0 m1) = primitiveFloat (/) "/" m0 m1
bigStep (Eq m0 m1) = primitiveFloat h "=" m0 m1
  where
    h a b = if a == b then 1 else 0
bigStep (NEq m0 m1) = primitiveFloat h "!=" m0 m1
  where
    h a b = if a /= b then 1 else 0
bigStep (Gt m0 m1) = primitiveFloat h ">" m0 m1
  where
    h a b = if a > b then 1 else 0
bigStep (Lt m0 m1) = primitiveFloat h "<" m0 m1
  where
    h a b = if a < b then 1 else 0
bigStep (GEq m0 m1) = primitiveFloat h ">=" m0 m1
  where
    h a b = if a >= b then 1 else 0
bigStep (LEq m0 m1) = primitiveFloat h "<=" m0 m1
  where
    h a b = if a <= b then 1 else 0
bigStep (Min m0 m1) = primitiveFloat min "min" m0 m1
bigStep (Max m0 m1) = primitiveFloat max "max" m0 m1
bigStep (Floor m) = do
  a <- bigStep m >>= \case (Flt a, Shape []) -> return a; _ -> throwError $ NonFloatArg m
  return (Flt $ fromInteger $ floor a, Shape [])
bigStep (Ceil m) = do
  a <- bigStep m >>= \case (Flt a, Shape []) -> return a; _ -> throwError $ NonFloatArg m
  return (Flt $ fromInteger $ ceiling a, Shape [])
bigStep (Not m) = do
  let getFlt ev = case ev of (Flt a, Shape []) | a == 0 || a == 1 -> return a; _ -> throwError $ NonBoolArg m
  a <- bigStep m >>= getFlt
  let out = if a == 1 then 0 else 1
  return (Flt out, Shape [])

-- Free variables are stuck terms
bigStep (Index n) = throwError (NoIndex n)

-- Helper to evaluate primitive floating point operators
primitiveFloat :: (Float -> Float -> Float) -> String -> AST -> AST -> ExceptT Error P.Eval (AST, Shape)
primitiveFloat op opName m0 m1 = do
  let mkErr b = NonFloatArgs {operator = opName, lhs = m0, rhs = m1, issueWithRHS = b}
  let getFlt b ev = case ev of (Flt a, Shape []) -> return a; _ -> throwError (mkErr b)
  a0 <- parEval' (bigStep m0) >>= getFlt False -- Run LHS and RHS in parallel
  a1 <- bigStep m1 >>= getFlt True
  return (Flt $ op a0 a1, Shape [])

parEval' :: ExceptT Error P.Eval a -> ExceptT Error P.Eval a
parEval' = ExceptT . P.parEval . runExceptT

-- Helps lift the Maybe monad into the Except monad.
throwMaybe :: Error -> Maybe a -> ExceptT Error P.Eval a
throwMaybe _ (Just a) = return a
throwMaybe e Nothing = throwError e

-- Apply every element of an array to Zilde
rpolyZ :: AST -> AST
rpolyZ (Fix m) = Fix (rpolyZ m)
rpolyZ (Cat m0 m1) = Cat (rpolyZ m0) (rpolyZ m1)
rpolyZ m = App m Syntax.Abstract.Zilde

-- Core rank-polymorphism procedure
rpoly :: Rank -> (AST, Shape) -> (AST, Shape) -> Maybe AST
rpoly (Nat er) (v', Shape s) (v0, Shape s0) = do
  let (frnt, back) = flip splitAt s0 $ length s0 - fromIntegral er
  slcm <- Semantics.Shape.lcm (Shape s) (Shape frnt) >>= getList
  let lhs = reshape slcm s v'
  let rhs = reshape (slcm ++ back) s0 v0
  return $ lhs `P.par` rhs `P.pseq` applyArrays (length slcm) lhs rhs
  where
    -- reshape leaves its result in a known structure (thanks to foldr Cat)
    -- Therefore both arguements are going to have the same structure
    -- Therefore it is safe to mutually recurse
    -- We use a depth measure to ensure that arrays of the appropriate rank are
    -- applied to eachother
    applyArrays :: Int -> AST -> AST -> AST
    applyArrays d (Cat lhs1 lhs2) (Cat rhs1 rhs2) = Cat (applyArrays d lhs1 rhs1) (applyArrays d lhs2 rhs2)
    applyArrays 0 lhs rhs = App lhs rhs
    applyArrays d (Fix lhs) (Fix rhs) | d > 0 = Fix $ applyArrays (d - 1) lhs rhs
    applyArrays _ _ _ = undefined
-- The case of expected rank zilde is already handled by rpolyZ
-- and rpoly only works for non-zilde shapes
rpoly _ _ _ = Nothing

reshape :: [Natural] -> [Natural] -> AST -> AST
reshape target actual =
  let fixUp = nTimes Fix . (length target -) . length
   in copyData target . fixUp actual
  where
    nTimes :: (a -> a) -> Int -> a -> a
    nTimes _ 0 = id
    nTimes f n
      | n > 0 = f . nTimes f (n - 1)
      | otherwise = undefined

    -- Copy data until AST has given shape. Only works for non-zilde values
    -- Only works if the given shape is bigger than the original
    copyData :: [Natural] -> AST -> AST
    copyData [] ast = ast
    copyData (d : ds) ast =
      let unfix = \case Fix t -> t; t -> t
          parts = Fix . copyData ds . unfix <$> rows ast
          -- Evaluate parts in parallel so that the recursive calls are parallelised
          (first :| inf) = Data.List.NonEmpty.cycle (parts `P.using` P.evalTraversable P.rpar)
       in unrows $ first :| take (fromIntegral d - 1) inf
