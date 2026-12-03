module Syntax.Abstract (AST (..), valueNonZilde, value, expectedRank, ErrorNoExpectedRank (..), isApplicable, rows, unrows, prettyPrint) where

import Control.Monad ((>=>))
import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..), append)
import GHC.Generics (Generic)
import GHC.Natural (Natural)
import Syntax.Rank (Rank (Zilde))

data AST
  = Index Natural
  | Lambda Rank AST
  | App AST AST
  | Recurse Rank AST
  | Zilde
  | Fix AST
  | Cat AST AST
  | Flt Float
  | Add AST AST
  | Sub AST AST
  | Mul AST AST
  | Div AST AST
  | Floor AST
  | Ceil AST
  | Eq AST AST
  | NEq AST AST
  | Gt AST AST
  | Lt AST AST
  | GEq AST AST
  | LEq AST AST
  | Not AST
  | Min AST AST
  | Max AST AST
  | Ite AST AST AST
  deriving (Generic, Show, Eq)

valueNonZilde :: AST -> Maybe AST
valueNonZilde m@(Lambda _ _) = Just m
valueNonZilde m@(Recurse _ _) = Just m
valueNonZilde m@(Flt _) = Just m
valueNonZilde (Fix m) = Fix <$> valueNonZilde m
valueNonZilde (Cat m0 m1) = Cat <$> (valueNonZilde m0 >>= fixed) <*> (valueNonZilde m1 >>= fixed)
  where
    -- Returns Nothing if concatenating two scalars directly
    -- Otherwise returns Just
    fixed t@(Fix _) = Just t
    fixed (Cat l r) = Cat <$> fixed l <*> fixed r
    fixed _ = Nothing
valueNonZilde _ = Nothing

value :: AST -> Maybe AST
value Syntax.Abstract.Zilde = Just Syntax.Abstract.Zilde
value m = valueNonZilde m

data ErrorNoExpectedRank = NonValueOrZilde | NoRank | NonUniformRank deriving (Show, Eq)

expectedRank :: AST -> Either ErrorNoExpectedRank Rank
expectedRank = maybe (Left NonValueOrZilde) Right . valueNonZilde >=> er
  where
    er :: AST -> Either ErrorNoExpectedRank Rank
    er (Lambda r _) = return r
    er (Recurse r _) = return r
    er (Fix v') = er v'
    er (Cat v'0 v'1) = do
      r0 <- er v'0
      r1 <- er v'1
      if r0 == r1 then return r0 else Left NonUniformRank
    er _ = Left NoRank

isApplicable :: AST -> Bool
isApplicable = isRight . expectedRank

-- Extract the top level elements of an array (not looking inside fixes)
rows :: AST -> NonEmpty AST
rows (Cat lhs rhs) = rows lhs `append` rows rhs
rows (Fix ast) = Fix ast :| []
rows ast = ast :| []

-- Combine a list of ASTs into one array
unrows :: NonEmpty AST -> AST
unrows (first :| rest) = foldl Cat first rest

prettyPrint :: AST -> String
prettyPrint ast = maybe "?" prettyPrint' (value ast)

prettyPrint' :: AST -> String
prettyPrint' ast = reduceR (\a x -> a ++ "_" ++ x) $ flip fmap (rows ast) $ \case
  Fix a@(Fix _) -> "[" ++ prettyPrint' a ++ "]"
  Fix a@(Cat _ _) -> "[" ++ prettyPrint' a ++ "]"
  Fix (Lambda Syntax.Rank.Zilde m) -> printBox m
  Fix Syntax.Abstract.Zilde -> printZilde
  Fix (Flt f) -> printFlt f
  (Lambda Syntax.Rank.Zilde m) -> printBox m
  Syntax.Abstract.Zilde -> printZilde
  (Flt f) -> printFlt f
  _ -> "?"
  where
    reduceR :: (a -> a -> a) -> NonEmpty a -> a
    reduceR f (a :| as) = foldl f a as

    printBox m = "{" ++ prettyPrint' m ++ "}"
    printZilde = "."
    printFlt f = if f - fromIntegral (floor f :: Int) == 0 then show (floor f :: Int) else show f
