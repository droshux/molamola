{-# OPTIONS_GHC -Wno-orphans #-}

module Syntax.Test (properties, equalUpToCatAssoc, NonZildeValue (..), liftNZV) where

import Data.Either (isRight)
import Data.Maybe (isNothing)
import Syntax.Abstract
  ( AST (..),
    ErrorNoExpectedRank (..),
    expectedRank,
    rows,
    unrows,
    value,
    valueNonZilde,
  )
import Syntax.Rank qualified
import Test.QuickCheck qualified as QC

properties :: QC.Property
properties =
  QC.label "Abstract syntax tests" $
    QC.conjoin
      [ QC.counterexample "valueNonZilde:" prop_valueNonZilde,
        QC.counterexample "value:" prop_value,
        QC.property prop_expectedRank_valueNonZilde,
        QC.counterexample "expected rank of concatenation:" prop_expectedRank_Cat,
        QC.property prop_rows_unrows,
        QC.counterexample "NonZildeValue type definition broken!" prop_ensureNZV
      ]

prop_valueNonZilde :: AST -> QC.Property
prop_valueNonZilde ast = case valueNonZilde ast of
  Nothing ->
    let zilde = QC.counterexample "failed but ast is not zilde" (ast QC.=== Zilde)
        hasInvalid = QC.counterexample "failed but ast has no invalid values" $ invalidValue ast
     in zilde QC..||. hasInvalid
  Just ast' ->
    let noInvalid = not (invalidValue ast)
        leavesUnchanged = QC.counterexample "does not leave values unchanged" $ ast' QC.=== ast
     in noInvalid QC..&&. leavesUnchanged

invalidValue :: AST -> Bool
invalidValue (Index _) = True
invalidValue (Lambda _ _) = False
invalidValue (Recurse _ _) = False
invalidValue Zilde = True
invalidValue (Flt _) = False
invalidValue (Fix a) = invalidValue a
invalidValue (Cat l r) = case (l, r) of
  (Fix _, Fix _) -> res
  (Fix _, Cat _ _) -> res
  (Cat _ _, Fix _) -> res
  (Cat _ _, Cat _ _) -> res
  _ -> True
  where
    res = invalidValue l || invalidValue r
invalidValue (App _ _) = True
invalidValue (Add _ _) = True
invalidValue (Sub _ _) = True
invalidValue (Mul _ _) = True
invalidValue (Div _ _) = True
invalidValue (Floor _) = True
invalidValue (Ceil _) = True
invalidValue (Eq _ _) = True
invalidValue (NEq _ _) = True
invalidValue (Gt _ _) = True
invalidValue (Lt _ _) = True
invalidValue (GEq _ _) = True
invalidValue (LEq _ _) = True
invalidValue (Min _ _) = True
invalidValue (Max _ _) = True
invalidValue (Not _) = True
invalidValue (Ite {}) = True

prop_value :: AST -> QC.Property
prop_value ast = case value ast of
  Nothing -> QC.counterexample "failed but ast is a valid value" $ invalidValueZ ast
  Just ast' ->
    let noInvalidValues = QC.counterexample "succeeded but ast contains an invalid value" $ not (invalidValueZ ast)
        leavesUnchanged = QC.counterexample "does not leave values unchanged" $ ast' QC.=== ast
     in noInvalidValues QC..&&. leavesUnchanged

invalidValueZ :: AST -> Bool
invalidValueZ Zilde = False
invalidValueZ ast = invalidValue ast

prop_expectedRank_Cat :: QC.Property
prop_expectedRank_Cat =
  QC.conjoin
    [ QC.counterexample
        "incorrect expected rank when combining terms with the same expected rank"
        $ h2 ((== Right True) . sameEr) expectedRank,
      QC.counterexample "incorrect error concatenating terms with different expected ranks" $
        h2 ((== Right False) . sameEr) (const $ Left NonUniformRank),
      QC.forAll QC.arbitrary $ \err ->
        QC.counterexample ("incorrect error when concatenating term without expected rank" ++ show err) $
          h (leftInvalid err) err QC..&&. h (rightInvalid err) err
    ]
  where
    sameEr (a, b) = do
      ar <- expectedRank a
      br <- expectedRank b
      return $ ar == br
    leftInvalid err (a, b) = Left err == expectedRank a && isRight (expectedRank b)
    rightInvalid err (a, b) = leftInvalid err (b, a)
    h f ex = QC.forAll (QC.suchThat QC.arbitrary2 f) $
      \(a, b) -> Left ex QC.=== expectedRank (tie a b)
    h2 f ex = QC.forAll (QC.suchThat QC.arbitrary2 f) $
      \(a, b) -> ex a QC.=== expectedRank (tie a b)

    -- Concatenate without breaking the "no concating scalars directly" rule
    tie a@(Fix _) b@(Fix _) = Cat a b
    tie a@(Fix _) b@(Cat _ _) = Cat a b
    tie a@(Cat _ _) b@(Fix _) = Cat a b
    tie a@(Cat _ _) b@(Cat _ _) = Cat a b
    tie a@(Fix _) b = Cat a (Fix b)
    tie a b@(Fix _) = Cat (Fix a) b
    tie a@(Cat _ _) b = Cat a (Fix b)
    tie a b@(Cat _ _) = Cat (Fix a) b
    tie a b = Cat (Fix a) (Fix b)

prop_expectedRank_valueNonZilde :: AST -> QC.Property
prop_expectedRank_valueNonZilde ast =
  isNothing (valueNonZilde ast) QC.==> QC.counterexample errMessage $ Left NonValueOrZilde QC.=== expectedRank ast
  where
    errMessage = "incorrect error trying to find expected rank of non-value or zilde term"

prop_rows_unrows :: QC.Property
prop_rows_unrows = QC.counterexample errMsg $
  QC.forAll QC.arbitrary $
    \(MkNZV ast) -> equalUpToCatAssoc ast (unrows $ rows ast)
  where
    errMsg = "rows/unrows is not an isomorphism on non-zilde values"

equalUpToCatAssoc :: AST -> AST -> Bool
equalUpToCatAssoc (Index i0) (Index i1) = i0 == i1
equalUpToCatAssoc (Index _) _ = False
equalUpToCatAssoc (Lambda r0 m0) (Lambda r1 m1) = r0 == r1 && equalUpToCatAssoc m0 m1
equalUpToCatAssoc (Lambda _ _) _ = False
equalUpToCatAssoc (App lhs0 rhs0) (App lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (App _ _) _ = False
equalUpToCatAssoc (Recurse r0 m0) (Recurse r1 m1) = r0 == r1 && equalUpToCatAssoc m0 m1
equalUpToCatAssoc (Recurse _ _) _ = False
equalUpToCatAssoc Zilde Zilde = True
equalUpToCatAssoc Zilde _ = False
equalUpToCatAssoc (Fix m0) (Fix m1) = equalUpToCatAssoc m0 m1
equalUpToCatAssoc (Fix _) _ = False
equalUpToCatAssoc (Flt a0) (Flt a1) = a0 == a1
equalUpToCatAssoc (Flt _) _ = False
equalUpToCatAssoc (Add lhs0 rhs0) (Add lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (Add _ _) _ = False
equalUpToCatAssoc (Sub lhs0 rhs0) (Sub lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (Sub _ _) _ = False
equalUpToCatAssoc (Mul lhs0 rhs0) (Mul lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (Mul _ _) _ = False
equalUpToCatAssoc (Div lhs0 rhs0) (Div lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (Div _ _) _ = False
equalUpToCatAssoc (Floor a0) (Floor a1) = equalUpToCatAssoc a0 a1
equalUpToCatAssoc (Floor _) _ = False
equalUpToCatAssoc (Ceil a0) (Ceil a1) = equalUpToCatAssoc a0 a1
equalUpToCatAssoc (Ceil _) _ = False
equalUpToCatAssoc (Eq lhs0 rhs0) (Eq lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (Eq _ _) _ = False
equalUpToCatAssoc (NEq lhs0 rhs0) (NEq lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (NEq _ _) _ = False
equalUpToCatAssoc (Gt lhs0 rhs0) (Gt lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (Gt _ _) _ = False
equalUpToCatAssoc (Lt lhs0 rhs0) (Lt lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (Lt _ _) _ = False
equalUpToCatAssoc (GEq lhs0 rhs0) (GEq lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (GEq _ _) _ = False
equalUpToCatAssoc (LEq lhs0 rhs0) (LEq lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (LEq _ _) _ = False
equalUpToCatAssoc (Min lhs0 rhs0) (Min lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (Min _ _) _ = False
equalUpToCatAssoc (Max lhs0 rhs0) (Max lhs1 rhs1) = equalUpToCatAssoc lhs0 lhs1 && equalUpToCatAssoc rhs0 rhs1
equalUpToCatAssoc (Max _ _) _ = False
equalUpToCatAssoc (Not m0) (Not m1) = equalUpToCatAssoc m0 m1
equalUpToCatAssoc (Not _) _ = False
equalUpToCatAssoc (Ite b0 x0 y0) (Ite b1 x1 y1) = threqCatAssoc b0 x0 y0 b1 x1 y1
equalUpToCatAssoc (Ite {}) _ = False
equalUpToCatAssoc (Cat (Cat a0 b0) c0) (Cat (Cat a1 b1) c1) = threqCatAssoc a0 b0 c0 a1 b1 c1
equalUpToCatAssoc (Cat (Cat a0 b0) c0) (Cat a1 (Cat b1 c1)) = threqCatAssoc a0 b0 c0 a1 b1 c1
equalUpToCatAssoc (Cat a0 (Cat b0 c0)) (Cat (Cat a1 b1) c1) = threqCatAssoc a0 b0 c0 a1 b1 c1
equalUpToCatAssoc (Cat a0 (Cat b0 c0)) (Cat a1 (Cat b1 c1)) = threqCatAssoc a0 b0 c0 a1 b1 c1
equalUpToCatAssoc (Cat a0 b0) (Cat a1 b1) = equalUpToCatAssoc a0 a1 && equalUpToCatAssoc b0 b1
equalUpToCatAssoc (Cat _ _) _ = False

threqCatAssoc :: AST -> AST -> AST -> AST -> AST -> AST -> Bool
threqCatAssoc a0 b0 c0 a1 b1 c1 =
  equalUpToCatAssoc a0 a1
    && equalUpToCatAssoc b0 b1
    && equalUpToCatAssoc c0 c1

-- Wrapper containing nonzilde values
newtype NonZildeValue = MkNZV AST

prop_ensureNZV :: NonZildeValue -> QC.Property
prop_ensureNZV (MkNZV ast) = value ast QC.=/= Nothing QC..&&. ast QC.=/= Zilde

liftNZV :: (AST -> AST) -> NonZildeValue -> NonZildeValue
liftNZV f (MkNZV ast) = MkNZV (f ast)

instance QC.Arbitrary NonZildeValue where
  arbitrary = QC.suchThatMap QC.arbitrary (fmap MkNZV . valueNonZilde)
  shrink (MkNZV ast) = map MkNZV $ QC.shrink ast

instance Show NonZildeValue where
  show (MkNZV ast) = show ast

instance QC.Arbitrary Syntax.Rank.Rank where
  -- Randomly generated Ranks are only zilde 1/4 of the time
  arbitrary = QC.frequency [(3, Syntax.Rank.Nat <$> QC.arbitrary), (1, return Syntax.Rank.Zilde)]
  shrink Syntax.Rank.Zilde = []
  shrink (Syntax.Rank.Nat _) = [Syntax.Rank.Zilde]

instance QC.Arbitrary AST where
  arbitrary = QC.sized arbitrary'
    where
      arbitrary' n =
        QC.oneof $
          [ Index <$> QC.arbitrary,
            pure Zilde,
            Flt <$> QC.arbitrary
          ]
            ++ if n <= 0
              then []
              else
                [ Lambda
                    <$> QC.arbitrary
                    <*> arbitrary' (n - 1),
                  Recurse
                    <$> QC.arbitrary
                    <*> arbitrary' (n - 1),
                  Fix <$> arbitrary' (n - 1),
                  App <$> arbitrary' (n `div` 2) <*> arbitrary' (n `div` 2),
                  Cat <$> arbitrary' (n `div` 2) <*> arbitrary' (n `div` 2),
                  Add <$> arbitrary' (n `div` 2) <*> arbitrary' (n `div` 2)
                ]
  shrink ast = shrinkToZilde ast ++ QC.genericShrink ast
    where
      shrinkToZilde Zilde = []
      shrinkToZilde _ = [Zilde]

instance QC.Arbitrary ErrorNoExpectedRank where
  arbitrary = QC.oneof $ map return [NonValueOrZilde, NoRank, NonUniformRank]
