{-# OPTIONS_GHC -Wno-orphans #-}

module Semantics.Test (properties) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (fromMaybe, isJust, isNothing)
import GHC.Natural (Natural)
import Semantics.Operational (Error (..), bigStep, reshape, rpoly, rpolyZ, runBigStep)
import Semantics.Shape
import Syntax.Abstract (AST (..), expectedRank, unrows, value, valueNonZilde)
import Syntax.Rank (Rank (..))
import Syntax.Test (NonZildeValue (MkNZV), equalUpToCatAssoc)
import Test.QuickCheck qualified as QC
import Test.QuickCheck.Monadic qualified as QCM

properties :: QC.Property
properties =
  QC.label "Operational Semantics" $
    QC.conjoin
      [ QC.label "Shape" $
          QC.conjoin
            [ QC.property prop_lcm_zilde,
              QC.property prop_lcm_rank,
              QC.counterexample "non-zilde value has no shape or shape zilde" prop_shape_vnz
            ],
        QC.label "Big step" $
          QC.conjoin
            [ QC.counterexample "rpolyZ does not apply each term to zilde" prop_rpolyZ,
              QC.counterexample "shape of reshaped array does not match target" prop_reshape_final_shape,
              QC.counterexample "reshape of two arrays does not give them the same Cat structure" prop_reshape_concistent_structure,
              QC.counterexample "reshaping an array to it's own shape is not identity (up to Cat structure)" prop_reshape_identity,
              QC.counterexample "issue with rpoly" prop_rpoly,
              prop_bigStep_value,
              QC.label "Big step rules" prop_bigStep_rules,
              prop_apply_zilde,
              prop_invalid_er,
              prop_rank_too_small,
              QC.property prop_free_var,
              prop_bigStep_ITE_invalid,
              prop_bigStep_ITE_valid
            ],
        QC.label "Example programs" $
          QC.conjoin
            [ QC.counterexample "cartesian product" prop_example_cartesian_product,
              QC.counterexample "addition" prop_example_addition,
              QC.counterexample "half" prop_example_half,
              QC.counterexample "factorial" prop_example_factorial,
              QC.counterexample "fibbonacci" prop_example_fibbonacci
            ]
      ]

prop_example_cartesian_product :: QC.Property
prop_example_cartesian_product =
  let cart = Lambda (Nat 0) (Lambda (Nat 1) (Lambda (Nat 0) (App (App (Index 2) (Index 1)) (Index 0))))
      plus = Lambda (Nat 0) (Lambda (Nat 0) (Add (Index 0) (Index 1)))
      lhs = Cat (Cat (Fix (Flt 0)) (Fix (Flt 1))) (Fix (Flt 2))
      rhs = Cat (Fix (Flt 3)) (Cat (Fix (Flt 4)) (Fix (Flt 5)))
      expr = App (App (App cart plus) lhs) rhs
      expected =
        Cat
          (Fix (Cat (Cat (Fix (Flt 3)) (Fix (Flt 4))) (Fix (Flt 5))))
          ( Cat
              (Fix (Cat (Cat (Fix (Flt 4)) (Fix (Flt 5))) (Fix (Flt 6))))
              (Fix (Cat (Cat (Fix (Flt 5)) (Fix (Flt 6))) (Fix (Flt 7))))
          )
   in case runBigStep (bigStep expr) of
        Left err -> QC.counterexample (show err) False
        Right (got, gotShape) ->
          let errMessage = "Expected: " ++ show expected ++ "\n Got: " ++ show got
           in QC.counterexample errMessage (equalUpToCatAssoc expected got) QC..&&. Just gotShape QC.=== shape expected

prop_example_addition :: Float -> Float -> QC.Property
prop_example_addition m n =
  let expr = Lambda (Nat 0) (Lambda (Nat 0) (Add (Index 1) (Index 0)))
   in runBigStep (bigStep $ App (App expr (Flt m)) (Flt n)) QC.=== Right (Flt (m + n), Shape [])

prop_example_half :: Float -> QC.Property
prop_example_half a =
  let expr = Lambda (Nat 0) (Floor (Div (Index 0) (Flt 2)))
      expected = fromInteger (floor (a / 2))
   in runBigStep (bigStep $ App expr (Flt a)) QC.=== Right (Flt expected, Shape [])

prop_example_factorial :: Natural -> QC.Property
prop_example_factorial n =
  let expr = Recurse (Nat 0) (Ite (Lt (Index 1) (Flt 2)) (Flt 1) (Mul (Index 1) (App (Index 0) (Sub (Index 1) (Flt 1)))))
      -- Compute fact using floats to ensure that precision behaviour is the same
      expected = Right (Flt $ fact $ fromIntegral n, Shape [])
   in runBigStep (bigStep $ App expr (Flt $ fromIntegral n)) QC.=== expected
  where
    fact a
      | a < 2 = 1
      | otherwise = a * fact (a - 1)

prop_example_fibbonacci :: Natural -> QC.Property
prop_example_fibbonacci n =
  let expr = Recurse (Nat 0) (Ite (Lt (Index 1) (Flt 2)) (Index 1) (Add (App (Index 0) (Sub (Index 1) (Flt 1))) (App (Index 0) (Sub (Index 1) (Flt 2)))))
      expected = Right (Flt $ fib $ fromIntegral n, Shape [])
   in runBigStep (bigStep $ App expr (Flt $ fromIntegral n)) QC.=== expected
  where
    fib a
      | a < 2 = a
      | otherwise = fib (a - 1) + fib (a - 2)

prop_lcm_zilde :: Shape -> Shape -> QC.Property
prop_lcm_zilde s0 s1 =
  s0 == Semantics.Shape.Zilde || s1 == Semantics.Shape.Zilde QC.==>
    isNothing $
      Semantics.Shape.lcm s0 s1

prop_lcm_rank :: Shape -> Shape -> QC.Property
prop_lcm_rank s0 s1 =
  s0 /= Semantics.Shape.Zilde && s1 /= Semantics.Shape.Zilde QC.==>
    fmap rank (Semantics.Shape.lcm s0 s1) QC.=== Just (max (rank s0) (rank s1))

prop_shape_vnz :: NonZildeValue -> QC.Property
prop_shape_vnz (MkNZV ast) = QC.counterexample errMsg $ shape ast QC.=/= Nothing QC..&&. shape ast QC.=/= Just Semantics.Shape.Zilde
  where
    errMsg = "Failing NZV: " ++ show ast

prop_reshape_final_shape :: QC.Property
prop_reshape_final_shape = monadic' $ do
  -- Target shape must be small and non-zilde.
  targetShape <- QCM.pick shapeForReshape
  (ast, currentShape) <- QCM.pick (astFor Nothing)
  QCM.monitor (QC.counterexample $ "Before Shape: " ++ show currentShape)
  QCM.monitor (QC.counterexample $ "Before AST: " ++ show ast)

  -- The actual target is the LCM of the current and target shape (easier than
  target <- run' "Failed to get current shape" $ Semantics.Shape.lcm targetShape (Shape currentShape) >>= getList
  QCM.monitor (QC.counterexample $ "Target Shape: " ++ show target)

  let resultAST = reshape target currentShape ast
  QCM.monitor (QC.counterexample $ "After AST: " ++ show resultAST)
  result <- run' "Failed to get result's shape" $ shape resultAST >>= getList
  QCM.monitor (QC.counterexample $ "After Shape: " ++ show result)

  return $ target QC.=== result QC..&&. isJust (valueNonZilde resultAST)

prop_reshape_concistent_structure :: QC.Property
prop_reshape_concistent_structure = monadic' $ do
  (ast1, shp1) <- QCM.pick (astFor Nothing)
  QCM.monitor (QC.counterexample $ "LHS Ast: " ++ show ast1)
  QCM.monitor (QC.counterexample $ "LHS Shape: " ++ show shp1)

  (ast2, shp2) <- QCM.pick (astFor Nothing)
  QCM.monitor (QC.counterexample $ "RHS Ast: " ++ show ast2)
  QCM.monitor (QC.counterexample $ "RHS Shape: " ++ show shp2)

  slcm <- run' "Failed to get LCM of shapes" $ Semantics.Shape.lcm (Shape shp1) (Shape shp2) >>= getList
  QCM.monitor (QC.counterexample $ "LCM of shapes: " ++ show slcm)

  let res1 = describe $ reshape slcm shp1 ast1
  let res2 = describe $ reshape slcm shp2 ast2

  return $ res1 QC.=== res2
  where
    describe :: AST -> String
    describe (Fix a) = "(" ++ describe a ++ ")"
    describe (Cat a b) = describe a ++ describe b
    describe _ = "."

prop_reshape_identity :: QC.Property
prop_reshape_identity = QCM.monadic (fromMaybe $ QC.property False) $ do
  (ast, shp) <- QCM.pick (astFor Nothing)
  let res = reshape shp shp ast
  return $ equalUpToCatAssoc res ast

-- The implementation isn't performant enough to support enormous data
shapeForReshape :: QC.Gen Shape
shapeForReshape = flip QC.suchThat (/= Semantics.Shape.Zilde) $ QC.scale (min 5) QC.arbitrary

astFor :: Maybe Rank -> QC.Gen (AST, [Natural])
astFor r = do
  shp <- QC.suchThatMap shapeForReshape getList
  ast <- genValue r (Shape shp)
  return (ast, shp)

prop_rpolyZ :: NonZildeValue -> QC.Property
prop_rpolyZ (MkNZV ast) =
  let before = describe ast
      after = describe $ rpolyZ ast
      expected = map (\case '.' -> 'X'; 'X' -> '_'; c -> c) before
   in after QC.=== expected
  where
    describe :: AST -> String
    describe (App _ Syntax.Abstract.Zilde) = "X"
    describe (Fix a) = "(" ++ describe a ++ ")"
    describe (Cat a b) = describe a ++ describe b
    describe _ = "."

prop_rpoly :: QC.Property
prop_rpoly = QCM.monadic (fromMaybe $ QC.counterexample "OH NO" False) $ do
  (lhs, lhss, er) <- QCM.pick $ QC.suchThat astForRpolyLHS $ \(_, _, er) -> er <= 5
  QCM.monitor (QC.counterexample $ "LHS Ast: " ++ show lhs)
  QCM.monitor (QC.counterexample $ "LHS Shape: " ++ show lhss)
  QCM.monitor (QC.counterexample $ "Expected rank: " ++ show er)

  -- Rank of RHS must be >= than expected rank of LHS
  (rhs, rhss) <- QCM.pick $ QC.suchThat (astFor Nothing) $ \(_, rhss) -> rank (Shape rhss) >= er
  QCM.monitor (QC.counterexample $ "RHS Ast: " ++ show rhs)
  QCM.monitor (QC.counterexample $ "RHS Shape: " ++ show rhss)

  res <- QCM.run $ rpoly er (lhs, lhss) (rhs, Shape rhss)
  QCM.monitor $ QC.counterexample $ "Result: " ++ show res
  return $ QC.counterexample "Result is not made up of Apps w/ appropriate ranks" $ rankMatches res
  where
    -- Ensure array is made up of Apps,
    -- where the expected rank of the left equals the rank of the right
    rankMatches :: AST -> Bool
    rankMatches (Fix a) = rankMatches a
    rankMatches (Cat a b) = rankMatches a && rankMatches b
    rankMatches (App a b) =
      Just True == do
        er <- either (const Nothing) Just $ expectedRank a
        r <- rank <$> shape b
        return $ er == r
    rankMatches _ = False

    astForRpolyLHS :: QC.Gen (AST, Shape, Rank)
    astForRpolyLHS = do
      er <- QC.suchThat QC.arbitrary (/= Syntax.Rank.Zilde)
      QC.suchThatMap (astFor (Just er)) $ \(ast, shp) ->
        -- must be an array not a scalar
        if rank (Shape shp) > 0 then Just (ast, Shape shp, er) else Nothing

prop_bigStep_value :: QC.Property
prop_bigStep_value = QC.forAll (QC.suchThat QC.arbitrary (isRight . runBigStep . bigStep)) $
  \ast -> case runBigStep $ bigStep ast of
    Right (res, shp) ->
      QC.counterexample "ast result of bigStep is not a value" (isJust $ value res)
        QC..&&. QC.counterexample "shape result of bigStep does not match shape of ast result " (shape res QC.=== Just shp)
    Left _ -> QC.discard -- The suchThat above ensures bigStep will always succeed

prop_apply_zilde :: QC.Property
prop_apply_zilde = QC.forAll generator $ \((m0, _, _), (m1, _, _)) -> runBigStep (bigStep $ App m0 m1) QC.=== Left (ApplyingNonApplicable m0)
  where
    generator = (,) <$> bigStepPremise (\ast _ -> ast == Syntax.Abstract.Zilde) <*> bigStepPremise (\_ _ -> True)

prop_invalid_er :: QC.Property
prop_invalid_er = QC.forAll generator $ \(m0, m1, err) -> runBigStep (bigStep $ App m0 m1) QC.=== Left (InvalidExpectedRank err m0)
  where
    generator = do
      (m0, err) <- QC.suchThatMap (bigStepPremise (\ast _ -> ast /= Syntax.Abstract.Zilde)) $ \(m, v, _) -> case expectedRank v of
        Left err -> Just (m, err)
        _ -> Nothing
      (m1, _, _) <- bigStepPremise (\_ _ -> True)
      return (m0, m1, err)

prop_rank_too_small :: QC.Property
prop_rank_too_small = QC.forAll generator $
  \(m0, m1, r) -> runBigStep (bigStep $ App m0 m1) QC.=== Left (RankSmallerThanExpected r m1)
  where
    generator = do
      r <- QC.suchThat QC.arbitrary (/= Syntax.Rank.Zilde)
      shp <- shapeForReshape
      m0 <- Cat Syntax.Abstract.Zilde <$> genValue (Just r) shp
      (m1, _, _) <- bigStepPremise $ \_ -> (< r) . rank
      return (m0, m1, r)

prop_free_var :: Natural -> QC.Property
prop_free_var i = runBigStep (bigStep $ Index i) QC.=== Left (NoIndex i)

prop_bigStep_ITE_invalid :: QC.Property
prop_bigStep_ITE_invalid = QC.forAll generator $
  \(b, m0, m1) ->
    let ast = Cat Syntax.Abstract.Zilde (Ite b m0 m1)
     in runBigStep (bigStep ast) QC.=== Left (NonBoolArg b)
  where
    generator = do
      (badB, _, _) <- bigStepPremise invalidBool
      (lhs, _, _) <- bigStepPremise $ \_ _ -> True
      (rhs, _, _) <- bigStepPremise $ \_ _ -> True
      return (badB, lhs, rhs)
    invalidBool (Flt a) (Shape []) | a == 0 || a == 1 = False
    invalidBool _ _ = True

prop_bigStep_ITE_valid :: QC.Property
prop_bigStep_ITE_valid = QC.forAll generator $ \(expr, expt) -> runBigStep (bigStep expr) QC.=== expt
  where
    generator = do
      (mb, b, _) <- bigStepPremise validBool
      (m0, v0, s0) <- bigStepPremise $ \_ _ -> True
      (m1, v1, s1) <- bigStepPremise $ \ast _ -> ast /= v0
      let expr = Cat Syntax.Abstract.Zilde (Ite mb m0 m1)
      let expt = Right $ if b == Flt 1 then (v0, s0) else (v1, s1)
      return (expr, expt)
    validBool (Flt a) (Shape []) = a == 1 || a == 0
    validBool _ _ = False

prop_bigStep_rules :: QC.Property
prop_bigStep_rules =
  QC.conjoin
    [ h "FLT" prop_bigStep_FLT,
      h "BOX" prop_bigStep_BOX,
      h "BRX" prop_bigStep_BRX,
      h "ZIN" prop_bigStep_ZIN,
      h "FIX" prop_bigStep_FIX,
      h "ZUF" prop_bigStep_ZUF,
      h "ZEL/ZER" prop_bigStep_ZEL_ZER,
      h "ADD" prop_bigStep_ADD,
      h "SUB" prop_bigStep_SUB,
      h "MUL" prop_bigStep_MUL,
      h "DIV" prop_bigStep_DIV,
      h "MIN" prop_bigStep_MIN,
      h "MAX" prop_bigStep_MAX,
      h "EQQ" prop_bigStep_EQQ,
      h "NEQ" prop_bigStep_NEQ,
      h "LEQ" prop_bigStep_LEQ,
      h "GEQ" prop_bigStep_GEQ,
      h "LET" prop_bigStep_LET,
      h "GRT" prop_bigStep_GRT,
      h "CAT" prop_bigStep_CAT,
      h "NOT" prop_bigStep_NOT
    ]
  where
    h name = QC.counterexample ("Rule: " ++ name)

basicRule :: AST -> AST -> Shape -> QC.Property
basicRule term expTerm expShape = let res = runBigStep $ bigStep term in res QC.=== Right (expTerm, expShape)

prop_bigStep_FLT :: Float -> QC.Property
prop_bigStep_FLT a = basicRule (Flt a) (Flt a) (Shape [])

prop_bigStep_BOX :: Rank -> AST -> QC.Property
prop_bigStep_BOX r m = basicRule (Lambda r m) (Lambda r m) (Shape [])

prop_bigStep_BRX :: Rank -> AST -> QC.Property
prop_bigStep_BRX r m = basicRule (Recurse r m) (Recurse r m) (Shape [])

prop_bigStep_ZIN :: QC.Property
prop_bigStep_ZIN = basicRule Syntax.Abstract.Zilde Syntax.Abstract.Zilde Semantics.Shape.Zilde

prop_bigStep_FIX :: QC.Property
prop_bigStep_FIX = QC.forAll (bigStepPremise nonZildeShape) $ \case
  (ast, val, Shape shp) -> basicRule (Fix ast) (Fix val) (Shape (1 : shp))
  _ -> QC.discard -- Other cases already handled by generator
  where
    nonZildeShape _ (Shape _) = True
    nonZildeShape _ _ = False

prop_bigStep_CAT :: QC.Property
prop_bigStep_CAT = QC.forAll generator $ \case
  -- Both non-scalar
  ((m0, v'0, Shape s0@(h0 : t0)), (m1, v'1, Shape s1@(h1 : t1))) ->
    if t0 == t1
      -- Almost never going to be this case but whatever
      then QC.label "CAT Tail match!" $ basicRule (Cat m0 m1) (Cat v'0 v'1) (Shape (h0 + h1 : t0))
      else
        let res = runBigStep $ bigStep (Cat m0 m1)
            expected =
              Left
                CatShapeMismatch
                  { lhsShape = s0,
                    rhsShape = s1,
                    lhs = m0,
                    rhs = m1,
                    lhsVal = v'0,
                    rhsVal = v'1
                  }
         in res QC.=== expected
  ((m0, v, Shape []), (m1, _, _)) -> expectCatScalar m0 m1 v False
  ((m0, _, _), (m1, v, Shape [])) -> expectCatScalar m0 m1 v True
  _ -> QC.discard -- Other cases handled by ZEL/ZER, blocked by generator
  where
    generator = (,) <$> bigStepPremise nonZilde <*> bigStepPremise nonZilde
    nonZilde Syntax.Abstract.Zilde Semantics.Shape.Zilde = False
    nonZilde _ _ = True
    expectCatScalar :: AST -> AST -> AST -> Bool -> QC.Property
    expectCatScalar m0 m1 v rhs =
      let res = runBigStep $ bigStep $ Cat m0 m1
          expected = Left $ CatScalar m0 m1 v rhs
       in res QC.=== expected

prop_bigStep_ZUF :: QC.Property
prop_bigStep_ZUF = QC.forAll (bigStepPremise evalsToZilde) $ \(m, _, _) -> basicRule (Fix m) Syntax.Abstract.Zilde Semantics.Shape.Zilde
  where
    evalsToZilde Syntax.Abstract.Zilde Semantics.Shape.Zilde = True
    evalsToZilde _ _ = False

prop_bigStep_ZEL_ZER :: QC.Property
prop_bigStep_ZEL_ZER =
  QC.forAll (bigStepPremise isNonScalar) $
    \(m, v, s) ->
      basicRule (Cat Syntax.Abstract.Zilde m) v s QC..&&. basicRule (Cat m Syntax.Abstract.Zilde) v s
  where
    isNonScalar _ (Shape (_ : _)) = True
    isNonScalar _ _ = False

prop_bigStep_NOT :: Bool -> QC.Property
prop_bigStep_NOT b = QC.forAll (bigStepPremise evalsToB) $ \case
  (m, Flt a, _) -> basicRule (Not m) (Flt $ if a == 1 then 0 else 1) (Shape [])
  _ -> QC.discard -- Filtered by evalsToB
  where
    evalsToB (Flt a) (Shape []) | a == 0 || a == 1 = if b then a == 1 else a == 0
    evalsToB _ _ = False

floatRuleWithPredicate :: (Float -> Float -> Bool) -> (AST -> AST -> AST) -> (Float -> Float -> Float) -> QC.Property
floatRuleWithPredicate p cons op = QC.forAll generator $ \case
  ((m0, Flt a0, _), (m1, Flt a1, _)) | p a0 a1 -> basicRule (cons m0 m1) (Flt $ op a0 a1) (Shape [])
  _ -> QC.discard -- Filtered out by evalsToFlt above
  where
    generator = (,) <$> bigStepPremise evalsToFlt <*> bigStepPremise evalsToFlt
    evalsToFlt (Flt _) (Shape []) = True
    evalsToFlt _ _ = False

floatRule :: (AST -> AST -> AST) -> (Float -> Float -> Float) -> QC.Property
floatRule = floatRuleWithPredicate (const $ const True)

prop_bigStep_ADD :: QC.Property
prop_bigStep_ADD = floatRule Add (+)

prop_bigStep_SUB :: QC.Property
prop_bigStep_SUB = floatRule Sub (-)

prop_bigStep_MUL :: QC.Property
prop_bigStep_MUL = floatRule Mul (*)

prop_bigStep_DIV :: QC.Property
prop_bigStep_DIV = floatRuleWithPredicate (const (> 0)) Div (/)

prop_bigStep_MIN :: QC.Property
prop_bigStep_MIN = floatRule Min min

prop_bigStep_MAX :: QC.Property
prop_bigStep_MAX = floatRule Max max

prop_bigStep_EQQ :: QC.Property
prop_bigStep_EQQ = floatRule Eq $ \a b -> if a == b then 1 else 0

prop_bigStep_NEQ :: QC.Property
prop_bigStep_NEQ = floatRule NEq $ \a b -> if a /= b then 1 else 0

prop_bigStep_LEQ :: QC.Property
prop_bigStep_LEQ = floatRule LEq $ \a b -> if a <= b then 1 else 0

prop_bigStep_GEQ :: QC.Property
prop_bigStep_GEQ = floatRule GEq $ \a b -> if a >= b then 1 else 0

prop_bigStep_LET :: QC.Property
prop_bigStep_LET = floatRule Lt $ \a b -> if a < b then 1 else 0

prop_bigStep_GRT :: QC.Property
prop_bigStep_GRT = floatRule Gt $ \a b -> if a > b then 1 else 0

bigStepPremise :: (AST -> Shape -> Bool) -> QC.Gen (AST, AST, Shape)
bigStepPremise p = QC.suchThatMap QC.arbitrary $ \ast -> do
  (val, shp) <- either (const Nothing) Just $ runBigStep $ bigStep ast
  if p val shp then return (ast, val, shp) else Nothing

-- Generates an extremely simple value with a given shape,
genValue :: Maybe Rank -> Shape -> QC.Gen AST
genValue _ Semantics.Shape.Zilde = pure Syntax.Abstract.Zilde
genValue r (Shape []) =
  let next = pure (Flt 0) -- QC.scale (\x -> max 0 $ x - 1) QC.arbitrary
   in QC.oneof $ case r of
        Nothing ->
          [ Flt <$> QC.arbitrary,
            Lambda
              <$> QC.arbitrary
              <*> next,
            Recurse
              <$> QC.arbitrary
              <*> next
          ]
        Just er ->
          [ Lambda er <$> next,
            Recurse er <$> next
          ]
genValue r (Shape (d : ds)) = do
  h <- genValue r (Shape ds)
  t <- QC.vectorOf (fromEnum $ d - 1) $ genValue r (Shape ds)
  return $ unrows $ Fix <$> h :| t

-- Helper for monadic properties
monadic' :: (QC.Testable a) => QCM.PropertyM (Either String) a -> QC.Property
monadic' = QCM.monadic (either (\s -> QC.counterexample s $ QC.property False) id)

-- Use a Maybe in a monadic property, providing an error message if it is none
run' :: String -> Maybe a -> QCM.PropertyM (Either String) a
run' errMsg = QCM.run . maybe (Left errMsg) Right

instance QC.Arbitrary Shape where
  -- Randomly generated Shapes are only zilde 1/4 of the time
  arbitrary =
    QC.frequency
      [ (3, Shape <$> QC.listOf (fmap (+ 1) QC.arbitrary)),
        (1, return Semantics.Shape.Zilde)
      ]
  shrink Semantics.Shape.Zilde = []
  shrink (Shape _) = [Semantics.Shape.Zilde]
