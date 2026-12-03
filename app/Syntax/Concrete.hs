module Syntax.Concrete
  ( Var (..),
    RankCtx,
    emptyRankCtx,
    within,
    CompleteRankCtx,
    emptyCompleteRankCtx,
    withinComplete,
    lowerCtx,
    RankNotFound (..),
    getRank,
    UnaryOp (..),
    BinOp (..),
    CST (..),
    rank,
    Function (..),
    isRecursive,
    completeRankInfo,
    getDeBrujin,
  )
where

import Control.Monad (when)
import Data.List ((!?))
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import GHC.Natural (Natural)
import Syntax.Rank (Rank (..))

newtype RankCtx = Ctx [[Rank]]

-- Stores the full inferred rank information of the function we're in
-- Cannot be used until the number of variables for each function (including
-- self calls) is known.
newtype CompleteRankCtx = CCtx [(Bool, NonEmpty Rank)]

emptyRankCtx :: RankCtx
emptyRankCtx = Ctx []

emptyCompleteRankCtx :: CompleteRankCtx
emptyCompleteRankCtx = CCtx []

within :: [Rank] -> RankCtx -> RankCtx
within rs (Ctx ctx) = Ctx (rs : ctx)

withinComplete :: Function -> CompleteRankCtx -> (Bool, NonEmpty Rank, CompleteRankCtx)
withinComplete f (CCtx ctx) =
  let rec = isRecursive f
      info = completeRankInfo f
   in (rec, info, CCtx ((rec, info) : ctx))

-- Lowers a complete rank context to just a rank context
lowerCtx :: CompleteRankCtx -> RankCtx
lowerCtx (CCtx ctx) = Ctx $ map (NE.toList . snd) ctx

data RankNotFound
  = LiftTooHigh {badLift :: Natural, maxLift :: Maybe Natural}
  | TieMismatch {lhsRank :: Rank, rhsRank :: Rank}
  | FunctionNotRecursive {selfLift :: Natural}
  | IteBoolNonScalar {gotRank :: Rank}
  deriving (Eq, Ord)

-- Get rank from context for a variable.
-- Returns nothing if variable is self reference,
-- Returns the expected rank of the variable otherwise (defaults to zero if no
-- rank given)
getRank :: RankCtx -> Var -> Either RankNotFound Rank
getRank (Ctx ctx) (Var {index, lift}) = do
  let errMsg = LiftTooHigh lift $ case length ctx of 0 -> Nothing; l -> Just (fromIntegral l - 1)
  ranks <- maybe (Left errMsg) Right $ ctx !? fromIntegral lift
  case index of
    Nothing -> return $ Nat 0 -- Self call is a Recurse construct so is scalar
    Just i -> let mbr = ranks !? fromIntegral i in return $ fromMaybe (Nat 0) mbr

-- Gets the DeBrujin index of a variable, based off the complete rank context
getDeBrujin :: CompleteRankCtx -> Var -> Either RankNotFound Natural
getDeBrujin (CCtx ctx) (Var {index, lift}) = do
  let errMsg = LiftTooHigh lift $ case length ctx of 0 -> Nothing; l -> Just (fromIntegral l - 1)
  (recursive, ranks) <- maybe (Left errMsg) Right $ ctx !? fromIntegral lift
  -- Add up the number of jumps needed for each lift level
  let accountForLift = sum $ map (uncurry contribution) $ take (fromIntegral lift) ctx
  case index of
    Nothing ->
      if recursive
        then return $ fromIntegral accountForLift
        -- This should never happen in practice because of the way isRecursive
        -- is defined. However, it is better to have an error here just in case.
        else Left FunctionNotRecursive {selfLift = lift}
    Just i ->
      let db = fromIntegral $ accountForLift + length ranks - 1 - fromIntegral i
       in return $ if recursive then db + 1 else db
  where
    contribution rec rs = let s = length rs in if rec then s + 1 else s

data Var = Var
  { index :: Maybe Natural, -- Nothing => Self reference
    lift :: Natural
  }
  deriving (Show)

data CST
  = V Var
  | F Float
  | U UnaryOp CST
  | B BinOp CST CST
  | Fun Function
  | App CST CST
  | Zilde
  | Tie CST CST
  | Fix CST
  | Ite CST CST CST
  deriving (Show)

data UnaryOp = Not | Neg | Floor | Ceil deriving (Show)

data BinOp
  = Add
  | Sub
  | Mul
  | Div
  | Min
  | Max
  | Eq
  | NEq
  | LEq
  | GEq
  | Gt
  | Lt
  | InfixApp
  deriving (Show)

-- Attempt to determine the rank of a CST in advance, returns Nothing if it
-- cannot be determined before runtime.
rank :: RankCtx -> CST -> Either RankNotFound (Maybe Rank)
rank ctx (V var) = Just <$> getRank ctx var
rank _ (F _) = Right $ Just $ Nat 0
rank ctx (Fix cst) = case rank ctx cst of
  Right (Just r) -> Right $ Just $ r + 1
  other -> other
rank ctx (U _ cst) = rank ctx cst
rank ctx (Tie l r) = do
  mbrl <- rank ctx l
  mbrr <- rank ctx r
  case (mbrl, mbrr) of
    (Just rl, Just rr) | rl == rr -> Right $ Just (1 + rl)
    (Just rl, Just rr) | rl - 1 == rr || rl + 1 == rr -> Right $ Just $ max rl rr
    _ -> Right Nothing
-- Special case for infix application: just defers to app
rank ctx (B InfixApp l r) = rank ctx $ App l r
rank ctx (B _ l r) = do
  rl <- rank ctx l
  rr <- rank ctx r
  return $ max rl rr
rank _ (Fun _) = Right $ Just $ Nat 0
rank _ (App _ _) = Right Nothing -- We can't know the rank of an applied term
rank _ Syntax.Concrete.Zilde = Right $ Just Syntax.Rank.Zilde
rank ctx (Ite b lhs rhs) = do
  -- If we know b is non-scalar: error
  rank ctx b >>= \case
    Just br -> when (br /= Nat 0) $ Left IteBoolNonScalar {gotRank = br}
    Nothing -> return ()
  mblr <- rank ctx lhs
  mbrr <- rank ctx rhs
  -- If we know both clauses have the same rank in advance use that rank
  return $ case (mblr, mbrr) of
    (Just lr, Just rr) | lr == rr -> Just lr
    _ -> Nothing

data Function = Function [Rank] CST deriving (Show)

isRecursive :: Function -> Bool
isRecursive (Function _ c) = findSelf 0 c
  where
    findSelf ll (V (Var {index = Nothing, lift})) = lift == ll
    findSelf _ (V _) = False
    findSelf ll (Fun (Function _ cst)) = findSelf (ll + 1) cst
    findSelf ll (U _ cst) = findSelf ll cst
    findSelf ll (B _ lhs rhs) = findSelf ll lhs || findSelf ll rhs
    findSelf ll (Tie lhs rhs) = findSelf ll lhs || findSelf ll rhs
    findSelf ll (App lhs rhs) = findSelf ll lhs || findSelf ll rhs
    findSelf ll (Fix cst) = findSelf ll cst
    findSelf _ (F _) = False
    findSelf _ Syntax.Concrete.Zilde = False
    findSelf ll (Ite b lhs rhs) = findSelf ll b || findSelf ll lhs || findSelf ll rhs

-- Returns the expected ranks of all arguments, including implicit ones
-- Returns a single expected rank of zilde if function has no arguments
completeRankInfo :: Function -> NonEmpty Rank
completeRankInfo (Function explicit cst) = case maxIndex 0 cst of
  Just i -> take1Plus (max i $ fromIntegral $ max 0 $ length explicit - 1) $ NE.prependList explicit $ NE.repeat (Nat 0)
  Nothing -> Syntax.Rank.Zilde :| []
  where
    maxIndex ll (V (Var {index = Just i, lift})) | lift == ll = Just i
    maxIndex _ (V _) = Nothing
    maxIndex ll (Fun (Function _ c)) = maxIndex (ll + 1) c
    maxIndex ll (U _ c) = maxIndex ll c
    maxIndex ll (B _ l r) = max (maxIndex ll l) (maxIndex ll r)
    maxIndex ll (App l r) = max (maxIndex ll l) (maxIndex ll r)
    maxIndex ll (Tie l r) = max (maxIndex ll l) (maxIndex ll r)
    maxIndex ll (Fix c) = maxIndex ll c
    maxIndex _ (F _) = Nothing
    maxIndex _ Syntax.Concrete.Zilde = Nothing
    maxIndex ll (Ite b l r) = max (maxIndex ll b) (max (maxIndex ll l) (maxIndex ll r))

    -- take1Plus n xs takes one more than n elements from xs
    -- Ensuring nonempty answer
    take1Plus :: Natural -> NonEmpty a -> NonEmpty a
    take1Plus 0 (x :| _) = x :| []
    take1Plus n (x :| xs) = x :| take (fromIntegral n) xs

instance Show RankNotFound where
  show (LiftTooHigh {badLift, maxLift}) = "Too many variable lifts: " ++ show badLift ++ " (max: " ++ show maxLift ++ ")"
  show (TieMismatch {lhsRank, rhsRank}) = "Ranks of Tie arguments are incompatible: " ++ show lhsRank ++ " and " ++ show rhsRank
  show (FunctionNotRecursive {selfLift}) = "Function with lift " ++ show selfLift ++ " is not recursive."
  show (IteBoolNonScalar {gotRank}) = "Boolean part of if construct must be scalar, got: " ++ show gotRank
