module Syntax.Rank (Rank (..)) where

import GHC.Natural (Natural)

data Rank = Zilde | Nat Natural deriving (Show)

instance Num Rank where
  (+) Zilde r = r
  (+) r Zilde = r
  (+) (Nat r0) (Nat r1) = Nat $ r0 + r1

  -- The following aren't used but it is nice to have Num Rank because it lets
  -- us use numeric literals.
  (*) Zilde r = r
  (*) r Zilde = r
  (*) (Nat r0) (Nat r1) = Nat $ r0 * r1
  abs r = r
  signum Zilde = 0
  signum (Nat 0) = 0
  signum (Nat _) = 1
  fromInteger i = Nat (fromInteger i)
  negate r = r

instance Eq Rank where
  (==) Zilde Zilde = True
  (==) Zilde (Nat _) = False
  (==) (Nat _) Zilde = False
  (==) (Nat r0) (Nat r1) = r0 == r1

instance Ord Rank where
  (<=) Zilde _ = True
  (<=) (Nat _) Zilde = False
  (<=) (Nat r0) (Nat r1) = r0 <= r1
