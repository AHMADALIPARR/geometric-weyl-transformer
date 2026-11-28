-- This file is part of Geometric Weyl Transformer.
-- Copyright (C) 2026 AHMAD ALI PARR / SnapKitty Research Lab
--
-- This program is free software: you can redistribute it and/or modify
-- it under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- This program is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program.  If not, see <https://www.gnu.org/licenses/>.

-- | Owned Weyl-fiber accumulators and polynomial normalization
-- workspaces.
--
-- An 'Accumulator' owns a running sparse-polynomial sum bounded by a
-- target fiber degree; a 'Workspace' owns a two-stage normalization
-- buffer (retained plus pending terms). Both are linear resources:
-- every step that takes one consumes it exactly once, so the same
-- accumulator cannot be consumed by two competing transitions.
--
-- As in "ConformalWeyl.Linear.State", the ownership half is linear and
-- the mathematics half is unrestricted. The polynomial payloads are
-- plain data; 'addToPayload', 'addTermToWorkspace', and
-- 'normalizeWsPayload' are ordinary pure functions built from
-- 'ConformalWeyl.WeylAlgebra' ('addP', 'truncateP', 'degree'), and the
-- linear steps are 'takeAccumulator' \/ 'sealAccumulator' \/
-- 'swapAccumulator' (and the workspace analogues), which move the
-- payload whole between the linear shell and the caller's hands. The
-- caller computes a new payload unrestrictedly and the linear swap
-- seals it in, returning the superseded payload in a 'Ur' carrier:
-- superseded data is auditable and disposable, and never folds back
-- into the retained sum.
--
-- Immutable mathematical objects stay unrestricted: polynomial
-- expressions, coefficients, metric values ('applyMetric'), and the
-- reusable Weyl commutator constant ('weylCommutator') are ordinary
-- values, freely shared and never threaded through linear arrows.
-- Linear resource consumption and mathematical linearity are different
-- things, and this module does not confuse them.
--
-- Discarded terms: 'addToPayload' and 'normalizeWsPayload' truncate
-- the retained sum to the target degree, so terms above the target are
-- dropped one-way and cannot re-enter the retained sum.

{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}

module ConformalWeyl.Linear.Weyl
  ( AccPayload(..)
  , Accumulator
  , WsPayload(..)
  , Workspace
  , AccError(..)
  , openAccumulator
  , openAccumulatorChecked
  , takeAccumulator
  , sealAccumulator
  , swapAccumulator
  , accumulatorPayload
  , addToPayload
  , addToPayloadChecked
  , accumulateTerms
  , accumulateChecked
  , closeAccumulator
  , openWorkspace
  , takeWorkspace
  , sealWorkspace
  , swapWorkspace
  , workspacePayload
  , addTermToWorkspace
  , normalizeWsPayload
  , normalizeWorkspace
  , closeWorkspace
  , applyMetric
  , weylCommutator
  , unurAccPayload
  , unurWsPayload
  ) where

import ConformalWeyl.Linear.Ownership (Outcome(..), Receipt, Token, Ur(..), move, spendToken)
import ConformalWeyl.WeylAlgebra (Polynomial, addP, degree, scaleP, truncateP, zeroP)
import Data.Complex (Complex(..))

-- | The mathematical payload of an 'Accumulator': the running sparse
-- polynomial sum and the target fiber degree that bounds it. Plain data.
data AccPayload = AccPayload
  { accPoly :: Polynomial
  , accTarget :: Int
  } deriving (Eq, Show)

-- | An owned Weyl-fiber accumulator. The payload is a single linear
-- field, so the accumulator is moved whole by every step.
data Accumulator where
  Accumulator :: AccPayload %1 -> Accumulator

instance Show Accumulator where
  show (Accumulator p) = "Accumulator " ++ show p

instance Eq Accumulator where
  Accumulator a == Accumulator b = a == b

-- | The mathematical payload of a 'Workspace': the normalized retained
-- sum, the pending unnormalized terms, and the target fiber degree.
-- Plain data.
data WsPayload = WsPayload
  { wsRetained :: Polynomial
  , wsPending :: Polynomial
  , wsTarget :: Int
  } deriving (Eq, Show)

-- | An owned polynomial normalization workspace. As 'Accumulator', the
-- payload is a single linear field.
data Workspace where
  Workspace :: WsPayload %1 -> Workspace

instance Show Workspace where
  show (Workspace p) = "Workspace " ++ show p

instance Eq Workspace where
  Workspace a == Workspace b = a == b

-- | What can go wrong while opening an accumulator or adding a term.
data AccError
  = NegativeTarget
  | DegreeOverflow
  deriving (Eq, Show)

-- | Open an accumulator bounded by the given target fiber degree,
-- spending a token to certify the opening. The receipt names the token
-- that paid for it.
openAccumulator :: Token %1 -> Int -> (Accumulator, Receipt)
openAccumulator tok target = (Accumulator (AccPayload zeroP target), spendToken tok)

-- | Open an accumulator, refusing a negative target. On failure the
-- token is returned through 'Failed' and stays owned.
openAccumulatorChecked :: Token %1 -> Int -> Outcome AccError Token (Accumulator, Receipt)
openAccumulatorChecked tok target
  | target < 0 = Failed NegativeTarget tok
  | otherwise = Done (openAccumulator tok target)

-- | Consume an accumulator and take its payload out, for the caller to
-- compute on and then seal back.
takeAccumulator :: Accumulator %1 -> AccPayload
takeAccumulator acc = case acc of Accumulator p -> p

-- | Seal a payload into an accumulator.
sealAccumulator :: AccPayload -> Accumulator
sealAccumulator p = Accumulator p

-- | Seal a caller-computed payload into an accumulator, returning the
-- superseded payload in a 'Ur' carrier. The superseded payload never
-- re-enters the new accumulator.
swapAccumulator :: Accumulator %1 -> AccPayload -> (Accumulator, Ur AccPayload)
swapAccumulator acc newPayload = case acc of Accumulator old -> (Accumulator newPayload, move old)

-- | Observe an accumulator's payload without consuming the accumulator.
-- For an accumulator held unrestrictedly by the caller.
accumulatorPayload :: Accumulator -> AccPayload
accumulatorPayload (Accumulator p) = p

-- | Add a polynomial term to a payload's running sum, truncating the
-- result to the target fiber degree. Terms above the target are
-- discarded one-way and do not re-enter the retained sum.
addToPayload :: AccPayload -> Polynomial -> AccPayload
addToPayload (AccPayload poly tgt) term =
  AccPayload (truncateP tgt (addP poly term)) tgt

-- | Add a term, refusing one whose own degree already exceeds the
-- target. Runs on the payload, so a failure leaves the caller's
-- accumulator untouched.
addToPayloadChecked :: AccPayload -> Polynomial -> Either AccError AccPayload
addToPayloadChecked p term
  | degree term > accTarget p = Left DegreeOverflow
  | otherwise = Right (addToPayload p term)

-- | Accumulate a list of terms into an accumulator, threading it
-- through a linear take and seal at each step.
accumulateTerms :: Accumulator -> [Polynomial] -> Accumulator
accumulateTerms acc [] = acc
accumulateTerms acc (t : ts) =
  accumulateTerms (sealAccumulator (addToPayload (takeAccumulator acc) t)) ts

-- | Accumulate one term, refusing a term whose degree exceeds the
-- target. On failure the accumulator is returned unconsumed.
accumulateChecked :: Accumulator -> Polynomial -> Either (AccError, Accumulator) Accumulator
accumulateChecked acc term
  | degree term > accTarget (accumulatorPayload acc) = Left (DegreeOverflow, acc)
  | otherwise = Right (sealAccumulator (addToPayload (takeAccumulator acc) term))

-- | Close an accumulator, spending a token to certify the close, and
-- take its final payload out. The receipt names the closing token.
closeAccumulator :: Token %1 -> Accumulator %1 -> (AccPayload, Receipt)
closeAccumulator tok acc = (takeAccumulator acc, spendToken tok)

-- | Open a normalization workspace bounded by the given target fiber
-- degree, spending a token to certify the opening.
openWorkspace :: Token %1 -> Int -> (Workspace, Receipt)
openWorkspace tok target = (Workspace (WsPayload zeroP zeroP target), spendToken tok)

-- | Consume a workspace and take its payload out.
takeWorkspace :: Workspace %1 -> WsPayload
takeWorkspace ws = case ws of Workspace p -> p

-- | Seal a payload into a workspace.
sealWorkspace :: WsPayload -> Workspace
sealWorkspace p = Workspace p

-- | Seal a caller-computed payload into a workspace, returning the
-- superseded payload in a 'Ur' carrier, as 'swapAccumulator'.
swapWorkspace :: Workspace %1 -> WsPayload -> (Workspace, Ur WsPayload)
swapWorkspace ws newPayload = case ws of Workspace old -> (Workspace newPayload, move old)

-- | Observe a workspace's payload without consuming the workspace.
workspacePayload :: Workspace -> WsPayload
workspacePayload (Workspace p) = p

-- | Add a polynomial term to a workspace's pending buffer, leaving the
-- retained sum untouched until normalization.
addTermToWorkspace :: WsPayload -> Polynomial -> WsPayload
addTermToWorkspace (WsPayload retained pending tgt) term =
  WsPayload retained (addP pending term) tgt

-- | Normalize a workspace payload: fold the pending terms into the
-- retained sum and truncate to the target fiber degree, leaving the
-- pending buffer empty. Terms above the target are discarded one-way.
normalizeWsPayload :: WsPayload -> WsPayload
normalizeWsPayload (WsPayload retained pending tgt) =
  WsPayload (truncateP tgt (addP retained pending)) zeroP tgt

-- | Normalize a workspace, threading it through a linear take and seal.
normalizeWorkspace :: Workspace -> Workspace
normalizeWorkspace ws = sealWorkspace (normalizeWsPayload (takeWorkspace ws))

-- | Close a workspace, spending a token to certify the close, and take
-- its final payload out. The receipt names the closing token. Pending
-- terms are returned as part of the payload, not silently dropped: run
-- 'normalizeWorkspace' first if they should be folded into the
-- retained sum before closing.
closeWorkspace :: Token %1 -> Workspace %1 -> (WsPayload, Receipt)
closeWorkspace tok ws = (takeWorkspace ws, spendToken tok)

-- | Scale a polynomial by a metric value. Metric values are
-- unrestricted mathematical data, not linear resources.
applyMetric :: Double -> Polynomial -> Polynomial
applyMetric g = scaleP (g :+ 0)

-- | The Weyl commutator @[x_j, p_j] = i@, with @hbar = 1@. A reusable
-- algebraic constant: unrestricted, freely shared.
weylCommutator :: Complex Double
weylCommutator = 0 :+ 1

-- | Unwrap a superseded accumulator payload carried in a 'Ur'.
unurAccPayload :: Ur AccPayload %1 -> AccPayload
unurAccPayload (Ur p) = p

-- | Unwrap a superseded workspace payload carried in a 'Ur'.
unurWsPayload :: Ur WsPayload %1 -> WsPayload
unurWsPayload (Ur p) = p
