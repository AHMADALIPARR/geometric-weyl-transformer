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

-- | Fedosov recursion state as a linear resource.
--
-- A 'Recursion' owns one bounded Fedosov recursion: a formal-series
-- value advanced degree by degree under the Fedosov degree convention
-- @deg_F = deg_y + 2 * deg_hbar@, toward a target degree, with the
-- remaining budget @remaining = targetDegree - currentDegree@ tracked
-- at every step. The recursion is a linear resource -- 'takeRecursion',
-- 'sealRecursion', and 'swapRecursion' move it whole and consume it
-- exactly once -- so the same owned accumulator cannot be consumed by
-- two competing transitions.
--
-- The invariants are enforced by 'checkStep' \/ 'stepRecPayload', which
-- run on the payload observed through 'recursionPayload' and refuse a
-- proposed step unless all three hold:
--
-- * @nextDegree > currentDegree@ ('NotIncreasing' otherwise),
-- * @nextDegree <= targetDegree@ ('ExceedsTarget' otherwise),
-- * @remainingNext < remainingCurrent@ ('InvariantViolated' otherwise,
--   a fail-closed assertion of the invariant, implied by the first two
--   and checked explicitly).
--
-- The drivers 'advanceRecursion', 'jumpRecursion', and 'runRecursion'
-- compose the check with the linear swap: on a refused step the
-- recursion is returned unconsumed, so no owned state leaks on an
-- error path; on an accepted step the old payload is superseded and
-- the new value is truncated to the target degree. The connection to
-- the linear ownership substrate is 'openRecursion', which spends a
-- token to open the recursion (the receipt names the token) and returns
-- the token through 'Failed' when the configuration or the target is
-- invalid.
--
-- Discarded higher-order terms: 'stepRecPayload' truncates the stepped
-- value to the target degree with 'ConformalWeyl.WeylAlgebra.truncateP',
-- and the truncated-away part is never stored anywhere -- not in the
-- new payload, not in the superseded payload, not in any receipt -- so
-- it cannot re-enter the retained formal quotient. The step itself is
-- supplied by the caller, as in
-- 'ConformalWeyl.Fedosov.solveFormalRecursion'; 'homotopyStep' is the
-- ready-made step that scales by the delta-inverse homotopy
-- coefficient 'ConformalWeyl.Fedosov.deltaHomotopyCoefficient'.

{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}

module ConformalWeyl.Linear.Fedosov
  ( RecPayload(..)
  , Recursion
  , RecursionError(..)
  , fedosovDegree
  , payloadDegree
  , payloadRemaining
  , currentDegree
  , remainingBudget
  , openRecursion
  , takeRecursion
  , sealRecursion
  , swapRecursion
  , recursionPayload
  , checkStep
  , stepRecPayload
  , truncateValue
  , homotopyStep
  , advanceRecursion
  , jumpRecursion
  , runRecursion
  , closeRecursion
  , unurRecPayload
  ) where

import ConformalWeyl.Fedosov (FedosovConfig(..), FedosovError(..), deltaHomotopyCoefficient, validateFedosovConfig)
import ConformalWeyl.Linear.Ownership (Outcome(..), Receipt, Token, Ur(..), move, spendToken)
import ConformalWeyl.WeylAlgebra (Polynomial, scaleP, truncateP, zeroP)
import Data.Complex (Complex(..))

-- | The mathematical payload of a 'Recursion': the Fedosov
-- configuration, the current fiber degree @deg_y@ and hbar order
-- @deg_hbar@, the target Fedosov degree, and the retained formal-series
-- value (a sparse polynomial over complex coefficients). Plain data.
data RecPayload = RecPayload
  { recConfig :: FedosovConfig
  , recFiberDegree :: Int
  , recHbarOrder :: Int
  , recTarget :: Int
  , recValue :: Polynomial
  } deriving (Eq, Show)

-- | An owned bounded Fedosov recursion. The payload is a single linear
-- field, so the recursion is moved whole by every step.
data Recursion where
  Recursion :: RecPayload %1 -> Recursion

instance Show Recursion where
  show (Recursion p) = "Recursion " ++ show p

instance Eq Recursion where
  Recursion a == Recursion b = a == b

-- | What can go wrong while opening a recursion or proposing a step.
data RecursionError
  = InvalidConfig FedosovError
  | NegativeTarget
  | TargetUnreachable
  | NotIncreasing
  | ExceedsTarget
  | BudgetExhausted
  | InvariantViolated
  deriving (Eq, Show)

-- | The Fedosov degree convention: @deg_F = deg_y + 2 * deg_hbar@.
fedosovDegree :: Int -> Int -> Int
fedosovDegree degY degHbar = degY + 2 * degHbar

-- | The current Fedosov degree of a payload.
payloadDegree :: RecPayload -> Int
payloadDegree p = fedosovDegree (recFiberDegree p) (recHbarOrder p)

-- | The remaining budget of a payload: @targetDegree - currentDegree@.
payloadRemaining :: RecPayload -> Int
payloadRemaining p = recTarget p - payloadDegree p

-- | The current Fedosov degree of a recursion, observed without
-- consuming it. For a recursion held unrestrictedly by the caller.
currentDegree :: Recursion -> Int
currentDegree = payloadDegree . recursionPayload

-- | The remaining budget of a recursion, observed without consuming it.
remainingBudget :: Recursion -> Int
remainingBudget = payloadRemaining . recursionPayload

-- | Validate a configuration and target for opening a recursion,
-- reusing 'validateFedosovConfig' for the configuration itself.
validateOpen :: FedosovConfig -> Int -> Either FedosovError ()
validateOpen cfg target = case validateFedosovConfig cfg of
  Left err -> Left err
  Right () -> checkTarget
  where
    checkTarget
      | target < 0 = Left InvalidTruncation
      | target > maximumFiberDegree cfg + 2 * maximumHbarOrder cfg = Left InvalidTruncation
      | otherwise = Right ()

-- | Open a bounded Fedosov recursion at degree zero with an empty
-- value, spending a token to certify the opening. On an invalid
-- configuration or target the token is returned through 'Failed' and
-- stays owned; on success the receipt names the token that paid for
-- the opening.
openRecursion :: Token %1 -> FedosovConfig -> Int -> Outcome FedosovError Token (Recursion, Receipt)
openRecursion tok cfg target = case validateOpen cfg target of
  Left err -> Failed err tok
  Right () -> Done (Recursion (RecPayload cfg 0 0 target zeroP), spendToken tok)

-- | Consume a recursion and take its payload out, for the caller to
-- compute on and then seal back.
takeRecursion :: Recursion %1 -> RecPayload
takeRecursion r = case r of Recursion p -> p

-- | Seal a payload into a recursion.
sealRecursion :: RecPayload -> Recursion
sealRecursion p = Recursion p

-- | Seal a caller-computed payload into a recursion, returning the
-- superseded payload in a 'Ur' carrier. The superseded payload never
-- re-enters the new recursion.
swapRecursion :: Recursion %1 -> RecPayload -> (Recursion, Ur RecPayload)
swapRecursion r newPayload = case r of Recursion old -> (Recursion newPayload, move old)

-- | Observe a recursion's payload without consuming the recursion. For
-- a recursion held unrestrictedly by the caller; the step checks run
-- on this observation, so a refused step never consumes -- and never
-- leaks -- the recursion.
recursionPayload :: Recursion -> RecPayload
recursionPayload (Recursion p) = p

-- | Check a proposed step to @(newFiber, newHbar)@ against the three
-- degree invariants. The 'InvariantViolated' guard is a fail-closed
-- assertion: it follows from @nextDegree > currentDegree@, and is
-- checked explicitly so a broken invariant can never slip through.
checkStep :: RecPayload -> Int -> Int -> Either RecursionError ()
checkStep p newFiber newHbar
  | newFiber < 0 || newHbar < 0 = Left (InvalidConfig InvalidTruncation)
  | newDeg <= curDeg = Left NotIncreasing
  | newDeg > recTarget p = Left ExceedsTarget
  | newRemaining >= curRemaining = Left InvariantViolated
  | otherwise = Right ()
  where
    curDeg = payloadDegree p
    newDeg = fedosovDegree newFiber newHbar
    curRemaining = payloadRemaining p
    newRemaining = recTarget p - newDeg

-- | Truncate a polynomial value to a payload's target degree,
-- discarding higher-order terms one-way.
truncateValue :: RecPayload -> Polynomial -> Polynomial
truncateValue p = truncateP (recTarget p)

-- | The ready-made Fedosov step: scale the value by the delta-inverse
-- homotopy coefficient 'deltaHomotopyCoefficient' at the new degree
-- (fiber degree @newDeg@, exterior degree @0@).
homotopyStep :: Int -> Polynomial -> Polynomial
homotopyStep newDeg val =
  case deltaHomotopyCoefficient newDeg 0 of
    Left _ -> val
    Right coeff -> scaleP (coeff :+ 0) val

-- | The checked numeric step: check the proposed @(newFiber, newHbar)@
-- against the degree invariants, then apply the caller's step function
-- at the new Fedosov degree and truncate the result to the target.
-- The truncated-away higher-order terms are never stored, so they
-- cannot re-enter the retained formal quotient.
stepRecPayload :: RecPayload -> Int -> Int -> (Int -> Polynomial -> Polynomial) -> Either RecursionError RecPayload
stepRecPayload p newFiber newHbar step =
  case checkStep p newFiber newHbar of
    Left err -> Left err
    Right () ->
      let newDeg = fedosovDegree newFiber newHbar
          newVal = truncateP (recTarget p) (step newDeg (recValue p))
      in Right (RecPayload (recConfig p) newFiber newHbar (recTarget p) newVal)

-- | Advance a recursion by exactly one fiber degree (@deg_F + 1@),
-- applying the caller's step function. On a refused step the recursion
-- is returned unconsumed; on success the old recursion is consumed by
-- the linear swap and the new recursion is returned.
advanceRecursion :: Recursion -> (Int -> Polynomial -> Polynomial) -> Either (RecursionError, Recursion) Recursion
advanceRecursion rec step =
  let p = recursionPayload rec
      newFiber = recFiberDegree p + 1
      newHbar = recHbarOrder p
  in case stepRecPayload p newFiber newHbar step of
    Left err -> Left (err, rec)
    Right p' -> Right (fst (swapRecursion rec p'))

-- | Jump a recursion to a proposed @(newFiber, newHbar)@, applying the
-- caller's step function. As 'advanceRecursion', with the target
-- degrees supplied by the caller.
jumpRecursion :: Recursion -> Int -> Int -> (Int -> Polynomial -> Polynomial) -> Either (RecursionError, Recursion) Recursion
jumpRecursion rec newFiber newHbar step =
  let p = recursionPayload rec
  in case stepRecPayload p newFiber newHbar step of
    Left err -> Left (err, rec)
    Right p' -> Right (fst (swapRecursion rec p'))

-- | Run a recursion to its target degree, advancing one fiber degree at
-- a time. On success the recursion is consumed and its final payload
-- returned; on a refused step the recursion is returned unconsumed
-- alongside the error.
runRecursion :: Recursion -> (Int -> Polynomial -> Polynomial) -> Either (RecursionError, Recursion) RecPayload
runRecursion rec step
  | payloadRemaining (recursionPayload rec) <= 0 = Right (takeRecursion rec)
  | otherwise = case advanceRecursion rec step of
      Left (err, rec') -> Left (err, rec')
      Right rec' -> runRecursion rec' step

-- | Close a recursion, spending a token to certify the close, and take
-- its final payload out. The receipt names the closing token.
closeRecursion :: Token %1 -> Recursion %1 -> (RecPayload, Receipt)
closeRecursion tok rec = (takeRecursion rec, spendToken tok)

-- | Unwrap a superseded recursion payload carried in a 'Ur'.
unurRecPayload :: Ur RecPayload %1 -> RecPayload
unurRecPayload (Ur p) = p
