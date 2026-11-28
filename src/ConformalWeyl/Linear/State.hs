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

-- | State-indexed types for valid computational transitions.
--
-- A 'State' is indexed by its 'Phase' (@Ready@, @Advanced@,
-- @Normalized@), so only the transitions 'initialize', 'advance',
-- 'normalize', 'finalize' typecheck, in that order. Each transition is
-- a linear arrow ('%1 ->'), so a state is consumed exactly once by the
-- transition that follows it: the same state cannot drive two competing
-- transitions.
--
-- The design keeps two halves apart:
--
-- * The /ownership/ half is linear: the 'State' shell, its phase
--   transitions, and the 'Outcome' routing on checked transitions.
--   The numeric payload travels inside the shell as one linear field,
--   and is moved whole -- never duplicated, never dropped.
-- * The /mathematics/ half is unrestricted: 'Payload' is plain data,
--   and 'stepPayload', 'normalizePayload', and the degree checks are
--   ordinary pure functions on it. The numeric step of 'advance' is
--   'stepPayload': the degree rises by one and the accumulator gains
--   the delta-inverse homotopy coefficient @1/(p+q)@ with @p = d+1@,
--   @q = 0@, mirroring 'ConformalWeyl.Fedosov.deltaHomotopyCoefficient'.
--   The caller applies the numeric step between 'openState' and
--   'sealAdvanced' (or through 'advanceWith'), so the arithmetic is
--   never forced through a linear arrow.
--
-- Ownership on failing branches: the fallible numeric check
-- ('advancePayloadChecked') runs on the payload observed through
-- 'statePayload', which does not consume the state, so on failure the
-- caller still owns the untouched state. Where a linear transition
-- itself can fail ('advanceChecked', 'normalizeChecked'), the failure
-- branch returns the owned state through 'Outcome' ('Failed'), so the
-- state is never leaked on an error path.

{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}

module ConformalWeyl.Linear.State
  ( Phase(..)
  , Config(..)
  , Payload(..)
  , State
  , Result(..)
  , StateError(..)
  , initialize
  , initializeChecked
  , initializeOwned
  , advance
  , normalize
  , finalize
  , runPipeline
  , statePayload
  , resultPayload
  , openState
  , sealReady
  , sealAdvanced
  , sealNormalized
  , stepPayload
  , normalizePayload
  , advancePayloadChecked
  , advanceToTarget
  , advanceChecked
  , normalizeChecked
  , advanceWith
  , normalizeWith
  , unurPayload
  , runComputation
  ) where

import ConformalWeyl.Linear.Ownership (Outcome(..), Receipt, Token, Ur(..), move, spendToken)

-- | Phases of the computational pipeline. Promoted to the type level to
-- index 'State'.
data Phase = Ready | Advanced | Normalized
  deriving (Eq, Show)

-- | Configuration of one computation: fiber dimension, target degree,
-- and hbar order. Mirrors the truncation fields of
-- 'ConformalWeyl.Fedosov.FedosovConfig'.
data Config = Config
  { configFiberDimension :: Int
  , configTargetDegree :: Int
  , configHbarOrder :: Int
  } deriving (Eq, Show)

-- | The mathematical payload carried by a 'State': its configuration,
-- the current degree, and the accumulated homotopy value. Plain data;
-- all arithmetic on it is unrestricted.
data Payload = Payload
  { payloadConfig :: Config
  , payloadDegree :: Int
  , payloadAccum :: Double
  } deriving (Eq, Show)

-- | An owned computation state, indexed by its phase. The payload is a
-- single linear field, so the state is moved whole by every transition.
data State (p :: Phase) where
  State :: Payload %1 -> State p

instance Show (State p) where
  show (State p) = "State " ++ show p

instance Eq (State p) where
  State a == State b = a == b

-- | The final result of a completed computation, holding the payload of
-- the finalized state.
data Result where
  Result :: Payload %1 -> Result

instance Show Result where
  show (Result p) = "Result " ++ show p

instance Eq Result where
  Result a == Result b = a == b

-- | What can go wrong while validating a configuration or advancing a
-- state past its target degree.
data StateError
  = InvalidFiberDimension
  | NegativeTargetDegree
  | NegativeHbarOrder
  | DegreeExhausted
  deriving (Eq, Show)

-- | Begin a computation at degree zero with an empty accumulator.
initialize :: Config -> State Ready
initialize cfg = State (Payload cfg 0 0)

-- | Validate a configuration before initializing. Mirrors
-- 'ConformalWeyl.Fedosov.validateFedosovConfig'.
initializeChecked :: Config -> Either StateError (State Ready)
initializeChecked cfg
  | configFiberDimension cfg <= 0 = Left InvalidFiberDimension
  | configTargetDegree cfg < 0 = Left NegativeTargetDegree
  | configHbarOrder cfg < 0 = Left NegativeHbarOrder
  | otherwise = Right (initialize cfg)

-- | Begin a computation, spending a token to certify the start. The
-- receipt names the token that paid for the initialization.
initializeOwned :: Token %1 -> Config -> (State Ready, Receipt)
initializeOwned tok cfg = (initialize cfg, spendToken tok)

-- | The ownership step of the @Ready -> Advanced@ transition: the state
-- is consumed exactly once and re-emerges in the next phase carrying
-- the same payload. The numeric step is 'stepPayload', applied by the
-- caller between 'openState' and 'sealAdvanced' (or through
-- 'advanceWith').
advance :: State Ready %1 -> State Advanced
advance s = case s of State p -> State p

-- | The ownership step of the @Advanced -> Normalized@ transition, as
-- 'advance'. The numeric step is 'normalizePayload'.
normalize :: State Advanced %1 -> State Normalized
normalize s = case s of State p -> State p

-- | Consume a normalized state and produce its result.
finalize :: State Normalized %1 -> Result
finalize s = case s of State p -> Result p

-- | The bare phase pipeline: initialize, advance, normalize, finalize.
runPipeline :: Config -> Result
runPipeline cfg = finalize (normalize (advance (initialize cfg)))

-- | Observe a state's payload without consuming the state. For a state
-- held unrestrictedly by the caller; the numeric checks run on this
-- observation, so a failed check never consumes -- and never leaks --
-- the state.
statePayload :: State p -> Payload
statePayload (State p) = p

-- | Observe a result's payload.
resultPayload :: Result -> Payload
resultPayload (Result p) = p

-- | Consume a state and take its payload out. The caller owns the
-- payload afterwards and may compute on it freely, then seal a new
-- state from the updated payload.
openState :: State p %1 -> Payload
openState s = case s of State p -> p

-- | Seal a payload into a 'Ready' state.
sealReady :: Payload -> State Ready
sealReady p = State p

-- | Seal a payload into an 'Advanced' state.
sealAdvanced :: Payload -> State Advanced
sealAdvanced p = State p

-- | Seal a payload into a 'Normalized' state.
sealNormalized :: Payload -> State Normalized
sealNormalized p = State p

-- | The numeric step of 'advance': the degree rises by one and the
-- accumulator gains the delta-inverse homotopy coefficient @1/(d+1)@,
-- the value of 'ConformalWeyl.Fedosov.deltaHomotopyCoefficient' at
-- fiber degree @d+1@ and exterior degree @0@.
stepPayload :: Payload -> Payload
stepPayload (Payload cfg d a) = Payload cfg (d + 1) (a + 1 / fromIntegral (d + 1))

-- | The numeric step of 'normalize': drop an accumulator whose
-- magnitude is below @1e-14@, mirroring the magnitude filter in
-- 'ConformalWeyl.WeylAlgebra' normalization.
normalizePayload :: Payload -> Payload
normalizePayload (Payload cfg d a)
  | abs a < 1e-14 = Payload cfg d 0
  | otherwise = Payload cfg d a

-- | The checked numeric step: advance one degree unless the target
-- degree is already reached. Runs on the payload, so a failure leaves
-- the caller's state untouched.
advancePayloadChecked :: Payload -> Either StateError Payload
advancePayloadChecked p
  | payloadDegree p >= configTargetDegree (payloadConfig p) = Left DegreeExhausted
  | otherwise = Right (stepPayload p)

-- | Step a payload up to its target degree, stopping when the target is
-- reached. Fails only if a step itself is refused, which cannot happen
-- while the degree is below the target.
advanceToTarget :: Payload -> Either StateError Payload
advanceToTarget p
  | payloadDegree p >= configTargetDegree (payloadConfig p) = Right p
  | otherwise = case advancePayloadChecked p of
      Left err -> Left err
      Right p' -> advanceToTarget p'

-- | The checked @Ready -> Advanced@ transition. The caller supplies the
-- observed current degree and the target; on success the state advances,
-- on failure the state is returned through 'Failed' and stays owned.
advanceChecked :: State Ready %1 -> Int -> Int -> Outcome StateError (State Ready) (State Advanced)
advanceChecked (State p) cur tgt
  | cur < tgt = Done (State p)
  | otherwise = Failed DegreeExhausted (State p)

-- | The checked @Advanced -> Normalized@ transition, as
-- 'advanceChecked': a state advanced past its target cannot normalize.
normalizeChecked :: State Advanced %1 -> Int -> Int -> Outcome StateError (State Advanced) (State Normalized)
normalizeChecked (State p) cur tgt
  | cur <= tgt = Done (State p)
  | otherwise = Failed DegreeExhausted (State p)

-- | Advance a state with a caller-computed payload: the old payload is
-- superseded and returned in a 'Ur' carrier for audit or disposal, and
-- the new payload is sealed into the advanced state. The superseded
-- payload never re-enters the new state.
advanceWith :: State Ready %1 -> Payload -> (State Advanced, Ur Payload)
advanceWith s newPayload = case s of State old -> (State newPayload, move old)

-- | Normalize a state with a caller-computed payload, as 'advanceWith'.
normalizeWith :: State Advanced %1 -> Payload -> (State Normalized, Ur Payload)
normalizeWith s newPayload = case s of State old -> (State newPayload, move old)

-- | Unwrap a superseded payload carried in a 'Ur'.
unurPayload :: Ur Payload %1 -> Payload
unurPayload (Ur p) = p

-- | Run a computation to its target degree and finalize it: initialize
-- (checked), step the payload to the target, normalize, seal, finalize.
runComputation :: Config -> Either StateError Result
runComputation cfg = case initializeChecked cfg of
  Left err -> Left err
  Right s0 -> case advanceToTarget (openState s0) of
    Left err -> Left err
    Right p1 -> Right (finalize (sealNormalized (normalizePayload p1)))
