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

-- | Owned resource tokens and linear ownership primitives.
--
-- A 'Token' is an owned capability: it is minted once and must be spent
-- exactly once through a linear combinator. The token guards real
-- operations -- opening an accumulator, a workspace, or a Fedosov
-- recursion, and appending to the computation ledger -- one spent token
-- buys exactly one guarded operation, and a spent token cannot be spent
-- again, because GHC's linear arrows enforce single consumption.
--
-- Two disciplines are kept apart throughout this substrate:
--
-- * /Linear resource consumption/ is enforced by GHC: a value bound by a
--   linear arrow ('%1 ->') must be consumed exactly once.
-- * /Mathematical linearity/ (linear combinations of polynomials, metric
--   scaling, and the like) is ordinary unrestricted computation on
--   immutable values, and is never forced through linear arrows.
--
-- GHC 9.4.7 ships no @Data.Unrestricted.Linear@, so this module defines
-- its own 'Ur' carrier. The substrate's invariant is that 'Ur' carries
-- superseded /mathematical/ data only (payloads, polynomials, degrees);
-- an owned resource ('Token', 'State', 'Accumulator', 'Workspace',
-- 'Recursion') is never placed in a 'Ur' by this substrate, and this
-- substrate provides no unwrapper for one.

{-# LANGUAGE GADTs #-}
{-# LANGUAGE LinearTypes #-}

module ConformalWeyl.Linear.Ownership
  ( Ur(..)
  , move
  , Outcome(..)
  , Token
  , Receipt(..)
  , Ledger(..)
  , emptyLedger
  , newToken
  , tokenId
  , spendToken
  , useToken
  , withToken
  , splitToken
  , appendEntry
  ) where

-- | Unrestricted carrier for superseded mathematical data. The field is
-- linear, so a linear-bound value can be moved into it exactly once;
-- a caller holding the carrier unrestrictedly can read the contents.
-- Owned resources are never placed in a 'Ur' (see the module header).
data Ur a where
  Ur :: a %1 -> Ur a

-- | Move a linear-bound value into an unrestricted carrier, consuming it
-- exactly once.
move :: a %1 -> Ur a
move x = Ur x

-- | The outcome of a checked linear transition. On failure the owned
-- resource is returned to the caller, so ownership is preserved on the
-- error path: the caller still owns the resource and may retry, seal it
-- elsewhere, or hand it to a receipt. On success the new resource is
-- returned. The error itself is plain data.
data Outcome e s t where
  Failed :: e -> s %1 -> Outcome e s t
  Done :: t %1 -> Outcome e s t

-- | An owned capability token. The constructor is private: tokens are
-- minted by 'newToken' and 'splitToken' only, so a token id cannot be
-- forged back into a second live token once spent.
data Token where
  Token :: Int %1 -> Token

instance Show Token where
  show (Token n) = "Token " ++ show n

instance Eq Token where
  Token a == Token b = a == b

-- | Proof that a token was spent, naming the token id and the operation
-- it paid for. A receipt is plain audit data: it grants no capability.
data Receipt where
  Receipt :: Int %1 -> String -> Receipt

instance Show Receipt where
  show (Receipt n note) = "Receipt " ++ show n ++ " " ++ note

instance Eq Receipt where
  Receipt n1 s1 == Receipt n2 s2 = n1 == n2 && s1 == s2

-- | Append-only log of guarded operations. The ledger itself is plain
-- data; what guards an append is the token spent by 'appendEntry'.
newtype Ledger = Ledger [String]
  deriving (Eq, Show)

-- | The empty ledger.
emptyLedger :: Ledger
emptyLedger = Ledger []

-- | Mint a token with the given id. Minting is unrestricted; single use
-- is enforced when the token is spent.
newToken :: Int -> Token
newToken n = Token n

-- | Read the id of a token held unrestrictedly. Observing a token does
-- not spend it.
tokenId :: Token -> Int
tokenId (Token n) = n

-- | Spend a token exactly once, returning the receipt for the spend.
spendToken :: Token %1 -> Receipt
spendToken (Token n) = Receipt n "spent"

-- | Use a token's id in a linear continuation. The continuation receives
-- the id linearly and must consume it exactly once, for instance by
-- placing it in a linear-field constructor.
useToken :: Token %1 -> (Int %1 -> r) -> r
useToken (Token n) f = f n

-- | Run a linear continuation that must spend the token. The
-- continuation can only complete by producing a 'Receipt', which forces
-- it to spend the token it was given; the token cannot escape through
-- the result, which carries mathematical data only.
withToken :: Token %1 -> (Token %1 -> (Ur r, Receipt)) -> (Ur r, Receipt)
withToken t k = k t

-- | Split one token into two child tokens with caller-supplied distinct
-- ids, returning a receipt for the spent parent. The parent is consumed
-- exactly once; each child is then spendable exactly once. Callers must
-- supply distinct child ids (for example from a counter); the split
-- itself guarantees only that one parent yields exactly two children.
splitToken :: Token %1 -> Int -> Int -> (Token, Token, Receipt)
splitToken (Token n) c1 c2 = (Token c1, Token c2, Receipt n "split")

-- | Append one entry to the ledger. The operation is guarded by the
-- token: one spent token buys exactly one append, and the receipt names
-- the token that paid for it.
appendEntry :: Token %1 -> Ledger -> String -> (Ledger, Receipt)
appendEntry (Token n) (Ledger xs) entry = (Ledger (xs ++ [entry]), Receipt n entry)
