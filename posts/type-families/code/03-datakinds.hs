--------------------------------------------------------------------------------
-- 03-datakinds.hs — `DataKinds`: promote `data` to the type level.
--
-- Run with:  runghc 03-datakinds.hs
--
-- New extensions: DataKinds, GADTs.
--------------------------------------------------------------------------------
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs     #-}

module Main (main) where

--------------------------------------------------------------------------------
-- * 1. A data type, as you know it --------------------------------------------
--------------------------------------------------------------------------------

-- Two players.  Two values, `X` and `O`.
data Player = X | O
  deriving (Eq, Show)

-- * 2. The same declaration, one level up -------------------------------------
--
-- With `DataKinds`, `Player` also becomes a **kind**, and its constructors
-- become **types**:
--
--     value level          type level
--     ───────────          ──────────
--     X     :: Player      'X    :: Player
--     O     :: Player      'O    :: Player
--     Player :: Type       Player :: Type      (the kind itself)
--
-- The tick mark `'` says "this is the promoted constructor".  Promotion is
-- automatic: it needs no second declaration, and it costs nothing at runtime
-- (type-level things are erased before the program runs).

--------------------------------------------------------------------------------
-- * 3. A GADT: a data type whose *constructors* have richer types -------------
--------------------------------------------------------------------------------

-- `Proxy p` carries no data at all.  Its *only* job is to have a type
-- parameter `p`, so we can talk about `p` in a function's signature.
data Proxy (p :: k) = Proxy

-- (defined for completeness; the singleton below is the useful version)
_useProxy :: Proxy 'X
_useProxy = Proxy

-- This is a *singleton*: for every type `p :: Player` there is exactly one
-- value of type `PlayerRep p`.  Reading the constructors:
--
--   PX :: PlayerRep 'X      -- "here is evidence that p is 'X"
--   PO :: PlayerRep 'O      -- "here is evidence that p is 'O"
--
-- Constructing `PX` is the only way to make a `PlayerRep 'X`; there is no way
-- to make a `PlayerRep 'X` that is secretly an O.  The value *is* the proof.
data PlayerRep (p :: Player) where
  PX :: PlayerRep 'X
  PO :: PlayerRep 'O

-- * 4. Turning a type-level player back into a value --------------------------

-- `case` on a singleton *refines* the type: in the `PX` branch, GHC now knows
-- `p ~ 'X`, so the two sides of the result agree.
toPlayer :: PlayerRep p -> Player
toPlayer PX = X
toPlayer PO = O

-- And the other direction?  We would like
--
--     fromPlayer :: Player -> PlayerRep p
--     fromPlayer X = PX        -- ⊗
--     fromPlayer O = PO        -- ⊗
--
-- Uncomment those three lines and GHC says:
--
--     • Couldn't match type 'X with p
--       Expected: PlayerRep p
--         Actual: PlayerRep 'X
--
-- The argument is a *runtime* value: it might be X or O.  The result type
-- `PlayerRep p` claims a type that the caller chose in advance.  A function
-- cannot conjure a type out of a value — that asymmetry is exactly why
-- singletons (and later existentials) exist.

--------------------------------------------------------------------------------
-- * 5. Why bother?  A typed `other` --------------------------------------------
--------------------------------------------------------------------------------

-- Version B (type level) wants to write the result type as a *function of p*:
--
--     otherB :: PlayerRep p -> PlayerRep (Not p)     -- ← 'Not' does not exist
--
-- Computing `Not p` from `p` is **not** something DataKinds can do.  We need a
-- type family, which is page 06.  Everything between here and there is the
-- scaffolding that makes a type family *usable*.

--------------------------------------------------------------------------------
-- * 6. Let's run it -------------------------------------------------------------
--------------------------------------------------------------------------------

-- A GADT can also be an existential/heterogeneous bundle, but we save that for
-- page 07.  Here we just check the machinery works.
describe :: PlayerRep p -> String
describe PX = "type parameter is 'X; value is " ++ show (toPlayer PX)
describe PO = "type parameter is 'O; value is " ++ show (toPlayer PO)

main :: IO ()
main = do
  putStrLn (describe PX)
  putStrLn (describe PO)
  putStrLn ("Not 'X    = " ++ show (other (toPlayer PX)))
  putStrLn ("Not 'O    = " ++ show (other (toPlayer PO)))
  where other p = case p of X -> O; O -> X

-- * Points to take away ---------------------------------------------------------
--
--  * `DataKinds` promotes an ordinary `data` declaration: constructors become
--    types, the type becomes a kind.  `'X` and `'O` are *types*.
--  * A **singleton** (`PlayerRep`) is a value-level copy of a type index: one
--    constructor per promoted constructor, each proving which index you hold.
--  * `case` on a singleton *refines* the type.  This is how type-level
--    information gets back into a function body.
--  * You cannot go from `Player` to `PlayerRep p` for a free `p`.  The type has
--    to be known when the function is called.  (That is why page 07 needs an
--    existential: to say "some player, I don't know which until I look".)
