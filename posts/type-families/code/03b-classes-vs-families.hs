{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
--------------------------------------------------------------------------------
-- 03b-classes-vs-families.hs — two lenses on the same idea.
--
-- Run with:  runghc 03b-classes-vs-families.hs
--
-- Extensions: DataKinds, TypeFamilies, KindSignatures, UndecidableInstances.
--------------------------------------------------------------------------------

module Main (main) where

import Data.Kind (Type)

data Player = X | O
  deriving (Eq, Show)

--------------------------------------------------------------------------------
-- * 1. Two lenses on "type-level functions" ------------------------------------
--------------------------------------------------------------------------------
--
-- A family is a *function* on types: apply it, get a type back.
--
-- A class is a *predicate plus a record of methods*: apply a constraint, get
-- a dictionary of functions.  They feel unrelated, but both are "give GHC a
-- lookup table keyed by types".  The differences matter:
--
--                     type family              type class
--   ─────────────────────────────────────────────────────────────────────────
--   you get back       a *type*                a *value* (and a constraint)
--   syntax             F a                     f :: C a => ...
--   dispatch           at compile time         dictionary passed at runtime
--   openness           closed (usually)        open (anyone adds an instance)
--   recursion          optional                often the whole point
--
-- Modern Haskell regularly uses them together: a class whose methods have
-- *family-computed* types.  This page is the smallest useful example.

--------------------------------------------------------------------------------
-- * 2. One family and one class, side by side ---------------------------------
--------------------------------------------------------------------------------

-- The family: what does "the other player" mean, as a *type*?
type family Not (p :: Player) :: Player where
  Not 'X = 'O
  Not 'O = 'X

-- The class: how do I *print* a player?  (One method, one job.)
class Playerish p where
  pName  :: p -> String
  -- A *same-type* flip: legal here, and exactly the thing that forced the
  -- associated family in section 3.

-- Two tiny value types, so the class has something to cover.
data PX = PX deriving (Eq, Show)
data PO = PO deriving (Eq, Show)

instance Playerish PX where
  pName  _ = "X"

instance Playerish PO where
  pName  _ = "O"

-- Notice what the class *cannot* do.  A method `pOther :: p -> p` must return
-- the type it was given — but `Not 'X` is `'O`, a *different* type.  Only a
-- family can change the type, which is exactly what section 3 does.

--------------------------------------------------------------------------------
-- * 3. A class with family-computed method types -------------------------------
--------------------------------------------------------------------------------

-- The class's *methods* are keyed by a type `p`, but their result type is
-- computed by a family — and that type differs per instance.  This is the
-- standard "associated type" pattern, written out by hand.

class Flip p where
  type Flipped p :: Type       -- an *associated type family*
  flipP :: p -> Flipped p

instance Flip PX where
  type Flipped PX = PO
  flipP _ = PO

instance Flip PO where
  type Flipped PO = PX
  flipP _ = PX

-- Now `flipP . flipP :: p -> p` typechecks *because* the family says so:
-- `Flipped (Flipped p)` is only reducible when `p` is known, so write
-- `flipP (flipP PX) :: PO` and GHC agrees.

--------------------------------------------------------------------------------
-- * 4. A worked call where the family saves us a case --------------------------
--------------------------------------------------------------------------------

-- Think of the *value* of a player as its own type: `PEither` lets us keep
-- "which one" in the type and still print it.
data PEither (p :: Player) where
  IsX :: PEither 'X
  IsO :: PEither 'O

-- The value-level mirror of `Not p`.  Note that this function is only
-- definable at all *because* `Not` is a family: its type mentions `Not p`.
notP :: PEither p -> PEither (Not p)
notP IsX = IsO
notP IsO = IsX

--------------------------------------------------------------------------------
-- * 5. Run ---------------------------------------------------------------------
--------------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn (pName PX)                                   -- X
  putStrLn (pName (flipP (flipP (flipP PX))))            -- O, computed by the family
  print (flipP PX == PO)                                -- True
  -- `notP IsX` has type `PEither 'O`, so this *partial* case is total to GHC:
  putStrLn ('n' : 'o' : 't' : 'P' : ' ' : 'I' : 's' : 'X' : " = "
            ++ (case notP IsX of IsO -> "IsO"))

--------------------------------------------------------------------------------
-- * Points to take away -------------------------------------------------------
--
--  * A class *and* a family can express the same three-way relation.  The
--    class gives you runtime methods; the family gives you compile-time types.
--  * Associated type families (`class C p where type T p`) are how the two
--    are combined: the class's methods *are* typed by the family.
--  * When a result's *type* depends on an input's *type*, you want a family.
--    When you need a *behaviour* for an unknown input type, you want a class.
--  * Page 07 is where both show up in the same value: an existential carrying
--    a family-indexed type *plus* a class constraint.
