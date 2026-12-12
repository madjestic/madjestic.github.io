--------------------------------------------------------------------------------
-- 06-type-families.hs — computing with types: the first real type families.
--
-- Run with:  runghc 06-type-families.hs
--
-- Extensions: DataKinds, TypeFamilies, UndecidableInstances.
--------------------------------------------------------------------------------
{-# LANGUAGE DataKinds            #-}
{-# LANGUAGE TypeFamilies         #-}
{-# LANGUAGE UndecidableInstances #-}   -- only to nest families inside families

module Main (main) where

data Player = X | O
  deriving (Eq, Show)

data Cell = Taken Player | Open

--------------------------------------------------------------------------------
-- * 1. A type family is a *function on types* ---------------------------------
--------------------------------------------------------------------------------

-- `Not` maps the type 'X to the type 'O and back.  Read the equations exactly
-- like a function definition — only the arguments and the results are types.
type family Not (p :: Player) :: Player where
  Not 'X = 'O
  Not 'O = 'X

-- To *print* the result of a type-level computation we need a value-level
-- mirror (page 05's trick, here for a single player).
data PlayerRep (p :: Player) where
  PX :: PlayerRep 'X
  PO :: PlayerRep 'O

toPlayer :: PlayerRep p -> Player
toPlayer PX = X
toPlayer PO = O

-- GHC has already reduced `Not 'X` to `'O` by the time it checks the
-- signature: these two definitions really are `PO` and `PX`.
notX :: PlayerRep (Not 'X)
notX = PO

notO :: PlayerRep (Not 'O)
notO = PX

--------------------------------------------------------------------------------
-- * 2. Closed vs open families; and the shape of a family ----------------------
--------------------------------------------------------------------------------
--
-- Closed (above): all equations in one `where` block, matched top to bottom.
-- Open:  `type family F a` declared alone; equations added later as
--        `type family F a where ...` instances elsewhere (useful in libraries).
--        We use closed families throughout.
--
-- Two rules that bite later:
--
--   * A family applied to a *type variable* cannot reduce.  `Not p` for an
--     unknown `p` is "stuck" and stays as written until `p` is known.
--   * Family patterns are flat: you cannot match on `F (Maybe a)` *inside*
--     another family's pattern.  That is why the helpers below exist.

-- * 3. Small helpers -----------------------------------------------------------
--------------------------------------------------------------------------------

-- Three cells won for the same player?
--
-- This is the whole game of tic-tac-toe in one equation: `Same a a a`.  It
-- only matches when all three players are literally the same type, and the
-- answer is then that player.
type family Same (a :: Player) (b :: Player) (c :: Player) :: Maybe Player where
  Same a a a = 'Just a
  Same a b c = 'Nothing

-- Fold three candidate results, preferring the first real winner.
type family AnyOf3 (a :: Maybe Player) (b :: Maybe Player) (c :: Maybe Player) :: Maybe Player where
  AnyOf3 'Nothing 'Nothing c = c
  AnyOf3 'Nothing b       _  = b
  AnyOf3 a       _       _   = a

-- Fold two candidate results.
type family AnyOf2 (a :: Maybe Player) (b :: Maybe Player) :: Maybe Player where
  AnyOf2 'Nothing b = b
  AnyOf2 a       _ = a

--------------------------------------------------------------------------------
-- * 4. One line of the board ---------------------------------------------------
--------------------------------------------------------------------------------

-- `Line` answers "is this line won, and by whom?" for three cells.
--
-- Note the *pattern*: `'Taken a` deconstructs each cell down to its player.
-- If any cell is `'Open`, the first equation does not match and the second
-- gives `'Nothing`.  (This is the same `Maybe` you wrote at the value level on
-- page 01, only lifted to the type level.)
type family Line (a :: Cell) (b :: Cell) (c :: Cell) :: Maybe Player where
  Line ('Taken a) ('Taken b) ('Taken c) = Same a b c
  Line _ _ _ = 'Nothing

--------------------------------------------------------------------------------
-- * 5. The whole board ---------------------------------------------------------
--------------------------------------------------------------------------------

-- Rows, columns and diagonals are *views* on the same nine cells, so each one
-- takes all nine and picks out the three it needs.  Passing the cells as plain
-- type variables is deliberate: `Line` is what inspects them, and a family can
-- always be reduced when its argument is a bare variable.
type family Rows (a1 :: Cell) (b1 :: Cell) (c1 :: Cell)
                 (a2 :: Cell) (b2 :: Cell) (c2 :: Cell)
                 (a3 :: Cell) (b3 :: Cell) (c3 :: Cell) :: Maybe Player where
  Rows a1 b1 c1 a2 b2 c2 a3 b3 c3 =
    AnyOf3 (Line a1 b1 c1) (Line a2 b2 c2) (Line a3 b3 c3)

type family Cols (a1 :: Cell) (b1 :: Cell) (c1 :: Cell)
                 (a2 :: Cell) (b2 :: Cell) (c2 :: Cell)
                 (a3 :: Cell) (b3 :: Cell) (c3 :: Cell) :: Maybe Player where
  Cols a1 b1 c1 a2 b2 c2 a3 b3 c3 =
    AnyOf3 (Line a1 a2 a3) (Line b1 b2 b3) (Line c1 c2 c3)

type family Diags (a1 :: Cell) (b1 :: Cell) (c1 :: Cell)
                  (a2 :: Cell) (b2 :: Cell) (c2 :: Cell)
                  (a3 :: Cell) (b3 :: Cell) (c3 :: Cell) :: Maybe Player where
  Diags a1 b1 c1 a2 b2 c2 a3 b3 c3 =
    AnyOf2 (Line a1 b2 c3) (Line c1 b2 a3)

-- The whole truth.  Peel nine cells off the list, feed them to the three
-- views, fold.  The catch-all says "any other shape has no winner", which also
-- keeps the family *total*: a board shape we did not anticipate reduces to
-- `'Nothing` instead of getting stuck.
type family Winner (b :: [Cell]) :: Maybe Player where
  Winner (a1 ': b1 ': c1 ': a2 ': b2 ': c2 ': a3 ': b3 ': c3 ': rest) =
    AnyOf3 (Rows  a1 b1 c1 a2 b2 c2 a3 b3 c3)
           (Cols  a1 b1 c1 a2 b2 c2 a3 b3 c3)
           (Diags a1 b1 c1 a2 b2 c2 a3 b3 c3)
  Winner _ = 'Nothing

--------------------------------------------------------------------------------
-- * 6. Asking the type checker questions ---------------------------------------
--------------------------------------------------------------------------------

-- Boards as types (page 05).
type XRow  = '[ 'Taken 'X, 'Taken 'X, 'Taken 'X        -- X takes the top row
              , 'Open,     'Open,     'Open
              , 'Open,     'Open,     'Open ]

type OCol  = '[ 'Taken 'O, 'Taken 'X, 'Open           -- O takes the left column
              , 'Taken 'O, 'Taken 'X, 'Open
              , 'Taken 'O, 'Open,     'Open ]

type ADraw = '[ 'Taken 'X, 'Taken 'O, 'Taken 'X       -- nobody wins
              , 'Open,     'Taken 'O, 'Open
              , 'Open,     'Open,     'Open ]

-- A value-level mirror of "maybe a player", so the answers can be printed.
data Result (r :: Maybe Player) where
  RNone :: Result 'Nothing
  RSome :: Player -> Result ('Just p)

-- The proofs.  GHC *computes* `Winner XRow` while checking these signatures,
-- so `RSome X` is accepted only when the answer comes out `'Just 'X`.
--
-- TRY IT: change one cell of `XRow` and `winX` stops compiling.  The type
-- checker has just refused a wrong board.
winX :: Result (Winner XRow)
winX = RSome X

winO :: Result (Winner OCol)
winO = RSome O

draw :: Result (Winner ADraw)
draw = RNone

showResult :: Result r -> String
showResult RNone     = "nobody"
showResult (RSome p) = show p

--------------------------------------------------------------------------------
-- * 7. What you just saw ------------------------------------------------------
--------------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn ("Not 'X          = " ++ show (toPlayer notX))
  putStrLn ("Not 'O          = " ++ show (toPlayer notO))
  putStrLn ("Winner XRow     = " ++ showResult winX)
  putStrLn ("Winner OCol     = " ++ showResult winO)
  putStrLn ("Winner ADraw    = " ++ showResult draw)

--------------------------------------------------------------------------------
-- * Points to take away -------------------------------------------------------
--
--  * A `type family` is a function from types to types, evaluated by GHC
--    while it typechecks (`Not 'X` simply *is* `'O`).
--  * Closed families match equations top to bottom on flat type patterns.
--    No nesting of family applications inside a pattern — hence `Line`,
--    `Rows`, `Cols`, `Diags` as small composable pieces.
--  * A family applied to something unknown stays *stuck*.  Passing cells as
--    bare type variables (`Rows a1 b1 c1 …`) and letting `Line` inspect them is
--    what keeps reduction going.  A catch-all equation keeps it *total*.
--  * `UndecidableInstances` is only needed because families call other
--    families; it is a promise that reduction terminates.
--  * The real payoff: `Winner XRow` is computed for free, at compile time, and
--    a wrong board is impossible to write down.  Page 07 asks the obvious next
--    question: what if the answer genuinely depends on something we only know
--    at runtime?
