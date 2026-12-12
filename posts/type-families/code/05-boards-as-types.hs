--------------------------------------------------------------------------------
-- 05-boards-as-types.hs — the board moves entirely into the type system.
--
-- Run with:  runghc 05-boards-as-types.hs
--
-- Extensions: DataKinds, GADTs, TypeOperators.
--------------------------------------------------------------------------------
{-# LANGUAGE DataKinds      #-}
{-# LANGUAGE GADTs          #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeOperators  #-}

module Main (main) where

--------------------------------------------------------------------------------
-- * 1. The pieces, promoted ---------------------------------------------------
--------------------------------------------------------------------------------

data Player = X | O
  deriving (Eq, Show)

-- A *filled* cell is a type now: `Taken 'X` and `Taken 'O` are types.
-- `'()` is the promoted unit type — the "empty cell" marker.
data Cell = Taken Player
          | Open

-- * 2. Lists at the type level --------------------------------------------------
--
-- `DataKinds` also promotes the built-in list syntax: `'[a, b, c]` is a
-- type-level list whose elements are types.  The result below is a type of
-- kind `[Cell]`.
--
--     '[ 'Taken 'X, 'Open, 'Taken 'O ]
--
-- ... and that whole thing is a *type*.  It is erased at runtime.  So we need a
-- value form of it too — otherwise we could never print it, parse it, take it
-- apart, or hand one to a player.

--------------------------------------------------------------------------------
-- * 3. The value mirror ------------------------------------------------------
--------------------------------------------------------------------------------

-- `Rep` = "representation".  For every type `b :: [Cell]` there is exactly one
-- value of type `Rep b`, and that value spells out every cell.  This is a
-- singleton for lists (chapter 3 did it for a single `Player`).
data Rep (b :: [Cell]) where
  RNil  :: Rep '[]
  RCons :: CellRep c -> Rep cs -> Rep (c ': cs)

-- ... which needs a singleton for a single cell ...
data CellRep (c :: Cell) where
  RTaken :: PlayerRep p -> CellRep ('Taken p)
  ROpen  :: CellRep 'Open

-- ... which needs a singleton for a player (page 03).
data PlayerRep (p :: Player) where
  PX :: PlayerRep 'X
  PO :: PlayerRep 'O

-- `':` is the promoted cons constructor (from `TypeOperators`).

--------------------------------------------------------------------------------
-- * 4. Reading the mirror back out -------------------------------------------
--------------------------------------------------------------------------------

toPlayer :: PlayerRep p -> Player
toPlayer PX = X
toPlayer PO = O

toCell :: CellRep c -> Char
toCell (RTaken p) = case toPlayer p of            -- exhaustive: X or O
                      X -> 'X'
                      O -> 'O'
toCell ROpen      = '.'

-- Turn a type-level board into the plain string of its cells.  Note: no `case`
-- on a list is needed here — `Rep` guarantees the shape, and the two cases
-- `RNil`/`RCons` are exactly "empty" and "cons".
render :: Rep b -> String
render RNil         = ""
render (RCons c cs) = toCell c : render cs

-- A little pretty printer that shows the 3x3 grid.
grid :: Rep b -> String
grid b = unlines (chunksOf 3 (render b))
  where
    chunksOf _ [] = []
    chunksOf n s  = take n s : chunksOf n (drop n s)

--------------------------------------------------------------------------------
-- * 5. A real board, as a type ------------------------------------------------
--------------------------------------------------------------------------------

-- A board where X takes the whole top row.  Note this is a *type*, written
-- with a type signature — `::` here introduces a type synonym, not a value.
type XWins = '[ 'Taken 'X, 'Taken 'X, 'Taken 'X
             , 'Open,     'Taken 'O, 'Open
             , 'Open,     'Open,     'Taken 'O ]

-- And here is its (only!) value.  If the type and the value ever disagree,
-- this does not compile.
xWinsRep :: Rep XWins
xWinsRep = RCons (RTaken PX) $ RCons (RTaken PX) $ RCons (RTaken PX) $
           RCons ROpen        $ RCons (RTaken PO) $ RCons ROpen        $
           RCons ROpen        $ RCons ROpen        $ RCons (RTaken PO) $
           RNil

-- Get it wrong on purpose:
--
--     xWinsRep' :: Rep XWins
--     xWinsRep' = RCons (RTaken PO) ...        -- ⊗ 'O is not 'X
--
-- "Couldn't match type 'X with 'O": the type system now notices the typo.

-- * 6. Everything so far is still *data*; now the fun part ---------------------
--------------------------------------------------------------------------------

-- There is nothing in `Rep b` that says `b` has nine cells — the type `b` is
-- any `[Cell]`.  To *check for a winner* we need to look at the shape of the
-- type `b` itself.  That requires computing with `b` at the type level.
-- That is a **type family** — page 06.

--------------------------------------------------------------------------------
-- * 7. Run ---------------------------------------------------------------------
--------------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn (render xWinsRep)        -- XXX.O..O
  putStrLn (grid xWinsRep)          -- three lines of three
  putStrLn ("cells: " ++ show (length (render xWinsRep)))

--------------------------------------------------------------------------------
-- * Points to take away -------------------------------------------------------
--
--  * `DataKinds` promotes *constructors* and the list/tuple syntax, so a board
--    becomes a type like `'[ 'Taken 'X, 'Open, ... ] :: [Cell]`.
--  * Types are erased; anything you want to *use* at runtime needs a
--    value-level mirror.  `CellRep` and `Rep` are those mirrors (singletons).
--  * Writing the mirror is mechanical, and being forced to write it is the
--    price of admission: only then can a type-level board be parsed, printed,
--    or passed to a player.
--  * The type index `b` still says nothing *about* `b`.  Asking "who won?" is a
--    question about the shape of a type, and to answer questions about types we
--    need type families.  → page 06.
