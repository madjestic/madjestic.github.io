--------------------------------------------------------------------------------
-- 02-typeclasses.hs — the same tic-tac-toe, but now "things that can be
-- checked for a winner" is a *class*, so the checker can be reused.
--
-- Run with:  runghc 02-typeclasses.hs
--
-- Still no type families.  Just classes and instances.
--------------------------------------------------------------------------------

module Main (main) where

-- * 1. The types from before ------------------------------------------------

data Player = X | O
  deriving (Eq, Show)

data Cell = Taken Player | Empty
  deriving (Eq, Show)

type Board = [Cell]

-- * 2. A class is a *contract* ----------------------------------------------------
--
-- `class HasWinner a` says: for any type `a`, there is a function
-- `winner :: a -> Maybe Player`.  Different types satisfy it differently.
class HasWinner a where
  winner :: a -> Maybe Player

--------------------------------------------------------------------------------
-- * 3. Two different shapes of board, two instances -------------------------
--------------------------------------------------------------------------------

-- (a) The plain list-of-cells board.  Works, but nothing stops a 2-cell board.
newtype ListBoard = ListBoard [Cell]

instance HasWinner ListBoard where
  winner (ListBoard b) = winnerRL b

-- A *top-level* definition rather than an `instance` method: it lets us use it
-- from more than one place, and keeps each instance tiny.
winnerRL :: Board -> Maybe Player
winnerRL b = first [ lineWinner a b' c
                   | (a, b', c) <- linesOf b ]

-- (b) A "board" that stores the board as a string of 9 characters.  Same
--     question ("who won?"), answered differently.  The class does not care.
newtype TextBoard = TextBoard String

instance HasWinner TextBoard where
  winner (TextBoard s) = winnerRL (map toCell s)
    where
      toCell 'X' = Taken X
      toCell 'O' = Taken O
      toCell _   = Empty

--------------------------------------------------------------------------------
-- * 4. Polymorphic code: written once, works for every instance --------------
--------------------------------------------------------------------------------

-- `HasWinner a => ...` is a *constraint*: "any `a` that satisfies the contract".
-- The body is written against the contract only, so it works for every type
-- that has an instance — even types invented after this file was written.
announce :: HasWinner a => String -> a -> IO ()
announce label b = case winner b of
  Just p  -> putStrLn (label ++ ": " ++ show p ++ " wins")
  Nothing -> putStrLn (label ++ ": no winner yet")

--------------------------------------------------------------------------------
-- * 5. Helpers (shared, value-level) ------------------------------------------
--------------------------------------------------------------------------------

linesOf :: [Cell] -> [(Cell, Cell, Cell)]
linesOf [a, b, c, d, e, f, g, h, i] =
  [ (a, b, c), (d, e, f), (g, h, i)
  , (a, d, g), (b, e, h), (c, f, i)
  , (a, e, i), (c, e, g)
  ]
linesOf _ = []

lineWinner :: Cell -> Cell -> Cell -> Maybe Player
lineWinner (Taken a) (Taken b) (Taken c)
  | a == b && b == c = Just a
lineWinner _ _ _ = Nothing

-- The first winning line, if any.  Written with explicit recursion so the
-- "no winner" case is a real, observable pattern rather than an implicit gap.
first :: [Maybe Player] -> Maybe Player
first []                 = Nothing
first (Nothing : rest)   = first rest
first (Just p  : _)      = Just p

main :: IO ()
main = do
  let cells = [ Taken X, Taken X, Taken X
              , Empty,   Taken O, Empty
              , Empty,   Empty,   Taken O ]
  announce "ListBoard" (ListBoard cells)       -- Just X wins
  announce "TextBoard" (TextBoard "XXX.O...O") -- Just X wins
  announce "TextBoard" (TextBoard "XX..O..OO") -- no winner yet
  announce "TextBoard" (TextBoard "nonsense")  -- no winner yet

--------------------------------------------------------------------------------
-- * Points to take away -------------------------------------------------------
--
--  * A `class` is a named bundle of methods; an `instance` implements it for one
--    type; a `HasWinner a =>` constraint lets you write code against the bundle
--    without knowing the type.
--  * The payoff: `announce` is written *once* and works for boards that do not
--    exist yet.  That is genuine, and this is how most Haskell code is written.
--
--  * The limit: a class answers *one* question — "does this type have a winner
--    function?" — for *any* value of that type.  It cannot say "this particular
--    board shape", nor "X has not already won", nor "it is O's turn".
--    Classes classify *types*.  We now want to classify *values* using the type
--    system.  That is what page 03 is for.
