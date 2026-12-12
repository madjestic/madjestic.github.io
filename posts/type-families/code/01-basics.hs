--------------------------------------------------------------------------------
-- 01-basics.hs — everything you already know, in tic-tac-toe clothing.
--
-- Run with:  runghc 01-basics.hs
--
-- No extensions.  No type families.  Just types, values, and functions.
--------------------------------------------------------------------------------

module Main (main) where

-- * 1. A type names a set of values --------------------------------------------

-- `Player` is a *type*; `X` and `O` are its two *values* (constructors).
-- `deriving Show` tells GHC how to turn a value into text for printing.
data Player = X | O
  deriving (Eq, Show)

-- A cell either holds a player's mark, or nothing yet.
data Cell = Taken Player | Empty
  deriving (Eq, Show)

-- * 2. Values live at runtime ---------------------------------------------------

-- A board is 9 cells.  This is *data*: it exists in memory while the program
-- runs, and it can differ from run to run.
type Board = [Cell]

-- The empty board.
emptyBoard :: Board
emptyBoard = replicate 9 Empty

-- * 3. Functions transform values -----------------------------------------------

-- Who, if anyone, occupies all three cells of a single line?
--
-- `Just p` = "the line is won by p", `Nothing` = "nobody".
lineWinner :: Cell -> Cell -> Cell -> Maybe Player
lineWinner (Taken a) (Taken b) (Taken c)
  | a == b && b == c = Just a
lineWinner _ _ _ = Nothing

-- The full check: eight lines, any of them wins.
--
-- This is the *reference implementation*.  Keep it in mind: every later page
-- is a different way of expressing this same idea.
winner :: Board -> Maybe Player
winner b = go (map (uncurry3 lineWinner) (linesOf b))
  where
    go []               = Nothing
    go (Nothing : rest) = go rest
    go (Just p  : _)    = Just p

-- Trim a 9-element board down to `Just` its eight lines, or `Nothing` if the
-- board has the wrong shape.  (This shape check is exactly the sort of thing a
-- type could have guaranteed us for free — remember that.)
linesOf :: Board -> [(Cell, Cell, Cell)]
linesOf [a, b', c, d, e, f, g, h, i] =
  [ (a, b', c), (d, e, f), (g, h, i)            -- rows
  , (a, d, g), (b', e, h), (c, f, i)            -- columns
  , (a, e, i), (c, e, g)                        -- diagonals
  ]
linesOf _ = []

uncurry3 :: (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (a, b, c) = f a b c

-- * 4. Let's use it ---------------------------------------------------------------

-- A board where X takes the top row, built index by index.
xWins :: Board
xWins = emptyBoard & setAt 0 (Taken X)
                    & setAt 1 (Taken X)
                    & setAt 2 (Taken X)

setAt :: Int -> Cell -> Board -> Board
setAt i c xs = take i xs <> [c] <> drop (i + 1) xs

infixl 1 &
(&) :: a -> (a -> b) -> b
x & f = f x

main :: IO ()
main = do
  putStrLn "empty board ................."
  print (winner emptyBoard)                              -- Nothing
  putStrLn "top row for X (built by setAt)"
  print (winner xWins)                                   -- Just X
  putStrLn "middle row for X ............"
  print (winner [ Empty, Empty, Empty
                , Taken X, Taken X, Taken X
                , Taken O, Taken O, Empty ])              -- Just X
  putStrLn "left column for O ..........."
  print (winner [ Taken O, Taken X, Empty
                , Taken O, Taken X, Empty
                , Taken O, Empty,   Empty ])              -- Just O
  putStrLn "a DRAW (board made by hand).."
  print (winner [ Taken X, Taken O, Taken X
                , Taken X, Taken O, Taken O
                , Taken O, Taken X, Taken X ])            -- Nothing
  putStrLn "a board with the wrong shape!"
  print (winner [Taken X, Taken X])                      -- Nothing

-- * Points to take away ------------------------------------------------------------
--
--  * `data` builds types; types classify *values*.
--  * Values exist at runtime.  A function consumes and produces values.
--  * `Maybe` is how Haskell says "might fail" without exceptions.
--  * Every mistake in this program is caught only *when it runs*: the last line
--    shows `winner` silently accepting a 2-cell board and answering `Nothing`.
--    Nothing in the type `Board -> Maybe Player` says "nine cells, please".
--
-- The rest of this tutorial asks a funny question: what if the *type checker*
-- knew about boards?  What if `winner` could not even be *called* with the
-- wrong shape, or with a board that someone has already won?
