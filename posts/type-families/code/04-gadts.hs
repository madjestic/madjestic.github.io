--------------------------------------------------------------------------------
-- 04-gadts.hs — plain GADTs, no DataKinds needed: types that follow *values*.
--
-- Run with:  runghc 04-gadts.hs
--
-- Extension: GADTs.
--------------------------------------------------------------------------------
{-# LANGUAGE GADTs #-}

module Main (main) where

--------------------------------------------------------------------------------
-- * 1. A little expression language -------------------------------------------
--------------------------------------------------------------------------------

-- Haskell98 syntax: every constructor returns `Expr`, so the type tells you
-- nothing about what is inside.
--
--     data Expr' = Lit' Int | Add' Expr' Expr' | IsZero' Expr' | If' Expr' Expr' Expr'
--
-- GADT syntax: each constructor may return a *different* instance of the type.
-- Read each line as a claim about that constructor alone.
data Expr a where
  Lit    :: Int -> Expr Int
  Add    :: Expr Int -> Expr Int -> Expr Int
  IsZero :: Expr Int -> Expr Bool
  If     :: Expr Bool -> Expr a -> Expr a -> Expr a

-- * 2. An evaluator that cannot go wrong ---------------------------------------

-- No `Maybe`, no `undefined`, no "ill-typed expression" error case.  The types
-- make those programs impossible to write down.
--
-- Watch what `case` does: matching `Lit` refines `a ~ Int`, so `n` is an `Int`
-- and the result is an `Int`.  Matching `IsZero` refines `a ~ Bool`.  GHC checks
-- every branch against the constructor it came from.
eval :: Expr a -> a
eval (Lit n)        = n
eval (Add e1 e2)    = eval e1 + eval e2
eval (IsZero e)     = eval e == 0
eval (If c t f)
  | eval c          = eval t
  | otherwise       = eval f

--------------------------------------------------------------------------------
-- * 3. Proofs, not checks -----------------------------------------------------
--------------------------------------------------------------------------------

-- Anything that would be a *runtime* type error in a Unity-ish language is a
-- *compile-time* error here.  These do not typecheck:
--
--     Add (Lit 1) (Lit True)         -- ⊗ Lit True :: Expr Int  fails
--     If (Lit 1) (Lit 2) (Lit 3)     -- ⊗ condition must be Expr Bool
--     Lit 1 + 1                      -- ⊗ no Num instance, and that is the point
--
-- Uncomment any of them and read the error: "Couldn't match type 'Bool'
-- with 'Int".  That message is the interpreter we did not have to write.

--------------------------------------------------------------------------------
-- * 4. The same trick on the game ---------------------------------------------
--------------------------------------------------------------------------------

-- Page 01 needed `linesOf :: Board -> [(Cell,Cell,Cell)]` and then had to shrug
-- if the board had the wrong shape.  With a GADT we can give "a board with
-- exactly nine cells" its own type — and later (page 07) we push the contents
-- into the *type* too.
data Board9 where
  Board9 :: Cell -> Cell -> Cell -> Cell -> Cell -> Cell -> Cell -> Cell -> Cell
         -> Board9

data Cell = Taken Player | Empty
  deriving (Eq, Show)

data Player = X | O
  deriving (Eq, Show)

-- Now `linesOf` cannot be given a 2- or 10-cell board: there is no way to
-- construct one.  The `linesOf _ = []` fallback from page 01 simply vanishes.
linesOf :: Board9 -> [(Cell, Cell, Cell)]
linesOf (Board9 a b c d e f g h i) =
  [ (a, b, c), (d, e, f), (g, h, i)
  , (a, d, g), (b, e, h), (c, f, i)
  , (a, e, i), (c, e, g)
  ]

lineWinner :: Cell -> Cell -> Cell -> Maybe Player
lineWinner (Taken a) (Taken b) (Taken c)
  | a == b && b == c = Just a
lineWinner _ _ _ = Nothing

winner :: Board9 -> Maybe Player
winner b = go (map (\(x,y,z) -> lineWinner x y z) (linesOf b))
  where
    go []                  = Nothing
    go (Nothing : rest)    = go rest
    go (Just p  : _)       = Just p

--------------------------------------------------------------------------------
-- * 5. Run --------------------------------------------------------------------
--------------------------------------------------------------------------------

main :: IO ()
main = do
  -- arithmetic
  print (eval (Add (Lit 2) (Lit 3)))                     -- 5
  print (eval (IsZero (Add (Lit 2) (Lit 3))))            -- False
  print (eval (If (IsZero (Lit 0)) (Lit 10) (Lit 20)))   -- 10

  -- the expression's type is inferred from the expression itself
  let truth = eval (IsZero (Lit 0) :: Expr Bool)
  print truth                                            -- True

  -- tic-tac-toe, this time with no way to pass a malformed board
  print (winner (Board9 (Taken X) (Taken X) (Taken X)
                        Empty     (Taken O) Empty
                        Empty     Empty     (Taken O)))  -- Just X

--------------------------------------------------------------------------------
-- * Points to take away -------------------------------------------------------
--
--  * A GADT lets each constructor state its own return type.  `Expr Int` and
--    `Expr Bool` are genuinely different types, though they share a name.
--  * Pattern-matching *refines* types: `Lit` tells GHC `a ~ Int`.
--  * This is how Haskell writes interpreters, type-safe DSLs and `Board9`.
--    Errors that would be runtime crashes become compile-time refusals.
--
--  * GADT indices can be types of any kind — including a `DataKinds` kind like
--    `Player`.  That is page 05: a board whose *contents* are type-level.
