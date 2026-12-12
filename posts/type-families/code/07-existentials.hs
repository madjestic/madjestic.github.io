--------------------------------------------------------------------------------
-- 07-existentials.hs — the last piece: "some player, I don't know which yet".
--
-- Run with:  runghc 07-existentials.hs
--
-- Extensions: DataKinds, TypeFamilies, GADTs, ExistentialQuantification.
--------------------------------------------------------------------------------
{-# LANGUAGE DataKinds                 #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE GADTs                     #-}
{-# LANGUAGE TypeFamilies              #-}

module Main (main) where


--------------------------------------------------------------------------------
-- * 1. The problem, in one sentence --------------------------------------------
--------------------------------------------------------------------------------

data Player = X | O
  deriving (Eq, Show)

data Cell = Taken Player | Open

-- (the small helpers from page 06, so this file stands alone)
type family Same (a :: Player) (b :: Player) (c :: Player) :: Maybe Player where
  Same a a a = 'Just a
  Same a b c = 'Nothing

type family Line (a :: Cell) (b :: Cell) (c :: Cell) :: Maybe Player where
  Line ('Taken a) ('Taken b) ('Taken c) = Same a b c
  Line _ _ _ = 'Nothing

type family Winner (b :: [Cell]) :: Maybe Player where
  Winner (a ': b ': c ': rest) = Line a b c
  Winner _ = 'Nothing

-- Page 06 ended with this.  `Winner` is a *type-level* function, and a type
-- cannot be printed, stored in a variable, or compared at runtime.  When we
-- had a proof `Result (Winner b)` we had to write the constructor by hand.
--
-- But a *running game* builds its board at runtime!  It knows
-- `Winner b = 'Just p` for some `p`, and it does not know which until the
-- board has been played.  We need a value that carries:
--
--     a board type  b,  its winner type `Winner b`,
--     and the *value* of that winner — with their match preserved.

--------------------------------------------------------------------------------
-- * 2. The wrong first attempt -------------------------------------------------
--------------------------------------------------------------------------------

-- "A player and the proof that it is the winner."
--
--     data Known (b :: [Cell]) where
--       Known :: Winner b ~ 'Just p => Player -> Known b
--
-- looks tempting and fails: `p` is not bound anywhere on the right, so GHC
-- cannot relate it to the `Player` argument.  You get "ambiguous type
-- variable" or an outright refusal.
--
-- Put differently: a family is not a *type constructor*, so `Winner b` does
-- not give you back `b`.  Information that goes into a family does not come
-- out again unless you carry it yourself.  Keep that in mind for section 4.

-- * 3. Carry the index, and the value ------------------------------------------
--------------------------------------------------------------------------------

-- A value-level mirror of `Maybe Player` that *records which player* it holds.
-- `RNone :: Result 'Nothing`, `RSome :: Player -> Result ('Just p)`.
data Result (r :: Maybe Player) where
  RNone :: Result 'Nothing
  RSome :: Player -> Result ('Just p)

-- * 4. The existential: a board we do not know, packaged with its answer ------
--------------------------------------------------------------------------------

-- Read this out loud:
--
--   "SomeBoard is a value made from *some* board type `b`,
--    for which we have a `Result (Winner b)`."
--
-- The `forall b.` is what `ExistentialQuantification` enables in the old
-- syntax (`data SomeBoard = forall b. SomeBoard (Result (Winner b))`); the
-- GADT syntax below writes the same thing without the explicit `forall`.
--
-- Once packaged, `b` is *sealed*: nobody outside can name it, so nobody can
-- ask an impossible question about it.  All you can do is run the uniform
-- operations below.
--
-- There is a wrinkle.  When we *build* a `SomeBoard` we hand it a
-- `Result (Winner b)`; when someone else *destructs* it, they see a fresh,
-- unknown `b`.  Nothing ties the two together, and since `Winner` is not an
-- injective family GHC cannot guess `b` back from `Winner b` anyway.  So the
-- sealed type must be written down: `SomeBoardOf b`.
--
--     data SomeBoard = forall b. SomeBoard (Result (Winner b))   -- ⊗ ambiguous
--
-- This is a real, common gotcha, not a tutorial artefact.
data SomeBoardOf (b :: [Cell]) where
  SomeBoardOf :: Result (Winner b) -> SomeBoardOf b

-- And the existential proper: "there is some board; here it is".
data SomeBoard where
  SomeBoard :: SomeBoardOf b -> SomeBoard

-- * 5. Consumers: written once, work for every board ---------------------------

-- The winner, as a plain value (or `Nothing` for a draw).
winnerOf :: SomeBoardOf b -> Maybe Player
winnerOf (SomeBoardOf (RSome p)) = Just p
winnerOf (SomeBoardOf RNone)     = Nothing
-- `Maybe Player` does not mention `b`, so this signature would also work with
-- `SomeBoard` as the argument.  Try it.

-- A Haddock-style explanation for the player.
explain :: SomeBoardOf b -> String
explain b = case winnerOf b of
  Just p  -> "won by " ++ show p
  Nothing -> "no winner (yet, or a draw)"

-- * 6. Building them at runtime ------------------------------------------------
--------------------------------------------------------------------------------

-- Because `Winner` for a *concrete* board reduces to a *concrete* index, the
-- matching `Result` is easy to write — and the signature is what makes it
-- safe.  (`XRow` is concretely `'Just 'X`, so `RSome X` typechecks; `RNone`
-- would not.)
type XRow = '[ 'Taken 'X, 'Taken 'X, 'Taken 'X
            , 'Open,     'Open,     'Open
            , 'Open,     'Open,     'Open ]

type ADraw = '[ 'Taken 'X, 'Taken 'O, 'Taken 'X
              , 'Open,     'Taken 'O, 'Open
              , 'Open,     'Open,     'Open ]

xWin :: SomeBoardOf XRow
xWin = SomeBoardOf (RSome X)

aDraw :: SomeBoardOf ADraw
aDraw = SomeBoardOf RNone

-- Wrapped up as "some board": this is the form that goes into a list.
someWin :: SomeBoard
someWin = SomeBoard xWin

-- * 7. Why bother?  Heterogeneous collections ----------------------------------
--------------------------------------------------------------------------------

-- The scene set in the real engine (`Graphics.RedViz.SceneSet`) is exactly
-- this shape: one constructor per project scene, each with a different `World`
-- type, all stored in one list.  A tic-tac-toe version:
data Scene where
  SceneIntro     :: Scene
  SceneGame      :: Scene
  SceneOutro     :: Scene
  -- ...and a *generic* constructor for boards whose type we do not know:
  SceneAnyBoard  :: SomeBoardOf b -> Scene

allScenes :: [Scene]
allScenes = [SceneIntro, SceneGame, SceneOutro, SceneAnyBoard xWin]

-- The one thing you can do with any `SomeBoard`: apply a uniform consumer.
withBoard :: (forall b. SomeBoardOf b -> r) -> SomeBoard -> r
withBoard f (SomeBoard b) = f b

winnerOfOf :: SomeBoard -> Maybe Player
winnerOfOf = withBoard winnerOf

sceneName :: Scene -> String
sceneName SceneIntro    = "intro"
sceneName SceneGame     = "game"
sceneName SceneOutro    = "outro"
sceneName (SceneAnyBoard b) = "board: " ++ explain b

-- One list, three different value shapes and a fourth whose *type* we could
-- not even name when writing `allScenes`.  That is what an existential buys.

--------------------------------------------------------------------------------
-- * 8. The catch: an existential is a *black box* ------------------------------
--------------------------------------------------------------------------------

-- With `Result (Winner b)` sealed inside `SomeBoard`, the only things you can
-- do are things whose result does not mention `b`.  You cannot, for example,
-- write
--
--     boardCells :: SomeBoardOf b -> [Cell]    -- ⊗ `b` escapes
--
-- without either storing the cells (as a `Rep b`, page 05) or adding a method
-- to a class.  That is not a limitation of Haskell, it is what "unknown type"
-- means: any operation must be uniform across all boards.
--
-- In the real project this is why `SceneRef t` exists: it re-states `t` as a
-- *value*, so dispatching on it is possible (a GADT `case`), while the
-- existential keeps the collection open.

--------------------------------------------------------------------------------
-- * 9. Run ---------------------------------------------------------------------
--------------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn ("xWin    : " ++ explain xWin)
  putStrLn ("aDraw   : " ++ explain aDraw)
  putStrLn ("existential winner: " ++ show (winnerOfOf someWin))
  mapM_ (putStrLn . sceneName) allScenes

--------------------------------------------------------------------------------
-- * Points to take away -------------------------------------------------------
--
--  * `forall t.` in a *constructor* (existential) = "some type, sealed".
--    `forall a.` in a *function argument* = "works for every type".
--    They are duals, and both are just `forall` in different positions.
--  * An existential lets one list hold values of different types while keeping
--    each one's *constraints* and *index* available to uniform operations.
--  * It cannot be opened: anything you return must not mention the sealed type.
--  * Combine it with a GADT index (`Result (Winner b)`) and you get "some
--    board, and its winner is consistent with its type" — which is exactly the
--    `SomeScene`/`SceneRef` pattern in `Graphics.RedViz.SceneSet`.
