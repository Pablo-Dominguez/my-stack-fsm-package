-- |
-- Module      : Main
-- Description : Runnable demo of the CTL model checker.
--
-- Builds a small finite state machine, labels its states with the atomic
-- proposition @p@ and evaluates a list of CTL formulas on it, printing the
-- set of states that satisfy each formula and whether the automaton itself
-- (i.e. its initial state) models it.
--
-- Run it with @stack run FSM-example@ or @cabal run FSM-example@.
module Main (main) where

import FSM.Automata (Automata, createAutomata, getInitialState)
import FSM.Logic (CTL (..), checkCTL, modelsCTL)
import FSM.States (AutomataInfo, fromlsStateInfo, getStatesWithInfo)

import qualified Data.Map as Map
import qualified Data.Matrix as M

-- | A three state machine over the alphabet @\"ab\"@:
--
-- @
--   1 --a--> 2 --a--> 1      (a two state cycle where @p@ holds)
--   1 --b--> 3               (escape to a state where @p@ does not hold)
--   2 --b--> -               (no transition)
--   3 --*--> -               (no transition)
-- @
--
-- Rows are states in ascending order, columns are the inputs in
-- lexicographical order and a @0@ means \"no transition\".
exampleAutomata :: Automata
exampleAutomata = createAutomata 3 "ab" 1 (M.fromLists [[2, 3], [1, 0], [0, 0]]) [1]

-- | The atomic proposition @p@ holds in states 1 and 2, nowhere else.
exampleInfo :: AutomataInfo (CTL String)
exampleInfo =
  fromlsStateInfo 2 [("p", Atom "p")]
    (Just (fromlsStateInfo 1 [("p", Atom "p")] Nothing))

-- | Formulas exercising every family of temporal operators.
exampleFormulas :: [CTL String]
exampleFormulas =
  [ Atom "p"
  , Not (Atom "p")
  , EX (Atom "p")
  , AX (Atom "p")
  , EF (Atom "p")
  , EG (Atom "p")
  , AF (Atom "p")
  , AG (Atom "p")
  , EU (Atom "p") (Not (Atom "p"))
  , AU (Atom "p") (Not (Atom "p"))
  ]

-- | States in which a formula holds, according to 'checkCTL'.
satisfyingStates :: CTL String -> [Int]
satisfyingStates formula =
  Map.keys (Map.filter id (checkCTL formula exampleAutomata exampleInfo))

pad :: Int -> String -> String
pad n s = s ++ replicate (max 0 (n - length s)) ' '

report :: Int -> CTL String -> IO ()
report width formula =
  putStrLn $
    "  "
      ++ pad width (show formula)
      ++ " { "
      ++ pad 9 (unwords (map show (satisfyingStates formula)))
      ++ "}    modelsCTL = "
      ++ show (modelsCTL formula exampleAutomata exampleInfo)

main :: IO ()
main = do
  putStrLn "Automaton:"
  putStrLn (show exampleAutomata)
  putStrLn ""
  putStrLn $
    "States with atomic propositions: " ++ show (getStatesWithInfo exampleInfo)
  putStrLn ""
  putStrLn $ "  " ++ pad width "formula" ++ "   states satisfying it   (initial state is 1)"
  putStrLn ("  " ++ replicate (width + 46) '-')
  mapM_ (report width) exampleFormulas
  putStrLn ""
  putStrLn $ "Initial state: " ++ show (getInitialState exampleAutomata) ++ "."
  where
    width = maximum (map (length . show) exampleFormulas)
