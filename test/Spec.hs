-- |
-- Module      : Main
-- Description : Test suite for the FSM package.
--
-- Two layers:
--
-- * known-answer unit tests on automata whose CTL truth values were worked
--   out by hand (the worked exercises of the dissertation), and
-- * QuickCheck properties that hold for /every/ automaton and /every/ formula.
module Main (main) where

import FSM.Automata
  ( Automata
  , addState
  , changeInitialState
  , createAutomata
  , deleteState
  , getDeadlocks
  , getIncomingStates
  , getInitialState
  , getOutgoingStates
  , getStates
  , getTransitions
  , validInput
  )
import FSM.Logic (CTL (..), checkCTL, checkFormulas, modelsCTL)
import FSM.States
  ( AutomataInfo
  , alterStateInfo
  , createStateInfo
  , fromlsStateInfo
  , getInfoInState
  , getStateInfo
  , getStatesWithInfo
  , getTagsInState
  , unionStateInfo
  )

import Control.Exception (ErrorCall (..), evaluate)
import Control.Monad (forM)
import qualified Data.Map as Map
import qualified Data.Matrix as M
import qualified Data.Set as Set

import Test.Hspec
import Test.QuickCheck

-- * Automata used by the unit tests

-- | Three states over the alphabet @\"ab\"@, with the @p@-cycle
-- @1 --a--> 2 --a--> 1@ and an escape transition @1 --b--> 3@ to a state
-- without successors. @p@ holds in states 1 and 2 only.
cycleMatrix :: M.Matrix Int
cycleMatrix = M.fromLists [[2, 3], [1, 0], [0, 0]]

cycleAutomaton :: Automata
cycleAutomaton = createAutomata 3 "ab" 1 cycleMatrix [1]

cycleInfo :: AutomataInfo (CTL String)
cycleInfo =
  fromlsStateInfo 2 [("p", Atom "p")]
    (Just (fromlsStateInfo 1 [("p", Atom "p")] Nothing))

-- | The three state automaton of the dissertation examples: @p@ and @q@ hold
-- in state 1, @q@ and @r@ in state 2 and only @r@ in state 3.
demoAutomaton :: Automata
demoAutomaton = createAutomata 3 "ab" 1 (M.fromLists [[2, 3], [1, 3], [0, 3]]) [3]

demoInfo :: AutomataInfo (CTL String)
demoInfo =
  fromlsStateInfo 3 [("atom1", Atom "r")]
    ( Just
        ( fromlsStateInfo 2
            [("atom1", Atom "q"), ("atom2", Atom "r")]
            (Just (fromlsStateInfo 1 [("atom1", Atom "p"), ("atom2", Atom "q")] Nothing))
        )
    )

-- | The four state automaton of exercise 5: @p@ and @q@ in state 1, @r@ in
-- state 2, @p@ and @t@ in state 3, @q@ and @r@ in state 4.
exercise5Automaton :: Automata
exercise5Automaton = createAutomata 4 "ab" 1 (M.fromLists [[2, 4], [2, 3], [1, 4], [1, 0]]) [1, 3]

exercise5Info :: AutomataInfo (CTL String)
exercise5Info =
  fromlsStateInfo 1 [("p", Atom "p"), ("q", Atom "q")]
    ( Just
        ( fromlsStateInfo 2
            [("r", Atom "r")]
            ( Just
                ( fromlsStateInfo 3
                    [("p", Atom "p"), ("t", Atom "t")]
                    (Just (fromlsStateInfo 4 [("q", Atom "q"), ("r", Atom "r")] Nothing))
                )
            )
        )
    )

allTrue :: Map.Map Int Bool
allTrue = Map.fromList [(1, True), (2, True), (3, True)]

allFalse :: Map.Map Int Bool
allFalse = Map.fromList [(1, False), (2, False), (3, False)]

-- | Matches any 'ErrorCall', for the tests that check the argument validation
-- of 'createAutomata'.
isErrorCall :: ErrorCall -> Bool
isErrorCall _ = True

-- * Unit tests

spec :: Spec
spec = do
  describe "FSM.Automata" $ do
    it "reads a sparse transition matrix" $ do
      getStates cycleAutomaton `shouldBe` Set.fromList [1, 2, 3]
      getTransitions cycleAutomaton 2 `shouldBe` Set.fromList "a"
      getOutgoingStates cycleAutomaton 1 `shouldBe` Set.fromList [2, 3]
      getIncomingStates cycleAutomaton 1 `shouldBe` Set.fromList [2]

    it "reports states without outgoing transitions as deadlocks" $
      getDeadlocks cycleAutomaton `shouldBe` Set.fromList [3]

    it "accepts exactly the words that end in an accepting state" $ do
      validInput "" cycleAutomaton `shouldBe` True
      validInput "aa" cycleAutomaton `shouldBe` True
      validInput "b" cycleAutomaton `shouldBe` False

    it "adds and deletes states" $ do
      let withState4 = addState cycleAutomaton [1, 3]
      getStates withState4 `shouldBe` Set.fromList [1, 2, 3, 4]
      getOutgoingStates withState4 4 `shouldBe` Set.fromList [1, 3]
      getStates (deleteState withState4 4) `shouldBe` Set.fromList [1, 2, 3]

    it "changes the initial state" $
      getInitialState (changeInitialState cycleAutomaton 2) `shouldBe` 2

    it "rejects an initial state that is not part of the automaton" $
      evaluate (createAutomata 3 "ab" 9 cycleMatrix [1]) `shouldThrow` isErrorCall

  describe "FSM.States" $ do
    it "stores tags per state" $ do
      getStatesWithInfo cycleInfo `shouldBe` [1, 2]
      getTagsInState cycleInfo 1 `shouldBe` ["p"]
      Map.keys (getStateInfo (getInfoInState cycleInfo 2 Nothing)) `shouldBe` ["p"]
      Map.keys (getStateInfo (getInfoInState cycleInfo 9 Nothing)) `shouldBe` []

    it "deletes a state when the tag is Nothing" $
      getStatesWithInfo (alterStateInfo 1 Nothing (Atom "p") cycleInfo) `shouldBe` [2]

    it "takes the union of the tags of two AutomataInfo" $
      getTagsInState
        (unionStateInfo (createStateInfo 1 "a" (Atom "p")) (createStateInfo 1 "b" (Atom "q")))
        1
        `shouldBe` ["a", "b"]

  describe "FSM.Logic" $ do
    it "labels exactly the states where the atom holds" $
      checkCTL (Atom "p") cycleAutomaton cycleInfo
        `shouldBe` Map.fromList [(1, True), (2, True), (3, False)]

    it "treats CTrue and CFalse as all states and no state" $ do
      checkCTL CTrue cycleAutomaton cycleInfo `shouldBe` allTrue
      checkCTL CFalse cycleAutomaton cycleInfo `shouldBe` allFalse

    it "distinguishes EG from AG: the p-cycle exists but is not the only path" $ do
      modelsCTL (EG (Atom "p")) cycleAutomaton cycleInfo `shouldBe` True
      modelsCTL (AG (Atom "p")) cycleAutomaton cycleInfo `shouldBe` False

    it "AF fails in a state that can never reach the proposition" $
      checkCTL (AF (Atom "p")) cycleAutomaton cycleInfo
        `shouldBe` Map.fromList [(1, True), (2, True), (3, False)]

    it "AX holds vacuously in states without successors" $
      Map.lookup 3 (checkCTL (AX (Atom "p")) cycleAutomaton cycleInfo)
        `shouldBe` Just True

    it "reproduces the worked example of the dissertation notes" $ do
      checkCTL (EG (Atom "r")) demoAutomaton demoInfo
        `shouldBe` Map.fromList [(1, False), (2, True), (3, True)]
      checkCTL (AF (Atom "r")) demoAutomaton demoInfo `shouldBe` allTrue
      checkCTL (EX (And (Atom "q") (Atom "r"))) demoAutomaton demoInfo
        `shouldBe` Map.fromList [(1, True), (2, False), (3, False)]
      modelsCTL (And (Atom "p") (Atom "q")) demoAutomaton demoInfo `shouldBe` True

      checkCTL (EU (And (Atom "p") (Atom "q")) (Atom "r")) demoAutomaton demoInfo
        `shouldBe` allTrue
      checkCTL (AU (Atom "p") (Atom "r")) demoAutomaton demoInfo `shouldBe` allTrue

    it "reproduces the four state example of exercise 5" $ do
      modelsCTL (AF (Atom "t")) exercise5Automaton exercise5Info `shouldBe` False
      modelsCTL (AG (EF (Or (Atom "p") (Atom "r")))) exercise5Automaton exercise5Info
        `shouldBe` True
      modelsCTL (EX (EX (Atom "r"))) exercise5Automaton exercise5Info `shouldBe` True
      modelsCTL (AG (AF (Atom "q"))) exercise5Automaton exercise5Info `shouldBe` False
      modelsCTL
        (AF (Atom "t"))
        (changeInitialState exercise5Automaton 2)
        exercise5Info
        `shouldBe` False

    it "folds modelsCTL over a list of formulas" $
      checkFormulas cycleAutomaton cycleInfo [Atom "p", CTrue, CFalse] []
        `shouldBe` [True, True, False]

  describe "properties" $ do
    it "Not . Not is the identity on labelings" $
      property propDoubleNegation

    it "modelsCTL agrees with checkCTL at the initial state" $
      property propModelsMatches

    it "And is the intersection of the satisfying state sets" $
      property propAndIsIntersection

    it "Or is the union of the satisfying state sets" $
      property propOrIsUnion

main :: IO ()
main = hspec spec

-- * QuickCheck generators

-- | A well formed automaton: 1 to 5 states, 1 to 3 inputs and at most one
-- transition per (state, input) pair.
genAutomaton :: Gen Automata
genAutomaton = do
  states <- choose (1, 5)
  inputs <- choose (1, 3)
  entries <- vectorOf (states * inputs) (choose (0, states))
  initial <- choose (1, states)
  accepting <- listOf (choose (1, states))
  pure
    ( createAutomata
        states
        (take inputs "abc")
        initial
        (M.fromList states inputs entries)
        accepting
    )

-- | Random annotation of the states of an automaton with the atoms @p@ and @q@.
genInfo :: Automata -> Gen (AutomataInfo (CTL String))
genInfo automaton = do
  labelings <- forM (Set.toList (getStates automaton)) $ \state -> do
    holdsP <- arbitrary
    holdsQ <- arbitrary
    pure (state, [("p", Atom "p") | holdsP] ++ [("q", Atom "q") | holdsQ])
  pure (foldr addStateInfo emptyInfo labelings)
  where
    addStateInfo (state, tags) info = fromlsStateInfo state tags (Just info)
    emptyInfo = fromlsStateInfo 0 [] Nothing

-- | Random formulas, with a bounded depth so that the generated models stay
-- small.
genFormula :: Gen (CTL String)
genFormula = sized $ \n -> genCTL (min 3 n)
  where
    genCTL :: Int -> Gen (CTL String)
    genCTL 0 = oneof [pure CTrue, pure CFalse, pure (Atom "p"), pure (Atom "q")]
    genCTL depth =
      oneof $
        [ Not <$> sub
        , EX <$> sub
        , AX <$> sub
        , EF <$> sub
        , AF <$> sub
        , EG <$> sub
        , AG <$> sub
        , genCTL 0
        ]
          ++ [binary And, binary Or, binary RArrow, binary DArrow, binary EU, binary AU]
      where
        sub = genCTL (depth - 1)
        binary constructor = constructor <$> sub <*> sub

-- * QuickCheck properties

forAllModel :: (Automata -> AutomataInfo (CTL String) -> Property) -> Property
forAllModel body =
  forAll genAutomaton $ \automaton ->
    forAll (genInfo automaton) (body automaton)

-- | States in which a formula holds.
satisfying :: Automata -> AutomataInfo (CTL String) -> CTL String -> Set.Set Int
satisfying automaton info formula =
  Map.keysSet (Map.filter id (checkCTL formula automaton info))

propDoubleNegation :: Property
propDoubleNegation = forAllModel $ \automaton info ->
  forAll genFormula $ \formula ->
    checkCTL (Not (Not formula)) automaton info === checkCTL formula automaton info

propModelsMatches :: Property
propModelsMatches = forAllModel $ \automaton info ->
  forAll genFormula $ \formula ->
    modelsCTL formula automaton info
      === (checkCTL formula automaton info Map.! getInitialState automaton)

propAndIsIntersection :: Property
propAndIsIntersection = forAllModel $ \automaton info ->
  forAll genFormula $ \formula ->
    forAll genFormula $ \other ->
      satisfying automaton info (And formula other)
        === Set.intersection (satisfying automaton info formula) (satisfying automaton info other)

propOrIsUnion :: Property
propOrIsUnion = forAllModel $ \automaton info ->
  forAll genFormula $ \formula ->
    forAll genFormula $ \other ->
      satisfying automaton info (Or formula other)
        === Set.union (satisfying automaton info formula) (satisfying automaton info other)

