# FSM

[![Hackage](https://img.shields.io/hackage/v/FSM.svg)](https://hackage.haskell.org/package/FSM)
[![Haskell CI](https://github.com/Pablo-Dominguez/my-stack-fsm-package/actions/workflows/haskell.yml/badge.svg)](https://github.com/Pablo-Dominguez/my-stack-fsm-package/actions/workflows/haskell.yml)

A small Haskell library for **CTL model checking over finite state machines**.

You describe a finite state machine as a state/input transition matrix, label
its states with atomic propositions, and then ask questions such as "is there
a path where `p` always holds?" (`EG p`) or "does every path eventually reach
`q`?" (`AF q`). The answer is computed for *every* state at once, so the same
run also tells you which states would satisfy the formula if they were the
initial one.

```console
$ stack build && stack run FSM-example
```

## Installation

```console
$ cabal install FSM            # or: stack install FSM
```

The package depends only on `base`, `containers`, `matrix` and `vector` and
builds with any GHC that provides `base >= 4.13` (GHC 8.8 onwards); the CI
configuration uses GHC 9.6 (Stackage LTS 22).

## Modules

The library is three independent layers, so you can use the one you need:

### `FSM.Automata`

Defines the `Automata` type and everything needed to build it, query it and
edit it. An automaton is created from the number of states, the alphabet, the
initial state, a transition matrix and the list of accepting states:

```haskell
import qualified Data.Matrix as M
import FSM.Automata

--   'a' 'b' 'c' 'd'
-- 1 | 2   0   0   0
-- 2 | 2   1   4   0
-- 3 | 1   4   0   0
-- 4 | 0   0   0   3
mat :: M.Matrix Int
mat = M.fromLists [[2,0,0,0],[2,1,4,0],[1,4,0,0],[0,0,0,3]]

tom :: Automata
tom = createAutomata 4 "abcd" 1 mat [4]
```

`createAutomata` validates its arguments (number of states, initial state,
matrix shape, matrix entries and accepting states) and reports an error instead
of building an inconsistent automaton.

The rest of the module is a set of total accessors and editors:

* accessors: `getStates`, `getInputs`, `getInitialState`, `getAcceptingStates`,
  `getAssociations`, `getTransitions`, `getOutgoingStates`,
  `getIncomingStates`, `getDeadlocks`, `getIsolated`;
* checks: `validInput`;
* editors: `addState`, `deleteState`, `changeInitialState`,
  `addAcceptingState`.

### `FSM.States`

Keeps the labels — the atomic propositions of the temporal logic — separately
from the automaton, using
[`Data.Map`](https://hackage.haskell.org/package/containers/docs/Data-Map-Strict.html).
Because the two modules are independent, an `AutomataInfo` can be built for an
`Automata` that is not defined yet, and a state may hold any number of tags of
any type:

```haskell
import FSM.Logic (CTL (..))
import FSM.States

state1 = fromlsStateInfo 1 [("atom1", Atom "p"), ("atom2", Atom "q")] Nothing
state2 = fromlsStateInfo 2 [("atom1", Atom "q"), ("atom2", Atom "r")] (Just state1)
state3 = fromlsStateInfo 3 [("atom1", Atom "r")] (Just state2)
```

If you need several data types in the same automaton, wrap them in your own sum
type and derive `Show` and `Eq`.

### `FSM.Logic`

Defines the CTL language and the model checking algorithm that combines the two
previous modules.

```haskell
data CTL a
  = CTrue | CFalse
  | Atom a
  | Not (CTL a) | And (CTL a) (CTL a) | Or (CTL a) (CTL a)
  | RArrow (CTL a) (CTL a) | DArrow (CTL a) (CTL a)
  | EX (CTL a) | AX (CTL a)   -- next
  | EF (CTL a) | AF (CTL a)   -- eventually
  | EG (CTL a) | AG (CTL a)   -- globally
  | EU (CTL a) (CTL a) | AU (CTL a) (CTL a)   -- until
```

`FSM.Logic` takes a formula, an automaton and a labelling, and returns the set of
states where the formula holds; `modelsCTL` looks the answer up at the initial
state while `checkFormulas` folds `modelsCTL` over a list of formulas:

```haskell
checkCTL      :: Eq a => CTL a -> Automata -> AutomataInfo (CTL a) -> Map.Map Int Bool
modelsCTL     :: Eq a => CTL a -> Automata -> AutomataInfo (CTL a) -> Bool
checkFormulas :: Eq a => Automata -> AutomataInfo (CTL a) -> [CTL a] -> [Bool] -> [Bool]
```

```haskell
import qualified Data.Matrix as M

-- 1 --a--> 2 --a--> 1    'b' escapes from 1 to the dead end 3
machine :: Automata
machine = createAutomata 3 "ab" 1 (M.fromLists [[2,3],[1,0],[0,0]]) [1]

info :: AutomataInfo (CTL String)
info =
  fromlsStateInfo 2 [("p", Atom "p")]
    (Just (fromlsStateInfo 1 [("p", Atom "p")] Nothing))
```

```haskell
>>> modelsCTL (EG (Atom "p")) machine info        -- the p-cycle can be kept forever
True
>>> checkCTL (AG (Atom "p")) machine info         -- but state 1 can still escape to 3
fromList [(1,False),(2,False),(3,False)]
```

The implementation is the classical backward, fixpoint-based labelling
algorithm of Queille, Sifakis, Clarke, Emerson and Sistla: `EX` and `EU` are
solved by walking the predecessors, `AU` additionally keeps, for every state, a
count of the successors that cannot yet satisfy the formula, and the remaining
operators are reduced to those (`AF p = AU CTrue p`, `EG p = Not (AF (Not p))`,
`AX p = Not (EX (Not p))`, …).

## Example

`stack run FSM-example` (or `cabal run FSM-example`) builds a three state
machine

```text
        'a' 'b'
 1 |     2   3     p holds in states 1 and 2
 2 |     1   0     'a' stays in the p-cycle, 'b' escapes to 3
 3 |     0   0     dead end: no outgoing transition at all
```

and prints, for every operator, the states that satisfy it, plus whether the
initial state (1) models it:

```text
States with atomic propositions: [1,2]

  formula                          states satisfying it   (initial state is 1)
  ----------------------------------------------------------------------------
  Atom "p"                       { 1 2      }    modelsCTL = True
  Not (Atom "p")                 { 3        }    modelsCTL = False
  EX (Atom "p")                  { 1 2      }    modelsCTL = True
  AX (Atom "p")                  { 2 3      }    modelsCTL = False
  EF (Atom "p")                  { 1 2      }    modelsCTL = True
  EG (Atom "p")                  { 1 2      }    modelsCTL = True
  AF (Atom "p")                  { 1 2      }    modelsCTL = True
  AG (Atom "p")                  {          }    modelsCTL = False
  EU (Atom "p") (Not (Atom "p")) { 1 2 3    }    modelsCTL = True
  AU (Atom "p") (Not (Atom "p")) { 3        }    modelsCTL = False
```

The output is also a compact summary of the semantics: `EG p` holds on the
cycle, `AG p` does not (state 1 has the escape transition), `AX p` holds
vacuously in the dead end state 3, and `AU` fails wherever the cycle can be
repeated forever.

## Documentation and tests

* API documentation: <https://hackage.haskell.org/package/FSM>
* `stack test` / `cabal test` runs the known-answer tests for the three modules
  plus QuickCheck properties on the labelling algorithm (double negation,
  `And`/`Or` as intersection/union of state sets, and agreement between
  `checkCTL` and `modelsCTL`).
* [`CONTRIBUTING.md`](CONTRIBUTING.md) documents the automaton conventions, the
  worked examples behind the test expectations and the release process.

## Background

This package was developed as the practical part of a dissertation on model
checking, and is published on
[Hackage](https://hackage.haskell.org/package/FSM). See [`ChangeLog.md`](ChangeLog.md)
for the version history and [`LICENSE`](LICENSE) for the (BSD-3-Clause) terms.
