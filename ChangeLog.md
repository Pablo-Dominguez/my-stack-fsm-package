# Changelog for FSM

## 1.0.1

* Add the missing `CFalse` case to `checkCTL`; it used to fail with a
  pattern-match error.
* Add a test suite (`test/Spec.hs`) covering `FSM.Automata`, `FSM.States` and
  `FSM.Logic`, plus QuickCheck properties on the CTL labelling algorithm.
* Replace the empty `app/Main.hs` with a runnable example (`FSM-example`) that
  prints the result of `checkCTL` for a small automaton.
* Build with Stackage LTS 22 / GHC 9.6; relax the `vector` and `matrix` upper
  bounds so that the current LTS versions are accepted.
* Fix the version mismatch between `package.yaml` and `FSM.cabal` (both are now
  `1.0.1`), fix the `license` field to `BSD-3-Clause`, and point the
  `synopsis`, `category` and `bug-reports` fields at the actual content of the
  package.
* Remove the generated `docs/`, `haddock/` and `dist/` directories from version
  control and add them to `.gitignore`.
* Remove `dep/` (two abandoned, non-compiling prototypes of `FSM.States`) and
  merge `notes/` into a single `CONTRIBUTING.md`.
* Add a GitHub Actions workflow that builds and tests the package with GHC 9.6.

## 1.0.0

* First published version: `FSM.Automata`, `FSM.States` and `FSM.Logic`
  (CTL model checking over finite state machines).
