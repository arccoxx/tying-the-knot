# tying-the-knot

Small, self-contained Haskell programs about values that depend on results
computed later, and about where that idea stops working. No dependencies
beyond GHC.

| File | What it shows |
| --- | --- |
| `TyingTheKnot.hs` | Laziness lets a value be used before it is computed: a self-referential list, a one-pass computation that uses its own total, a ring whose nodes point at nodes not yet built, and a loop with no consistent answer. |
| `Tardis.hs` | A monad with one state flowing forwards and one flowing backwards, written from scratch. (The packaged version is `tardis` on Hackage.) |
| `Computers.hs` | The abstract computer, the subcomputer, Turing's oracle machine, and three ways to fill in an oracle: postulated, sound, and naively closed. |
| `StoredPrograms.hs` | Two ways to fit a lot into little storage: a one-byte rule that generates 255 screens, and a table that solves tic-tac-toe (5,478 positions, a draw). |
| `Futamura.hs` | A partial evaluator. It specialises `power(x, n)` to `n = 5`, writes the result to disk as a new Haskell file, runs it, and checks it against the interpreter. |
| `Qudit.lhs` | The file that ties the others together, written as literate Haskell with a plain-language comment above every line of code. Every computer here seen three ways: one arbitrarily long number, a grid of 0s and 1s, and a d-level quantum system (a qudit). Includes Grover search with an oracle gate, two qudits as a 2D grid, and notes on sizing a simulation for a 16 GB graphics card. |
| `Tricks.lhs` | Seven computing tricks in the order that teaches Haskell: remember results, prefer the short description, shrink the difference, let simple parts vote, let instability choose, then functors and monads. Each lesson adds one new piece of Haskell. |
| `BitTricks.lhs` | Nine classic tricks with the bits inside a number, each checked against the plain method for 1 to 5000. |
| `Exercises.lhs` | Eight small numerical exercises for learning Haskell (sums, averages, Newton's square root, area under a curve, Horner's rule), each solved, commented line by line and checked. |
| `FourValued.hs` | Belnap's four-valued logic: true, false, both, neither. A contradiction about one fact does not spread. Ends with a one-qubit check showing that "both" is not quantum superposition. |
| `Quine.hs` | A program whose output is its own source. Check with `runghc Quine.hs \| cmp - Quine.hs`. |

## Run

```
runghc TyingTheKnot.hs
runghc Tardis.hs
runghc Computers.hs
runghc StoredPrograms.hs
runghc Futamura.hs
runghc Qudit.lhs
runghc Exercises.lhs
runghc Tricks.lhs
runghc BitTricks.lhs
runghc FourValued.hs
runghc Quine.hs
```

Tested with GHC 9.4.7. Every file compiles with `-Wall` and no warnings, except `Quine.hs`, which has to be a single line and so leaves out its type signature. `Futamura.hs` calls `runghc` to run the file it generates.

## The one rule

Every trick here needs a self-consistent answer to exist. `x = const 42 x`
has one, so it returns 42. `x = not x` has none, so it never returns. The
backwards state in `Tardis.hs` obeys the same rule: a line may read what a
later line sends back, but it cannot use that message to decide what the
later line sends.

Nothing in this repository computes anything an ordinary program cannot.
In `Computers.hs`, the oracle that is forced to always answer gives a
confident wrong answer on a hard case; the sound one says "unknown".
