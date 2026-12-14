# tying-the-knot

Small, self-contained Haskell programs about values that depend on results
computed later, and about where that idea stops working. No dependencies
beyond GHC.

| File | What it shows |
| --- | --- |
| `TyingTheKnot.hs` | Laziness lets a value be used before it is computed: a self-referential list, a one-pass computation that uses its own total, a ring whose nodes point at nodes not yet built, and a loop with no consistent answer. |
| `Tardis.hs` | A monad with one state flowing forwards and one flowing backwards, written from scratch. (The packaged version is `tardis` on Hackage.) |
| `Computers.hs` | The abstract computer, the subcomputer, Turing's oracle machine, and three ways to fill in an oracle: postulated, sound, and naively closed. |

## Run

```
runghc TyingTheKnot.hs
runghc Tardis.hs
runghc Computers.hs
```

Tested with GHC 9.4.7. All three compile with `-Wall` and no warnings.

## The one rule

Every trick here needs a self-consistent answer to exist. `x = const 42 x`
has one, so it returns 42. `x = not x` has none, so it never returns. The
backwards state in `Tardis.hs` obeys the same rule: a line may read what a
later line sends back, but it cannot use that message to decide what the
later line sends.

Nothing in this repository computes anything an ordinary program cannot.
In `Computers.hs`, the oracle that is forced to always answer gives a
confident wrong answer on a hard case; the sound one says "unknown".
