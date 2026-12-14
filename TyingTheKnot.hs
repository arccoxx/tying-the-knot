-- TyingTheKnot.hs
-- Values that depend on results computed "later". No time travel is
-- involved: Haskell is lazy, so a name can be used before its value is
-- worked out, as long as a self-consistent value (a fixed point) exists.
--
-- Run with:  runghc TyingTheKnot.hs

module Main where

import Control.Exception (NonTermination (..), evaluate, try)
import System.Timeout (timeout)

------------------------------------------------------------------------
-- 1. A list defined in terms of itself
------------------------------------------------------------------------

fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

------------------------------------------------------------------------
-- 2. Using the answer before the pass that computes it has finished
------------------------------------------------------------------------
-- Turn each number into its share of the total, walking the list ONCE.
-- 'total' is used inside 'go' while 'go' is still the thing computing it.

shares :: [Double] -> [Double]
shares xs = out
  where
    (out, total) = go xs
    go []       = ([], 0)
    go (y : ys) = let (rest, t) = go ys
                  in  (y / total : rest, y + t)

------------------------------------------------------------------------
-- 3. A ring: every node points at its neighbours, including ones that
--    did not exist yet when it was built
------------------------------------------------------------------------

data Ring a = Ring { prev :: Ring a, value :: a, next :: Ring a }

mkRing :: [a] -> Ring a
mkRing [] = error "mkRing: empty list"
mkRing xs = first
  where
    -- The first node needs the last node as its 'prev', and the last
    -- needs the first as its 'next'. Each is handed in before it exists.
    (first, lastNode) = go lastNode xs
    go _ []       = error "mkRing: unreachable"
    go p [y]      = let node = Ring p y first in (node, node)
    go p (y : ys) = let node      = Ring p y rest
                        (rest, l) = go node ys
                    in  (node, l)

walk :: Int -> (Ring a -> Ring a) -> Ring a -> [a]
walk n dir = map value . take n . iterate dir

------------------------------------------------------------------------
-- 4. The catch: there has to be a consistent answer
------------------------------------------------------------------------
-- 'consistent' has a fixed point: 42 satisfies x = const 42 x.
-- 'paradox' has none: no Bool satisfies x = not x. Asking for it never
-- returns. (This is the grandfather paradox, and the same condition
-- Deutsch put on computers with closed timelike curves in 1991.)

consistent :: Int
consistent = let x = const 42 x in x

paradox :: Bool
paradox = let x = not x in x

main :: IO ()
main = do
  putStrLn "1. Self-referential list"
  putStrLn ("   first 12 Fibonacci numbers: " ++ show (take 12 fibs))

  putStrLn "\n2. One pass, using the total before it is known"
  putStrLn ("   shares of [1,2,3,4]: " ++ show (shares [1, 2, 3, 4]))

  putStrLn "\n3. A ring built by tying the knot"
  let r = mkRing "abc"
  putStrLn ("   forwards  from a, 7 steps: " ++ walk 7 next r)
  putStrLn ("   backwards from a, 7 steps: " ++ walk 7 prev r)

  putStrLn "\n4. Consistent and inconsistent loops"
  putStrLn ("   x = const 42 x  gives " ++ show consistent)
  r2 <- try (timeout 1000000 (evaluate paradox))
  putStrLn $ "   x = not x       gives " ++ case r2 of
    Left NonTermination -> "nothing: the runtime caught the loop"
    Right Nothing       -> "nothing: still running after 1 second, stopped"
    Right (Just b)      -> show b
