-- FourValued.hs
-- Belnap's four-valued logic (1977), the formal version of the Buddhist
-- "four corners": a statement can be true, false, both, or neither.
--
-- The values are about INFORMATION, not about the world. Think of a
-- database fed by several sources:
--   Neither = nobody has said anything         (a gap)
--   T       = told true only
--   F       = told false only
--   Both    = told true AND told false         (a contradiction)
--
-- The point of the logic: a contradiction about one fact stays put.
-- It does not let you conclude everything, as it would classically.
--
-- The last section checks a tempting idea and finds it false: "both"
-- is NOT quantum superposition. Superposition interferes; "both" cannot.
--
-- Run with:  runghc FourValued.hs

module Main where

import Data.Complex (Complex (..), magnitude)

------------------------------------------------------------------------
-- 1. The four values
------------------------------------------------------------------------
-- Each value is two independent bits: have we been told it is true,
-- and have we been told it is false.

data V = V { toldTrue :: Bool, toldFalse :: Bool } deriving Eq

neither, true, false, both :: V
neither = V False False
true    = V True  False
false   = V False True
both    = V True  True

instance Show V where
  show v | v == neither = "Neither"
         | v == true    = "T"
         | v == false   = "F"
         | otherwise    = "Both"

allValues :: [V]
allValues = [neither, true, false, both]

-- Negation swaps the two bits, so Both and Neither are unchanged by it.
neg :: V -> V
neg (V t f) = V f t

conj, disj :: V -> V -> V
conj (V t1 f1) (V t2 f2) = V (t1 && t2) (f1 || f2)
disj (V t1 f1) (V t2 f2) = V (t1 || t2) (f1 && f2)

-- Merging what two sources say about the same fact.
merge :: V -> V -> V
merge (V t1 f1) (V t2 f2) = V (t1 || t2) (f1 || f2)

------------------------------------------------------------------------
-- 2. What follows from what
------------------------------------------------------------------------
-- A formula over two atoms p and q.

type Formula = V -> V -> V

-- "premise entails conclusion": in every assignment where we have been
-- told the premise is true, we have been told the conclusion is true.
entails :: Formula -> Formula -> Bool
entails premise conclusion =
  and [ toldTrue (conclusion p q)
      | p <- allValues, q <- allValues, toldTrue (premise p q) ]

-- The same test with only the two classical values, for comparison.
entailsClassically :: Formula -> Formula -> Bool
entailsClassically premise conclusion =
  and [ toldTrue (conclusion p q)
      | p <- [true, false], q <- [true, false], toldTrue (premise p q) ]

------------------------------------------------------------------------
-- 3. Is "Both" a superposition?  A one-qubit check.
------------------------------------------------------------------------
-- A qubit is two complex amplitudes. The chance of reading 0 or 1 is
-- the squared size of each amplitude.

type Qubit = (Complex Double, Complex Double)

zero :: Qubit
zero = (1 :+ 0, 0 :+ 0)

-- The Hadamard gate: turns a definite 0 into an equal superposition.
hadamard :: Qubit -> Qubit
hadamard (a, b) = (s * (a + b), s * (a - b))
  where s = (1 / sqrt 2) :+ 0

chances :: Qubit -> (Double, Double)
chances (a, b) = (round2 (magnitude a ^ (2 :: Int)), round2 (magnitude b ^ (2 :: Int)))
  where round2 x = fromIntegral (round (x * 100) :: Int) / 100

-- The four-valued stand-in for "make it uncertain": a definite value
-- becomes Both, and Both stays Both.
blur :: V -> V
blur v = merge v (neg v)

main :: IO ()
main = do
  putStrLn "1. Truth tables"
  putStrLn ("   not      : " ++ show [(v, neg v) | v <- allValues])
  putStrLn ("   Both and Neither : " ++ show (conj both neither))
  putStrLn ("   Both or  Neither : " ++ show (disj both neither))
  putStrLn ("   p or not p, when p is Neither : " ++ show (disj neither (neg neither)))

  putStrLn "\n2. Two sources disagree about one fact"
  let sensorA = true
      sensorB = false
      doorOpen = merge sensorA sensorB
      lightOn  = true
  putStrLn ("   door open? " ++ show doorOpen ++ "   light on? " ++ show lightOn)
  putStrLn ("   door open and light on : " ++ show (conj doorOpen lightOn))
  putStrLn ("   light on, on its own   : " ++ show lightOn ++ "  (untouched by the contradiction)")

  putStrLn "\n3. What follows from what                      classical   four-valued"
  let row name premise conclusion =
        putStrLn ("   " ++ name ++ show (entailsClassically premise conclusion)
                  ++ "        " ++ show (entails premise conclusion))
  row "p and not p    gives  q                 : " (\p _ -> conj p (neg p)) (\_ q -> q)
  row "(p or q) and not p  gives  q            : " (\p q -> conj (disj p q) (neg p)) (\_ q -> q)
  row "p              gives  p or q            : " (\p _ -> p) disj
  row "p and q        gives  p                 : " conj (\p _ -> p)

  putStrLn "\n4. \"Both\" is not superposition"
  putStrLn ("   qubit 0                       chances of (0, 1): " ++ show (chances zero))
  putStrLn ("   after one Hadamard            chances of (0, 1): " ++ show (chances (hadamard zero)))
  putStrLn ("   after two Hadamards           chances of (0, 1): " ++ show (chances (hadamard (hadamard zero))))
  putStrLn "   -> the two paths cancel and the qubit is definitely 0 again"
  putStrLn ("   F blurred once  : " ++ show (blur false))
  putStrLn ("   F blurred twice : " ++ show (blur (blur false)))
  putStrLn "   -> Both stays Both. It has no amplitudes, so nothing can cancel."
