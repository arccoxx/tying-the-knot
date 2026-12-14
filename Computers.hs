-- Computers.hs
-- The abstract computer, the subcomputer, the supercomputer (oracle machine),
-- the tower above it, and three ways to fill in an "imaginary" oracle.
--
-- Run with:  runghc Computers.hs

module Main where

import Control.Exception (ErrorCall (..), evaluate, try)

------------------------------------------------------------------------
-- 1. THE ABSTRACT COMPUTER
------------------------------------------------------------------------
-- A computer is a rule for one step. From a state it either moves to a
-- new state (Left) or halts with a result (Right). Nothing else.

newtype Computer s r = Computer { step :: s -> Either s r }

-- You can only ever watch a computer for a finite number of steps,
-- so an honest run reports one of two things.

data Outcome r
  = Halted Int r      -- halted after this many steps, with this result
  | StillRunning Int  -- had not halted when the budget ran out
  deriving (Show, Eq)

runFor :: Int -> Computer s r -> s -> Outcome r
runFor budget c = go 0
  where
    go n s
      | n >= budget = StillRunning n
      | otherwise =
          case step c s of
            Right r -> Halted (n + 1) r
            Left s' -> go (n + 1) s'

-- Three example machines, all with an Int for a state.

countdown :: Computer Int String
countdown = Computer $ \n -> if n <= 0 then Right "done" else Left (n - 1)

-- Collatz: halve if even, 3n+1 if odd, halt at 1.
-- Nobody has proved this halts from every start.
collatz :: Computer Int String
collatz = Computer $ \n ->
  if n == 1 then Right "reached 1"
  else Left (if even n then n `div` 2 else 3 * n + 1)

forever :: Computer Int String
forever = Computer Left

------------------------------------------------------------------------
-- 2. THE SUBCOMPUTER
------------------------------------------------------------------------
-- A subcomputer is a computer that comes with a promise: a bound on how
-- many steps it needs. That promise is what you give up power to get.
-- (Agda's termination checker only accepts machines of this kind.)

data SubComputer s r = SubComputer
  { machine :: Computer s r
  , bound   :: s -> Int
  }

-- Always returns. Nothing means the promised bound was false.
runSub :: SubComputer s r -> s -> Maybe r
runSub sc s =
  case runFor (bound sc s) (machine sc) s of
    Halted _ r     -> Just r
    StillRunning _ -> Nothing

countdownSub :: SubComputer Int String
countdownSub = SubComputer countdown (\n -> max 0 n + 1)

------------------------------------------------------------------------
-- 3. THE SUPERCOMPUTER (Turing's oracle machine, 1939)
------------------------------------------------------------------------
-- A supercomputer is a computer with a hole in it. Each step may ask a
-- yes/no question (of type q) that the machine cannot answer itself.

newtype OracleComputer q s r =
  OracleComputer { stepWith :: (q -> Bool) -> s -> Either s r }

-- Plug the hole and you get an ordinary computer back.
-- So a supercomputer is exactly as real as whatever you plug in.
withOracle :: (q -> Bool) -> OracleComputer q s r -> Computer s r
withOracle oracle oc = Computer (stepWith oc oracle)

-- The tower. Each level asks questions about the level below.
--   level 0: Computer                       ordinary machines
--   level 1: OracleComputer Q0              asks "does this level-0 machine halt?"
--   level 2: OracleComputer Q1              asks the same about level-1 machines
-- and so on. That is the super / hyper ladder, and it never closes.

-- A question about a level-0 Collatz run: "does it halt from n?"
type Q0 = Int

-- A level-1 machine: ask the oracle one question and report the answer.
askCollatz :: OracleComputer Q0 Int Bool
askCollatz = OracleComputer $ \oracle n -> Right (oracle n)

------------------------------------------------------------------------
-- 4. THREE WAYS TO FILL THE HOLE
------------------------------------------------------------------------

-- (a) IMAGINARY: just postulate it. This type-checks. It cannot run.
imaginaryOracle :: Q0 -> Bool
imaginaryOracle _ = error "imaginary oracle: postulated, never computed"

-- (b) SOUND: watch for a while and admit when you do not know.
data Answer = Yes Int | Unknown deriving (Show, Eq)

haltsWithin :: Int -> Computer s r -> s -> Answer
haltsWithin budget c s =
  case runFor budget c s of
    Halted n _     -> Yes n
    StillRunning _ -> Unknown

-- (c) NAIVE CLOSURE: force every Unknown to "no" so there is always
-- an answer. This runs, looks complete, and is wrong on hard cases.
naiveOracle :: Int -> Q0 -> Bool
naiveOracle budget n =
  case haltsWithin budget collatz n of
    Yes _   -> True
    Unknown -> False

------------------------------------------------------------------------
-- 5. WHY THE TOWER CANNOT BE FLATTENED
------------------------------------------------------------------------
-- Diag is built from a claim about itself and does the opposite:
-- told "you halt", it loops; told "you loop", it halts.
-- So any decider living at the same level as Diag is wrong about Diag.
-- The answer has to come from one level up. That is the whole reason
-- there is a supercomputer above the computer and a hypercomputer above that.

diag :: Bool -> Computer Int String
diag claimedToHalt = if claimedToHalt then forever else countdown

------------------------------------------------------------------------
-- DEMO
------------------------------------------------------------------------

main :: IO ()
main = do
  putStrLn "1. Abstract computer, run on a budget of 1000 steps"
  putStrLn ("   countdown from 5   : " ++ show (runFor 1000 countdown 5))
  putStrLn ("   collatz from 27    : " ++ show (runFor 1000 collatz 27))
  putStrLn ("   forever            : " ++ show (runFor 1000 forever 0))

  putStrLn "\n2. Subcomputer: always returns"
  putStrLn ("   countdown from 5   : " ++ show (runSub countdownSub 5))

  putStrLn "\n3. Supercomputer asking: does collatz halt from 27?"
  putStrLn "   (the true answer is yes, after 112 steps)"

  -- Haskell is lazy: the machine "halts" holding an answer nobody has
  -- looked at yet. The postulate only fails when the answer is forced.
  let imagined = runFor 10 (withOracle imaginaryOracle askCollatz) 27
      forced   = case imagined of
        Halted _ b     -> b `seq` imagined
        StillRunning _ -> imagined
  r <- try (evaluate forced)
  putStrLn $ "   (a) imaginary oracle : " ++ case r of
    Left (ErrorCall msg) -> "CRASH - " ++ msg
    Right o              -> show o

  putStrLn ("   (b) sound, budget 100 : " ++ show (haltsWithin 100 collatz (27 :: Int)))
  putStrLn ("   (b) sound, budget 200 : " ++ show (haltsWithin 200 collatz (27 :: Int)))

  putStrLn ("   (c) naive, budget 100 : "
            ++ show (runFor 10 (withOracle (naiveOracle 100) askCollatz) 27)
            ++ "   <- confident and wrong")
  putStrLn ("   (c) naive, budget 200 : "
            ++ show (runFor 10 (withOracle (naiveOracle 200) askCollatz) 27))

  putStrLn "\n5. Diag defeats any same-level decider"
  mapM_ showDiag [True, False]
  where
    showDiag claim = do
      let actual = runFor 1000 (diag claim) 0
          halted = case actual of
            Halted _ _     -> True
            StillRunning _ -> False   -- forever is 'Computer Left' by construction
      putStrLn ("   decider says halts = " ++ show claim
                ++ ", diag actually halts = " ++ show halted
                ++ "  -> decider " ++ (if claim == halted then "right" else "WRONG"))
