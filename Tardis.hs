-- Tardis.hs
-- A monad with two states: one flows forwards through the program in
-- the usual way, the other flows BACKWARDS, from later lines to earlier
-- ones. Written from scratch here; the packaged version is 'tardis' on
-- Hackage, by Dan Burton.
--
-- It works by laziness, exactly like tying the knot: the backwards
-- state is a value the earlier lines hold before the later lines have
-- produced it. If a line needs its own future to decide what to send
-- back, there is no consistent answer and the program never returns.
--
-- Run with:  runghc Tardis.hs

module Main where

import Control.Monad (ap, liftM)

-- bw: state travelling backwards.  fw: state travelling forwards.
newtype Tardis bw fw a = Tardis { runTardis :: (bw, fw) -> (a, (bw, fw)) }

instance Functor (Tardis bw fw) where
  fmap = liftM

instance Applicative (Tardis bw fw) where
  pure a = Tardis (\s -> (a, s))
  (<*>)  = ap

instance Monad (Tardis bw fw) where
  m >>= f = Tardis $ \ ~(bw, fw) ->
    let (a, ~(bwToPast, fwMid)) = runTardis m     (bwMid, fw)
        (b, ~(bwMid, fwOut))    = runTardis (f a) (bw, fwMid)
    in  (b, (bwToPast, fwOut))
  -- Read the wiring: the forwards state goes m -> f a.
  -- The backwards state goes f a -> m. 'bwMid' is used by m on the
  -- first line and only produced by f a on the second.

-- Forwards-travelling state: ordinary State.
getPast :: Tardis bw fw fw
getPast = Tardis (\ ~(bw, fw) -> (fw, (bw, fw)))

sendFuture :: fw -> Tardis bw fw ()
sendFuture x = Tardis (\ ~(bw, _) -> ((), (bw, x)))

modifyForwards :: (fw -> fw) -> Tardis bw fw ()
modifyForwards f = Tardis (\ ~(bw, fw) -> ((), (bw, f fw)))

-- Backwards-travelling state.
getFuture :: Tardis bw fw bw
getFuture = Tardis (\ ~(bw, fw) -> (bw, (bw, fw)))

sendPast :: bw -> Tardis bw fw ()
sendPast x = Tardis (\ ~(_, fw) -> ((), (x, fw)))

modifyBackwards :: (bw -> bw) -> Tardis bw fw ()
modifyBackwards f = Tardis (\ ~(bw, fw) -> ((), (f bw, fw)))

-- Run with a starting value for each direction. The backwards state
-- starts at the END of the program.
evalTardis :: Tardis bw fw a -> (bw, fw) -> a
evalTardis t s = fst (runTardis t s)

------------------------------------------------------------------------
-- Demo 1: a message from the future
------------------------------------------------------------------------

prophecy :: Tardis String () String
prophecy = do
  heard <- getFuture          -- line 1 reads...
  sendPast "it works out"     -- ...what line 2 sends back
  return ("the future says: " ++ heard)

------------------------------------------------------------------------
-- Demo 2: one pass, both directions at once
------------------------------------------------------------------------
-- For each number, report the sum of everything before it (forwards
-- state) and the sum of everything after it (backwards state).

beforeAndAfter :: [Int] -> [(Int, Int, Int)]
beforeAndAfter xs = evalTardis (mapM step xs) (0, 0)
  where
    step x = do
      before <- getPast
      modifyForwards (+ x)
      modifyBackwards (+ x)   -- tell everything EARLIER about x
      after <- getFuture      -- read here: sees only what is LATER
      return (before, x, after)

main :: IO ()
main = do
  putStrLn "1. A message sent backwards"
  putStrLn ("   " ++ evalTardis prophecy ("nothing", ()))

  putStrLn "\n2. (sum before, value, sum after) for [1,2,3,4,5], in one pass"
  mapM_ (\t -> putStrLn ("   " ++ show t)) (beforeAndAfter [1, 2, 3, 4, 5])
