Tricks.lhs : seven computing tricks, in the order that teaches Haskell
======================================================================

This file is literate Haskell. Ordinary lines are prose. Lines that start
with "> " are the program, and each one has a plain comment above it.

    runghc Tricks.lhs

The file is sorted two ways at once. Each lesson is one classic trick for
getting a computer to do more than it seems it should, and each lesson
also adds exactly one new piece of Haskell on top of the lessons before.

    Lesson  Trick                          New Haskell
    1       Remember what you worked out   a list that is filled in lazily
    2       Prefer the short description   taking a list apart with x:xs
    3       Shrink the difference          guards, written with |
    4       Let many simple parts vote     map, filter and the dot
    5       Let instability choose         passing a state along by hand
    6       Reach inside a box             fmap (the functor)
    7       Chain steps that can fail      >>= (the monad)

The first five are the five tricks of early AI: remember results, prefer
short descriptions, reduce a difference, vote in parallel, and let
instability select. The last two are Haskell's own.

> -- This file is one program, and it starts at "main".
> module Main where


LESSON 1.  REMEMBER WHAT YOU WORKED OUT
---------------------------------------

The trick: never work out the same answer twice. Keep a table.

The slow way to get the n-th Fibonacci number asks for the same smaller
answers over and over.

> -- slowFib takes a position and gives back the number at that position.
> slowFib :: Int -> Integer
> -- Position 0 holds 0.
> slowFib 0 = 0
> -- Position 1 holds 1.
> slowFib 1 = 1
> -- Every other position is the sum of the two before it, worked out from scratch.
> slowFib n = slowFib (n - 1) + slowFib (n - 2)

The new Haskell: a list is only worked out as far as you look, and each
item is worked out once and then kept. So an endless list can be a table.

> -- fibTable is an endless list: the answer for position 0, 1, 2, and so on.
> fibTable :: [Integer]
> -- Each entry is fastFib of its own position.
> fibTable = map fastFib [0 ..]
>
> -- fastFib takes a position and gives back the number at that position.
> fastFib :: Int -> Integer
> -- Position 0 holds 0.
> fastFib 0 = 0
> -- Position 1 holds 1.
> fastFib 1 = 1
> -- Every other position looks up the two before it in the table.
> fastFib n = fibTable !! (n - 1) + fibTable !! (n - 2)

"xs !! n" means "item number n of xs". slowFib 80 would take longer than
your lifetime. fastFib 80 is instant.


LESSON 2.  PREFER THE SHORT DESCRIPTION
---------------------------------------

The trick: if data has a pattern, describe the pattern, not the data.
"aaaa" becomes "four a's".

The new Haskell: taking a list apart. "(c : cs)" matches a list that has
a first item c and a rest cs. "[]" matches the empty list.

> -- squeeze turns text into a list of (how many, which letter).
> squeeze :: String -> [(Int, Char)]
> -- Empty text squeezes to an empty list.
> squeeze [] = []
> -- Otherwise: count this letter and its repeats, then squeeze what is left.
> squeeze (c : cs) = (1 + length same, c) : squeeze rest
>   -- "same" is the run of letters equal to c; "rest" is everything after it.
>   where (same, rest) = span (== c) cs
>
> -- unsqueeze turns the list back into text.
> unsqueeze :: [(Int, Char)] -> String
> -- For each pair, write the letter that many times, and join the pieces.
> unsqueeze pairs = concatMap (\(n, c) -> replicate n c) pairs
>
> -- worthIt asks: is the squeezed form shorter than the text?
> worthIt :: String -> Bool
> -- Each pair costs two symbols, so compare twice the pairs with the length.
> worthIt text = 2 * length (squeeze text) < length text

A description is only shorter when there is a pattern to describe. Text
with no repeats gets longer. That is the whole idea behind Kolmogorov
complexity, in one function.


LESSON 3.  SHRINK THE DIFFERENCE
--------------------------------

The trick: look at how far you are from the goal, and make a move that
cuts the gap. Guessing a number between 1 and 1000 takes at most ten
questions if every guess halves what is left.

The new Haskell: guards. A line starting with "|" is a test. The first
test that is true decides the answer. "otherwise" always passes.

> -- hunt takes: a way to compare a guess with the secret, the lowest and
> -- highest numbers still possible, and how many questions were asked.
> -- It gives back the secret and the number of questions it took.
> hunt :: (Int -> Ordering) -> Int -> Int -> Int -> (Int, Int)
> -- Name the four inputs.
> hunt compareWithSecret low high asked
>   -- The guess was right: report it, and count this question.
>   | verdict == EQ = (middle, asked + 1)
>   -- The guess was too small: search the upper half.
>   | verdict == LT = hunt compareWithSecret (middle + 1) high (asked + 1)
>   -- The guess was too big: search the lower half.
>   | otherwise     = hunt compareWithSecret low (middle - 1) (asked + 1)
>   -- Two helper values:
>   where
>     -- Guess the number halfway between low and high.
>     middle  = (low + high) `div` 2
>     -- Ask the question: is the guess less than, equal to, or greater than the secret?
>     verdict = compareWithSecret middle


LESSON 4.  LET MANY SIMPLE PARTS VOTE
-------------------------------------

The trick: one unreliable part is useless. Several of them voting are
reliable. Send every bit three times, and take the majority on arrival.

The new Haskell: map, filter and the dot. "map f" does f to every item.
"filter p" keeps the items that pass the test p. "f . g" is the function
that does g first and then f.

> -- threeTimes repeats every item three times.
> threeTimes :: [Bool] -> [Bool]
> -- Make three copies of each item and join them all up.
> threeTimes = concatMap (replicate 3)
>
> -- majority asks: are more than half of the votes True?
> majority :: [Bool] -> Bool
> -- Count the True votes, double the count, and compare with the total.
> majority votes = 2 * length (filter id votes) > length votes
>
> -- inThrees cuts a list into pieces of three.
> inThrees :: [a] -> [[a]]
> -- An empty list gives no pieces.
> inThrees [] = []
> -- Otherwise take three, then cut up what is left.
> inThrees xs = take 3 xs : inThrees (drop 3 xs)
>
> -- recover rebuilds the message from its tripled, possibly damaged, form.
> recover :: [Bool] -> [Bool]
> -- Read right to left: cut into threes, then take the majority of each.
> recover = map majority . inThrees
>
> -- damage flips the item at one position, as noise on the line would.
> damage :: Int -> [Bool] -> [Bool]
> -- Everything before it, then the item turned over, then everything after.
> damage i xs = take i xs ++ [not (xs !! i)] ++ drop (i + 1) xs


LESSON 5.  LET INSTABILITY CHOOSE
---------------------------------

The trick: do not work the answer out. Try a setting at random, and if
the machine is unstable, try another. Keep the first one that holds
still. This is Ashby's homeostat of 1948.

The new Haskell: a function cannot roll dice, because the same input
must always give the same output. So "random" numbers come from a seed,
and you must pass the new seed along by hand each time. Keep that chore
in mind. Lesson 7 is the tool that removes it.

> -- nextSeed turns one seed into the next, in a scrambled-looking way.
> nextSeed :: Int -> Int
> -- Multiply, add, and keep the remainder: a classic recipe.
> nextSeed seed = (seed * 1103515245 + 12345) `mod` 2147483648
>
> -- wiringFrom turns a seed into a wiring strength from -9 to 9.
> wiringFrom :: Int -> Int
> -- Drop the low, less scrambled part of the seed, then fold it into the range.
> wiringFrom seed = (seed `div` 65536) `mod` 19 - 9
>
> -- stable asks: does a machine with this wiring settle down?
> stable :: Int -> Bool
> -- It settles when each step shrinks the signal: wiring between -3 and 3.
> stable wiring = abs wiring < 4
>
> -- settle takes a starting seed and gives back (the wiring that held, how many re-rolls).
> settle :: Int -> (Int, Int)
> -- Start with no re-rolls.
> settle seed = go seed 0
>   -- The helper below does the re-rolling.
>   where
>     -- s is the current seed; n is the re-rolls so far.
>     go s n
>       -- This wiring holds still: keep it.
>       | stable (wiringFrom s) = (wiringFrom s, n)
>       -- It does not: roll again, passing the new seed along by hand.
>       | otherwise             = go (nextSeed s) (n + 1)


LESSON 6.  REACH INSIDE A BOX
-----------------------------

The trick: apply an ordinary function to something that is wrapped up,
without unwrapping it yourself.

The new Haskell: fmap. A list is a box of many things. "Maybe" is a box
that holds one thing (written Just 5) or nothing (written Nothing). fmap
works the same way on both: it changes the contents and leaves the box.
Anything fmap works on is called a functor.

> -- double takes a whole number and gives back twice it.
> double :: Int -> Int
> -- Multiply by two.
> double n = n * 2
>
> -- Double everything inside a list.
> doubledList :: [Int]
> -- fmap reaches into the list: still a list, still three items.
> doubledList = fmap double [1, 2, 3]
>
> -- Double the thing inside a box that holds 21.
> doubledJust :: Maybe Int
> -- fmap reaches into the box: still a box with one thing in it.
> doubledJust = fmap double (Just 21)
>
> -- Double the thing inside an empty box.
> doubledNothing :: Maybe Int
> -- There is nothing to double, so the box stays empty. No crash.
> doubledNothing = fmap double Nothing


LESSON 7.  CHAIN STEPS THAT CAN FAIL
------------------------------------

The trick: write a chain of steps as if nothing could go wrong, and let
the plumbing stop the chain at the first failure.

A step that can fail gives back a box: Just the answer, or Nothing.

> -- safeDivide divides the first number by the second, if it can.
> safeDivide :: Int -> Int -> Maybe Int
> -- Dividing by zero fails: give back the empty box.
> safeDivide _ 0 = Nothing
> -- Otherwise give back the answer in a box.
> safeDivide a b = Just (a `div` b)

Now do two such steps in a row: divide 100 by n, then divide 1000 by
whatever that gave. The second step wants a plain number, but the first
step hands over a box. fmap is not enough here, because the second step
makes a box too, and you would end up with a box inside a box.

The new Haskell: >>=, said "bind" or "feeds into". It opens the box on
its left. If there is a value, it hands the value to the function on its
right. If the box is empty, it stops and gives back an empty box.

> -- twoSteps takes n and gives back 1000 / (100 / n), if both divisions work.
> twoSteps :: Int -> Maybe Int
> -- The result of 100 / n feeds into "divide 1000 by".
> twoSteps n = safeDivide 100 n >>= safeDivide 1000

A do block is the same thing written with labels. "<-" opens the box and
names what is inside.

> -- twoStepsDo does exactly what twoSteps does.
> twoStepsDo :: Int -> Maybe Int
> -- Do these in order, stopping at the first empty box:
> twoStepsDo n = do
>   -- first gets the result of 100 / n.
>   first <- safeDivide 100 n
>   -- Then divide 1000 by it. This is the answer of the whole block.
>   safeDivide 1000 first

Anything with a >>= that behaves this way is called a monad. Maybe is
one: its >>= means "carry on unless something failed". IO is another:
its >>= means "run this, then that". The seed-passing chore of lesson 5
is a third: there is a monad whose >>= passes the seed along for you.
One operator, and what "then" means depends on the box.


THE CHECKS

> -- check prints PASS or FAIL for one claim.
> check :: String -> Bool -> IO ()
> -- Print the claim, then the verdict.
> check claim ok = putStrLn ("   " ++ (if ok then "PASS  " else "FAIL  ") ++ claim)
>
> -- A short message to send down a noisy line.
> message :: [Bool]
> -- Five bits.
> message = [True, False, True, True, False]
>
> -- main is where the program starts.
> main :: IO ()
> -- Do these things, in order:
> main = do
>   -- Lesson 1.
>   putStrLn "1. Remember what you worked out"
>   -- The slow and fast ways agree where the slow one can finish.
>   check "slow and fast Fibonacci agree at position 20 (6765)" (slowFib 20 == 6765 && fastFib 20 == 6765)
>   -- The fast way reaches position 80 at once.
>   check "the table reaches position 80 (23416728348467685)" (fastFib 80 == 23416728348467685)
>   -- Lesson 2.
>   putStrLn "2. Prefer the short description"
>   -- Squeezing gives counts and letters.
>   check "squeeze \"aaabccdddd\" is 3 a, 1 b, 2 c, 4 d" (squeeze "aaabccdddd" == [(3, 'a'), (1, 'b'), (2, 'c'), (4, 'd')])
>   -- Unsqueezing gives the text back.
>   check "unsqueeze undoes squeeze" (unsqueeze (squeeze "aaabccdddd") == "aaabccdddd")
>   -- Patterned text gets shorter; patternless text does not.
>   check "worth it for \"aaaaaaaabbbbbbbb\", not for \"abcdef\"" (worthIt "aaaaaaaabbbbbbbb" && not (worthIt "abcdef"))
>   -- Lesson 3.
>   putStrLn "3. Shrink the difference"
>   -- Hunt for 777 between 1 and 1000.
>   let (found, questions) = hunt (\guess -> compare guess 777) 1 1000 0
>   -- It finds the number in at most ten questions.
>   check ("found 777 between 1 and 1000 in " ++ show questions ++ " questions (at most 10)") (found == 777 && questions <= 10)
>   -- Lesson 4.
>   putStrLn "4. Let many simple parts vote"
>   -- One flipped bit is outvoted.
>   check "one damaged bit is repaired by the vote" (recover (damage 4 (threeTimes message)) == message)
>   -- Two flipped bits in the same group of three win the vote.
>   check "two damaged bits in one group are not" (recover (damage 3 (damage 4 (threeTimes message))) /= message)
>   -- Lesson 5.
>   putStrLn "5. Let instability choose"
>   -- Try fifty different starting seeds.
>   let runs = map settle [1 .. 50]
>   -- Every run ends on a stable wiring.
>   check "all 50 machines ended on a stable wiring" (all (stable . fst) runs)
>   -- Report how much re-rolling it took.
>   putStrLn ("         re-rolls needed, fewest to most: " ++ show (minimum (map snd runs)) ++ " to " ++ show (maximum (map snd runs)))
>   -- Lesson 6.
>   putStrLn "6. Reach inside a box"
>   -- fmap on a list, a full box and an empty box.
>   check "fmap double gives [2,4,6], Just 42 and Nothing" (doubledList == [2, 4, 6] && doubledJust == Just 42 && doubledNothing == Nothing)
>   -- Lesson 7.
>   putStrLn "7. Chain steps that can fail"
>   -- 100 / 5 is 20, and 1000 / 20 is 50.
>   check "twoSteps 5 is Just 50" (twoSteps 5 == Just 50)
>   -- 100 / 0 fails, so the chain stops.
>   check "twoSteps 0 is Nothing (first step fails)" (twoSteps 0 == Nothing)
>   -- 100 / 200 is 0, and then 1000 / 0 fails.
>   check "twoSteps 200 is Nothing (second step fails)" (twoSteps 200 == Nothing)
>   -- The >>= spelling and the do spelling always agree.
>   check ">>= and the do block agree for every n from 0 to 300" (all (\n -> twoSteps n == twoStepsDo n) [0 .. 300])
