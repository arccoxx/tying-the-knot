Exercises.lhs : learning Haskell through small numerical exercises
===================================================================

This file is literate Haskell. Ordinary lines are prose. Lines that start
with "> " are the program, and each one has a plain comment above it.

    runghc Exercises.lhs

Each exercise states a small numerical task, solves it, and is checked at
the bottom of the file. To practise, cover the solution, write your own
under a different name, and add it to the checks.

The four pieces of notation used here:

    f x        a space applies a function:      "f of x"
    f $ x      the same, but "everything to my right is the argument"
    x : xs     one item stuck on the front of a list
    f . g      do g first, then f:              "f after g"

> -- This file is one program, and it starts at "main".
> module Main where


EXERCISE 1.  Add up the whole numbers from 1 to 100.

"[1 .. 100]" is the list 1, 2, 3, up to 100. "sum" adds a list up.

> -- The answer is a whole number.
> exercise1 :: Int
> -- Add up the list that runs from 1 to 100.
> exercise1 = sum [1 .. 100]


EXERCISE 2.  Build the list 5, 4, 3, 2, 1 using only the colon.

A list is one item, then the rest. The empty list is written [].

> -- countdownFrom takes a number and gives back a list of numbers.
> countdownFrom :: Int -> [Int]
> -- Counting down from 0 gives the empty list.
> countdownFrom 0 = []
> -- Otherwise: put n on the front of the countdown from n - 1.
> countdownFrom n = n : countdownFrom (n - 1)


EXERCISE 3.  Add up the squares of the odd numbers below 20.

Three small jobs in a row: keep the odd ones, square each, add them up.
The dot chains the jobs. Read it right to left.

> -- The answer is a whole number.
> exercise3 :: Int
> -- Starting from 1..19: keep the odd ones, then square each, then add up.
> exercise3 = sum . map (^ (2 :: Int)) . filter odd $ [1 .. 19]


EXERCISE 4.  Find the average of a list of numbers.

"length" counts the items, but it gives a whole number, and Haskell will
not divide a decimal by a whole number without being told. "fromIntegral"
converts the count.

> -- mean takes a list of decimals and gives back one decimal.
> mean :: [Double] -> Double
> -- Add them up, and divide by how many there are.
> mean xs = sum xs / fromIntegral (length xs)


EXERCISE 5.  Find a square root by guessing better and better.

Newton's method: if g is a guess at the square root of n, then the
average of g and n / g is a better guess. Repeat a few times.

> -- improve takes the number n and a guess, and gives back a better guess.
> improve :: Double -> Double -> Double
> -- The better guess is halfway between the guess and n divided by the guess.
> improve n g = (g + n / g) / 2
>
> -- squareRoot takes a number and gives back its square root.
> squareRoot :: Double -> Double
> -- Start by guessing 1, improve it over and over, and take the 20th guess.
> squareRoot n = iterate (improve n) 1 !! 20

"iterate f x" is the endless list x, f x, f (f x), and so on. Haskell only
works out as much of it as you ask for. "!! 20" asks for item number 20.


EXERCISE 6.  Find the area under a curve.

Cut the stretch from a to b into thin slices. Treat each slice as a
trapezoid: its width times the average of the curve's height at its two
edges. Add the slices up.

> -- area takes a curve, where to start, where to stop, and how many slices.
> area :: (Double -> Double) -> Double -> Double -> Int -> Double
> -- Add up the area of every slice.
> area f a b slices = sum [slice i | i <- [0 .. slices - 1]]
>   -- Three helper values:
>   where
>     -- The width of one slice.
>     width   = (b - a) / fromIntegral slices
>     -- Where slice number i starts.
>     edge i  = a + fromIntegral i * width
>     -- One slice: its width, times the average height at its two edges.
>     slice i = width * (f (edge i) + f (edge (i + 1))) / 2


EXERCISE 7.  Work out a polynomial without computing any powers.

To find 2x^2 + 3x + 1, write it as 1 + x * (3 + x * 2). This is Horner's
rule. The coefficients are listed lowest power first: [1, 3, 2].

> -- polynomial takes the coefficients and a value for x.
> polynomial :: [Double] -> Double -> Double
> -- Work from the right: each step is "this coefficient, plus x times what we have so far".
> polynomial coefficients x = foldr (\c soFar -> c + x * soFar) 0 coefficients

"foldr" walks a list from the right, carrying a running result.


EXERCISE 8.  List the Fibonacci numbers.

Each one is the sum of the two before it. In Haskell the list can be
defined in terms of itself, which is the trick the rest of this
repository is named after.

> -- fibs is an endless list of whole numbers.
> fibs :: [Integer]
> -- It starts 0, 1, and the rest is the list added to itself shifted along by one.
> fibs = 0 : 1 : zipWith (+) fibs (tail fibs)


THE CHECKS

> -- check prints PASS or FAIL for one exercise.
> check :: String -> Bool -> IO ()
> -- Print the name of the exercise, then the verdict.
> check name ok = putStrLn ("   " ++ name ++ (if ok then "PASS" else "FAIL"))
>
> -- near asks whether two decimals agree to about six places.
> near :: Double -> Double -> Bool
> -- Yes, if the gap between them is tiny.
> near a b = abs (a - b) < 1e-6
>
> -- main is where the program starts.
> main :: IO ()
> -- Do these things, in order:
> main = do
>   -- Print a heading.
>   putStrLn "Exercises"
>   -- 1 + 2 + ... + 100 should be 5050.
>   check "1. sum of 1 to 100 is 5050            : " (exercise1 == 5050)
>   -- The countdown from 5 should be 5, 4, 3, 2, 1.
>   check "2. countdown from 5                   : " (countdownFrom 5 == [5, 4, 3, 2, 1])
>   -- The squares of the odd numbers below 20 add up to 1330.
>   check "3. squares of odd numbers below 20    : " (exercise3 == 1330)
>   -- The average of 2, 4 and 9 is 5.
>   check "4. mean of 2, 4, 9 is 5               : " (near (mean [2, 4, 9]) 5)
>   -- The square root of 2 is about 1.4142136.
>   check "5. square root of 2                   : " (near (squareRoot 2) 1.41421356)
>   -- The area under x squared from 0 to 1 is one third.
>   check "6. area under x*x from 0 to 1 is 1/3  : " (near (area (\x -> x * x) 0 1 2000) (1 / 3))
>   -- 2x^2 + 3x + 1 at x = 2 is 15.
>   check "7. 2x^2 + 3x + 1 at x = 2 is 15       : " (near (polynomial [1, 3, 2] 2) 15)
>   -- The first ten Fibonacci numbers.
>   check "8. first ten Fibonacci numbers        : " (take 10 fibs == [0, 1, 1, 2, 3, 5, 8, 13, 21, 34])
