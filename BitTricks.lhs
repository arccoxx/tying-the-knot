BitTricks.lhs : nine tricks with the 1s and 0s inside a number
==============================================================

This file is literate Haskell. Ordinary lines are prose. Lines that start
with "> " are the program, and each one has a plain comment above it.

    runghc BitTricks.lhs

A whole number is stored as a row of bits, each 1 or 0. Thirteen is 1101:
one 8, one 4, no 2, one 1. These tricks get answers by working on the
whole row at once, where the obvious way would loop or branch. They are
old programmers' folklore. Each trick here is checked against the obvious
way, for every number from 1 to 5000.

Four operations do all the work. Each acts on every bit position at once.

    a .&. b        AND: a 1 only where both have a 1
    a .|. b        OR:  a 1 where either has a 1
    xor a b        XOR: a 1 where exactly one has a 1
    shiftR a n     slide every bit n places right (halve, n times)
    shiftL a n     slide every bit n places left (double, n times)

> -- This file is one program, and it starts at "main".
> module Main where
>
> -- Borrow the bit operations.
> import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))


TRICK 1.  Is it odd?   Look at the last bit.

> -- isOdd takes a number and says whether it is odd.
> isOdd :: Int -> Bool
> -- Keep only the last bit. It is 1 exactly when the number is odd.
> isOdd n = n .&. 1 == 1


TRICK 2.  Is it a power of two?

A power of two is a single 1 followed by 0s: 8 is 1000. Subtract one and
that 1 becomes 0 and every 0 after it becomes 1: 7 is 0111. The two rows
share no 1s. For any other number, they do.

> -- isPowerOfTwo takes a number and says whether it is 1, 2, 4, 8 and so on.
> isPowerOfTwo :: Int -> Bool
> -- It must be positive, and it must share no 1s with the number just below it.
> isPowerOfTwo n = n > 0 && n .&. (n - 1) == 0


TRICK 3.  Find the lowest 1.

The negative of a number, in the way computers store it, is every bit
turned over, plus one. That leaves exactly one position where a number
and its negative both have a 1: the lowest 1.

> -- lowestOne takes a number and gives back its lowest 1 bit, as a number.
> lowestOne :: Int -> Int
> -- AND the number with its own negative.
> lowestOne n = n .&. negate n


TRICK 4.  Count the 1s.

"n AND (n - 1)" wipes out the lowest 1, as trick 2 showed. So wipe one
out, count it, and repeat until nothing is left. The work is one step
for each 1, not one step for each bit.

> -- countOnes takes a number and gives back how many 1 bits it has.
> countOnes :: Int -> Int
> -- No 1s left: the count is zero.
> countOnes 0 = 0
> -- Otherwise: one, plus the count after wiping out the lowest 1.
> countOnes n = 1 + countOnes (n .&. (n - 1))


TRICK 5.  Swap two numbers with no spare box.

XOR has a useful habit: doing it twice with the same thing undoes it.

> -- swap takes a pair and gives back the pair the other way round.
> swap :: (Int, Int) -> (Int, Int)
> -- Name the two numbers, and build the answer from three XORs.
> swap (a, b) = (a2, b1)
>   -- Three helper values:
>   where
>     -- Mix b into a.
>     a1 = xor a b
>     -- Take b back out of the mix. What is left is the old a.
>     b1 = xor a1 b
>     -- Take the old a out of the mix. What is left is the old b.
>     a2 = xor a1 b1


TRICK 6.  Is the number of 1s odd?

Fold the row in half onto itself with XOR, again and again. Each fold
keeps "odd or even" the same and halves the width. After five folds the
answer for a 32-bit number sits in the last bit.

> -- oddOnes takes a number below 2^32 and says whether it has an odd number of 1s.
> oddOnes :: Int -> Bool
> -- After the folds, look at the last bit.
> oddOnes n = e .&. 1 == 1
>   -- The five folds:
>   where
>     -- Fold the top 16 bits onto the bottom 16.
>     a = xor n (shiftR n 16)
>     -- Fold 8 onto 8.
>     b = xor a (shiftR a 8)
>     -- Fold 4 onto 4.
>     c = xor b (shiftR b 4)
>     -- Fold 2 onto 2.
>     d = xor c (shiftR c 2)
>     -- Fold 1 onto 1.
>     e = xor d (shiftR d 1)


TRICK 7.  Round up to the next power of two.

Take one away. Smear the highest 1 over every position to its right, so
the row becomes all 1s from there down. Add one, and the row rolls over
into a single 1 one place higher.

> -- nextPowerOfTwo takes a number from 1 to 2^31 and gives the smallest power of two that is not below it.
> nextPowerOfTwo :: Int -> Int
> -- After the smearing, add one.
> nextPowerOfTwo n = f + 1
>   -- The steps:
>   where
>     -- Take one away, so an exact power of two stays put.
>     a = n - 1
>     -- Copy every 1 one place to the right.
>     b = a .|. shiftR a 1
>     -- Now two places.
>     c = b .|. shiftR b 2
>     -- Now four.
>     d = c .|. shiftR c 4
>     -- Now eight.
>     e = d .|. shiftR d 8
>     -- Now sixteen. Every position below the highest 1 is filled.
>     f = e .|. shiftR e 16


TRICK 8.  Average two numbers without adding them.

Adding two big numbers can overflow the space they are stored in. But a
sum is made of two parts: the bits both share, which count double, and
the bits only one has, which count once. Halve each part on its own.

> -- average takes two numbers, zero or more, and gives back their average, rounded down.
> average :: Int -> Int -> Int
> -- The shared bits, plus half of the bits that differ.
> average a b = (a .&. b) + shiftR (xor a b) 1


TRICK 9.  Multiply by ten with two slides and an add.

Ten is eight plus two, and sliding left is doubling.

> -- timesTen takes a number and gives back ten times it.
> timesTen :: Int -> Int
> -- Eight times the number, plus twice the number.
> timesTen n = shiftL n 3 + shiftL n 1


THE CHECKS.  Each trick against the obvious way, for 1 to 5000.

> -- The bits of a number as a list of 0s and 1s, worked out the slow way.
> bitsOf :: Int -> [Int]
> -- Zero has no bits left to list.
> bitsOf 0 = []
> -- Otherwise: the remainder on halving, then the bits of the half.
> bitsOf n = n `mod` 2 : bitsOf (n `div` 2)
>
> -- The powers of two, as an endless list: 1, 2, 4, 8 and so on.
> powersOfTwo :: [Int]
> -- Start at 1 and keep doubling.
> powersOfTwo = iterate (* 2) 1
>
> -- check prints PASS or FAIL for one claim.
> check :: String -> Bool -> IO ()
> -- Print the verdict, then the claim.
> check claim ok = putStrLn ("   " ++ (if ok then "PASS  " else "FAIL  ") ++ claim)
>
> -- main is where the program starts.
> main :: IO ()
> -- Do these things, in order:
> main = do
>   -- The numbers to test on.
>   let ns = [1 .. 5000]
>   -- Print a heading.
>   putStrLn "Bit tricks, each checked against the obvious way for 1 to 5000"
>   -- Trick 1 against Haskell's own "odd".
>   check "1. odd: look at the last bit" (all (\n -> isOdd n == odd n) ns)
>   -- Trick 2 against looking the number up among the powers of two.
>   check "2. power of two: no 1s shared with n - 1" (all (\n -> isPowerOfTwo n == (n `elem` takeWhile (<= n) powersOfTwo)) ns)
>   -- Trick 3 against the largest power of two that divides the number.
>   check "3. lowest 1: n AND minus n" (all (\n -> lowestOne n == last (takeWhile (\p -> n `mod` p == 0) powersOfTwo)) ns)
>   -- Trick 4 against adding up the list of bits.
>   check "4. count the 1s by wiping them out" (all (\n -> countOnes n == sum (bitsOf n)) ns)
>   -- Trick 5 against swapping in the plain way.
>   check "5. swap with three XORs" (all (\n -> swap (n, 5000 - n) == (5000 - n, n)) ns)
>   -- Trick 6 against counting the bits and asking if the count is odd.
>   check "6. odd number of 1s, by folding" (all (\n -> oddOnes n == odd (sum (bitsOf n))) ns)
>   -- Trick 7 against walking up the powers of two.
>   check "7. round up to a power of two, by smearing" (all (\n -> nextPowerOfTwo n == head (dropWhile (< n) powersOfTwo)) ns)
>   -- Trick 8 against adding and halving.
>   check "8. average without adding" (all (\n -> average n (3 * n + 7) == (n + 3 * n + 7) `div` 2) ns)
>   -- Trick 9 against plain multiplication.
>   check "9. times ten with two slides" (all (\n -> timesTen n == n * 10) ns)
>   -- A worked example to look at.
>   putStrLn ("   Example: 13 is " ++ concatMap show (reverse (bitsOf 13)) ++ ", has " ++ show (countOnes 13)
>             -- (the rest of that line)
>             ++ " ones, lowest one worth " ++ show (lowestOne 13) ++ ", next power of two " ++ show (nextPowerOfTwo 13))
