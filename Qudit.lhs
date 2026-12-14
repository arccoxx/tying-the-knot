Qudit.lhs : every computer in this repository, seen as one large d-level system
================================================================================

This file is literate Haskell. Ordinary lines like this one are prose.
Lines that start with "> " are the program. Every program line has a
plain-language comment on the line above it, starting with "--".
Run it with:

    runghc Qudit.lhs

THE SCHEME

Take any machine that can be in one of d distinguishable configurations,
and number the configurations 0, 1, ... d-1. That one number is the whole
state of the machine. There are then three ways to write the same machine
down, and the rest of this file is those three ways, one after another:

    A. THE NUMBER VIEW.  The state is one whole number, as long as it
       needs to be. A step is a rule that turns a number into a number.

    B. THE MATRIX VIEW.  When d is finite, a step is a d-by-d grid of
       0s and 1s. The state is a column with a single 1 in it.

    C. THE QUDIT VIEW.   The state is d complex numbers ("amplitudes"),
       one per configuration. A step is a matrix that keeps total
       probability equal to 1. View B is the special case where every
       amplitude is 0 except one.

The other files in the repository each become one corner of this picture:

    Computers.hs       the abstract computer    -> view A, section 1
                       the subcomputer          -> view B, section 3
                       the supercomputer        -> an oracle gate, section 7
    StoredPrograms.hs  the table of answers     -> view B is that table
    FourValued.hs      "both" versus amplitudes -> section 5
    TyingTheKnot.hs    needing a fixed point    -> section 8
    Tardis.hs          state flowing backwards  -> section 8

> -- This file is one program, and it starts at "main".
> module Main where
>
> -- Borrow a fixed list we can look things up in by position.
> import Data.Array (Array, listArray, (!))
> -- Borrow two tools for working with the 1s and 0s inside a number.
> import Data.Bits (popCount, (.&.))
> -- Borrow numbers that have a real part and an imaginary part.
> import Data.Complex (Complex (..), cis, imagPart, magnitude, realPart)


1. VIEW A: THE PURE COMPUTER ON AN ARBITRARILY LONG NUMBER
----------------------------------------------------------

A computer is a rule for one step. From a state it either moves to a new
state (Left) or halts with a result (Right). This is the same definition
as in Computers.hs.

> -- A computer is just a rule: from where you are, either move on or stop with an answer.
> newtype Computer s r = Computer { step :: s -> Either s r }

You can only ever watch a machine for finitely many steps, so an honest
run takes a budget and says which of two things happened.

> -- When we watch a computer, it has either stopped (after so many steps) or is still going.
> data Outcome r = Halted Int r | StillRunning Int
>   -- Let Haskell print that for us.
>   deriving Show
>
> -- runFor takes a step limit, a computer and a starting point, and says what happened.
> runFor :: Int -> Computer s r -> s -> Outcome r
> -- Start with zero steps taken.
> runFor budget c = go 0
>   -- The helper below does the walking.
>   where
>     -- n is how many steps so far; s is where the machine is now.
>     go n s
>       -- Out of patience? Say "still running".
>       | n >= budget = StillRunning n
>       -- Otherwise take one step and look at what came back.
>       | otherwise   = case step c s of
>           -- It stopped: report the step count and the answer.
>           Right r -> Halted (n + 1) r
>           -- It moved: count one more step and keep going.
>           Left s' -> go (n + 1) s'

The PURE computer is the case where the state is a single whole number.
Haskell's Integer has no upper limit, so the number can be as long as
memory allows: 512 bits, a million bits, anything.

> -- A "number computer" is a computer whose whole state is one whole number.
> type NumberComputer = Computer Integer ()

Example: the Collatz rule. Halve an even number, send an odd number n to
3n+1, stop at 1. Nobody has proved this stops from every start.

> -- collatz is one of those.
> collatz :: NumberComputer
> -- Its rule looks at the current number, n.
> collatz = Computer $ \n ->
>   -- If n is 1, we are done.
>   if n == 1 then Right ()
>   -- Otherwise halve an even number, or triple an odd one and add 1.
>   else Left (if even n then n `div` 2 else 3 * n + 1)

One number is enough for ANY machine, because several numbers can always
be packed into one and unpacked again without loss. Here two numbers a
and b become the single number 2^a * (2b + 1) - 1.

> -- pack squeezes two numbers into one.
> pack :: Integer -> Integer -> Integer
> -- Hide a as a count of twos, and hide b in what is left over.
> pack a b = 2 ^ a * (2 * b + 1) - 1
>
> -- unpack gets the two numbers back out.
> unpack :: Integer -> (Integer, Integer)
> -- a is the count of twos; divide them away and what remains gives b.
> unpack n = (a, (m `div` 2 ^ a - 1) `div` 2)
>   -- Two helper values:
>   where
>     -- Undo the "minus 1" that pack did.
>     m = n + 1
>     -- Count how many times m can be halved evenly.
>     a = fromIntegral (length (takeWhile even (iterate (`div` 2) m)))

So "a computer with registers, a tape and a program counter" and "a
computer whose state is one long number" are the same thing.


2. VIEW B: THE SAME MACHINE AS A GRID
-------------------------------------

Now suppose the machine has only d configurations. A step rule f sends
each configuration to exactly one next configuration. Write that as a
grid with d rows and d columns: put a 1 in row r, column c when f sends
c to r, and 0 everywhere else. Every column holds exactly one 1.

> -- A grid is a list of rows, and a row is a list of entries.
> type Matrix a = [[a]]
>
> -- stepMatrix turns a step rule into a grid.
> stepMatrix :: Int -> (Int -> Int) -> Matrix Int
> -- Put a 1 where the rule sends column c to row r, and a 0 everywhere else.
> stepMatrix d f = [[if f c == r then 1 else 0 | c <- [0 .. d - 1]] | r <- [0 .. d - 1]]

The state is a column of d numbers with a single 1 marking where the
machine is. Taking a step is multiplying the grid by the column.

> -- apply multiplies a grid by a column of numbers.
> apply :: Num a => Matrix a -> [a] -> [a]
> -- For each row: multiply entry by entry, then add up.
> apply m v = [sum (zipWith (*) row v) | row <- m]
>
> -- "at d k" is a column saying "the machine is at configuration k".
> at :: Int -> Int -> [Int]
> -- A 1 in position k, and 0 everywhere else.
> at d k = [if i == k then 1 else 0 | i <- [0 .. d - 1]]

Two example machines with 8 configurations.

A countdown: 5 goes to 4, 4 to 3, and so on. 0 stays at 0, which is how
a finite machine says "halted".

> -- countdown is a step rule on small whole numbers.
> countdown :: Int -> Int
> -- Go down by one, but never below 0.
> countdown k = max 0 (k - 1)

A shift: every configuration moves up one, and 7 wraps round to 0.

> -- shiftRule is another step rule.
> shiftRule :: Int -> Int
> -- Go up by one, and wrap from 7 back round to 0.
> shiftRule k = (k + 1) `mod` 8

There is one difference between them that matters later. The shift can
be run backwards, because no two configurations land in the same place:
every ROW of its grid also holds exactly one 1. The countdown cannot,
because 1 and 0 both land on 0. A grid with one 1 in every row and every
column is called a permutation.

> -- isPermutation asks: can this grid be run backwards?
> isPermutation :: Matrix Int -> Bool
> -- Yes, if every row adds up to exactly 1.
> isPermutation m = all ((== 1) . sum) m

This grid is also the "table of answers" from StoredPrograms.hs: the
whole behaviour of the machine written out in advance, to be read, not
computed.


3. THE SUBCOMPUTER: WHY A FINITE MACHINE CAN ALWAYS BE DECIDED
--------------------------------------------------------------

A machine with d configurations that has run for d steps without halting
must have visited some configuration twice. From then on it repeats
forever. So for a finite machine the halting question has a real answer
that an ordinary program can compute: run it for d steps and look.

> -- A verdict is either "halts after this many steps" or "never halts".
> data Verdict = HaltsAfter Int | NeverHalts
>   -- Let Haskell print it.
>   deriving Show
>
> -- decide takes: how many configurations, the rule, the halting spot, and the start.
> decide :: Int -> (Int -> Int) -> Int -> Int -> Verdict
> -- Begin walking with zero steps taken.
> decide d f haltingState start = go 0 start
>   -- The helper below does the walking.
>   where
>     -- n is steps so far; k is where we are.
>     go n k
>       -- Reached the halting spot? Say how many steps it took.
>       | k == haltingState = HaltsAfter n
>       -- Taken as many steps as there are configurations? Then we are going round in circles.
>       | n >= d            = NeverHalts
>       -- Otherwise take a step and keep going.
>       | otherwise         = go (n + 1) (f k)

A machine with a trap in it: 5 and 3 send the machine to each other.

> -- trapped is a step rule with a trap in it.
> trapped :: Int -> Int
> -- 5 sends you to 3 ...
> trapped 5 = 3
> -- ... and 3 sends you back to 5.
> trapped 3 = 5
> -- Everything else counts down like before.
> trapped k = max 0 (k - 1)

This is the subcomputer of Computers.hs, with the promised bound now
explained: the bound is d. And it shows exactly where the halting
problem comes from. It is not a property of computers with a fixed
number of bits. It appears only in view A, when the number is allowed to
grow without limit, so that there is no d to run up to.


4. VIEW C: THE QUDIT
--------------------

Keep the d configurations, now called levels. Replace the column of 0s
and a single 1 by a column of d COMPLEX numbers, one per level. These
are amplitudes. Reading the qudit gives one level, and the chance of
each level is the squared size of its amplitude.

> -- A qudit's state is a list of complex numbers, one per level.
> type State = [Complex Double]
>
> -- "level d k" is a qudit with d levels sitting exactly on level k.
> level :: Int -> Int -> State
> -- Amplitude 1 at level k, and 0 everywhere else.
> level d k = [if i == k then 1 else 0 | i <- [0 .. d - 1]]
>
> -- uniform spreads the qudit evenly over all d levels.
> uniform :: Int -> State
> -- Every level gets the same amplitude, sized so the chances add up to 1.
> uniform d = replicate d ((1 / sqrt (fromIntegral d)) :+ 0)
>
> -- chance turns an amplitude into a probability.
> chance :: Complex Double -> Double
> -- Square its size.
> chance a = magnitude a ^ (2 :: Int)

A classical state is the special case "amplitude 1 at one level, 0
elsewhere". A classical step that can be run backwards (a permutation)
is a legal qudit step as it stands. The shift machine from section 2
becomes the qudit gate usually called X:

> -- shift moves every level up by one.
> shift :: State -> State
> -- Take the last amplitude and put it at the front.
> shift s = last s : init s

The first genuinely new gate is the clock, usually called Z. It leaves
every chance alone and turns the amplitude of level k by k steps round
the unit circle. The steps are the d-th roots of 1.

> -- roots gives d points spaced evenly round a circle of radius 1.
> roots :: Int -> Array Int (Complex Double)
> -- Store them so we can look one up by its position.
> roots d = listArray (0, d - 1)
>             -- Point k sits k/d of the way round the circle.
>             [cis (2 * pi * fromIntegral k / fromIntegral d) | k <- [0 .. d - 1]]
>
> -- clock turns each amplitude round the circle.
> clock :: State -> State
> -- The amplitude at level k is turned by k steps.
> clock s = [w ! k * a | (k, a) <- zip [0 ..] s]
>   -- w is the circle points for this many levels.
>   where w = roots (length s)

For d = 4 those roots are 1, i, -1 and -i. This is where the imaginary
unit enters, and it is the only sense in which this computer is
"imaginary": its amplitudes live in the complex numbers, where i * i = -1
is an ordinary rule you can calculate with.

The second new gate is the Fourier gate. It spreads each level over all
the levels, each with a different pattern of turns. For d = 2 it is the
Hadamard gate.

> -- fourier spreads each level over all the levels.
> fourier :: State -> State
> -- It builds a new list of amplitudes:
> fourier s =
>   -- for new level j, add up every old amplitude, each turned by j times k steps,
>   [ scale * sum [w ! ((j * k) `mod` d) * a | (k, a) <- zip [0 ..] s]
>   -- and do that for every new level j.
>   | j <- [0 .. d - 1] ]
>   -- Three helper values:
>   where
>     -- d is the number of levels.
>     d     = length s
>     -- w is the circle points.
>     w     = roots d
>     -- scale keeps the chances adding up to 1.
>     scale = (1 / sqrt (fromIntegral d)) :+ 0

The Fourier grid is not a permutation. No classical machine has it as a
step, because it sends one level to many at once.

One qudit with 8 levels and three qubits are the same thing written two
ways: both are 8 amplitudes. Here is the natural three-qubit gate, a
Hadamard on each qubit, written directly on those 8 amplitudes.

> -- hadamard3 is the standard gate on three qubits, written on 8 amplitudes.
> hadamard3 :: State -> State
> -- It builds a new list of 8 amplitudes:
> hadamard3 s =
>   -- for new position j, add up the old amplitudes, each with a plus or a minus sign.
>   [ scale * sum [sign j k * a | (k, a) <- zip [0 ..] s] | j <- [0 .. 7 :: Int] ]
>   -- Two helper values:
>   where
>     -- scale keeps the chances adding up to 1.
>     scale    = (1 / sqrt 8) :+ 0
>     -- Minus when j and k share an odd number of 1 bits, plus otherwise.
>     sign j k = if even (popCount (j .&. k)) then 1 else -1
>
> -- closeTo asks: are two states the same, give or take rounding?
> closeTo :: State -> State -> Bool
> -- Yes, if every pair of amplitudes differs by almost nothing.
> closeTo a b = and (zipWith (\x y -> magnitude (x - y) < 1e-9) a b)


5. INTERFERENCE: WHAT THE AMPLITUDES BUY
----------------------------------------

Apply the Fourier gate to one level and the qudit is spread evenly over
all of them. Apply it again and the spread-out amplitudes cancel
everywhere except one level. A table of probabilities could not do that:
once spread, probabilities stay spread. FourValued.hs makes the same
point about the logical value "both", which has no amplitudes either.

The useful version of this is period finding. Occupy every 8th level of
a 512-level qudit. One Fourier gate turns that into sharp peaks whose
spacing gives the period away.

> -- hiddenPeriod builds a state that sits on every so-many-th level.
> hiddenPeriod :: Int -> Int -> Int -> State
> -- The chosen levels get an amplitude; the rest get 0.
> hiddenPeriod d period start = [if k `elem` members then amp else 0 | k <- [0 .. d - 1]]
>   -- Two helper values:
>   where
>     -- The chosen levels: start, then start plus the period, and so on.
>     members = [start, start + period .. d - 1]
>     -- Equal amplitude on each, sized so the chances add up to 1.
>     amp     = (1 / sqrt (fromIntegral (length members))) :+ 0


6. THE 2D VERSION: TWO QUDITS ARE A GRID OF AMPLITUDES
------------------------------------------------------

Two d-level systems together have d * d joint levels, so their state is
naturally a d-by-d grid: the entry in row j, column k is the amplitude
for "first system at level j, second at level k".

> -- Two qudits together are a grid of amplitudes.
> type Pair = Matrix (Complex Double)

If the two systems are independent, the grid is just every amplitude of
one times every amplitude of the other.

> -- independent builds the grid for two qudits that have nothing to do with each other.
> independent :: State -> State -> Pair
> -- Multiply each amplitude of the first by each amplitude of the second.
> independent a b = [[x * y | y <- b] | x <- a]

A grid built that way has a telltale property: every 2-by-2 block inside
it has zero determinant. A grid that fails the test cannot be split into
two separate states. That is entanglement, and it is a property of the
grid as a whole.

> -- isIndependent tests whether a grid could have been built that way.
> isIndependent :: Pair -> Bool
> -- It could, when every small square of four entries passes this test:
> isIndependent m =
>   -- top-left times bottom-right equals top-right times bottom-left,
>   and [ magnitude (m !! r1 !! c1 * m !! r2 !! c2 - m !! r1 !! c2 * m !! r2 !! c1) < 1e-9
>       -- checked for every pair of rows and every pair of columns.
>       | r1 <- rows, r2 <- rows, r1 < r2, c1 <- cols, c2 <- cols, c1 < c2 ]
>   -- Two helper values:
>   where
>     -- The row numbers.
>     rows = [0 .. length m - 1]
>     -- The column numbers.
>     cols = [0 .. length (head m) - 1]

The standard entangled grid: both systems at level 0, or both at level
1, with equal amplitude, and never one of each.

> -- bell is the classic entangled pair.
> bell :: Pair
> -- Both at level 0, or both at level 1, and never one of each.
> bell = [[r, 0], [0, r]]
>   -- The two options get equal amplitude.
>   where r = (1 / sqrt 2) :+ 0

This is also the honest reason one giant qudit is not a free replacement
for many small ones. Mathematically a 512-level qudit and nine qubits
are the same 512 amplitudes. Physically the nine qubits are nine
separate objects you can address one at a time, and the single qudit is
512 levels of one object that must all be told apart at once.


7. THE SUPERCOMPUTER: AN ORACLE AS A GATE
-----------------------------------------

In Computers.hs a supercomputer is a computer with a hole: a yes/no
question it may ask but cannot answer itself. In the qudit view the hole
is a gate. It flips the sign of the amplitude at every level where the
answer is "yes" and leaves the rest alone.

> -- An oracle answers yes or no about each level.
> type Oracle = Int -> Bool
>
> -- oracleGate turns an oracle into a gate.
> oracleGate :: Oracle -> State -> State
> -- Flip the sign of the amplitude wherever the oracle says yes.
> oracleGate yes s = [if yes k then negate a else a | (k, a) <- zip [0 ..] s]

One more gate reflects every amplitude about the average.

> -- aboutTheMean reflects every amplitude around the average.
> aboutTheMean :: State -> State
> -- New amplitude = twice the average, minus the old one.
> aboutTheMean s = [2 * mean - a | a <- s]
>   -- mean is the average amplitude.
>   where mean = sum s / fromIntegral (length s)

Grover's search (1996): start spread evenly, then alternate the two.
Each round moves amplitude towards the levels the oracle says yes to.

> -- grover is the search. It takes an oracle, the number of levels, and how many rounds.
> grover :: Oracle -> Int -> Int -> State
> -- Start spread evenly, then repeat: ask the oracle, reflect about the average.
> grover yes d rounds = iterate (aboutTheMean . oracleGate yes) (uniform d) !! rounds

With d levels and one "yes", about (pi / 4) * sqrt d rounds are enough.
Checking levels one at a time takes d / 2 questions on average.

> -- roundsFor says how many rounds to use.
> roundsFor :: Int -> Int
> -- About 0.785 times the square root of the number of levels.
> roundsFor d = floor (pi / 4 * sqrt (fromIntegral d :: Double))

Note what the oracle is here: an ordinary function that this program can
compute. The search is faster, but nothing is being answered that could
not be answered without it.


8. THE IMAGINARY SUPERCOMPUTER
------------------------------

The imaginary supercomputer of Computers.hs has an oracle for a question
no program can answer: "does this number computer, from section 1, ever
halt?" In the qudit view that oracle is a gate like any other. Nothing
in the mathematics forbids writing its name down.

What is missing is the gate itself. Everything in this file is an
ordinary program manipulating lists of numbers, which means a qudit
computer can be simulated, slowly, by the pure number computer of
section 1. So a qudit computes exactly the same things a number computer
does. It can be faster, as in section 7. It cannot decide halting,
because if it could, so could its simulation.

A naive closure is still on offer, and still wrong in the same way as
before: watch the machine for a fixed budget and report "no" when the
budget runs out.

> -- naiveHaltingOracle pretends to know whether collatz ever stops from n.
> naiveHaltingOracle :: Int -> Integer -> Bool
> -- It just watches for a limited number of steps.
> naiveHaltingOracle budget n = case runFor budget collatz n of
>   -- Stopped in time? Say yes.
>   Halted _ _     -> True
>   -- Did not stop in time? Say no. This can be wrong.
>   StillRunning _ -> False

Wired into Grover's search, it will find the starting numbers that halt
within the budget, quickly and correctly. It says nothing true about the
others. The gate works; the answer it carries is only as good as what
was put into it.

The same condition shows up in TyingTheKnot.hs and Tardis.hs. A value
may depend on something computed later, or sent back from the future,
only when a self-consistent answer exists. An oracle for halting would
have to be consistent with a machine built to do the opposite of what
the oracle says, and no such answer exists.


9. NOTES: SIZING THIS FOR REAL HARDWARE
---------------------------------------

Simulating a d-level qudit means storing d complex numbers. At single
precision one complex number is 8 bytes, at double precision 16.

> -- How many bytes are there in 16 GB?
> bytesIn16GB :: Integer
> -- 16 times 1024 times 1024 times 1024.
> bytesIn16GB = 16 * 1024 ^ (3 :: Int)
>
> -- largestPowerOfTwo finds the biggest power of 2 that fits inside n.
> largestPowerOfTwo :: Integer -> Int
> -- Keep doubling from 1 while it still fits, and count the doublings.
> largestPowerOfTwo n = length (takeWhile (<= n) (iterate (* 2) 1)) - 1

A graphics card with 16 GB of memory (the RTX 5080 is sold with 16 GB;
check yours) therefore holds at most 2^31 single-precision amplitudes if
it holds nothing else. Most gates need a second working copy, so plan on
half of that:

    single precision   2^30 levels   about a billion   same as 30 qubits
    double precision   2^29 levels   about 537 million same as 29 qubits

The program prints these figures from the arithmetic, at the end.

Three rules for an implementation on such a card:

  * Never build the d-by-d grid. A full grid for a billion levels would
    need 10^18 numbers. A dense single-precision grid that fits in 16 GB
    stops near 46,000 levels. Apply each gate by its structure instead.

  * Each gate in this file has a fast structural form. Shift is a roll
    of the array. Clock and the oracle are one elementwise multiply. The
    mean reflection is one sum and one elementwise pass. Fourier is a
    fast Fourier transform, which costs about d * log d operations, not
    d * d as the plain version above does.

  * Use a GPU array library, not this file. In Python, CuPy or PyTorch
    give all four operations directly on the card, and NVIDIA's cuQuantum
    is built for exactly this job. Haskell's nearest equivalent is the
    "accelerate" library.

A 512-level qudit needs 8 kilobytes and runs on anything. A qudit with
512 BITS' worth of levels has 2^512 of them. That number is printed at
the end of the run. It is larger than the number of atoms in the
observable universe, so no card, and no physical object, can hold it.


THE DEMONSTRATION
-----------------

> -- main is where the program starts.
> main :: IO ()
> -- Do these things, in order:
> main = do
>   -- Print the heading for part 1.
>   putStrLn "1. View A: the pure computer on one arbitrarily long number"
>   -- Run collatz from 27 and print what happened.
>   putStrLn ("   collatz from 27                 : " ++ show (runFor 100000 collatz 27))
>   -- Make a very long number: 2 multiplied by itself 200 times, plus 1.
>   let big = 2 ^ (200 :: Int) + 1 :: Integer
>   -- Print how many digits it has ...
>   putStrLn ("   collatz from 2^200 + 1 (" ++ show (length (show big)) ++ " digits): "
>             -- ... and what happens when collatz starts there.
>             ++ show (runFor 100000 collatz big))
>   -- Pack 5 and 9 into one number, then unpack it again, and print both.
>   putStrLn ("   pack 5 9 = " ++ show (pack 5 9) ++ ",  unpack gives back " ++ show (unpack (pack 5 9)))
>
>   -- Print the heading for part 2.
>   putStrLn "\n2. View B: the same kind of machine as a grid (countdown, 8 configurations)"
>   -- Build the grid for the countdown machine.
>   let cd = stepMatrix 8 countdown
>       -- Build the grid for the shift machine.
>       sh = stepMatrix 8 shiftRule
>   -- Print the countdown grid, one row per line.
>   mapM_ (\row -> putStrLn ("   " ++ concatMap show row)) cd
>   -- Multiply the grid by "the machine is at 5" and print where it ends up.
>   putStrLn ("   grid times 'at 5'       : " ++ concatMap show (apply cd (at 8 5)) ++ "   (now at 4)")
>   -- Print whether the countdown can be run backwards.
>   putStrLn ("   countdown reversible?   : " ++ show (isPermutation cd))
>   -- Print whether the shift can be run backwards.
>   putStrLn ("   shift reversible?       : " ++ show (isPermutation sh))
>
>   -- Print the heading for part 3.
>   putStrLn "\n3. The subcomputer: a finite machine can always be decided"
>   -- Decide whether the countdown halts from 5.
>   putStrLn ("   countdown from 5        : " ++ show (decide 8 countdown 0 5))
>   -- Decide whether the trapped machine halts from 2.
>   putStrLn ("   trapped machine from 2  : " ++ show (decide 8 trapped 0 2))
>   -- Decide whether the trapped machine halts from 6.
>   putStrLn ("   trapped machine from 6  : " ++ show (decide 8 trapped 0 6))
>
>   -- Print the heading for part 4.
>   putStrLn "\n4. View C: the qudit"
>   -- Turn the shift grid's 0s and 1s into complex numbers.
>   let complexShift = map (map fromIntegral) sh :: Matrix (Complex Double)
>   -- Check that multiplying by the grid ...
>   putStrLn ("   shift grid and shift gate agree on level 7 : "
>             -- ... gives the same answer as the shift gate.
>             ++ show (apply complexShift (level 8 7) `closeTo` shift (level 8 7)))
>   -- Use the clock gate on an even spread of 4 levels ...
>   putStrLn ("   clock on an even spread of 4 levels        : "
>             -- ... and print the four amplitudes: 1, i, -1 and -i, each times a half.
>             ++ unwords (map showC (clock (uniform 4))))
>   -- Compare the Fourier gate with three Hadamards, starting on level 0 ...
>   putStrLn ("   Fourier = 3 Hadamards, from level 0        : "
>             -- ... they match.
>             ++ show (fourier (level 8 0) `closeTo` hadamard3 (level 8 0)))
>   -- Compare them again, starting on level 1 ...
>   putStrLn ("   Fourier = 3 Hadamards, from level 1        : "
>             -- ... they do not match ...
>             ++ show (fourier (level 8 1) `closeTo` hadamard3 (level 8 1))
>             -- ... and say why that is fine.
>             ++ "   (same 8 amplitudes, different natural gates)")
>
>   -- Print the heading for part 5.
>   putStrLn "\n5. Interference"
>   -- Print what the qudit looks like after 0, 1, 2, 3 and 4 Fourier gates ...
>   mapM_ (\(n, s) -> putStrLn ("   level 3 of 8 after " ++ show n ++ " Fourier gates : " ++ showPeaks s))
>         -- ... starting from level 3 of 8.
>         (zip [0 :: Int ..] (take 5 (iterate fourier (level 8 3))))
>   -- Hide a period of 8 in 512 levels, use one Fourier gate, and list the levels you could read.
>   let seen = peaks (fourier (hiddenPeriod 512 8 3))
>       -- Measure the gap between the first two of those levels.
>       gap  = fst (seen !! 1) - fst (head seen)
>   -- Print a line saying what comes next.
>   putStrLn ("   512 levels, every 8th occupied; after one Fourier gate the readable levels are")
>   -- Print the readable levels.
>   putStrLn ("   " ++ show (map fst seen))
>   -- Print the gap ...
>   putStrLn ("   spacing " ++ show gap ++ ", so the hidden period is 512 / " ++ show gap
>             -- ... and the period worked out from it.
>             ++ " = " ++ show (512 `div` gap))
>
>   -- Print the heading for part 6.
>   putStrLn "\n6. Two qudits as a grid"
>   -- Build two separate qubits as a grid ...
>   putStrLn ("   two separate qubits, independent? : "
>             -- ... and test whether the grid splits into two. It does.
>             ++ show (isIndependent (independent (fourier (level 2 0)) (level 2 1))))
>   -- Test the entangled pair the same way. It does not.
>   putStrLn ("   the entangled pair, independent?  : " ++ show (isIndependent bell))
>
>   -- Print the heading for part 7.
>   putStrLn "\n7. The supercomputer: searching 512 levels with an oracle gate"
>   -- Use 512 levels.
>   let d      = 512
>       -- The level we are searching for is 300.
>       target = 300
>       -- Work out how many rounds to run.
>       rounds = roundsFor d
>       -- Run the search with an oracle that says yes only to level 300.
>       found  = grover (== target) d rounds
>   -- Print how many times the oracle was asked.
>   putStrLn ("   oracle questions asked            : " ++ show rounds)
>   -- Print the chance that reading the qudit gives level 300.
>   putStrLn ("   chance of reading level 300       : " ++ show (round3 (chance (found !! target))))
>   -- Print how many questions an ordinary one-by-one search needs on average.
>   putStrLn ("   one-at-a-time search, on average  : " ++ show (d `div` 2) ++ " questions")
>
>   -- Print the heading for part 8.
>   putStrLn "\n8. The imaginary supercomputer: a naive halting oracle, budget 100 steps"
>   -- The naive oracle watches each start for only 100 steps.
>   let naive k = naiveHaltingOracle 100 (fromIntegral k)
>       -- Count the starts from 1 to 511 that it says halt.
>       claimed = length (filter naive [1 .. 511 :: Int])
>       -- Count the starts from 1 to 511 that really halt, given plenty of steps.
>       actual  = length [() | k <- [1 .. 511 :: Integer], halts (runFor 100000 collatz k)]
>   -- Print the first count.
>   putStrLn ("   starts 1..511 it says halt        : " ++ show claimed)
>   -- Print the second count.
>   putStrLn ("   starts 1..511 that really do halt : " ++ show actual)
>   -- Print how many it got wrong.
>   putStrLn ("   so it is wrong about " ++ show (actual - claimed) ++ " of them, with no warning")
>
>   -- Print the heading for part 9.
>   putStrLn "\n9. Sizing for a 16 GB graphics card"
>   -- How many 8-byte amplitudes fill 16 GB?
>   putStrLn ("   single precision, memory full : 2^" ++ show (largestPowerOfTwo (bytesIn16GB `div` 8)) ++ " levels")
>   -- How many fit if we also keep a second copy?
>   putStrLn ("   single precision, with a copy : 2^" ++ show (largestPowerOfTwo (bytesIn16GB `div` 16)) ++ " levels")
>   -- The same question for bigger, more exact 16-byte amplitudes.
>   putStrLn ("   double precision, with a copy : 2^" ++ show (largestPowerOfTwo (bytesIn16GB `div` 32)) ++ " levels")
>   -- Work out the largest full grid of amplitudes that fits.
>   let dense = floor (sqrt (fromIntegral (bytesIn16GB `div` 8) :: Double)) :: Integer
>   -- Print it.
>   putStrLn ("   largest dense grid that fits  : " ++ show dense ++ " levels a side")
>   -- Work out 2 multiplied by itself 512 times.
>   let huge = 2 ^ (512 :: Int) :: Integer
>   -- Print how many digits that number has.
>   putStrLn ("   2^512 has " ++ show (length (show huge)) ++ " digits:")
>   -- Print the number itself.
>   putStrLn ("   " ++ show huge)

Small helpers for printing.

> -- halts asks whether a run stopped.
> halts :: Outcome r -> Bool
> -- A halted run did.
> halts (Halted _ _)     = True
> -- A run that is still going did not.
> halts (StillRunning _) = False
>
> -- round3 rounds a number to three decimal places.
> round3 :: Double -> Double
> -- Multiply by 1000, round to a whole number, divide by 1000.
> round3 x = fromIntegral (round (x * 1000) :: Int) / 1000
>
> -- peaks lists the levels that have a real chance of being read.
> peaks :: State -> [(Int, Double)]
> -- Keep each level whose chance is above one in a thousand, with that chance.
> peaks s = [(k, round3 p) | (k, a) <- zip [0 ..] s, let p = chance a, p > 0.001]
>
> -- showPeaks describes a state in a few words.
> showPeaks :: State -> String
> -- Look at its list of likely levels.
> showPeaks s = case peaks s of
>   -- Exactly one? Say which level it is.
>   [(k, _)] -> "definitely level " ++ show k
>   -- More than one? Say how many levels it is spread over.
>   ps       -> "spread over " ++ show (length ps) ++ " levels"
>
> -- showC writes a complex number so a person can read it.
> showC :: Complex Double -> String
> -- Real part, plus imaginary part, then the letter i.
> showC z = "(" ++ show (round3 (realPart z)) ++ " + " ++ show (round3 (imagPart z)) ++ "i)"
