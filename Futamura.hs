-- Futamura.hs
-- Deriving a program instead of writing it.
--
-- An INTERPRETER runs a program on its input. A PARTIAL EVALUATOR takes
-- a program plus the part of the input that is already known, does all
-- the work that depends only on that part, and returns a smaller
-- "residual" program for the rest. Futamura (1971) pointed out that
-- specialising an interpreter to a fixed program is compiling it.
--
-- Here the idea is shown at small scale: power(x, n) is specialised to
-- n = 5, the residual program is written to disk as a new Haskell file,
-- and that file is run. A program writes a program.
--
-- Run with:  runghc Futamura.hs

module Main where

import Control.Exception (IOException, try)
import qualified Data.Map as Map
import System.Directory (getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import System.Process (readProcess)

------------------------------------------------------------------------
-- A tiny language: one recursive function over integers
------------------------------------------------------------------------

data Expr
  = Lit Int
  | Var String
  | Mul Expr Expr
  | Sub Expr Expr
  | IfZero Expr Expr Expr     -- if e == 0 then a else b
  | Call [Expr]               -- call the one function, recursively
  deriving (Show, Eq)

data Function = Function { params :: [String], body :: Expr }

-- power(x, n) = if n == 0 then 1 else x * power(x, n - 1)
power :: Function
power = Function ["x", "n"]
  (IfZero (Var "n")
          (Lit 1)
          (Mul (Var "x") (Call [Var "x", Sub (Var "n") (Lit 1)])))

------------------------------------------------------------------------
-- The interpreter: everything is known
------------------------------------------------------------------------

interpret :: Function -> [Int] -> Int
interpret f args = eval (Map.fromList (zip (params f) args)) (body f)
  where
    eval env e = case e of
      Lit k        -> k
      Var v        -> env Map.! v
      Mul a b      -> eval env a * eval env b
      Sub a b      -> eval env a - eval env b
      IfZero c a b -> if eval env c == 0 then eval env a else eval env b
      Call as      -> interpret f (map (eval env) as)

------------------------------------------------------------------------
-- The partial evaluator: only some inputs are known
------------------------------------------------------------------------
-- 'known' maps a parameter to its value. Anything computable from known
-- values is computed now; the rest is left as code.
-- (It unfolds every call, so the recursion must be controlled by a
-- known input, as n is here. Otherwise it would not terminate.)

specialise :: Function -> Map.Map String Expr -> Expr
specialise f = go (body f)
  where
    go e env = case e of
      Lit k   -> Lit k
      Var v   -> Map.findWithDefault (Var v) v env
      Mul a b -> mul (go a env) (go b env)
      Sub a b -> sub (go a env) (go b env)
      IfZero c a b -> case go c env of
        Lit 0 -> go a env                 -- test decided now: keep one branch
        Lit _ -> go b env
        c'    -> IfZero c' (go a env) (go b env)
      Call as -> go (body f) (Map.fromList (zip (params f) (map (`go` env) as)))

    mul (Lit a) (Lit b) = Lit (a * b)
    mul a (Lit 1)       = a
    mul (Lit 1) b       = b
    mul a b             = Mul a b

    sub (Lit a) (Lit b) = Lit (a - b)
    sub a b             = Sub a b

------------------------------------------------------------------------
-- Writing the residual program out as Haskell source
------------------------------------------------------------------------

toHaskell :: Expr -> String
toHaskell e = case e of
  Lit k        -> show k
  Var v        -> v
  Mul a b      -> "(" ++ toHaskell a ++ " * " ++ toHaskell b ++ ")"
  Sub a b      -> "(" ++ toHaskell a ++ " - " ++ toHaskell b ++ ")"
  IfZero c a b -> "(if " ++ toHaskell c ++ " == 0 then " ++ toHaskell a
                  ++ " else " ++ toHaskell b ++ ")"
  Call _       -> error "toHaskell: a call was left in the residual program"

generatedSource :: Expr -> String
generatedSource residual = unlines
  [ "-- Written by Futamura.hs. Not written by a person."
  , "power5 :: Int -> Int"
  , "power5 x = " ++ toHaskell residual
  , ""
  , "main :: IO ()"
  , "main = print (map power5 [0 .. 6])"
  ]

main :: IO ()
main = do
  let residual = specialise power (Map.fromList [("n", Lit 5)])
      inputs   = [0 .. 6]
      expected = [interpret power [x, 5] | x <- inputs]

  putStrLn "1. Interpreter, everything known"
  putStrLn ("   power(x, 5) for x = 0..6 : " ++ show expected)

  putStrLn "\n2. Partial evaluator, only n = 5 known"
  putStrLn ("   residual program : power5 x = " ++ toHaskell residual)
  putStrLn "   (the test on n, the subtraction and the recursion are gone)"

  putStrLn "\n3. The residual program written to disk and run"
  tmp <- getTemporaryDirectory
  let path = tmp </> "Power5Generated.hs"
  writeFile path (generatedSource residual)
  result <- try (readProcess "runghc" [path] "") :: IO (Either IOException String)
  case result of
    Left err  -> putStrLn ("   could not run runghc: " ++ show err)
    Right out -> do
      let got = read out :: [Int]
      putStrLn ("   generated file prints    : " ++ show got)
      putStrLn ("   matches the interpreter  : " ++ show (got == expected))
  _ <- try (removeFile path) :: IO (Either IOException ())
  return ()
