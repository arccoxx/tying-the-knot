-- StoredPrograms.hs
-- Two opposite ways to fit a lot into a little storage.
--
--   1. A short RULE that generates a large world on demand
--      (how 1980s cartridge and floppy games fitted big worlds
--      into a few kilobytes).
--   2. A TABLE of answers worked out once and then only read
--      (a ROM lookup table; chess endgame tablebases are the big case).
--
-- Run with:  runghc StoredPrograms.hs

module Main where

import Data.Bits (shiftR, testBit, xor, (.&.))
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Word (Word8)

------------------------------------------------------------------------
-- 1. A world from one byte and one rule
------------------------------------------------------------------------
-- A linear feedback shift register: shift right, and if the bit that
-- fell off was 1, flip some fixed bits. With the mask 0xB8 an 8-bit
-- register visits all 255 non-zero values before repeating, so one byte
-- of state and this rule describe 255 different "screens".

lfsrStep :: Word8 -> Word8
lfsrStep s =
  let shifted = s `shiftR` 1
  in  if s .&. 1 == 1 then shifted `xor` 0xB8 else shifted

-- How many steps until the state comes back to where it started.
period :: Word8 -> Int
period start = 1 + length (takeWhile (/= start) (tail (iterate lfsrStep start)))

-- Draw a screen from the 8 bits of its number.
screen :: Word8 -> String
screen s = concatMap tile [7, 6 .. 0]
  where
    tile i
      | not (testBit s i)        = "__"   -- flat ground
      | even i                   = "/\\"  -- hill
      | otherwise                = "~~"   -- water

------------------------------------------------------------------------
-- 2. A table of answers: tic-tac-toe, solved
------------------------------------------------------------------------
-- A board is 9 characters: 'X', 'O' or '.'.

type Board = String

emptyBoard :: Board
emptyBoard = replicate 9 '.'

winLines :: [[Int]]
winLines = [[0,1,2],[3,4,5],[6,7,8],[0,3,6],[1,4,7],[2,5,8],[0,4,8],[2,4,6]]

wins :: Char -> Board -> Bool
wins p b = any (all (\i -> b !! i == p)) winLines

toMove :: Board -> Char
toMove b = if count 'X' == count 'O' then 'X' else 'O'
  where count c = length (filter (== c) b)

finished :: Board -> Bool
finished b = wins 'X' b || wins 'O' b || notElem '.' b

moves :: Board -> [Board]
moves b
  | finished b = []
  | otherwise  = [ take i b ++ [toMove b] ++ drop (i + 1) b
                 | i <- [0 .. 8], b !! i == '.' ]

-- Every position that can actually occur in play.
reachable :: Set.Set Board
reachable = go Set.empty [emptyBoard]
  where
    go seen []       = seen
    go seen (b : bs)
      | Set.member b seen = go seen bs
      | otherwise         = go (Set.insert b seen) (moves b ++ bs)

-- The "ROM": the value of every position with best play from there.
-- +1 = X wins, 0 = draw, -1 = O wins.
-- Each entry is defined by looking up OTHER entries of the same table,
-- which works because the table is lazy: this is tying the knot again.
table :: Map.Map Board Int
table = Map.fromSet value reachable
  where
    value b
      | wins 'X' b    = 1
      | wins 'O' b    = -1
      | notElem '.' b = 0
      | toMove b == 'X' = maximum (map (table Map.!) (moves b))
      | otherwise       = minimum (map (table Map.!) (moves b))

verdict :: Int -> String
verdict 1    = "X wins"
verdict 0    = "draw"
verdict _    = "O wins"

main :: IO ()
main = do
  putStrLn "1. A world from one byte and one rule"
  putStrLn ("   screens before the sequence repeats: " ++ show (period 1))
  mapM_ (\s -> putStrLn ("   screen " ++ pad (show s) ++ "  " ++ screen s))
        (take 6 (iterate lfsrStep 1))

  putStrLn "\n2. A table of answers: tic-tac-toe solved"
  putStrLn ("   positions in the table        : " ++ show (Map.size table))
  putStrLn ("   empty board, best play        : " ++ verdict (table Map.! emptyBoard))
  putStrLn ("   after X takes the centre      : " ++ verdict (table Map.! "....X...."))
  putStrLn ("   X centre, O edge (a mistake)  : " ++ verdict (table Map.! ".O..X...."))
  putStrLn ("   X centre, O corner            : " ++ verdict (table Map.! "O...X...."))
  where
    pad t = replicate (3 - length t) ' ' ++ t
