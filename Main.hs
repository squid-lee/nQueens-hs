module Main where

import Data.List
import System.Environment

main :: IO ()
main = do
  -- maybe (return ()) (putStrLn . drawBoard) $ nQueensBruteForce 5 (0,0)
  a:_ <- getArgs
  maybe (return ()) (putStrLn . drawBoard) $ nQueensBackTrack (read a) (0,0)


type Board = [(Int, Int)]

nQueensBackTrack :: Int -> (Int, Int) -> Maybe Board
nQueensBackTrack n init = go 0 0 []
  where
    go x y board
      | length board == n = Just board
      -- Current column has no good rows, and we've run off the end so backtrack
      | y == n = case board of
                   ((lastCol,lastY):b) -> go lastCol (succ lastY) b
                   -- Hit (0,n) without a solution so it's impossible
                   [] -> Nothing
      -- Current queen doesn't clash, place it and move to next column
      | not $ any (queenClash (x,y)) board = go (succ x) 0 ((x,y):board)
      | otherwise = go x (succ y) board

queenClash :: (Int, Int) -> (Int, Int) -> Bool
queenClash (x,y) (gx, gy) = x==gx || y == gy || (x-y) == (gx-gy) || (x+y) == (gx+gy)

drawBoard :: Board -> String
drawBoard bs = unlines . map toRow . sort $ bs
  where
    toRow (_,y) = replicate y ' ' ++ "Q" ++ replicate (dim-y-1) ' '
    dim = maximum $ map fst bs

drawAny :: Board -> String
drawAny bs = unlines . split (succ w) $
  [ if (x,y) `elem` bs then 'Q' else  ' '
  | x <- [0..w]
  , y <- [0..h]
  ]
  where
    w = maximum $ map fst bs
    h = maximum $ map snd bs

split :: Int -> [a] -> [[a]]
split w bs = case splitAt w bs of
                (l, []) -> [l]
                (l, ls) -> l : split w ls
