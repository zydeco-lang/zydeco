module Main (main) where

import System.Environment (getArgs)

step :: Int -> Int -> Int
step 1 !acc = acc
step !x !acc
  | rem x 2 == 0 = onEven x acc
  | otherwise = onOdd x acc

onEven :: Int -> Int -> Int
onEven !v !steps = step (quot v 2) (steps + 1)

onOdd :: Int -> Int -> Int
onOdd !v !steps = step (v * 3 + 1) (steps + 1)

sumRange :: Int -> Int -> Int -> Int
sumRange !i !limit !total
  | i > limit = total
  | otherwise = sumRange (i + 1) limit (total + step i 0)

main :: IO ()
main = do
  args <- getArgs
  case args of
    (raw : _) -> print (sumRange 1 (read raw) 0)
    [] -> error "missing N"
