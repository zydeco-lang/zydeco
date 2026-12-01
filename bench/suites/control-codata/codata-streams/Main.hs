module Main (main) where

import System.Environment (getArgs)

data Step = Done | Yield !Int Stream

newtype Stream = Stream {nextStep :: Step}

rangeStream :: Int -> Int -> Stream
rangeStream cur limit =
  Stream $
    if cur > limit
      then Done
      else Yield cur (rangeStream (cur + 1) limit)

mapTripleInc :: Stream -> Stream
mapTripleInc s =
  Stream $
    case nextStep s of
      Done -> Done
      Yield x rest -> Yield (x * 3 + 1) (mapTripleInc rest)

filterOdd :: Stream -> Stream
filterOdd s =
  Stream $
    case nextStep s of
      Done -> Done
      Yield y rest
        | rem y 2 == 0 -> nextStep (filterOdd rest)
        | otherwise -> Yield y (filterOdd rest)

foldSum :: Stream -> Int -> Int
foldSum s !acc =
  case nextStep s of
    Done -> acc
    Yield v rest -> foldSum rest (acc + v)

main :: IO ()
main = do
  args <- getArgs
  case args of
    (raw : _) ->
      let n = read raw
          pipeline = filterOdd (mapTripleInc (rangeStream 1 n))
       in print (foldSum pipeline 0)
    [] -> error "missing N"
