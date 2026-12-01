module Main (main) where

import System.Environment (getArgs)

data Outcome a = Err !Int | Ok !a !Int

newtype StateExn a = StateExn {runStateExn :: Int -> Outcome a}

instance Functor StateExn where
  fmap f (StateExn m) = StateExn $ \s ->
    case m s of
      Err e -> Err e
      Ok a s' -> Ok (f a) s'

instance Applicative StateExn where
  pure a = StateExn $ \s -> Ok a s
  StateExn mf <*> StateExn ma = StateExn $ \s ->
    case mf s of
      Err e -> Err e
      Ok f s' ->
        case ma s' of
          Err e -> Err e
          Ok a s'' -> Ok (f a) s''

instance Monad StateExn where
  StateExn m >>= k = StateExn $ \s ->
    case m s of
      Err e -> Err e
      Ok a s' -> runStateExn (k a) s'

getState :: StateExn Int
getState = StateExn $ \s -> Ok s s

putState :: Int -> StateExn ()
putState !s = StateExn $ \_ -> Ok () s

guardStep :: Int -> StateExn ()
guardStep !i = StateExn $ \s ->
  if rem i 7 == 0 then Err i else Ok () s

monadicStep :: Int -> StateExn Int
monadicStep !i = do
  guardStep i
  s <- getState
  let !nextS = rem (s * 31 + i) 1000000007
      !contrib = rem nextS 997
  putState nextS
  pure contrib

runLoop :: Int -> Int -> Int -> Int -> Int
runLoop !i !limit !s !acc
  | i > limit = acc + s
  | otherwise =
      case runStateExn (monadicStep i) s of
        Err e ->
          let !nextS = rem (s + e) 1000000007
           in runLoop (i + 1) limit nextS (acc + e)
        Ok contrib nextS ->
          runLoop (i + 1) limit nextS (acc + contrib)

main :: IO ()
main = do
  args <- getArgs
  case args of
    (raw : _) -> print (runLoop 1 (read raw) 1 0)
    [] -> error "missing N"
