module Main (main) where

import Data.Int (Int64)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (peek, poke)
import System.Environment (getArgs)

step0 :: Ptr Int64 -> Int64 -> IO ()
step0 dst peer = do
  cur <- peek dst
  poke dst (cur * 6364136223846793005 + peer + 1442695040888963407)

step1 :: Ptr Int64 -> Int64 -> IO ()
step1 dst peer = do
  cur <- peek dst
  poke dst (cur * 2862933555777941757 + peer + 3037000493)

runIters :: Int -> Ptr Int64 -> Ptr Int64 -> IO ()
runIters 0 _ _ = pure ()
runIters !remIters slot0 slot1 = do
  peer1 <- peek slot1
  step0 slot0 peer1
  peer0 <- peek slot0
  step1 slot1 peer0
  runIters (remIters - 1) slot0 slot1

main :: IO ()
main = do
  args <- getArgs
  case args of
    (raw : _) -> do
      let n = read raw
      allocaBytes 16 $ \base -> do
        let slot0 = base :: Ptr Int64
            slot1 = base `plusPtr` 8 :: Ptr Int64
        poke slot0 1
        poke slot1 2
        runIters n slot0 slot1
        final0 <- peek slot0
        print final0
    [] -> error "missing N"
