module TimeDay where

import GHC.Clock (getMonotonicTimeNSec)
import Text.Printf (printf)

timeDay :: IO a -> IO a
timeDay action = do
  start <- getMonotonicTimeNSec
  result <- action
  end <- getMonotonicTimeNSec
  printf "Elapsed: %.2fs\n" (fromIntegral (end - start) / 1e9 :: Double)
  pure result
