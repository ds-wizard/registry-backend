module Shared.Util.Number where

import Crypto.Number.Generate (generateBetween)
import System.Random

generateInt :: Int -> IO Int
generateInt max = do
  number <- randomIO
  return $ number `mod` max

generateIntInRange :: Int -> Int -> IO Int
generateIntInRange min max = fromInteger <$> generateBetween (toInteger min) (toInteger max)
