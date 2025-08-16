{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import System.Random
import System.Random.Shuffle
import Data.Vector.Sized (Vector, fromList, index)
import Data.String
import Data.Maybe
import Data.Finite
import Data.List.Split
import Data.List

instance IsString Dice where
  fromString str = Dice (fromJust $ fromList str)

data Dice = Dice (Vector 6 Char)

-- Dutch dice
diceNL :: [Dice]
diceNL =
  [ "BATINL", "NOEKTZ", "WEGRUL", "WIEAAO", "PULNET", "RACSHE", "HESNIR", "STODEN"
  , "BODMJQ", "GUNJEY", "FRKXIA", "MAPCDE", "RISMAO", "TEGVIN", "HIFEES", "ZANVED"]

roll :: Dice -> IO Char
roll (Dice vec) = do
  x <- randomRIO (0, 5)
  return (index vec (finite x))

format :: [Char] -> [[Char]]
format = map (intersperse ' ') . chunksOf 4

main :: IO ()
main = do
  rolls <- Prelude.mapM roll diceNL >>= shuffleM
  Prelude.mapM_ putStrLn (format rolls)
