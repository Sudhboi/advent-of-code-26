module Part1 where

import Control.Monad (foldM)
import Data.Array
import Data.List (find)
import Data.Maybe (isJust)

main :: IO ()
main = do
  s <- readFile "day4/input.txt"
  print $ fmap sum (mapM (getMinLength . zipAndRemoveBlank) (lines s))
  print $ (getMinLength . zipAndRemoveBlank) (concat $ lines s)
  pure ()

zipAndRemoveBlank :: String -> [(Char, Int)]
zipAndRemoveBlank s = filter (\(c, _) -> c /= '?') $ zip s [0 ..]

getMinLength :: [(Char, Int)] -> Maybe Int
getMinLength l = find (testMod l) [1 ..]

testMod :: [(Char, Int)] -> Int -> Bool
testMod l n = isJust res
 where
  res = foldM (\prevList val -> fillModList prevList val n) (array (0, n - 1) (map (,'_') [0 .. n - 1])) l

fillModList :: Array Int Char -> (Char, Int) -> Int -> Maybe (Array Int Char)
fillModList prevList (newChar, idx) modVal
  | prevList ! (idx `mod` modVal) == '_' = Just $ prevList // [(idx `mod` modVal, newChar)]
  | prevList ! (idx `mod` modVal) == newChar = Just prevList
  | otherwise = Nothing
