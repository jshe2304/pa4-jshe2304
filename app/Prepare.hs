module Main where

import qualified Data.Map.Strict as M
import Data.Char (isAscii, isLetter, toLower)
import Data.List (foldl')
import Data.List.Split (splitOn)
import Data.Maybe (mapMaybe)

inputFile :: FilePath
inputFile = "data/enwiki-2023-04-13.txt"

outputFile :: FilePath
outputFile = "data/entropy.txt"

parseLine :: String -> Maybe (String, Int)
parseLine l = if validWord then Just (word, read count) else Nothing
    where [word, count] = words l
          validWord = all isAscii word

splitAndFilter :: String -> [String]
splitAndFilter = filter (not . null) . map (map toLower . filter isLetter) . splitOn "-"

buildFreqMap :: String -> M.Map String Int
buildFreqMap = M.filter (>= 50) . M.unionsWith (+) . concat . subwordFreqs
    where wordFreqs = mapMaybe parseLine . lines
          subwords (word, count) = [M.singleton subword count | subword <- splitAndFilter word]
          subwordFreqs = map subwords . wordFreqs

entropy :: Int -> Int -> Double
entropy total count = logBase 2 $ (fromIntegral total) / (fromIntegral count)

main :: IO ()
main = do
    f <- readFile inputFile
    let freqMap = buildFreqMap f
        total = M.foldl' (+) 0 freqMap
        entropyList = map (\(w, c) -> (w, entropy total c)) (M.toAscList freqMap)
        outLines = map (\(w, e) -> w ++ " " ++ (show e)) entropyList
    writeFile outputFile $ unlines outLines
