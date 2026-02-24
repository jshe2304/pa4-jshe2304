module Main where

import qualified Data.Map.Lazy as M
import Data.Array (Array, array, (!))
import Data.Char (isAscii, isLetter, isLower, toLower)
import Data.List (isPrefixOf)

entropyFile :: FilePath
entropyFile = "data/entropy.txt"

inputFile :: FilePath
inputFile = "data/ishmael.dec"

loadEntropyMap :: FilePath -> IO (M.Map String Double)
loadEntropyMap path = do
    f <- readFile path
    return $ M.fromAscList [(w, read e) | [w, e] <- map words (lines f)]

prefixes :: M.Map String Double -> String -> [(String, Double)]
prefixes eMap [] = []
prefixes eMap s = let
    (lt, v, gt) = M.splitLookup s eMap
    prevPrefixes = prefixes lt (init s)
    in case v of
        Nothing -> prevPrefixes
        Just val -> (s, val):prevPrefixes

segment :: M.Map String Double -> String -> [String]
segment eMap m = extractWords 0
  where
    n = length m

    entropyArr :: Array Int Double
    entropyArr = array (0, n) $
        (n, 0.0) : [(i, minimum [e + entropyArr!(i + length w)
                                 | (w, e) <- prefixes eMap (drop i m)])
                    | i <- [0..n-1]]

    extractWords :: Int -> [String]
    extractWords i
        | i >= n = []
        | otherwise = let
            ps = prefixes eMap (drop i m)
            consistentEntropy (w, e) = (e + entropyArr!(i + length w)) == entropyArr!i
            w = fst $ head $ filter consistentEntropy ps
            in w : (extractWords $ i + length w)

cleanInput :: String -> String
cleanInput = filter isLower

wrapWords :: [String] -> String
wrapWords [] = ""
wrapWords (w:ws) = wrapHelper (length w) w ws
    where
        wrapHelper col line [] = line
        wrapHelper col line (w:ws)
            | newCol <= 60 = wrapHelper newCol (line ++ " " ++ w) ws
            | otherwise = line ++ "\n" ++ wrapHelper (length w) w ws
            where newCol = col + 1 + length w

main :: IO ()
main = do
    f <- readFile inputFile
    eMap <- loadEntropyMap entropyFile
    let m = cleanInput f
        ws = segment eMap m
    putStrLn (wrapWords ws)
