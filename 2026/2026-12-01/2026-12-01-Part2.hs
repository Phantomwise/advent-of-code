{-# OPTIONS_GHC -Wno-tabs #-}

import Data.List
import Data.List.Split
import System.Directory (doesFileExist)

source :: FilePath
source = "./input"

main :: IO ()
main = do
	li <- getInput source
	let maxID = maximum li
	-- putStrLn (show maxID)
	let result = iterateFilter maxID li
	-- putStrLn (show result)
	let sorted = filterList (sortOn length result)
	-- putStrLn (show sorted)
	let threeMax = take 3 sorted
	putStrLn (show threeMax)
	let threeSingles = map head threeMax
	putStrLn (show threeSingles)
	let product3 = multiplyID threeSingles
	putStrLn (show product3)

getInput :: FilePath -> IO [Int]
getInput f = do
	xs <- readFile f
	-- putStrLn (show xs)
	let ls = splitOn "\n" xs
	-- putStrLn (show ls)
	let le = filter (/= "") ls
	-- putStrLn (show le)
	let li :: [Int] = map read le
	-- putStrLn (show li)
	return li

iterateFilter :: Int -> [Int] -> [[Int]]
iterateFilter nb list =
	let
		nbs = [1..nb]
		operation n = filter (== n) list
	in
	map operation nbs

multiplyID :: [Int] -> Int
multiplyID [a,b,c] = a * b * c

filterList :: [[Int]] -> [[Int]]
filterList xs = [x | x <- xs, x /= []]
