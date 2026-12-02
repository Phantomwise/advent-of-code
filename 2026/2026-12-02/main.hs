{-# OPTIONS_GHC -Wno-tabs #-}

import Data.Char

main :: IO ()
main = do
	input <- getInput source
	putStrLn ("input: " ++ show input)
	putStrLn ("waypoints: " ++ show (take 15 waypoints))
	putStrLn ("indexedWaypoints: " ++ show (take 15 indexedWaypoints))
	putStrLn ("trimmedWaypoints: " ++ show (take 15 trimmedWaypoints))
	let resultList = recursiveHell input trimmedWaypoints
	putStrLn ("resultList: " ++ show (take 15 resultList))
	let resultElem = take 1 resultList
	putStrLn ("resultElem: " ++ show resultElem)
	let resultIndex = takeIndex resultElem
	putStrLn ("resultIndex: " ++ show resultIndex)
	let resultFinal = resultIndex - 1
	putStrLn ("resultFinal: " ++ show resultFinal)
	return ()

source :: FilePath
source = "./input"

getInput :: FilePath -> IO String
getInput p = do
	input <- readFile p
	let trimmed = [x | x <- input, not (isControl x)]
	return trimmed

waypoints :: String
waypoints = cycle "roygbv"

indexedWaypoints :: [(Int, Char)]
indexedWaypoints = zip [0..] waypoints

trimmedWaypoints :: [(Int, Char)]
trimmedWaypoints = drop 1 indexedWaypoints

recursiveHell :: String -> [(Int, Char)] -> [(Int, Char)]
recursiveHell [] w = w
recursiveHell (x:xs) w = recursiveHell xs (dropUntilChar x w)

dropUntilChar :: Char -> [(Int, Char)] -> [(Int, Char)]
dropUntilChar c ((_,d):xs)
	| d == c    = xs
	| otherwise = dropUntilChar c xs

takeIndex :: [(Int, Char)] -> Int
takeIndex [(a, _)] = a
