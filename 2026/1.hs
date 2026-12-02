import Data.List
import Data.Ord

main = do
    input <- readFile "input/1.txt"
    print $ solve $ toNumbers input

toNumbers :: String -> [Int]
toNumbers = map read . words

sortByOccurrence :: [Int] -> [Int]
sortByOccurrence = map head . sortOn (Down . length) . group . sort

solve :: [Int] -> (Int, Int)
solve numbers = (product top, product bottom)
    where
        byOccurrence = sortByOccurrence numbers
        top = take 3 byOccurrence
        bottom = drop (length byOccurrence - 3) byOccurrence
