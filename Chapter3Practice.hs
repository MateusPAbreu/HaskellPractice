import Data.List (sortBy, sort)
import Data.Ord (comparing)
-- import Data.Stack (stack)

myLength :: [a] -> Int 
lengthSupport :: Int -> [a] -> Int
-- myLength x = lengthSupport 0 x
--             where 
--                 lengthSupport n (x:xs)
--                     | x == [] = 0
--                     | xs == [] = 1
--                     |otherwise = lengthSupport (n+1)(xs)

myLength [] = 0
myLength x = lengthSupport 1 x

lengthSupport n (x:[]) = n
lengthSupport n (x:xs) = lengthSupport (n+1) xs

-- listSum n [] = n
-- listSum n (x:xs) = listSum (n+x) xs


listMean (x:xs) = listSum x xs/(fromIntegral (length (x:xs)))
                 where
                    listSum n [] = n
                    listSum n (x:xs) = listSum (n+x) xs

toPalindrome (x:xs) = palindromeHelper (x:xs) (x:xs) []
                     where
                        palindromeHelper (x:xs) [] (y:ys) = (x:xs) ++ (y:ys) --I had (y:xs) here for some reason... 
                        palindromeHelper (x:xs) (y:ys) (z) = palindromeHelper (x:xs) (ys) (y:z)



removeLast (x:xs) = removeSupport (x:xs) []
               where
                  removeSupport (x:xs) y
                               | xs == [] = y
                               | otherwise = removeSupport (xs) (y ++ [x])

isPalindrome [] = True
isPalindrome x 
              | length x == 1 = False
isPalindrome (x:xs) 
                  | x == last xs = isPalindrome (removeLast xs)
                  | otherwise = False

check (x:xs) = xs

-- sortByLength :: [[a]] -> [[a]]
-- sortByLength [] = []
-- sortByLength (x:xs) = supportSort xs x
--                          where
--                            supportSort _ [] = []
--                            supportSort (x:[]) y 
--                                | length x > length y = [y] ++ [x]
--                                | otherwise = [x] ++ [y]
--                            supportSort (x:xs) y
--                                | length x > length y =  sortByLength (xs ++ [y] ++ [x])
--                                | otherwise = sortByLength (xs ++ [x] ++ [y])

sortByLength [] = []
sortByLength (x:xs) = support x (customHead xs) (customTail xs) [] (x:xs)

-- first iteration, puts in z, the list to be returned in the end, the smaller list between x and y
support x y (a:as) [] (l:ls)
        | length x < length y = support y a as [x] (l:ls)
        | length y < length x = support x a as [y] (l:ls)
-- if nothing else is left but x
support x [] _ z _ = insertInOrd x z
-- the middle iterations, go through the list and insert the elements in order
support x y (a:as) z (l:ls) 
        | elem x z = support l (customHead ls) ls z ls
        | length x < length y = support y a as (insertInOrd x z) (l:ls)
        | length y < length x = support x a as (insertInOrd y z) (l:ls)
-- if there is only one list left in y and you still have x
support x y [] z _ 
        | length x < length y = insertInOrd y (insertInOrd x z)
        | otherwise = insertInOrd x (insertInOrd y z)
support [] _ _ z _ = z

insertInOrd x [] = [x]
insertInOrd x (y:ys) 
        | length x < length y = [x] ++ (y:ys)
        | otherwise = [y] ++ insertInOrd x ys

customHead [] = []
customHead (x:xs) = x

customTail [] = []
customTail (x:xs) = xs

intersperse :: a -> [[a]] -> [a]

intersperse _ [] = []
intersperse i (x:[]) = x 
intersperse i (x:xs) = x ++ [i] ++ intersperse i xs

data Tree a = Node a (Tree a) (Tree a)
             | Empty
               deriving (Show)

traverseTree (Node a n1 Empty) = n1
traverseTree (Node a Empty n2) = n2


treeHeight Empty = 0
treeHeight a = heightSupport a 1
              where
                heightSupport (Node a Empty Empty) n = n     
                heightSupport (Node a Empty n2) n = heightSupport n2 (n+1)
                heightSupport (Node a n1 Empty ) n = heightSupport n1 (n+1)
                heightSupport (Node a n1 n2) n = heightSupport (Node a n1 n2) (n+1)

data Direction a b c = LineLeft a b c
                     | LineRight a b c
                     | LineStraight a b c
                       deriving (Show, Eq)


-- https://stackoverflow.com/questions/17592800/how-to-find-the-orientation-of-three-points-in-a-two-dimensional-space-given-coo

calculateDirection (ax, ay) (bx, by) (cx, cy) 
                   | (ay-by) * (cx-ax) - (bx-ax) * (cy-by) == 0 = LineStraight (ax, ay) (bx, by) (cx, cy) 
                   | (ay-by) * (cx-ax) - (bx-ax) * (cy-by) > 0 = LineRight (ax, ay) (bx, by) (cx, cy) 
                   | (ay-by) * (cx-ax) - (bx-ax) * (cy-by) < 0 = LineLeft (ax, ay) (bx, by) (cx, cy) 

-- listToDirections :: [(Int, Int), (Int, Int), (Int, Int)] -> [Direction Int Int Int]
listToDirections [] = []
listToDirections x 
                    | length x <= 2 = []
                    | otherwise = convert x [] 
                           where
                                convert (_:_:[]) n = n
                                convert (x:xs) n  = convert xs (n ++ [(calculateDirection x (xs !! 0) (xs !! 1))]) 


-- lowestCoordinate [] = []
lowestCoordinate (x:xs) = lowestSupport x xs 
                   where
                        lowestSupport (ax, ay) []  = (ax, ay)
                        lowestSupport (ax, ay) ((bx,by):xs) 
                             | ay < by = lowestSupport (ax, ay) xs
                             | ay == by && ax < bx = lowestSupport (ax, ay) xs
                             | otherwise = lowestSupport (bx, by) xs

checkIfLeft dir a b c = if dir a b c == LineLeft a b c
                        then True
                        else False

checkIfRight dir a b c = if dir a b c == LineRight a b c
                        then True
                        else False


points = [(0,0),(1,0),(1,1),(2,1),(2,0),(-1,0)]
lowestY = lowestCoordinate points;
sortedPoints = sort points
-- sortedDirections = listToDirections sortedPoints
testPoints = [(-1,1),(0,0),(1,-4), (-2,-1), (-2,-2), (-1,-1), (-3, -1), (-1,-3), (-1,-5), (-5,-3)]
sortedTP = sort testPoints

otherPoints = [(0,0),(0,3),(1,2),(1,1),(2,2),(3,3),(4,4),(3,1)]
sortedOP = sort otherPoints
-- need to make a get x and get y from directions

-- There are some changes I need to because this isn't quite the correct implementation
-- https://www.geeksforgeeks.org/dsa/convex-hull-algorithm/
grahamScan [] = listToDirections []
grahamScan (x:xs) = grahamScanSupport (x:xs) []
                     where 
                        grahamScanSupport (x:xs) [] = grahamScanSupport xs [x]
                        grahamScanSupport [] y = listToDirections y
                        grahamScanSupport (x:[]) y = listToDirections (x:y)
                        grahamScanSupport (x:z:[]) y 
                            | length y > 1 && snd x >=0 && snd z >= 0= listToDirections y
                            | otherwise =  listToDirections (x:(z:y)) --y represents the stack in this case
                        grahamScanSupport (x:xs) (y:ys)
                            | length (y:ys) > 2 && checkIfLeft calculateDirection (y) (ys!!0) (ys!!1) = grahamScanSupport xs (x:ys)
                            | length y > 1 && (snd y) >= 0 && (snd (ys!!0)) >= 0 && (snd (ys!!1) ) <=0 = grahamScanSupport xs (x:ys)
                            | otherwise = grahamScanSupport xs (x:(y:ys))