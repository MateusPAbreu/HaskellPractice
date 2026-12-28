
myConcat [] = []
myConcat (x:[]) = x
myConcat (x:xs) = x ++ (myConcat xs)

myReverse :: [a] -> [a]
myReverse [] = []
myReverse (x:xs) = (myReverse xs) ++ [x]