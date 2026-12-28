safeHead :: [a] -> Maybe a

safeHead [] = Nothing
safeHead (x:xs) = Just x

safeTail :: [a] -> Maybe [a]
safeTail [] = Nothing
safeTail (x:xs) = Just xs

safeLast :: [a] -> Maybe a
safeLast [] = Nothing
safeLast (x:[]) = Just x
safeLast (x:xs) = safeLast xs
               
safeInit :: [a] -> Maybe [a]
safeInit [] = Nothing
safeInit (x:xs) = Just (x : safeInitSupport xs)

safeInit :: [a] -> Maybe [a]
safeInitSupport (x:[]) = []
safeInitSupport (x:xs) = x: safeInitSupport xs