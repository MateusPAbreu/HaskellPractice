data List a = Cons a (List a)
            | Nil
             deriving (Show)

a = Cons 1 Nil

fromList (Cons x (a)) = [x] ++ fromList a
fromList Nil = []

data Tree a = Node a (Maybe (Tree a)) (Maybe (Tree a))    
        deriving (Show)

-- fromList (Cons a) (List as) = [a] ++ fromList (List as)