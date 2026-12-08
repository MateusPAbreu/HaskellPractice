data List a = Cons a (List a)
            | Nil
             deriving (Show)

a = Cons 1 Nil

fromList (Cons x (a)) = [x] ++ fromList a
fromList Nil = []



-- fromList (Cons a) (List as) = [a] ++ fromList (List as)