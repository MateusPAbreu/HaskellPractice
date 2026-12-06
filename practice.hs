add a b = a+b

multiply a b = a*b

primaries n x = support n [] x

support n x (y:ys) = if n == 0 || null ys 
                    then x
                    else support (n-1) (x ++ [y]) ys