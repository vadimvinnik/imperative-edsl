import ImperativeEdsl

fibonacci n =
    call (
        load 0 #>
        poke "x" #>
        load 1 #>
        poke "y" #>
        load n #>
        poke "n" #>
        while (peek "n" #> dip1 (/= 0)) (
            merge2 (+) (peek "x") (peek "y") #>
            hiding ["t"] (
                poke "t" #>
                peek "y" #>
                poke "x" #>
                peek "t" #>
                poke "y"
            ) #>
            peek "n" #>
            dip1 pred #>
            poke "n"
        ) #>
        peek "x"
    )

fibonacciList n =
    call (
        load 0 #>
        poke "x" #>
        load 1 #>
        poke "y" #>
        load n #>
        poke "n" #>
        load [] #>
        while (peek "n" #> dip1 (/= 0)) (
            merge2 (\x xs -> xs ++ [x]) (
                merge2 (+) (peek "x") (peek "y") #>
                hiding ["t"] (
                    poke "t" #>
                    peek "y" #>
                    poke "x" #>
                    peek "t" #>
                    poke "y"
                ) #>
                peek "n" #>
                dip1 pred #>
                poke "n" #>
                peek "x"
            )
            (nop)
        )
    )

arrayIndex :: String -> Int -> String
arrayIndex s i = s ++ "[" ++ (show i) ++ "]"

toArray :: String -> Action String a [a] Int
toArray s (s0, xs) = let
    as = zipWith f xs [0..]
    f x i = poke2 (arrayIndex s i) x
  in (mergeN as #> load (length xs)) (s0, xs)

fromArray :: String -> Action String a Int [a]
fromArray s (s0, n) = let
    actions = map f [0 .. n-1]
    f i = peek (arrayIndex s i)
  in (mergeN actions) (s0, n)

arrayItemRef :: Ord k => String -> k -> Action k Int a String
arrayItemRef arrayName indexName = peek indexName #> dip1 (arrayIndex arrayName)

sort xs =
    call (
        load xs #>
        toArray "data" #>
        poke "n" #>
        poke2 "i" 0 #>
        while (merge2 (/=) (peek "i") (peek "n")) (
            peek "i" #>
            poke "k" #>
            peeki (arrayItemRef "data" "i") #>
            poke "m" #>
            peek "i" #>
            dip1 succ #>
            poke "j" #>

            while (merge2 (/=) (peek "j") (peek "n")) (
                peeki (arrayItemRef "data" "j") #>
                poke "x" #>
                branch (merge2 (<) (peek "x") (peek "m"))
                    (
                        peek "x" #>
                        poke "m" #>
                        peek "j" #>
                        poke "k"
                    )
                    nop #>
                peek "j" #>
                dip1 succ #>
                poke "j"
            ) #>

            peeki (arrayItemRef "data" "i") #>
            pokei (arrayItemRef "data" "k") #>
            peek "m" #>
            pokei (arrayItemRef "data" "i") #>

            peek "i" #>
            dip1 succ #>
            poke "i"
        ) #>

        peek "n" #>
        fromArray "data"
    )
