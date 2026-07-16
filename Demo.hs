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
