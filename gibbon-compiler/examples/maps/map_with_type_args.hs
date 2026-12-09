module MapWithTypeArgs where
data Tree a = Node a (Tree a) (Tree a) | Empty

f :: Int -> Float
f x = (intToFloat x) .*. 1.5

gibbon_main = 
    let tr1 = Node 1 (Node 2 Empty Empty) (Node 3 Empty Empty)
        transformList = tlist [(Node, Node, f)]
        tr2 = gmap transformList tr1
        _ = printPacked tr1
        _ = printchar '\n'
        _ = printPacked tr2
    in ()