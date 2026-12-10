module MapDoublePayload where
data Tree a = Node a a (Tree a) (Tree a) | Empty

f :: (Int, Int) -> (Float, Float)
f (x, y) = ((intToFloat x) .*. 1.5, (intToFloat y) .*. 2.5)

gibbon_main = 
    let tr1 = Node 1 2 (Node 3 4 Empty Empty) (Node 5 6 Empty Empty)
        transformList = tlist [(Node, Node, f)]
        tr2 = gmap transformList tr1
        _ = printPacked tr1
        _ = printchar '\n'
        _ = printPacked tr2
    in ()