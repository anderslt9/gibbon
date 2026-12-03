module SimpleMap where
data TreeA = NodeA Int TreeA TreeA | EmptyA
data TreeB = NodeB Float TreeB TreeB | EmptyB

f :: Int -> Float
f x = (intToFloat x) .*. 1.5

gibbon_main = 
    let tr1 = NodeA 1 (NodeA 2 EmptyA EmptyA) (NodeA 3 EmptyA EmptyA)
        transformList = tlist [(NodeA, NodeB, f)]
        tr2 = gmap transformList tr1
        _ = printPacked tr1
        _ = printchar '\n'
        _ = printPacked tr2
    in ()