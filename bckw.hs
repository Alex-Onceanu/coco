data Combinator = B | C | K | W

data Tree = Leaf Combinator | Symbol Char | Node (Tree, Tree)

showTree :: Tree -> String
showTree (Leaf c) = case c of
    B -> "B"
    C -> "C"
    K -> "K"
    W -> "W"
showTree (Symbol c) = [c]
showTree (Node (l, r)) = "`" ++ showTree l ++ showTree r

auxParse :: [Char] -> (Tree, [Char])
auxParse ('B':t) = (Leaf B, t)
auxParse ('C':t) = (Leaf C, t)
auxParse ('K':t) = (Leaf K, t)
auxParse ('W':t) = (Leaf W, t)
auxParse ('`':t) = (Node (l, r), txtr)
    where (l, txtl) = auxParse t
          (r, txtr) = auxParse txtl
auxParse (h:t) = (Symbol h, t)
auxParse _ = error "Too many backquotes !"

parse :: [Char] -> Tree
parse = fst . auxParse

shallowReduce :: Tree -> (Tree, Bool)
shallowReduce (Node(Node(Node(Leaf B, f), g), x)) = (Node(f, Node(g, x)), False)
shallowReduce (Node(Node(Node(Leaf C, f), x), y)) = (Node(Node(f, y), x), False)
shallowReduce (Node(Node(Leaf K, x), y)) = (x, False)
shallowReduce (Node(Node(Leaf W, f), x)) = (Node(Node(f, x), x), False)
shallowReduce h = (h, True)
 
reduceOnce :: Tree -> (Tree, Bool)
reduceOnce (Node(l, r))
  | not stable_root = (root, False)
  | not stable_left = (Node (left, r), False)
  | not stable_right = (Node (l, right), False)
  | otherwise = (Node(l, r), True) 
  where
    (root, stable_root) = shallowReduce $ Node(l, r)
    (left, stable_left) = reduceOnce l
    (right, stable_right) = reduceOnce r
reduceOnce h = (h, True)

reduce :: Tree -> Tree
reduce t = if stable then reduced else reduce reduced
    where (reduced, stable) = reduceOnce t

main :: IO ()
main = do
    input <- readFile "main.bckw"
    let parsed = parse input in 
        if showTree parsed /= input then error "Too few backquotes !"
        else print $ showTree $ reduce parsed
