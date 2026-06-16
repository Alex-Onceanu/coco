-- B = \f g x -> f (g x)
-- C = \f x y -> f y x
-- K = \x y -> x
-- W = \f x -> f x x

-- I = getc
-- O = \x f -> putc x; f
data Combinator = B | C | K | W | I | O

data Tree = Leaf Combinator | Symbol Char | Node (Tree, Tree)

showTree :: Tree -> String
showTree (Leaf c) = case c of
  B -> "B"
  C -> "C"
  K -> "K"
  W -> "W"
  I -> "I"
  O -> "O"
showTree (Symbol c) = [c]
showTree (Node (l, r)) = "`" ++ showTree l ++ showTree r

auxParse :: String -> Maybe (Tree, String)
auxParse ('B' : t) = Just (Leaf B, t)
auxParse ('C' : t) = Just (Leaf C, t)
auxParse ('K' : t) = Just (Leaf K, t)
auxParse ('W' : t) = Just (Leaf W, t)
auxParse ('I' : t) = Just (Leaf I, t)
auxParse ('O' : t) = Just (Leaf O, t)
auxParse ('`' : t) =
  auxParse t
    >>= \(l, txtl) ->
      auxParse txtl
        >>= \(r, txtr) -> Just (Node (l, r), txtr)
auxParse (h : t) = Just (Symbol h, t)
auxParse [] = Nothing

parse :: String -> Maybe Tree
parse [] = Nothing
parse input =
  auxParse input
    >>= \(parsed, _) ->
      if showTree parsed /= input
        then parse $ '`' : input
        else Just parsed

reduceStep :: String -> Tree -> (Tree, Bool, String, String)
reduceStep input (Node (Node (Node (Leaf B, f), g), x)) =
  (Node (f, Node (g, x)), False, input, "")
reduceStep input (Node (Node (Node (Leaf C, f), x), y)) =
  (Node (Node (f, y), x), False, input, "")
reduceStep input (Node (Node (Leaf K, x), y)) =
  (x, False, input, "")
reduceStep input (Node (Node (Leaf W, f), x)) =
  (Node (Node (f, x), x), False, input, "")
reduceStep (h : t) (Leaf I) =
  (Symbol h, False, t, "")
reduceStep input (Node (Node (Leaf O, Symbol s), x)) =
  (x, False, input, [s])
reduceStep input (Node (l, r))
  | not stable_left = (Node (left, r), False, in_left, out_left)
  | not stable_right = (Node (l, right), False, in_right, out_left ++ out_right)
  | otherwise = (Node (l, r), True, in_right, out_left ++ out_right)
  where
    (left, stable_left, in_left, out_left) = reduceStep input l
    (right, stable_right, in_right, out_right) = reduceStep in_left r
reduceStep input h =
  (h, True, input, "")

reduceAux :: String -> String -> Tree -> (Tree, String)
reduceAux input output t =
  if stable
    then (reduced, output ++ next_output)
    else reduceAux next_input (output ++ next_output) reduced
  where
    (reduced, stable, next_input, next_output) = reduceStep input t

reduce :: String -> Tree -> (Tree, String)
reduce = flip reduceAux ""

first :: (t -> a) -> (t, b) -> (a, b)
first f (a, b) = (f a, b)

main :: IO ()
main = do
  source <- readFile "main.bckw"
  input <- readFile "main.in"
  let (reduced_str, out_str) = maybe ("", "") (first showTree . reduce input) $ parse source in do
    writeFile "reduced.bckw" reduced_str
    writeFile "main.out" out_str
