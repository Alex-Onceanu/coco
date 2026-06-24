import System.Environment

-- B = \f g x -> f (g x)
-- C = \f x y -> f y x
-- K = \x y -> x
-- W = \f x -> f x x

-- G = \f -> f getc
-- P = \x f -> putc x; f
-- E = \a b -> (a == b)
data Combinator = B | C | K | W | G | P | E

data Tree = Leaf Combinator | Symbol Char | Node (Tree, Tree)

readCombinator :: Char -> Combinator
readCombinator c = case c of
  'B' -> B ; 'C' -> C ; 'K' -> K ; 'W' -> W ; 'G' -> G ; 'P' -> P ; 'E' -> E

showCombinator :: Combinator -> Char
showCombinator c = case c of
  B -> 'B' ; C -> 'C' ; K -> 'K' ; W -> 'W' ; G -> 'G' ; P -> 'P' ; E -> 'E'

showTree :: Tree -> String
showTree (Leaf c) = [showCombinator c]
showTree (Symbol c) = '\\':[c]
showTree (Node (l, r)) = "`" ++ showTree l ++ showTree r

auxParse :: String -> Maybe (Tree, String)
auxParse ('\n' : t) = auxParse t
auxParse ('\\':h:t) = Just (Symbol h, t)
auxParse (h : t) | h `elem` "BCKWGPE" = Just (Leaf $ readCombinator h, t)
auxParse ('`' : t) =
  auxParse t
    >>= \(l, txtl) ->
      auxParse txtl
        >>= \(r, txtr) -> Just (Node (l, r), txtr)
auxParse (h : t) = Just (Symbol h, t)
auxParse [] = Nothing

parse :: String -> Maybe Tree
parse [] = Nothing
parse input = auxParse input >>= Just . fst

containsSymbol :: Tree -> Bool
containsSymbol (Symbol _) = True
containsSymbol (Leaf _) = False
containsSymbol (Node(l, r)) = containsSymbol l || containsSymbol r

reduceStep :: String -> Tree -> (Tree, Bool, String, String)
reduceStep input (Node (Node (Node (Leaf B, f), g), x)) =
  (Node (f, Node (g, x)), False, input, "")

reduceStep input (Node (Node (Node (Leaf C, f), x), y)) =
  (Node (Node (f, y), x), False, input, "")

reduceStep input (Node (Node (Leaf K, x), y)) =
  (x, False, input, "")

reduceStep input (Node (Node (Leaf W, f), x)) =
  (Node (Node (f, x), x), False, input, "")

reduceStep "" (Node (Leaf G, f)) =
  (Node(Leaf K, Node(Leaf C, Leaf K)), False, "", "")

-- reduceStep "" (Leaf G) =
--   (Symbol 'G', False, "", "")

reduceStep (h : t) (Node (Leaf G, f)) =
  (Node(f, Symbol h), False, t, "")

reduceStep input (Node(Node(Leaf E, Symbol a), Symbol b)) =
  (if a == b then Leaf K else Node(Leaf C, Leaf K), False, input, "")

reduceStep input (Node (Node (Leaf P, Symbol s), x)) =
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

-- _______________________________DEBUG______________________________________
-- reduceAux :: String -> String -> Tree -> (Tree, String)
-- reduceAux input output t =
--   if stable
--     then (reduced, output ++ showTree reduced ++ "\n")
--     else reduceAux next_input (output ++ showTree reduced ++ "\n") reduced
--   where
--     (reduced, stable, next_input, next_output) = reduceStep input t

-- reduce :: String -> Tree -> (Tree, String)
-- reduce s t = reduceAux s (showTree t ++ "\n") t
-- ___________________________________________________________________________


first :: (t -> a) -> (t, b) -> (a, b)
first f (a, b) = (f a, b)

interpret :: (String, String) -> (String, String)
interpret (source, input) = maybe ("Nothing :(", "") (first showTree . reduce input) (parse source) 

main :: IO ()
main = do
    which <- getArgs
    case which of
      (f_source:f_input:f_reduced:f_output:t) -> do
          source <- readFile f_source
          input <- readFile f_input
          let (reduced_str, out_str) = interpret (source, input) in do 
              writeFile f_reduced reduced_str 
              writeFile f_output out_str
      [] -> error "Wrong usage. This exe needs 4 filepaths as argv : source, input, reduced, output"

