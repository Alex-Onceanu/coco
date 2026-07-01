import Data.List.Utils

-- B = \f g x -> f (g x)
-- C = \f x y -> f y x
-- K = \x y -> x
-- W = \f x -> f x x
data AST = B | C | K | W | Symbol Char | Node (AST, AST)

----------------------------------- aux functions ----------------------------------

reduceStep :: AST -> (AST, Bool)
reduceStep (Node (Node (Node (B, f), g), x)) = (Node (f, Node (g, x)), False)
reduceStep (Node (Node (Node (C, f), x), y)) = (Node (Node (f, y), x), False)
reduceStep (Node (Node (K, x), y)) = (x, False)
reduceStep (Node (Node (W, f), x)) = (Node (Node (f, x), x), False)

reduceStep (Node (l, r))
  | not stable_left = (Node (left, r), False)
  | not stable_right = (Node (l, right), False)
  | otherwise = (Node (l, r), True)
  where
    (left, stable_left) = reduceStep l
    (right, stable_right) = reduceStep r

reduceStep h = (h, True)

parse :: String -> (AST, String)
parse ('\n' : t) = parse t
parse ('\\':h:t) = (Symbol h, t)
parse ('B' : t) = (B, t)
parse ('C' : t) = (C, t)
parse ('K' : t) = (K, t)
parse ('W' : t) = (W, t)
parse ('`' : t) = (Node(l, r), txtr)
  where 
    (r, txtr) = parse txtl
    (l, txtl) = parse t
parse (h : t) = (Symbol h, t)
parse [] = error "Too many backquotes !"

------------------------------------- private --------------------------------------

-- to generate inputMap : 
-- main = do
--  str <- readFile "input_map.txt"
--  print $ fmap (\(h:t) -> (h, t)) $ lines str

inputMap :: [(Char, String)]
inputMap = [('I',"`WK"),('S',"``B`BW``BBC"),('U',"`WI"),('Y',"``BU``CBU"),(';',"`CK"),('&',"``CC;"),('|',"``CIK"),('^',"`SB"),('+',"``C`BI^"),('V',"``C``BC``B`BC``C``BC``B`BB``CB``B`B`CI`CIKI"),('%',"``C``CI`K;K"),('-',"`C``C`BIV"),('=',"``B`B%-"),(':',"``BS``B`BB`CI"),('L',"``BC``C``BC``B`CI``B`B`CBCI"),('?',"``C``CI`K`K`CKK"),('@',"``B`C`B``CI;`B:"),('#',"``C``BC``B`CI``C``BC``B`BS``C``BS`BB:I;"),(',',"``BC`CI"),('<',"``CIK"),('>',"``CI;")]

developments :: [(String, String)]
developments = fmap (\(a, b) -> ([a], b)) inputMap

factorizations :: [(String, String)]
factorizations = [("``C``CI","``,"),("`W``B`C``BB``CI","``:"),("`W``B`CB","`^"),("`CK",";"),("``BU``CBU","Y"),("`WI","U"),("``B`BW``BBC","S"),("`WK","I")]

cocoToBCKW :: String -> String
cocoToBCKW = (flip $ foldr (uncurry Data.List.Utils.replace)) developments

readBCKW :: String -> AST
readBCKW [] = error "readBCKW error : empty input"
readBCKW input = fst $ parse input

interpretBCKW :: AST -> AST
interpretBCKW t = if stable then reduced else interpretBCKW reduced
  where (reduced, stable) = reduceStep t

showBCKW :: AST -> String
showBCKW B = "B"
showBCKW C = "C"
showBCKW K = "K"
showBCKW W = "W"
showBCKW (Symbol c) = '\\':[c]
showBCKW (Node (l, r)) = "`" ++ showBCKW l ++ showBCKW r

------------------------------------- public -----------------------------------------

factorize :: String -> String
factorize = (flip $ foldr (uncurry Data.List.Utils.replace)) factorizations

developOnce :: Char -> String
developOnce c = foldr (\(i, o) (h:t) -> if i == h then o else t) [c] inputMap

-- interpretCocoOnce :: String -> String
-- interpretCocoOnce = 

interpretCoco :: String -> String
interpretCoco = factorize . showBCKW . interpretBCKW . readBCKW . cocoToBCKW
