import Data.List.Utils
import qualified Data.Map

-- B = \f g x -> f (g x)
-- C = \f x y -> f y x
-- K = \x y -> x
-- W = \f x -> f x x
data AST = B | C | K | W | Symbol Char | Node (AST, AST)

-- Parenthesized expression
-- "ab(c(def)gh)ij" is SubExpr [Leaf "ab", SubExpr [Leaf "c", SubExpr [Leaf "def"], Leaf "gh"], Leaf "ij"]
data StringTree = Leaf Char | SubExpr [StringTree]

-------------------------------------------- data ----------------------------------

-- to generate inputMap (cf io_map.hs) : 
-- main = do
--  str <- readFile "input_map.txt"
--  print $ fmap (\(h:t) -> (h, t)) $ lines str

inputMap :: [(Char, String)]
inputMap = [('I',"`WK"),('S',"``B`BW``BBC"),('U',"`WI"),('Y',"``BU``CBU"),(';',"`CK"),('&',"``CC;"),('|',"``CIK"),('^',"`SB"),('+',"``C`BI^"),('V',"``C``BC``B`BC``C``BC``B`BB``CB``B`B`CI`CIKI"),('%',"``C``CI`K;K"),('-',"`C``C`BIV"),('=',"``B`B%-"),(':',"``BS``B`BB`CI"),('L',"``BC``C``BC``B`CI``B`B`CBCI"),('?',"``C``CI`K`K`CKK"),('@',"``B`C`B``CI;`B:"),('#',"``C``BC``B`CI``C``BC``B`BS``C``BS`BB:I;"),(',',"``BC`CI"),('<',"``CIK"),('>',"``CI;")]

developments :: [(String, String)]
developments = fmap (\(a, b) -> ([a], b)) inputMap

factorizations :: [(String, String)]
factorizations = [("`C``CI","`,"),("``BS``B`BB`CI",":"),("`W``B`C``BB``CI","``:"),("`W``B`CB","`^"),("`CK",";"),("`U```CBU","`Y"),("`WI","U"),("``B`BW``BBC","S"),("`WK","I")]

-- hardcode the number of steps for a symbol to become "readable" / re-factorizable
-- should find a better way of doing this... also it's certainly wrong for some of the complex symbols.
-- found these numbers using
-- debugn :: Int -> String -> String 
-- debugn n s = factorize $ showBCKW $ ntimes n interpretBCKWOnce $ readBCKW (cocoToBCKW s)

whenFires :: Char -> Int
whenFires c = case c of
  'B' -> 1 ; 'C' -> 1 ; 'K' -> 1 ; 'W' -> 1 ; 'I' -> 2 ; 'S' -> 6 ; 'U' -> 3 ; 'Y' -> 6 ; ';' -> 2 ; '&' -> 2 ; '|' -> 3 ; '^' -> 3 ; '+' -> 6 ; 'V' -> 7 ; '%' -> 4 ; '-' -> 5 ; '=' -> 11 ; ':' -> 13 ; 'L' -> 19 ; '?' -> 19 ; ',' -> 1 ; '<' -> 9 ; '>' -> 11 ; '@' -> 25 ; '#' -> 43 ; _ -> 0

----------------------------------- aux functions ----------------------------------

ntimes :: Int -> (a -> a) -> a -> a
ntimes n f x = if n <= 0 then x else f (ntimes (n - 1) f x)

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


auxParseParenthesis :: StringTree -> String -> (StringTree, String)
auxParseParenthesis acc (')' : t) = (acc, t)
auxParseParenthesis (SubExpr l) ('(' : t) = (afterClosing, ta)
  where 
    (beforeClosing, tb) = auxParseParenthesis (SubExpr []) t
    (afterClosing, ta)  = auxParseParenthesis (SubExpr $ l ++ [beforeClosing]) tb
auxParseParenthesis (SubExpr l) (h : t) = auxParseParenthesis (SubExpr $ l ++ [Leaf h]) t
auxParseParenthesis acc "" = (acc, "")

------------------------------------- private --------------------------------------

cocoToBCKW :: String -> String
cocoToBCKW = (flip $ foldr (uncurry Data.List.Utils.replace)) developments

readBCKW :: String -> AST
readBCKW [] = error "readBCKW error : empty input"
readBCKW input = fst $ parse input

interpretBCKWOnce :: AST -> AST
interpretBCKWOnce = fst . reduceStep

interpretBCKWNTimes :: Char -> AST -> AST
interpretBCKWNTimes leftmost = ntimes (whenFires leftmost) interpretBCKWOnce

interpretBCKW :: AST -> AST
interpretBCKW t = if stable then reduced else interpretBCKW reduced
  where (reduced, stable) = reduceStep t

showBCKW :: AST -> String
showBCKW B = "B"
showBCKW C = "C"
showBCKW K = "K"
showBCKW W = "W"
showBCKW (Symbol c) = [c]
showBCKW (Node (l, r)) = "`" ++ showBCKW l ++ showBCKW r

parseParenthesis :: String -> StringTree
parseParenthesis = fst . auxParseParenthesis (SubExpr [])

------------------------------------- public -----------------------------------------

factorize :: String -> String
factorize = (flip $ foldr (uncurry Data.List.Utils.replace)) factorizations

developOnce :: Char -> String
developOnce c = foldr (\(i, o) (h:t) -> if i == h then o else t) [c] inputMap

interpretCocoOnce :: Char -> String -> String
interpretCocoOnce leftmost = factorize . showBCKW . (interpretBCKWNTimes leftmost) . readBCKW . cocoToBCKW

interpretCoco :: String -> String
interpretCoco = factorize . showBCKW . interpretBCKW . readBCKW . cocoToBCKW


typeCheck :: String -> String
typeCheck "" = ""
typeCheck (h:t) = 



main = print $ interpretCoco "```Y`:2K_"