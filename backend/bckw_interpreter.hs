{-# LANGUAGE ForeignFunctionInterface #-}

import Data.List.Extra
import Data.List (find)
import Data.Maybe (fromJust)
import qualified Data.Map
import TypeCheck (typeCheck)

import Data.JSString (JSString, pack, unpack)
import qualified Data.JSString as JSS

-- B = \f g x -> f (g x)
-- C = \f x y -> f y x
-- K = \x y -> x
-- W = \f x -> f x x
data AST = B | C | K | W | Symbol Char | Node (AST, AST)

hsInterpret :: JSString -> JSString -> JSString -> JSString -> JSString -> JSString -> JSString
hsInterpret symbols develops factors steps types expr =
  pack $ interpret (unpack symbols) (unpack develops) (unpack factors) (unpack whenFires) (unpack types) (unpack expr)

interpret :: String -> String -> String -> String -> String -> String -> String
interpret symbols develops factors steps types expr = case typeCheck (symbolsList, lines types) expr of
  Nothing -> "Type error :("
  Just x -> interpretCocoOnce (fromJust $ find (/= '`') $ fst x) (fst x) ++ "," ++ (snd x)
  where
    symbolsList :: [Char]
    symbolsList = fmap (\(h:_) -> h) $ lines symbols

    whenFires :: Data.Map.Map Char Int
    whenFires = Data.Map.fromList $ zip symbolsList $ fmap read $ lines steps 

    inputMap :: [(Char, String)]
    inputMap = zip symbolsList $ lines develops

    developments :: [(String, String)]
    developments = fmap (\(a, b) -> ([a], b)) inputMap

    factorizations :: [(String, String)]
    factorizations = zip (fmap (:[]) symbolsList) $ lines factors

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

    readBCKW :: String -> AST
    readBCKW [] = error "readBCKW error : empty input"
    readBCKW input = fst $ parse input

    interpretBCKWOnce :: AST -> AST
    interpretBCKWOnce = fst . reduceStep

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

    interpretCocoOnce :: Char -> String -> String
    interpretCocoOnce leftmost = factorize . showBCKW . (interpretBCKWNTimes leftmost) . readBCKW . cocoToBCKW

    interpretBCKWNTimes :: Char -> AST -> AST
    interpretBCKWNTimes leftmost = ntimes (whenFires Data.Map.! leftmost) interpretBCKWOnce

    factorize :: String -> String
    factorize = (flip $ foldr (uncurry Data.List.Extra.replace)) factorizations

    developOnce :: Char -> String
    developOnce c = foldr (\(i, o) (h:t) -> if i == h then o else t) [c] inputMap

    cocoToBCKW :: String -> String
    cocoToBCKW = (flip $ foldr (uncurry Data.List.Extra.replace)) developments

    interpretCoco :: String -> String
    interpretCoco = factorize . showBCKW . interpretBCKW . readBCKW . cocoToBCKW

foreign export javascript "hsInterpret"
  hsInterpret :: JSString -> JSString -> JSString -> JSString -> JSString -> JSString -> JSString 
