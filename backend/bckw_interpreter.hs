{-# LANGUAGE JavaScriptFFI #-}

module Main where

import GHC.JS.Foreign.Callback (syncCallback1', Callback)
import GHC.JS.Prim (JSVal, fromJSString, toJSString)

import Data.List (find, stripPrefix, isPrefixOf)
import Data.Maybe (fromJust)
import qualified Data.Map
import TypeCheck (typeCheck)

foreign import javascript "((cb) => { window.processWithHaskell = cb; })"
  registerFunction :: Callback (JSVal -> IO JSVal) -> IO ()

foreign import javascript "(() => { window.dispatchEvent(new CustomEvent('HaskellReady')); })"
  notifyReady :: IO ()

-- B = \f g x -> f (g x)
-- C = \f x y -> f y x
-- K = \x y -> x
-- W = \f x -> f x x
data AST = B | C | K | W | Symbol Char | Node (AST, AST)

splitOnChar :: Char -> String -> [String]
splitOnChar sep s = let (h, t) = break (== sep) s in 
    case t of 
        "" -> [h]
        _ : sNext -> h : (splitOnChar sep sNext)

replace :: String -> String -> String -> String
replace [] to xs = go xs
    where go [] = to
          go (x:xs) = to ++ x : go xs
replace from to xs | Just xs <- stripPrefix from xs = to ++ replace from to xs
replace from to [] = []
replace from to (x:xs) = x : (replace from to xs)

interpret :: String -> String
interpret inpp =
  case typeCheck (symbolsList, lines types) expr of
  Nothing -> "Type error :("
  Just x -> interpretCocoOnce (firstToFire $ fst x) (fst x) ++ "," ++ (snd x)
  where
    symbols:develops:factors:steps:types:expr:_ = splitOnChar '|' inpp

    findSub :: ([a] -> Bool) -> [a] -> Maybe [a]
    findSub _ [] = Nothing
    findSub f (h:t) = if f (h:t) then Just (h:t) else findSub f t

    firstToFire :: String -> Int
    firstToFire s = case findSub (\l' -> any (flip isPrefixOf l') arities) s of
      Nothing -> error $ show $ (arities, s)
      Just s' -> error $ show $ whenFires Data.Map.! (fromJust $ find (/= '`') s')

    arities :: [String]
    arities = fmap (\((a, b), c) -> (take (arity c) $ repeat '`') ++ [a]) 
      $ filter (\((a, b), _) -> [a] /= b) $ zip inputMap (lines types)
      where
        arity :: String -> Int
        arity ('A' : t) = 1 + (arity $ skip t)
        arity _ = 0

        skip :: String -> String
        skip ('A' : t) = skip $ skip t
        skip (_ : t) = t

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

    interpretCocoOnce :: Int -> String -> String
    interpretCocoOnce leftmost = factorize . showBCKW . (interpretBCKWNTimes leftmost) . readBCKW . cocoToBCKW

    interpretBCKWNTimes :: Int -> AST -> AST
    interpretBCKWNTimes leftmost = ntimes leftmost interpretBCKWOnce

    factorize :: String -> String
    factorize = (flip $ foldr (uncurry replace)) factorizations

    developOnce :: Char -> String
    developOnce c = foldr (\(i, o) (h:t) -> if i == h then o else t) [c] inputMap

    cocoToBCKW :: String -> String
    cocoToBCKW = (flip $ foldr (uncurry replace)) developments

    interpretCoco :: String -> String
    interpretCoco = factorize . showBCKW . interpretBCKW . readBCKW . cocoToBCKW

haskellProcessor :: JSVal -> IO JSVal
haskellProcessor inputVal = do
  let inputStr = fromJSString inputVal
  let transformed = interpret inputStr
  return (toJSString transformed)

main :: IO ()
main = do
  cb <- syncCallback1' haskellProcessor
  registerFunction cb

  notifyReady
  putStrLn "Coco backend initialized."

