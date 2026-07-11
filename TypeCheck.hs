module TypeCheck (Type(..), initTypeMap, readType, showType) where

import Data.Char (digitToInt, intToDigit, ord, isDigit, isLower)
import Data.List (foldl1')
import Data.Map (Map, fromList)
import Data.Graph (Graph, Vertex, graphFromEdges)

data Type =
    Arrow (Type, Type)
    | Axiom Char
    | Polymorphic Int
    | Parametric (Char, [Type])

auxParseType :: Int -> Int -> String -> (Type, Int, String)
auxParseType _ _ "" = error "This is not a type"
auxParseType off maxord ('A':t) = (Arrow(a, b), mb, tb)
    where 
        (a, ma, ta) = auxParseType off maxord t
        (b, mb, tb) = auxParseType off ma ta
auxParseType off maxord (h:t) | isLower h = (Polymorphic id, max maxord id, t)
    where id = ord h - 96 + off
auxParseType off maxord (h:c:t) | isDigit h && h /= '0' = 
    (Parametric (c, fmap (\(a, _, _) -> a) seen), mi, ns)
    where 
        (_:seen) = take (digitToInt h + 1) 
            $ iterate (\(_, mt, st) -> auxParseType off mt st) (Axiom '_', maxord, t)
        (_, mi, ns) = last seen
auxParseType off maxord (h:t) = (Axiom h, maxord, t)

parseType :: Int -> String -> (Type, Int)
parseType n = (\(a, b, _) -> (a, b)) . (auxParseType 0 n)

parseTypes :: Int -> [String] -> [Type]
parseTypes _ [] = []
parseTypes off (s:t) = ty : (parseTypes next_off t)
    where (ty, next_off) = parseType off s

readType :: String -> Type
readType = fst . (parseType 0)

showType :: Type -> String
showType (Arrow (t1, t2)) = "A" ++ (showType t1) ++ (showType t2)
showType (Axiom c) = [c]
showType (Polymorphic n) = [intToDigit (n + 9)]
showType (Parametric (c, l)) = (intToDigit $ length l) : c : (foldl1' (++) $ fmap showType l)

initTypeMap :: String -> Map Char Type
initTypeMap s = fromList $ zip symbols types
    where
        l = lines s
        types = parseTypes 0 $ [t | (_:t) <- l]
        symbols = [h | (h:_) <- l]

-- Parenthesized expression
-- "ab(c(def)gh)ij" is SubExpr [Leaf "ab", SubExpr [Leaf "c", SubExpr [Leaf "def"], Leaf "gh"], Leaf "ij"]
data Expr = Leaf Char | SubExpr [Expr]

readExpr :: String -> Expr
readExpr = fst . auxReadExpr (SubExpr [])
    where 
        auxReadExpr acc (')' : t) = (acc, t)
        auxReadExpr (SubExpr l) ('(' : t) = (afterClosing, ta)
            where 
                (beforeClosing, tb) = auxReadExpr (SubExpr []) t
                (afterClosing, ta)  = auxReadExpr (SubExpr $ l ++ [beforeClosing]) tb
        auxReadExpr (SubExpr l) (h : t) = auxReadExpr (SubExpr $ l ++ [Leaf h]) t
        auxReadExpr acc "" = (acc, "")

type TypeGraph = (Graph, Vertex -> (Type, Int, Int), Int -> Maybe Vertex, Map (Vertex, Vertex) Char)

-- aaaaa faut tout changer
-- deja le truc est bcp trop gros faut encore + le decouper
-- et je pense qu'il vaut mieux faire ca avec 500 aux qu'avec des where pcq + habitué
-- il faut aussi stocker un Map Type Int pour associer un type à un "vertex" (qui est Int pas Vertex... )
-- pour que quand on croise 2 fois le meme type il le reconaisse
-- remplacer le "off" par ce map ..?
-- utiliser buildG au lieu de graphFromEdges, c'est bcp + simple
-- et gérer soi même les labels avec un Map Vertex Type et un Map (Vertex, Vertex) Char
graphFromExpr :: Int -> Map Char Type -> Expr -> (TypeGraph, Int)
graphFromExpr off types (Leaf c) = (graphFromEdges [[Axiom '_', 0, [off]], (types ! c, off, [])])
graphFromExpr off types e = (g, typeFromVertex, vertexFromInt, fromList labels)
    where
        (g, typeFromVertex, vertexFromInt) = graphFromEdges neighbours
        (neighbours, labels) = edgesFromExpr [] [] e
        
        edgesFromExpr v e (Leaf c) = 
        edgesFromExpr v e (SubExpr []) = (v, e)
        edgesFromExpr v e (SubExpr (h:t)) = 
