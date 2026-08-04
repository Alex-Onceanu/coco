module TypeCheck (typeCheck) where

import Data.Char (digitToInt, intToDigit, ord, isDigit, isLower)
import Data.List (foldl1', groupBy, group, sort, sortOn, partition)
import Data.Either (lefts, rights)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Graph (Graph, buildG)
import Data.Array ((!))
import Data.Maybe (isJust, isNothing, fromJust)

data Type =
    Arrow (Type, Type)
    | Axiom Char
    | Polymorphic Int
    | Parametric (Char, [Type])
    deriving (Eq, Ord, Show)

showType :: Type -> String
showType (Arrow (t1, t2)) = "A" ++ (showType t1) ++ (showType t2)
showType (Axiom c) = [c]
showType (Polymorphic n) = [intToDigit (n + 9)]
showType (Parametric (c, l)) = (intToDigit $ length l) : c : (foldl1' (++) $ fmap showType l)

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

initTypeMap :: ([Char], [String]) -> Map.Map Char Type
initTypeMap (symbols, types) = Map.fromList $ zip symbols $ parseTypes 0 types

-- Parenthesized expression
-- "ab(c(def)gh)ij" is SubExpr [Leaf "ab", SubExpr [Leaf "c", SubExpr [Leaf "def"], Leaf "gh"], Leaf "ij"]
data Expr a = Leaf a | SubExpr [Expr a]
    deriving (Eq, Ord, Show)

readExpr :: String -> Expr Char
readExpr = fst . auxReadExpr (SubExpr [])
    where 
        auxReadExpr acc (')' : t) = (acc, t)
        auxReadExpr (SubExpr l) ('(' : t) = (afterClosing, ta)
            where 
                (beforeClosing, tb) = auxReadExpr (SubExpr []) t
                (afterClosing, ta)  = auxReadExpr (SubExpr $ l ++ [beforeClosing]) tb
        auxReadExpr (SubExpr l) (h : t) = auxReadExpr (SubExpr $ l ++ [Leaf h]) t
        auxReadExpr acc "" = (acc, "")

exprToBinaryTree :: Expr Char -> String
exprToBinaryTree (Leaf x) = [x]
exprToBinaryTree (SubExpr l) = take (length l - 1) (repeat '`') ++ (foldr (++) "" $ fmap exprToBinaryTree l)

eqSnd :: Eq a => Eq b => (a, b) -> (a, b) -> Bool
eqSnd (_, x) (_, y) = x == y

-- first two inputs are in the same basis, third is not
unify :: Type -> Type -> Type -> Maybe Type
unify tar au bu = unifMap (Map.fromList []) a' b' >>= (\t -> Just $ polyToLocal $ replacePoly t tar')
    where 
        (tar', a', b') = polyToGlobal tar au bu

        polyToGlobal :: Type -> Type -> Type -> (Type, Type, Type)
        polyToGlobal x y z = (x, y, addToAll z $ max (foldPoly max 0 x) (foldPoly max 0 y))

        polyToLocal :: Type -> Type
        polyToLocal t = (\(a, _, _) -> a) $ aux 1 (Map.fromList []) t
            where 
                aux n m (Polymorphic a) | Map.member a m = (Polymorphic (m Map.! a), n, m)
                aux n m (Polymorphic a) = (Polymorphic n, n + 1, Map.insert a n m)
                aux n m (Arrow (inp, out)) = (Arrow(inp', out'), n'', m'')
                    where 
                        (inp', n', m') = aux n m inp
                        (out', n'', m'') = aux n' m' out
                aux n m t = (t, n, m)

        foldPoly :: (Int -> Int -> Int) -> Int -> Type -> Int
        foldPoly f e (Polymorphic a) = a
        foldPoly f e (Arrow (inp, out)) = f (foldPoly f e inp) (foldPoly f e out)
        foldPoly f e t = e

        addToAll :: Type -> Int -> Type
        addToAll (Polymorphic a) n = Polymorphic (a + n)
        addToAll (Arrow (inp, out)) n = Arrow(addToAll inp n, addToAll out n)
        addToAll t n = t

        replacePoly :: Map.Map Int Type -> Type -> Type
        replacePoly it (Polymorphic a) | Map.member a it = it Map.! a
        replacePoly it (Arrow (inp, out)) = Arrow(replacePoly it inp, replacePoly it out)
        replacePoly it t = t

        unifMap :: (Map.Map Int Type) -> Type -> Type -> Maybe (Map.Map Int Type)
        unifMap r (Axiom a) (Axiom b) | a == b = Just r
        unifMap r (Parametric a) (Parametric b) | a == b = Just r 
        unifMap r (Polymorphic a) (Polymorphic b) | a == b = Just r
        unifMap r (Arrow (a1, a2)) (Arrow (b1, b2)) = unifMap r a1 b1 >>= (\p -> unifMap p a2 b2)
        unifMap r (Polymorphic a) b | Map.member a r = 
            if isJust $ unifMap Map.empty (r Map.! a) b then Just r else Nothing
        unifMap r (Polymorphic a) b = Just (Map.insert a b r)
        unifMap r b (Polymorphic a) = Just r
        unifMap _ _ _ = Nothing

appsGraph :: [Type] -> (Graph, Map.Map Int Type, Map.Map (Int, Int) [Int], Map.Map Type Int)
appsGraph x = (buildG b ef, Map.fromList vf, Map.fromList wf, tif)
    where
        (ef, vf, wf, tif) = aux off0 e0 v0 w0 ti0 ignore0 pt0
        b = (0, maximum $ fmap fst vf)
        off0 = maxDepth + 1
        v0 = fmap (\(h:_) -> h) g0
        e0 = zip [0,0..] $ fmap (fst . (\(h:_) -> h)) g0
        w0 = zip e0 $ fmap (fmap fst) g0
        pt0 = fmap (\(h:t) -> (fmap fst (h:t), snd h)) $ g0
        g0 = groupBy eqSnd $ sortOn snd $ zip [1..] x
        ti0 = Map.fromList $ fmap (\(a, b) -> (b, a)) v0
        ignore0 = Map.fromList $ [(idi, (1, Set.singleton idi)) | (idi, _) <- v0]
        maxDepth = length x
        
        aux :: Int -> [(Int, Int)] -> [(Int, Type)] -> [((Int, Int), [Int])] -> Map.Map Type Int -> Map.Map Int (Int, Set.Set Int) -> [([Int], Type)] 
            -> ([(Int, Int)], [(Int, Type)], [((Int, Int), [Int])], Map.Map Type Int)
        aux off1 e v w ti ignore pt1 = 
            case step off1 pt1 v of
                (_, [], [], [], _) -> (e, v, w, ti)
                (off', e', v', w', ignore') -> aux off' (e ++ e') (v ++ v') (w ++ w') ti' ignore' (pt' ++ pt1) 
                    where
                        ti' = Map.union ti $ Map.fromList $ fmap (\(a, b) -> (b, a)) v'
                        pt' = fmap (\(i, ty) -> ([i], ty)) v'
            where
                step :: Int -> [([Int], Type)] -> [(Int, Type)] -> 
                    (Int, [(Int, Int)], [(Int, Type)], [((Int, Int), [Int])], Map.Map Int (Int, Set.Set Int))

                step off pt [] = (off, [], [], [], ignore)
                step off pt ((currId, Arrow(inp, out)) : todo) =
                    case unifiable of
                        [] -> step off pt todo
                        l -> (off + nbNew, newE, newV, zip newE idss, ignWAdd)
                            where
                                currDepth = fst $ ignore Map.! currId
                                newV = zip [off..] addedTypes
                                newE1 = take nbNew $ zip (repeat currId) [off..]
                                newE2 = zip (repeat currId) oldTargets
                                newE = newE1 ++ newE2
                                oldTargets = fmap (ti Map.!) oldTypes
                                ignWAdd = Map.union ign' $ Map.fromList $ zip newIds 
                                        $ zip (fmap ((currDepth +).minimum.(fmap $ fst.(ignore Map.!).repr)) addedIdss) 
                                        $ fmap Set.singleton newIds
                                newIds = fmap fst newV
                                ign' = Map.update (\(de, se) -> Just $ (de,
                                    Set.union se $ Set.fromList $ fmap fst newV ++ concat idss)) currId ignore
                                nbNew = length addedTypes
                                ((_, oldTypes), (addedIdss, addedTypes)) = (unzip oldl', unzip newl')
                                (oldl', newl') = partition ((flip Map.member ti) . snd) l'
                                (idss, _) = unzip l'
                                l' = fmap (\(a, b) -> (concat a, b)) 
                                    $ fmap (\(h:t) -> (fmap fst (h:t), snd h)) 
                                    $ groupBy eqSnd 
                                    $ sortOn snd l
                        where
                            unifiable = filter (not . null . fst) [(filter (isLegal . repr) i, t) 
                                | (i, Just t) <- fmap (\(i', t') -> (i', unify out inp t')) pt]
                            isLegal j = ((fst $ ignore Map.! currId) + (fst $ ignore Map.! j) <= maxDepth) 
                                        && (not $ Set.member j (snd $ ignore Map.! currId))
                            repr j = if Map.member j ignore then j else ti Map.! (x !! (j - 1))

                step off pt (_:todo) = step off pt todo

stableVertexToPath :: Int -> Graph -> Map.Map Int Type -> Map.Map (Int, Int) [Int] -> Map.Map Int [Expr Int]
stableVertexToPath lx g v w = developUntilStable lx $ removeDuplicates $ vertexToPath g v w 
    where
        allPaths :: Set.Set Int -> Graph -> Map.Map (Int, Int) [Int] -> Int -> Int -> [[Int]]
        allPaths _ _ _ src tar | tar == src = [[]]
        allPaths seen g w src tar = concat 
            $ fmap (\n -> couples (w Map.! (src, n)) 
            $ allPaths (Set.insert src seen) g w n tar) 
            $ filter (not . (flip Set.member seen))
            $ g ! src
            where 
                couples :: [Int] -> [[Int]] -> [[Int]]
                couples a b = [i:j | i <- a, j <- b]

        vertexToPath :: Graph -> Map.Map Int Type -> Map.Map (Int, Int) [Int] -> Map.Map Int [Expr Int]
        vertexToPath g v w = Map.fromList 
            $ zip nodes 
            $ fmap (
                (fmap $ \l -> SubExpr (fmap (Leaf) l)) 
                . (allPaths (Set.singleton 0) g w 0)) nodes
            where nodes = fmap fst $ Map.toList v 

        developVertexToPath :: Int -> Map.Map Int [Expr Int] -> Map.Map Int [Expr Int]
        developVertexToPath thresh m = Map.map (concat . (fmap intercalateAll)) m
            where
                intercalateAll :: Expr Int -> [Expr Int]
                intercalateAll (Leaf x) | x > thresh = m Map.! x 
                intercalateAll (Leaf x) = [Leaf x]
                intercalateAll (SubExpr l) = fmap (SubExpr) $ sequence $ fmap intercalateAll l

        developUntilStable :: Int -> Map.Map Int [Expr Int] -> Map.Map Int [Expr Int]
        developUntilStable thresh m = if m == m' then m else developUntilStable thresh m'
            where
                m' = removeDuplicates $ developVertexToPath thresh m

        removeDuplicates :: Map.Map Int [Expr Int] -> Map.Map Int [Expr Int]
        removeDuplicates = Map.map (filter (fst . (distinct Set.empty)))
            where
                distinct :: Set.Set Int -> Expr Int -> (Bool, Set.Set Int)
                distinct seen (Leaf x) = (not $ Set.member x seen, Set.insert x seen)
                distinct seen (SubExpr []) = (True, seen)
                distinct seen (SubExpr (h:t)) = (nb && nb', ns')
                    where 
                        (nb, ns) = distinct seen h
                        (nb', ns') = distinct ns (SubExpr t)

flattenExpr :: Expr a -> [a]
flattenExpr (Leaf x) = [x]
flattenExpr (SubExpr l) = concatMap flattenExpr l

allValidPaths :: Int -> Graph -> Map.Map (Int, Int) [Int] -> Map.Map Int [Expr Int] -> [([Expr Int], Int)]
allValidPaths lx g w vp = fmap (\(a, b) -> (reverse a, b)) $ auxPath Set.empty [] 0
    where
        auxPath :: Set.Set Int -> [Expr Int] -> Int -> [([Expr Int], Int)]
        auxPath used acc src | length used == lx = [(acc, src)]
        auxPath used acc src = 
            concatMap (\(next, labels) ->
                concatMap (\lab -> 
                    auxPath (Set.union used $ Set.fromList $ flattenExpr lab) (lab : acc) next) labels)
            $ filter (not . null . snd)
            $ fmap (\x -> (x, legalPaths x)) 
            $ g ! src
            where
                legalPaths :: Int -> [Expr Int]
                legalPaths n = filter (Set.null . Set.intersection used . Set.fromList . flattenExpr) 
                    $ concat $ fmap (vp Map.!) $ w Map.! (src, n)

fullPath :: Int -> Graph -> Map.Map (Int, Int) [Int] -> Map.Map Int [Expr Int] -> [[Int]] -> Either ([Expr Int], [Expr Int]) ([Expr Int], Int)
fullPath lx g w vp prio0 =
    case groupBy (\x y -> fst x == fst y) 
        $ sortOn fst 
        $ fmap (\x -> (nbErrs prio0 (flattenExpr $ SubExpr $ fst x), x)) 
        $ Set.toList 
        $ Set.fromList l of

        [] -> error "No valid path :("
        ([h]:_) -> Right $ snd h
        (th:_) -> either Left (Right . snd) $ disambiguate th
    where 
        l = allValidPaths lx g w vp

        nbErrs :: [[Int]] -> [Int] -> Int
        nbErrs _ [] = 0
        nbErrs (lh:lt) (h:t) = (if h `elem` lh then 0 else 1) 
            + (nbErrs (filter (not . null) $ fmap (filter (/= h)) (lh:lt)) t)

        disambiguate :: [(Int, ([Expr Int], Int))] -> Either ([Expr Int], [Expr Int]) (Int, ([Expr Int], Int))
        disambiguate [x] = Right x
        disambiguate ((e1, (h1, d1)) : (e2, (h2, d2)) : t) =
            if e1 /= e2 then Right (e1, (h1, d1))
            else if h1 == h2 || areEquivalent h1 h2 then disambiguate $ (e2, (h2, d2)) : t
            else Left (h1, h2)

        areEquivalent :: [Expr Int] -> [Expr Int] -> Bool
        areEquivalent [SubExpr l] x = rightAssoc (reverse x) (SubExpr l)
        areEquivalent x [SubExpr l] = rightAssoc (reverse x) (SubExpr l)
        areEquivalent _ _ = False

        rightAssoc :: [Expr Int] -> Expr Int -> Bool
        rightAssoc [SubExpr [h1], SubExpr [h2]] (SubExpr [h1', h2']) = h1 == h1' && h2 == h2'
        rightAssoc ((SubExpr [h]) : t) (SubExpr (he : [te])) = (h == he) && rightAssoc t te
        rightAssoc _ _ = False

-- fullPath :: Int -> Graph -> Map.Map (Int, Int) [Int] -> Map.Map Int [Expr Int] -> [[Int]] -> Either ([Expr Int], [Expr Int]) ([Expr Int], Int)
-- fullPath lx g w vp prio0 =
--     case auxPath 0 Set.empty prio0 [] 0 of
--         Left (er1, er2) -> Left (reverse er1, reverse er2)
--         Right (a, b, c) -> error $ show c --Right (reverse a, b)
--     where
--         auxPath :: Int -> Set.Set Int -> [[Int]] -> [Expr Int] -> Int -> Either ([Expr Int], [Expr Int]) ([Expr Int], Int, Int)
--         auxPath err used prio acc src | length used == lx = Right (acc, src, err)
--         auxPath err used prio acc src = leftMost 
--             $ fmap (fmap (\((next, label), err') -> 
--                         auxPath (err + err') 
--                                 (Set.union used $ Set.fromList $ flattenExpr label) 
--                                 (dropll (lengthExpr label) prio)
--                                 (label : acc)
--                                 next)) 
--             $ sortPrio prio
--             $ concat 
--             $ fmap (\(i, ll) -> zip (repeat i) ll) 
--             $ zip (g ! src) 
--             $ fmap legalPaths 
--             $ g ! src
--             where
--                 legalPaths :: Int -> [Expr Int]
--                 legalPaths n = filter (Set.null . Set.intersection used . Set.fromList . flattenExpr) 
--                     $ concat $ fmap (vp Map.!) $ w Map.! (src, n)

--         dropll :: Int -> [[Int]] -> [[Int]]
--         dropll n (l:t) | n > length l = dropll (n - length l) t 
--         dropll n p = p

--         lengthExpr :: Expr a -> Int
--         lengthExpr (Leaf _) = 1
--         lengthExpr (SubExpr l) = sum $ fmap lengthExpr l

--         flattenExpr :: Expr a -> [a]
--         flattenExpr (Leaf x) = [x]
--         flattenExpr (SubExpr l) = concatMap flattenExpr l

--         leftMost :: [[Either ([Expr Int], [Expr Int]) ([Expr Int], Int, Int)]] -> Either ([Expr Int], [Expr Int]) ([Expr Int], Int, Int)
--         leftMost [] = Right ([], 0, 0)
--         leftMost (l : t) = case lefts l of
--             [] -> case sortOn (\(_, _, c) -> c) $ filter (not . null . (\(a, _, _) -> a)) $ rights l of 
--                     [] -> leftMost t
--                     [x] -> Right x
--                     t' -> disambiguate t'
--             (h:_) -> Left h

--         disambiguate :: [([Expr Int], Int, Int)] -> Either ([Expr Int], [Expr Int]) ([Expr Int], Int, Int)
--         disambiguate [x] = Right x
--         disambiguate ((h1, d1, e1) : (h2, d2, e2) : t) =
--             if e1 /= e2 then Right (h1, d1, e1)
--             else if h1 == h2 || areEquivalent h1 h2 then disambiguate $ (h2,d2,e2) : t
--             -- else error $ "error = " ++ show e1
--             else Left (h1, h2)

--         areEquivalent :: [Expr Int] -> [Expr Int] -> Bool
--         areEquivalent [SubExpr l] x = rightAssoc (reverse x) (SubExpr l)
--         areEquivalent x [SubExpr l] = rightAssoc (reverse x) (SubExpr l)
--         areEquivalent _ _ = False

--         rightAssoc :: [Expr Int] -> Expr Int -> Bool
--         rightAssoc [SubExpr [h1], SubExpr [h2]] (SubExpr [h1', h2']) = h1 == h1' && h2 == h2'
--         rightAssoc ((SubExpr [h]) : t) (SubExpr (he : [te])) = (h == he) && rightAssoc t te
--         rightAssoc _ _ = False

--         -- groups by error nb asc.
--         sortPrio :: [[Int]] -> [(Int, Expr Int)] -> [[((Int, Expr Int), Int)]]
--         sortPrio prio l = groupBy (\x y -> snd x == snd y) $ sortOn snd $ zip l $ fmap (fst . (nbErrs 0 ([]:prio)) . snd) l

--         nbErrs :: Int -> [[Int]] -> Expr Int -> (Int, (Int, [[Int]]))
--         nbErrs 0 (_ : h2 : t) e = nbErrs (length h2) (h2:t) e
--         nbErrs off (lp : tp) (Leaf x) = (if x `elem` lp then 0 else 1, (off - 1, lp : tp))
--         nbErrs off prio (SubExpr []) = (0, (off, prio))
--         nbErrs off prio (SubExpr (h:t)) = (n1 + n2, (o2, p2))
--             where
--                 (n1, (o1, p1)) = nbErrs off prio h
--                 (n2, (o2, p2)) = nbErrs o1 p1 (SubExpr t)

typeCheck :: ([Char], [String]) -> String -> Maybe (String, String)
typeCheck typeFromCharSrc src = 
    (typeCheckExpr $ readExpr src) >>= (\(finalExpr, finalType) -> Just (exprToBinaryTree finalExpr, showType finalType))
    where 
        typeFromChar = initTypeMap typeFromCharSrc

        typeCheckExpr :: Expr Char -> Maybe (Expr Char, Type)
        typeCheckExpr (Leaf c) | not $ Map.member c typeFromChar = error ("didnt find c = " ++ show c ++ " in typeFromChar = " ++ show typeFromChar)
        typeCheckExpr (Leaf c) = Just (Leaf c, typeFromChar Map.! c)
        typeCheckExpr (SubExpr l) =
            case fullPath n g w vp prio of 
                Left (h1, h2) -> error $ "Ambiguity between " 
                    ++ (exprToBinaryTree $ mapExpr (\i -> ec !! (i - 1)) $ SubExpr h1) 
                    ++ " and " ++ (exprToBinaryTree $ mapExpr (\i -> ec !! (i - 1)) $ SubExpr h2)
                Right (order, dst) -> 
                    if any isNothing next || null order then Nothing
                    else if not $ Map.member dst v then error ("Didnt find dst = " ++ show dst ++ " in v = " ++ show v)
                    else Just (ans, v Map.! dst)
                    where
                        ans = mapExpr (\i -> ec !! (i - 1)) $ SubExpr order
            where
                -- next = fmap typeCheckExpr l
                -- (prio, l') = groupSymbols $ fmap fromJust next
                
                prio = computePrio $ reverse gr
                l' = fmap fromJust next
                next = fmap (typeCheckExpr . (\(h : _) -> h)) gr
                gr = sortOn length $ group $ sort l

                (ec, ty) = unzip l'
                (g, v, w, ti) = appsGraph ty
                n = length ec
                vp = withRepr n ty ti $ developBasis n $ stableVertexToPath n g v w

        -- exprReverse :: Expr Int -> Expr Int
        -- exprReverse (Leaf a) = Leaf a
        -- exprReverse (SubExpr l) = SubExpr (reverse $ fmap (exprReverse) l)

        developBasis :: Int -> Map.Map Int [Expr Int] -> Map.Map Int [Expr Int]
        developBasis lx vp = Map.mapWithKey developThis vp
            where 
                -- developThis :: Int -> [Expr Int] -> [Expr Int]
                -- developThis k l = 
                --     if k > lx then l
                --     else fmap (\l' -> SubExpr $ filter unique l') 
                --         $ concatMap (\(SubExpr se) -> 
                --             fmap (possibleExprs . (mapExpr (\i -> if i == k then Leaf l else Leaf [Leaf i]))) se) l

                cleanTree :: Expr a -> Expr a
                cleanTree (Leaf a) = Leaf a
                cleanTree (SubExpr xs) = 
                    let cleanedChildren = map cleanTree xs
                        extract (SubExpr inner) = inner
                        extract leaf = [leaf]
                    in SubExpr (concatMap extract cleanedChildren)

                developThis :: Int -> [Expr Int] -> [Expr Int]
                developThis k l = 
                    if k > lx then l
                    else fmap (\(h:_) -> h) $ group $ sort $ fmap cleanTree
                        $ concatMap (possibleExprs . mapExpr (\i -> if i == k then Leaf l else Leaf [Leaf i])) l

                unique :: Expr Int -> Bool
                unique = (all ((1 ==) . length)) . group . sort . flattenExpr
                
                possibleExprs :: Expr [Expr Int] -> [Expr Int]
                possibleExprs (Leaf [Leaf i]) = [Leaf i]
                possibleExprs (Leaf li) = li
                possibleExprs (SubExpr l) = filter unique $ fmap SubExpr $ sequence $ fmap possibleExprs l

        withRepr :: Int -> [Type] -> Map.Map Type Int -> Map.Map Int [Expr Int] -> Map.Map Int [Expr Int]
        withRepr lx ty ti vp = Map.union vp $ Map.fromList [(x, vp Map.! (ti Map.! (ty !! (x - 1)))) | x <- take lx [1..], not $ Map.member x vp]

        groupSymbols :: [(Expr Char, Type)] -> ([[Int]], [(Expr Char, Type)])
        groupSymbols l = (computePrio l', fmap (\(h : _) -> h) l')
            where l' = group $ sort l

        computePrio :: Show a => [[a]] -> [[Int]]
        computePrio ll =
            fmap (fmap fst) 
            $ groupBy eqSnd 
            $ sortOn snd 
            $ fmap (\(i, l) -> (i, length l)) 
            $ zip [1..] ll

        mapExpr :: (a -> Expr b) -> Expr a -> Expr b
        mapExpr f (Leaf a) = f a
        mapExpr f (SubExpr l) = SubExpr $ fmap (mapExpr f) l

