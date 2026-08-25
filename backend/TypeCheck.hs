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
showType (Polymorphic n) = show (n + 9)
showType (Parametric (c, l)) = (show $ length l) ++ c : (foldl1' (++) $ map showType l)

auxParseType :: Int -> Int -> String -> (Type, Int, String)
auxParseType _ _ "" = error "This is not a type"
auxParseType off maxord ('A':t) = (Arrow(a, b), mb, tb)
    where 
        (a, ma, ta) = auxParseType off maxord t
        (b, mb, tb) = auxParseType off ma ta
auxParseType off maxord (h:t) | isLower h = (Polymorphic id, max maxord id, t)
    where id = ord h - 96 + off
auxParseType off maxord (h:c:t) | isDigit h && h /= '0' = 
    (Parametric (c, map (\(a, _, _) -> a) seen), mi, ns)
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
exprToBinaryTree (SubExpr [x]) = exprToBinaryTree x
exprToBinaryTree (SubExpr (h:t)) = '`' : (exprToBinaryTree h) ++ (exprToBinaryTree $ SubExpr t)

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
        replacePoly it (Parametric (c, ts)) = Parametric (c, map (replacePoly it) ts)
        replacePoly it (Arrow (inp, out)) = Arrow(replacePoly it inp, replacePoly it out)
        replacePoly it t = t

        unifMap :: (Map.Map Int Type) -> Type -> Type -> Maybe (Map.Map Int Type)
        unifMap r (Axiom a) (Axiom b) | a == b = Just r
        unifMap r (Parametric (a, _)) (Parametric (b, _)) | a /= b = Nothing
        unifMap r (Parametric a) (Parametric b) = Just $ foldr Map.union r $ map fromJust $ filter isJust $ map (uncurry (unifMap r)) $ zip (snd a) (snd b)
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
        b = (0, maximum $ map fst vf)
        off0 = maxDepth + 1
        v0 = map (\(h:_) -> h) g0
        e0 = zip [0,0..] $ map (fst . (\(h:_) -> h)) g0
        w0 = zip e0 $ map (map fst) g0
        pt0 = map (\(h:t) -> (map fst (h:t), snd h)) $ g0
        g0 = groupBy eqSnd $ sortOn snd $ zip [1..] x
        ti0 = Map.fromList $ map (\(a, b) -> (b, a)) v0
        ignore0 = Map.fromList $ [(idi, (1, Set.singleton idi)) | (idi, _) <- v0]
        maxDepth = length x
        
        aux :: Int -> [(Int, Int)] -> [(Int, Type)] -> [((Int, Int), [Int])] -> Map.Map Type Int -> Map.Map Int (Int, Set.Set Int) -> [([Int], Type)] 
            -> ([(Int, Int)], [(Int, Type)], [((Int, Int), [Int])], Map.Map Type Int)
        aux off1 e v w ti ignore pt1 = 
            case step off1 pt1 v of
                (_, [], [], [], _) -> (e, v, w, ti)
                (off', e', v', w', ignore') -> aux off' (e ++ e') (v ++ v') (w ++ w') ti' ignore' (pt' ++ pt1) 
                    where
                        ti' = Map.union ti $ Map.fromList $ map (\(a, b) -> (b, a)) v'
                        pt' = map (\(i, ty) -> ([i], ty)) v'
            where
                step :: Int -> [([Int], Type)] -> [(Int, Type)] -> 
                    (Int, [(Int, Int)], [(Int, Type)], [((Int, Int), [Int])], Map.Map Int (Int, Set.Set Int))

                step off pt [] = (off, [], [], [], ignore)
                step off pt ((currId, Arrow(inp, out)) : todo) =
                    case unifiable of
                        [] -> step off pt todo
                        l -> (off + nbNew, newE, newV, zip newE (repeat [currId]), ignWAdd)
                            where
                                currDepth = fst $ ignore Map.! currId
                                newV = zip [off..] addedTypes
                                newE1 = take nbNew $ concatMap (flip zip [off..]) idss
                                newE2 = concatMap (flip zip oldTargets) idss
                                newE = newE1 ++ newE2
                                oldTargets = map (ti Map.!) oldTypes
                                ignWAdd = Map.union ign' $ Map.fromList $ zip newIds 
                                        $ zip (map ((currDepth +).minimum.(map $ fst.(ignore Map.!).repr)) addedIdss) 
                                        $ map Set.singleton newIds
                                newIds = map fst newV
                                ign' = Map.update (\(de, se) -> Just $ (de,
                                    Set.union se $ Set.fromList $ map fst newV ++ concat idss)) currId ignore
                                nbNew = length addedTypes
                                ((_, oldTypes), (addedIdss, addedTypes)) = (unzip oldl', unzip newl')
                                (oldl', newl') = partition ((flip Map.member ti) . snd) l'
                                (idss, _) = unzip l'
                                l' = map (\(a, b) -> (concat a, b)) 
                                    $ map (\(h:t) -> (map fst (h:t), snd h)) 
                                    $ groupBy eqSnd 
                                    $ sortOn snd l
                        where
                            unifiable = filter (not . null . fst) [(filter (isLegal . repr) i, t) 
                                | (i, Just t) <- map (\(i', t') -> (i', unify out inp t')) pt]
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
            $ map (\n -> couples (w Map.! (src, n)) 
            $ allPaths (Set.insert src seen) g w n tar) 
            $ filter (not . (flip Set.member seen))
            $ g ! src
            where 
                couples :: [Int] -> [[Int]] -> [[Int]]
                couples a b = [i:j | i <- a, j <- b]

        vertexToPath :: Graph -> Map.Map Int Type -> Map.Map (Int, Int) [Int] -> Map.Map Int [Expr Int]
        vertexToPath g v w = Map.fromList 
            $ zip nodes 
            $ map (
                (map $ \l -> SubExpr (map (Leaf) l)) 
                . (allPaths (Set.singleton 0) g w 0)) nodes
            where nodes = map fst $ Map.toList v 

        developVertexToPath :: Int -> Map.Map Int [Expr Int] -> Map.Map Int [Expr Int]
        developVertexToPath thresh m = Map.map (concat . (map intercalateAll)) m
            where
                intercalateAll :: Expr Int -> [Expr Int]
                intercalateAll (Leaf x) | x > thresh = m Map.! x 
                intercalateAll (Leaf x) = [Leaf x]
                intercalateAll (SubExpr l) = map (SubExpr) $ sequence $ map intercalateAll l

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
allValidPaths lx g w vp = map (\(a, b) -> (reverse a, b)) $ auxPath Set.empty [] 0
    where
        auxPath :: Set.Set Int -> [Expr Int] -> Int -> [([Expr Int], Int)]
        auxPath used acc src | length used == lx = [(acc, src)]
        auxPath used acc src = 
            concatMap (\(next, labels) ->
                concatMap (\lab -> 
                    auxPath (Set.union used $ Set.fromList $ flattenExpr lab) (lab : acc) next) labels)
            $ filter (not . null . snd)
            $ map (\x -> (x, legalPaths x)) 
            $ g ! src
            where
                legalPaths :: Int -> [Expr Int]
                legalPaths n = filter (Set.null . Set.intersection used . Set.fromList . flattenExpr) 
                    $ concat $ map (vp Map.!) $ w Map.! (src, n)

fullPath :: Int -> Graph -> Map.Map (Int, Int) [Int] -> Map.Map Int [Expr Int] -> [[Int]] -> Either ([Expr Int], [Expr Int], Int) ([Expr Int], Int)
fullPath lx g w vp prio0 =
    case groupBy (\x y -> fst x == fst y) 
        $ sortOn fst 
        $ map (\x -> (nbErrs prio0 (flattenExpr $ SubExpr $ fst x), x)) 
        $ Set.toList 
        $ Set.fromList l of

        [] -> Left ([], [], 0)
        -- [] -> error "No valid path :("
        -- l -> error $ show l
        ([(_,(a, b))]:_) -> Right (a, b)
        (th:_) -> either Left (Right . snd) $ disambiguate th
    where 
        l = allValidPaths lx g w vp

        nbErrs :: [[Int]] -> [Int] -> Int
        nbErrs _ [] = 0
        nbErrs (lh:lt) (h:t) = (if h `elem` lh then 0 else 1) 
            + (nbErrs (filter (not . null) $ map (filter (/= h)) (lh:lt)) t)

        disambiguate :: [(Int, ([Expr Int], Int))] -> Either ([Expr Int], [Expr Int], Int) (Int, ([Expr Int], Int))
        disambiguate [x] = Right x
        disambiguate ((e1, (h1, d1)) : (e2, (h2, d2)) : t) =
            if e1 /= e2 then Right (e1, (h1, d1))
            else if h1 == h2 || areEquivalent h1 h2 || concatMap flattenExpr h1 == concatMap flattenExpr h2 then disambiguate $ (e2, (h2, d2)) : t
            -- else error $ show (h1, h2)
            -- else Left (h1, h2, e1)
            else if length h1 < length h2 then Right (e2, (h2, d2)) 
            else Right (e1, (h1, d1))

        areEquivalent :: [Expr Int] -> [Expr Int] -> Bool
        areEquivalent [SubExpr l] x = associatively x (SubExpr l)
        areEquivalent x [SubExpr l] = associatively x (SubExpr l)
        areEquivalent _ _ = False

        associatively :: [Expr Int] -> Expr Int -> Bool
        associatively l l' | SubExpr l == l' = True
        associatively [l] l' = l == l'
        associatively ((SubExpr [h]) : t) (SubExpr (he : te)) = (h == he) && associatively t (SubExpr te)
        associatively _ _ = False

typeCheck :: ([Char], [String]) -> String -> Maybe (String, String)
typeCheck typeFromCharSrc src =
    (typeCheckExpr $ readExpr src) >>= (\(finalExpr, finalType) -> Just (exprToBinaryTree $ exprReverse finalExpr, showType finalType))
    where 
        typeFromChar = initTypeMap typeFromCharSrc

        typeCheckExpr :: Expr Char -> Maybe (Expr Char, Type)
        typeCheckExpr (Leaf c) | not $ Map.member c typeFromChar = error ("didnt find c = " ++ show c ++ " in typeFromChar = " ++ show typeFromChar)
        typeCheckExpr (Leaf c) = Just (Leaf c, typeFromChar Map.! c)
        typeCheckExpr (SubExpr l) = if any isNothing next then Nothing else
            case fullPath n g w vp prio of 
                Left _ -> Nothing
                -- Left (h1, h2, er) -> error $ "Ambiguity between " 
                --     ++ (exprToBinaryTree $ exprReverse $ mapExpr (\i -> ec !! (i - 1)) $ SubExpr h1) 
                --     ++ " and " ++ (exprToBinaryTree $ exprReverse $ mapExpr (\i -> ec !! (i - 1)) $ SubExpr h2)
                --     ++ " (both have error " ++ show er ++ ")"
                Right (order, dst) ->
                    if null order then Nothing
                    else if not $ Map.member dst v then error ("Didnt find dst = " ++ show dst ++ " in v = " ++ show v)
                    else Just (ans, v Map.! dst)
                    where
                        ans = mapExpr (\i -> ec !! (i - 1)) $ SubExpr order
            where
                -- next = map typeCheckExpr l
                -- (prio, l') = groupSymbols $ map fromJust next
                
                prio = computePrio gr
                l' = map fromJust next
                next = map (typeCheckExpr . (\(h : _) -> h)) gr
                gr = sortOn length $ group $ sort l

                (ec, ty) = unzip l'
                (g, v, w, ti) = appsGraph ty
                n = length ec
                vp = withRepr n ty ti $ stableVertexToPath n g v w

        exprReverse :: Expr a -> Expr a
        exprReverse (Leaf a) = Leaf a
        exprReverse (SubExpr l) = SubExpr (reverse $ map (exprReverse) l)

        developBasis :: Int -> Map.Map Int [Expr Int] -> Map.Map Int [Expr Int]
        developBasis lx vp = if vp == vp' then vp else developBasis lx vp'
            where 
                vp' = Map.mapWithKey developThis vp
                
                developThis :: Int -> [Expr Int] -> [Expr Int]
                developThis k l = 
                    if k > lx then l
                    else map (\(h:_) -> h) 
                        $ group $ sort 
                        $ map ((\(SubExpr l') -> SubExpr $ map removeSingletons l') . removeDoubleParenthesis) 
                        $ concatMap (possibleExprs . mapExpr (\i -> if i == k then Leaf l else Leaf [Leaf i])) l

                removeSingletons :: Expr Int -> Expr Int
                removeSingletons (SubExpr [x]) = x
                removeSingletons (SubExpr l) = SubExpr $ map removeSingletons l
                removeSingletons x = x

                removeDoubleParenthesis :: Expr Int -> Expr Int
                removeDoubleParenthesis (SubExpr [SubExpr x]) = removeDoubleParenthesis $ SubExpr x
                removeDoubleParenthesis (SubExpr l) = SubExpr $ map removeDoubleParenthesis l
                removeDoubleParenthesis x = x

                unique :: Expr Int -> Bool
                unique = (all ((1 ==) . length)) . group . sort . flattenExpr
                
                possibleExprs :: Expr [Expr Int] -> [Expr Int]
                possibleExprs (Leaf [Leaf i]) = [Leaf i]
                possibleExprs (Leaf li) = li
                possibleExprs (SubExpr l) = filter unique $ map SubExpr $ sequence $ map possibleExprs l

        withRepr :: Int -> [Type] -> Map.Map Type Int -> Map.Map Int [Expr Int] -> Map.Map Int [Expr Int]
        withRepr lx ty ti vp = Map.union vp $ Map.fromList [(x, vp Map.! (ti Map.! (ty !! (x - 1)))) | x <- take lx [1..], not $ Map.member x vp]

        groupSymbols :: [(Expr Char, Type)] -> ([[Int]], [(Expr Char, Type)])
        groupSymbols l = (computePrio l', map (\(h : _) -> h) l')
            where l' = group $ sort l

        computePrio :: Show a => [[a]] -> [[Int]]
        computePrio ll =
            map (map fst) 
            $ groupBy eqSnd 
            $ sortOn snd 
            $ map (\(i, l) -> (i, length l)) 
            $ zip [1..] ll

        mapExpr :: (a -> Expr b) -> Expr a -> Expr b
        mapExpr f (Leaf a) = f a
        mapExpr f (SubExpr l) = SubExpr $ map (mapExpr f) l

