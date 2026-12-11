import Data.Char
import Data.Function
import Data.List
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Maybe
import Text.Parsec
import Debug.Trace

import Data.SBV (z3)
import Math.LinearEquationSolver


import Common

data Location = Abs Int Int
    | Rel Int Int String
    | Bet String String
    | Str String String
    deriving (Eq, Show, Ord)

main = do
    content <- readContent
    let Right instructions = parse_ content
    --let (x, y) = solve1 instructions
    --putStrLn $ show x ++ "," ++ show y
    --let r = solve2 instructions
    --putStrLn $ show x2 ++ "," ++ show y2
    -- r <- solveZ3 x_rules "X"
    --putStrLn $ show r
    putStrLn $ gen_sympy instructions "X"


parse_ content = parse p "" content
    where
        p = place_p `endBy` newline <* eof
        place_p = (,) <$> name_p <* string " is " <*> location_p
        location_p = abs_p <|> rel_p <|> bet_p
        abs_p = Abs <$> (string "at " *> number_p) <* char ',' <*> number_p
        rel_p = Rel <$> (snumber_p <* char ',') <*> snumber_p <* string " from " <*> name_p
        bet_p = Bet <$> (string "between " *> name_p) <* string " and " <*> name_p
        number_p = readInt <$> (many1 $ oneOf ['0'..'9'])
        snumber_p = (\s1 s2 -> readInt $ s1 ++ s2) <$> sign_p <*> (many1 $ oneOf ['0'..'9'])
        sign_p = ("" <$ char '+') <|> ("-" <$ char '-')
        name_p = many1 $ oneOf ['A'..'Z']

get_point instructions p = get p
    where
        get p = Map.lookup p instructions >>= get'

        get' (Abs x y) = Just (x, y)
        get' (Rel dx dy p1) = do
            (x, y) <- get p1
            return (x+dx, y+dy)
        get' (Bet p1 p2) = do
            (x1, y1) <- get p1
            (x2, y2) <- get p2
            return ((x1+x2) `div` 2, (y1+y2) `div` 2)

solve1 instructions = fromJust $ get_point (Map.fromList instructions) "SHOVEL"


showL l = show (length l) ++ " --- " ++ show l


solve2 instructions
    -- | trace ("  NODES 0 = " ++ showL (nodes pairs)) False = undefined
    -- | trace ("  RULES 0 = " ++ showL pairs) False = undefined
    | trace ("  KNOWN = " ++ show (Map.size $ fst result)) False = undefined
    | trace ("  RULES_LEFT = " ++ showL (snd result)) False = undefined
    | trace ("  NODES LEFT = " ++ showL left_nodes) False = undefined
    | trace ("  COMMON = " ++ showL common_nodes) False = undefined
    | trace ("  X CLUSTER = " ++ showL x_cluster) False = undefined
    | trace ("  X CLUSTER COMMON = " ++ showL x_cluster_common) False = undefined
    | trace ("  X CLUSTER RULES = " ++ showL x_cluster_rules) False = undefined
    | trace ("  X EXTRA = " ++ showL x_extra) False = undefined
    -- | trace ("  MAGICK CANVAS:\n" ++ show (x_max - x_min) ++ "," ++ show (y_max - y_min)) False = undefined
    -- | trace ("  MAGICK:\n" ++ magick_drawing) False = undefined
    | otherwise = (0,0)
    where
        pairs =instructions

        nodes ps = nub $ concatMap (\(n, p) -> (n : nodes' p)) ps
            where
                nodes' (Abs _ _) = []
                nodes' (Rel _ _ n1) = [n1]
                nodes' (Bet n1 n2) = [n1, n2]

        is_rel (Rel _ _ _) = True
        is_rel _ = False

        is_bet (Bet _ _) = True
        is_bet _ = False

        merge same = merge' same []
            where
                merge' [] merged = reverse merged
                merge' (s : ss) merged = merge' remaining (eq : merged)
                    where
                        (remaining, intersecting) = partition (\l -> null $ intersect s l) ss
                        eq = nub $ concat (s : intersecting)

        merge_nodes pairs
            -- | trace ("SAME1 = " ++ (showL $ filter ((>1) . length) same1)) False = undefined
            -- | trace ("SAME2 = " ++ (showL $ filter ((>1) . length) same2)) False = undefined
            -- | trace ("SAME  = " ++ (showL $ filter ((>1) . length) same')) False = undefined
            -- | trace ("MERGE: " ++ (show $ length pairs) ++ " -> " ++ (show $ length new_pairs) ++ " ==> " ++ (show $ length pairs')) False = undefined
            | otherwise = pairs'
            where
                rels = filter (is_rel . snd) pairs
                rels_nodes = group $ sort $ concatMap (\(n, Rel _ _ n1) -> [n, n1]) rels
                rels_nodes_rep = map head $ filter ((>1) . length) rels_nodes

                rels_same = concatMap find_same rels_nodes_rep
                rels_same' = fromJust $ firstRepeat $ iterate merge rels_same

                new_pairs = nub $ foldl replace_node pairs rels_same'
                nodes_deduped1 = nodes new_pairs

                find_same n
                    -- | trace ("      FIND_SAME: " ++ show n ++ ": " ++ show same ++ " -------------- " ++ show coords) False = undefined
                    | otherwise = same
                    where
                        coords = fst $ run0 ((n, Abs 0 0) : rels)
                        same = filter ((>1) . length) $ Map.elems $ Map.fromListWith (++) $ map (\(n, c) -> (c, [n])) $ Map.toList coords

                betweens = filter (is_bet . snd) new_pairs

                --  nodes are the same if they are between same nodes (regardless their order)
                same1 = Map.elems $ Map.fromListWith (++) $ map (\(n, (Bet n1 n2)) -> (sort [n1, n2], [n])) betweens

                --  nodes are the same if they are on a side of "between" relationship with same nodes
                same2 = Map.elems $ Map.fromListWith (++) $ concatMap (\(n, (Bet n1 n2)) -> [([n, n1], [n2]), ([n, n2], [n1])]) betweens

                same = filter ((>1) . length) $ same1 ++ same2
                same' = fromJust $ firstRepeat $ iterate merge same

                pairs' = nub $ foldl replace_node new_pairs same'

        new_pairs = fromJust $ firstRepeat $ iterate merge_nodes pairs

        nodes_deduped2 = nodes new_pairs

        replace_node ps same = map replace ps
            where
                rep n
                    | elem n same = head same
                    | otherwise = n
                replace (n, Abs x y) = ((rep n), Abs x y)
                replace (n, Rel x y n1) = ((rep n), Rel x y (rep n1))
                replace (n, Bet n1 n2) = ((rep n), Bet n1' n2')
                    where
                        [n1', n2'] = sort [rep n1, rep n2]
        

{-
        new_rules = concatMap make_rule $ same0 ++ same1 ++ same2

        make_rule (n : ns) = map (\n1 -> (n, Rel 0 0 n1)) ns

        new_pairs = pairs ++ new_rules
-}

        result = run0 new_pairs

        coords = fst result

        known_nodes = Map.keys $ fst result
        left_nodes = nodes_deduped2 \\ Map.keys coords

        left_pairs = snd result

        nodes_in_left_pairs = nodes left_pairs

        common_nodes = intersect known_nodes nodes_in_left_pairs

        left_rels = filter (is_rel . snd) left_pairs
        nodes_left_rel = nodes left_rels
        common_nodes_left_rel = intersect known_nodes nodes_left_rel

        rel_ns = concatMap (\(n, (Rel _ _ n1)) -> [n, n1]) (left_rels)
        rel_known = filter (\n -> Map.member n coords) $ nub rel_ns
        rel_cnt = reverse $ sort $ map (\ns -> (length ns, head ns)) $ group $ sort rel_ns

        left_bets = filter (is_bet . snd) left_pairs
        left_bets_known_counts = filter (>1) $ map (\(n, p) -> length $ filter (\n_ -> elem n_ known_nodes) (nodes [(n, p)])) left_bets

        left_names = map node_names left_pairs
        left_names_clusters = fromJust $ firstRepeat $ iterate merge left_names

        x_cluster = fromJust $ find (\c -> elem "X" c) left_names_clusters
        x_cluster_common = intersect x_cluster known_nodes

        x_cluster_rules = filter (\p -> not $ null $ intersect x_cluster (node_names p)) left_pairs

        x_extra = common_nodes \\ x_cluster_common

        x_known_rules = map (\n -> let (x, y) = coords Map.! n in (n, Abs x y)) x_cluster_common
        x_rules = x_cluster_rules ++ x_known_rules

        --bet_pairs = [(b1, b2) | b1 <- left_bets, b2 <- left_bets, b1 < b2 && is_pair b1 b2]
        --is_pair b1 b2 = length (intersect (bet_names b1) (bet_names b2)) > 1

{-
        bet_ns = concatMap (\(n, (Bet n1 n2)) -> [n, n1, n2]) left_bets
        bet_known = filter (\n -> Map.member n coords) $ nub bet_ns
-}

{-
        tries = map (\n -> run coords ((n, Abs 0 0) : left_pairs)) left_nodes

        good_try = find (\t -> Map.member "X" $ fst t) tries
-}

--  attempt to start back from point X
{-
        result_x = run coords (("X", Abs 0 0) : left_pairs)
        res_x_known = Map.size $ fst result_x
-}

        xs = map fst $ Map.elems coords
        ys = map snd $ Map.elems coords
        x_min = minimum xs
        x_max = maximum xs
        y_min = minimum ys
        y_max = maximum ys

        coords' = Map.map (\(x, y) -> (x-x_min, y-y_min)) coords

        resolved_rules = filter (\r -> all (\n -> Map.member n coords') (node_names r)) pairs

        magick_drawing = concat $ intersperse " " $ concatMap draw resolved_rules

        draw (n, Abs x y) = []
        draw (n, Rel dx dy n1) = ["line " ++ show xn ++ "," ++ show yn ++ " " ++ show xn1 ++ "," ++ show yn1]
            where
                (xn, yn) = coords' Map.! n
                (xn1, yn1) = coords' Map.! n1
        draw (_, Bet n1 n2) = ["line " ++ show xn1 ++ "," ++ show yn1 ++ " " ++ show xn2 ++ "," ++ show yn2]
            where
                (xn1, yn1) = coords' Map.! n1
                (xn2, yn2) = coords' Map.! n2


--------------------------------------------------

        run0 pairs = run Map.empty pairs
        run coords pairs = fromJust $ firstRepeat $ iterate step (coords, pairs)

        step (coords, pairs)
            -- | trace (show newCoords) False = undefined
            | otherwise = (coords', pairs')
            where
                results = map fromJust $ filter isJust $ map eval pairs
                
                usedPairs = map fst results
                newCoords = map snd results

                coords' = Map.union coords $ Map.fromList newCoords
                pairs' = pairs \\ usedPairs

                eval r@(n, (Abs x y)) = Just (r, (n, (x, y)))

                eval r@(n1, (Rel dx dy n2))
                    | isJust p1 && isJust p2 = undefined
                    | isJust p1 = Just (r, (n2, ((fst $ fromJust p1) - dx, (snd $ fromJust p1) - dy)))
                    | isJust p2 = Just (r, (n1, ((fst $ fromJust p2) + dx, (snd $ fromJust p2) + dy)))
                    | otherwise = Nothing
                    where
                        p1 = Map.lookup n1 coords
                        p2 = Map.lookup n2 coords

                eval r@(n1, (Bet n2 n3))
                    | isJust p1 && isJust p2 && isJust p3 = undefined
                    | isJust p1 && isJust p2 = Just (r, (n3, project (fromJust p2) (fromJust p1)))
                    | isJust p1 && isJust p3 = Just (r, (n2, project (fromJust p3) (fromJust p1)))
                    | isJust p2 && isJust p3 = Just (r, (n1, between (fromJust p2) (fromJust p3)))
                    | otherwise = Nothing
                    where
                        p1 = Map.lookup n1 coords
                        p2 = Map.lookup n2 coords
                        p3 = Map.lookup n3 coords

                        between (x1,y1) (x2,y2) = ((x1+x2) `div` 2, (y1+y2) `div` 2)
                        project (x1,y1) (x2,y2) = (2*x2-x1, 2*y2-y1)


node_names (n, (Abs _ _)) = [n]
node_names (n, (Rel _ _ n1)) = [n, n1]
node_names (n, (Bet n1 n2)) = [n, n1, n2]

solveZ3 rules node = do
    let (m, r, ix, iy) = make_matrix rules node
    result <- solveIntegerLinearEqs Z3 m (map toInteger r)
    let x = (fromJust result) !! ix
    let y = (fromJust result) !! iy
    return (x,y)

make_matrix :: [(String, Location)] -> String -> ([[Integer]], [Integer], Int, Int)
make_matrix rules node
    | trace ("Rules: " ++ (show $ length rules)) False = undefined
    | trace ("IDX: " ++ (show $ length var_idx)) False = undefined
    | trace ("Rows: " ++ (show $ length rows)) False = undefined
    | otherwise = (mx, map toInteger r, ix, iy)
    where
        nodes = nub $ concatMap node_names rules
  
        var_idx :: Map.Map String Int
        var_idx = Map.fromList $ zip (concatMap (\n -> [n++"_X", n++"_Y"]) nodes) [0..]
        m = Map.size var_idx

        rows = concatMap make_rows rules

        make_rows (n, Abs x y) = [(row_x, x), (row_y, y)]
            where
                nx = var_idx Map.! (n++"_X")
                ny = var_idx Map.! (n++"_Y")
                row_x = map (\i -> if i == nx then 1 else 0) [0..m-1]
                row_y = map (\i -> if i == ny then 1 else 0) [0..m-1]
        make_rows (n, Rel dx dy n1) = [(row_x, dx), (row_y, dy)]
            where
                nx = var_idx Map.! (n++"_X")
                ny = var_idx Map.! (n++"_Y")
                n1x = var_idx Map.! (n1++"_X")
                n1y = var_idx Map.! (n1++"_Y")
                row_x = map (\i -> if i == nx then 1 else if i == n1x then -1 else 0) [0..m-1]
                row_y = map (\i -> if i == ny then 1 else if i == n1y then -1 else 0) [0..m-1]
        make_rows (n, Bet n1 n2) = [(row_x, 0), (row_y, 0)]
            where
                nx = var_idx Map.! (n++"_X")
                ny = var_idx Map.! (n++"_Y")
                n1x = var_idx Map.! (n1++"_X")
                n1y = var_idx Map.! (n1++"_Y")
                n2x = var_idx Map.! (n2++"_X")
                n2y = var_idx Map.! (n2++"_Y")
                row_x = map (\i -> if i == nx then 2 else if i == n1x || i == n2x then -1 else 0) [0..m-1]
                row_y = map (\i -> if i == ny then 2 else if i == n1y || i == n2y then -1 else 0) [0..m-1]

        mx = map fst rows
        r = map snd rows

        ix = var_idx Map.! (node++"_X")
        iy = var_idx Map.! (node++"_Y")

gen_sympy rules node
    | otherwise = code
    where
        nodes = nub $ concatMap node_names rules
        symbols = map (\n -> n ++ "x, " ++ n ++ "y = sp.symbols('" ++ n ++ "x, " ++ n ++ "y')") nodes
        equations = zipWith (\eq n -> "eq" ++ show n ++ " = sp.Eq(" ++ eq ++ ")") (concatMap make_eq rules) [1..]

        solve = ["ans = sp.solve((" ++ (concat $ intersperse "," $ map (\n -> "eq" ++ show n) [1.. length equations]) ++ "),",
                "       (" ++ (concat $ intersperse "," $ concatMap (\n -> [n ++ "x", n ++ "y"]) nodes) ++ "))",
                "print(f\"{ans[" ++ node ++ "x]}, {ans[" ++ node ++ "y]}\")"]
        
        code = concat $ intersperse "\n" $ symbols ++ equations ++ solve

        make_eq (n, Abs x y) = [
            n ++ "x, " ++ show x,
            n ++ "y, " ++ show y]
        make_eq (n, Rel dx dy n1) = [
            n ++ "x - " ++ n1 ++ "x, " ++ show dx,
            n ++ "y - " ++ n1 ++ "y, " ++ show dy]
        make_eq (n, Bet n1 n2) = [
            "2 * " ++ n ++ "x - " ++ n1 ++ "x - " ++ n2 ++ "x, 0",
            "2 * " ++ n ++ "y - " ++ n1 ++ "y - " ++ n2 ++ "y, 0"]
