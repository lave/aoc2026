import Data.Array
import Data.Function
import Data.Maybe
import Data.List
import qualified Data.Set as Set
import qualified Data.Map as Map
import Data.Tuple
import Text.Parsec
import Debug.Trace
import System.Random.Stateful (newStdGen, uniformShuffleList)

import Common

main = do
    content <- readContent
    let Right board = parse_ content
    --putStrLn $ showArray showCell board
    let board1 = solve1 board
    -- putStrLn $ show $ cost board1
    gen <- newStdGen
    let board2 = solve2 gen board1
    putStrLn $ showArray showCell board2
    putStrLn $ show $ cost board2

parse_ content = parse p "" content
    where
        p = toArray <$> line_p `endBy` newline <* eof
        line_p = many $ oneOf ".#-|F7JL"

cost board = sum $ map cost' $ indices board
    where
        cost' c@(y,x) = (weight (board ! c)) * (1 + y + x*1000)
            where
                weight '|' = 2
                weight '-' = 3
                weight 'F' = 5
                weight '7' = 7
                weight 'L' = 11
                weight 'J' = 13
                weight _ = 0

showCell c = case c of
    '|' -> '│'
    '-' -> '─'
    'F' -> '╭'
    '7' -> '╮'
    'L' -> '╰'
    'J' -> '╯'
    _ -> c
    

solve1 board = board'
    where
        (w, h) = bounds0 board
        board' = fromJust $ firstRepeat $ iterate restore board

        restore board
            | otherwise = board'
            where
                updates = map (\c -> (c, restore' c)) $ indices board
                updates' = map (\(c, v) -> (c, fromJust v)) $ filter (isJust . snd) $ updates
                board' = board // updates'

                restore' c@(y, x)
                    | board ! (y, x) /= '.' = Nothing
                    -- | fn == 2 = head forced
                    | length restorations == 1 = Just $ head restorations
                    | otherwise = Nothing
                    where
                        restorations = findRestorations board c


solve2 gen board
    | trace (showArray showCell board) False = undefined
    -- | trace ("Areas: " ++ (showL areas)) False = undefined
    | trace ("Restores: " ++ (showL $ map (\(n, g, cs) -> (n, length g, length cs)) restored)) False = undefined
    | trace ("N Restores: " ++ (show $ product $ map toInteger $ map (length . trd3) restored)) False = undefined
    | trace ("N Restores': " ++ (show $ product $ map (length . trd3) restored')) False = undefined
    -- | trace ("Restore options full: " ++ (show $ restored)) False = undefined
    -- | trace ("Restore options full: " ++ (show $ restored')) False = undefined
    -- | trace ("Restore options full: " ++ (show $ restored !! 80)) False = undefined
    -- | trace ("Restore options full: " ++ (show $ restored' !! 80)) False = undefined
    -- | trace ("GATES: " ++ (showL all_gates)) False = undefined
    -- | trace ("GATES': " ++ (show all_gates')) False = undefined
    -- | trace ("Int connections: " ++ (show $ sum $ map (\(a, g, cs) -> length $ snd $ head cs) restored)) False = undefined
    -- | trace ("Ext connections: " ++ (show $ length $  ext_connections)) False = undefined
    -- | trace ("EXT: " ++ (showL ext_connections)) False = undefined
    -- | trace ("INT: " ++ (showL restored)) False = undefined
    -- | trace ("INT: " ++ (showL restored')) False = undefined
    -- | trace ("MAP: " ++ (show restMap)) False = undefined
    -- | trace ("WAY: " ++ (show way)) False = undefined
    -- | trace ("LOOPS: " ++ (show loops)) False = undefined
    -- | trace ("LOOPS': " ++ (show loops')) False = undefined
    -- | trace ("ORD: " ++ (show order)) False = undefined
    -- | trace ("SEL: " ++ (show selection')) False = undefined
    | otherwise = board'
    where
        (w, h) = bounds0 board

        areas :: [[(Int, Int)]]
        areas = findAreas board [] Set.empty
        n_areas = length areas

        restored :: [(Int, [(Int, (Int, Int), (Int, Int))], [([((Int, Int), Char)], [(Int, Int)])] )]
        restored = zipWith (restoreArea board) areas [1..]

        all_gates = concatMap snd3 restored
        n_gates = length all_gates

        ext_connections = findConnections (\c -> board ! c) (map (\(id, p1, p2) -> (id, p2, p1)) all_gates) []

        filter_gates gates = gates'
            where
                gates' = filter (\g -> elem (fst3 g) $ map snd ext_connections) gates

        all_gates' = Set.fromList $ map fst3 $ filter_gates all_gates

        restored' = map (\(n, gs, cs) -> (n, filter_gates gs, filter is_good $ map remap_gates cs)) restored

        is_good (_, cs) = not $ any (\(k, v) -> k == v) cs
        --is_good (_, cs) = True

        remap_gates (area, cons) = (area, map remap cons)
            where
                remap (g1, g2) = (g1', g2')
                    where
                        m1 = find (\(k, v) -> k == g1) ext_connections
                        m2 = find (\(k, v) -> k == g2) ext_connections
                        g1' = fromMaybe g1 $ fmap snd m1
                        g2' = fromMaybe g2 $ fmap snd m2

        -- restored' = zipWith (\(_, g, cs) n -> (n, g, cs)) restored [0..]
        -- restored'' = sortBy (compare `on` (length . trd3)) restored'

        --restMap = Map.fromList $ concatMap (\r@(n, g, cs) -> map ((,(n,cs)) . fst3) g) restored'

        --way = findWay ext_connections

        --board' = foldl applyArea board $ fromJust way

        applyArea board (id, i) = board // patch
            where
                cs = trd3 $ restored' !! (id-1)
                patch = fst $ cs !! i

        selection = listArray (1, n_areas) (repeat 0)

        --(order, _) = uniformShuffleList [1..n_areas] gen
        order = map fst3 $ sortBy (compare `on` (\r -> length $ trd3 r)) restored'
        selection' = foldl adjust_sel selection $ order 

        adjust_sel sel i
            -- | trace ("ADJ " ++ show i ++ ": " ++ show (sel ! i) ++ "->" ++ show min_i) False = undefined
            | otherwise = sel // [(i, min_i)]
            where
                cs = trd3 $ restored' !! (i-1)
                loops = map (\n -> findLoops False all_gates' $ sel // [(i, n)]) [0..(length cs - 1)]
                min = minimum loops
                min_i = fromJust $ elemIndex min loops

        loops = findLoops True all_gates' selection'

        board' = foldl applyArea board (assocs selection')

        findLoops print gates selections
            -- | trace ("CONS = " ++ show all_cons) False = undefined
            -- | trace ("MAP = " ++ show consMap) False = undefined
            | otherwise= loops
            where
                --all_cons = concatMap (\(id, idx) -> (snd $ restMap Map.! id) !! idx) $ assocs selections
                all_cons = concat $ zipWith (\r idx -> snd ((trd3 r) !! idx)) restored' $ elems selections
                consMap = Map.fromListWith (++) $ concatMap (\(g1, g2) -> [(g1, [g2]), (g2, [g1])]) all_cons

                loops = findLoops' gates 0

                findLoops' gates n
                    -- | print && (trace ("N=" ++ show n ++ " | GATES: " ++ show gates) False) = undefined
                    | Set.null gates = n
                    | otherwise = findLoops' gates' (n+1)
                    where
                        gate = Set.elemAt 0 gates
                        prev = head $ consMap Map.! gate
                        visited = walk gate prev gate []
                        gates' = gates Set.\\ (Set.fromList visited)

                        walk target prev cur visited
                            -- | trace ("  " ++ show prev ++ "->" ++ show cur) False = undefined
                            | next == target = (cur : visited)
                            | otherwise = walk target cur next (cur : visited)
                            where
                                [next] = delete prev (consMap Map.! cur)

{-
        findWay connections = r
            where
                --  start with end of some external connection
                (start, end) = head connections
                r = findWay' start start end connections [] 1

                findWay' target prev cur connections track steps
                    -- | trace ("T=" ++ show target ++ " P=" ++ show prev ++ " C=" ++ show cur ++ " | " ++ show steps ++ " | " ++ show track ++ " --- CONS " ++ showL connections) False = undefined
                    -- | cur == target && trace ("FOUND: " ++ show track ++ ", " ++ show steps ++ " == " ++ show n_gates) True = if steps == n_gates then Just track else Nothing
                    | cur == target = if steps == n_gates then Just track else Nothing
                    -- | trace ("MOVES = " ++ showL moves) False = undefined
                    | length moves == 1 = findWay' target cur (head moves) connections track (steps+1)
                    | null moves = if isJust way then fromJust way else Nothing
                    | otherwise = undefined
                    where
                        moves = filter (/= prev) $ map fromJust $ filter isJust $ map (\(p1, p2) -> if p1 == cur then Just p2 else if p2 == cur then Just p1 else Nothing) connections
                        (n, cs) = restMap Map.! cur

                        way = find isJust $ zipWith tryWay cs [0..]

                        tryWay c i
                            | next == prev = Nothing
                            | otherwise = findWay' target cur next (connections ++ cons) ((n, i) : track) (steps+1)
                            where
                                ([con], cons) = partition (\(p1, p2) -> p1 == cur || p2 == cur) $ snd c
                                next = if fst con == cur then snd con else fst con
                                -}
                
                
        --  area: [point]
        findAreas board areas visited
            -- | trace ("START: " ++ show start) False = undefined
            | isNothing start = areas
            -- | trace ("AREA: " ++ showL area) False = undefined
            -- | trace ("BOARDS: " ++ (show $ length board')) False = undefined
            -- | trace (concatMap (\b -> showArray b id) board') False = undefined
            | otherwise = findAreas board (area : areas) visited'
            where
                start = find (\c -> (board ! c) == '.' && not (Set.member c visited)) $ indices board

                area = findArea [] $ fromJust start

                visited' = Set.union visited $ Set.fromList area

                findArea visited c@(y, x)
                    | x >= 0 && x < w && y >= 0 && y < h && (board ! c) == '.' && not (elem c visited) = visited'
                    | otherwise = visited
                    where
                        cs = [(y,x-1), (y,x+1), (y-1,x), (y+1,x)]
                        visited' = foldl findArea (c : visited) cs

        findConnections:: ((Int, Int) -> Char) -> [(Int, (Int, Int), (Int, Int))] -> [(Int, Int)] -> [(Int, Int)]
        findConnections getP [] connections = connections
        findConnections getP (gate : gates) connections
            -- | trace ("CONN: " ++ show (gate, gate2)) False = undefined
            | otherwise = findConnections getP gates' (connection : connections)
            where
                (id1, g1e, g1i) = gate
                gate2 = traceCon g1e g1i
                (id2, g2e, g2i) = gate2
                gates' = delete gate2 gates
                connection = (id1, id2)

                traceCon :: (Int, Int) -> (Int, Int) -> (Int, (Int, Int), (Int, Int))
                traceCon prev cur
                    | isJust gate = fromJust gate
                    | otherwise = traceCon cur next
                    where
                        p = getP cur
                        gate = find (\(_, c, p) -> c == cur && p == prev) gates
                        nexts = allowedNeighbours cur p
                        [next] = delete prev nexts

        restoreArea board area id
            -- | trace ("ALL GATES: " ++ (show $ nub $ map snd preprocessed)) False = undefined
            | otherwise = (id, gates, restorations')
            where
                restorations = restoreArea' board area []

                gates = findGates $ head restorations

                restorations' = map preprocess restorations

                restoreArea' board [] restored = [restored]
                restoreArea' board (c@(y,x) : cs) restored
                    -- | trace (show c ++ ": " ++ show options) False = undefined
                    | otherwise = restoreds
                    where
                        options = findRestorations board c
                        restoreds = concatMap (\o -> restoreArea' (board // [(c, o)]) cs ((c, o) : restored)) options

                preprocess :: [((Int, Int), Char)] -> ([((Int, Int), Char)], [(Int, Int)])
                preprocess restoration
                    | otherwise = (restoration, connections)
                    where
                        connections = findConnections (\c -> snd $ fromJust $ find ((==c) . fst) restoration) gates []

{-
                findConnections:: [((Int, Int), Char)] -> [((Int, Int), (Int, Int))] -> [((Int, Int), (Int, Int))] -> [((Int, Int), (Int, Int))]
                findConnections restoration [] connections = connections
                findConnections restoration (gate : gates) connections
                    -- | trace ("CONN: " ++ show (gate, gate2)) False = undefined
                    | otherwise = findConnections restoration gates' (connection : connections)
                    where
                        (g1e, g1i) = gate
                        gate2 = traceCon g1e g1i
                        (g2e, g2i) = gate2
                        gates' = delete gate2 gates
                        connection = (g1e, g2e)

                        traceCon :: (Int, Int) -> (Int, Int) -> ((Int, Int), (Int, Int))
                        traceCon prev cur
                            | elem (cur, prev) gates = (cur, prev)
                            | otherwise = traceCon cur next
                            where
                                p = fromJust $ find ((==cur) . fst) restoration
                                nexts = allowedNeighbours (fst p) (snd p)
                                next :: (Int, Int)
                                [next] = delete prev nexts
                                -}

                -- findGates :: ([((Int, Int), Char)], [(Int, Int)]) -> [(Int, (Int, Int), (Int, Int))]
                findGates restoration
                    -- | trace ("AREA: " ++ show restoration) False = undefined
                    -- | trace ("GATES: " ++ show gates) False = undefined
                    | otherwise = gates'
                    where
                        gates = concatMap findGates' restoration
                        gates' = zipWith (\(p1, p2) id -> (id, p1, p2)) gates [(id*1000)..]

                        area = map fst restoration

                        --  gate is pair (ID, c1, c2), where c1 - coordintate of a point on good part of the board, and c2 -
                        --  coordinate on restored area
                        findGates' (c@(y,x), p) = map (,c) ext_ns
                            where
                                ns = allowedNeighbours c p
                                --  neighbour nodes which are not part of this restoration - i.e. connections to good part
                                ext_ns = filter (\c' -> not $ elem c' area) ns 
{-
                                -}

allowedNeighbours (y,x) p
    | p == '-' = [(y, x-1), (y, x+1)]
    | p == '|' = [(y-1, x), (y+1, x)]
    | p == 'F' = [(y, x+1), (y+1, x)]
    | p == '7' = [(y, x-1), (y+1, x)]
    | p == 'J' = [(y, x-1), (y-1, x)]
    | p == 'L' = [(y, x+1), (y-1, x)]

findRestorations board (y,x)
    | fn == 2 = [fromJust $ head forced]
    | otherwise = map fromJust possible
    where
        (w, h) = bounds0 board

        --  blocked directions
        l_ = x == 0   || elem (board ! (y, x-1)) "#|7J"
        r_ = x == w-1 || elem (board ! (y, x+1)) "#|FL"
        u_ = y == 0   || elem (board ! (y-1, x)) "#-JL"
        d_ = y == h-1 || elem (board ! (y+1, x)) "#-F7"

        --  forced directions
        l' = x > 0   && elem (board ! (y, x-1)) "-FL"
        r' = x < w-1 && elem (board ! (y, x+1)) "-7J"
        u' = y > 0   && elem (board ! (y-1, x)) "|F7"
        d' = y < h-1 && elem (board ! (y+1, x)) "|JL"
        fn = length $ filter id [l', r', u', d']

        forced = filter isJust [
            if l' && r' then Just '-' else Nothing,
            if u' && d' then Just '|' else Nothing,
            if r' && d' then Just 'F' else Nothing,
            if l' && d' then Just '7' else Nothing,
            if l' && u' then Just 'J' else Nothing,
            if r' && u' then Just 'L' else Nothing]

        possible = filter isJust [
            if not l_ && not r_ && not u' && not d' then Just '-' else Nothing,
            if not l' && not r' && not u_ && not d_ then Just '|' else Nothing,
            if not l' && not r_ && not u' && not d_ then Just 'F' else Nothing,
            if not l_ && not r' && not u' && not d_ then Just '7' else Nothing,
            if not l_ && not r' && not u_ && not d' then Just 'J' else Nothing,
            if not l' && not r_ && not u_ && not d' then Just 'L' else Nothing]
