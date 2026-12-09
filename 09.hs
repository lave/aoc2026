import Data.Array
import Data.Maybe
import Data.List
import qualified Data.Set as Set
import Text.Parsec
import Debug.Trace

import Common

main = do
    content <- readContent
    let Right board = parse_ content
    --putStrLn $ showArray board id
    let board1 = solve1 board
    putStrLn $ show $ cost board1
    let board2 = solve2 board1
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

solve1 board = board'
    where
        (w, h) = bounds0 board
        board' = fromJust $ firstRepeat $ iterate restore board

        restore board
            -- | trace (showArray board' id) False = undefined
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


solve2 board
    | trace (showArray board id) False = undefined
    | trace ("Areas: " ++ (showL areas)) False = undefined
    | trace ("Restore options: " ++ (showL $ zip3 (map length areas) (map head areas) (map length restored))) False = undefined
    | trace ("Restore options: " ++ (showL $ restored)) False = undefined
    | otherwise = board
    where
        (w, h) = bounds0 board

        areas = findAreas board [] Set.empty

        restored = map (restoreArea board) areas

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

        restoreArea board area
            -- | trace ("ALL GATES: " ++ (show $ nub $ map snd preprocessed)) False = undefined
            | otherwise = preprocessed
            where
                restorations = restoreArea' board area []

                gates = findGates $ head restorations

                preprocessed = map preprocess restorations

                restoreArea' board [] restored = [restored]
                restoreArea' board (c@(y,x) : cs) restored
                    -- | trace (show c ++ ": " ++ show options) False = undefined
                    | otherwise = restoreds
                    where
                        options = findRestorations board c
                        restoreds = concatMap (\o -> restoreArea' (board // [(c, o)]) cs ((c, o) : restored)) options

                preprocess :: [((Int, Int), Char)] -> ([((Int, Int), Char)], [((Int, Int), (Int, Int))])
                preprocess restoration
                    | otherwise = (restoration, connections)
                    where
                        connections = findConnections restoration gates []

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

                findGates restoration
                    -- | trace ("AREA: " ++ show restoration) False = undefined
                    -- | trace ("GATES: " ++ show gates) False = undefined
                    | otherwise = gates
                    where
                        gates = concatMap findGates' restoration
                        area = map fst restoration

                        --  gate is pair (c1, c2), where c1 - coordintate of a point on good part of the board, and c2 -
                        --  coordinate on restored area
                        findGates' (c@(y,x), p) = map (,c) ext_ns
                            where
                                ns = allowedNeighbours c p
                                --  neighbour nodes which are not part of this restoration - i.e. connections to good part
                                ext_ns = filter (\c' -> not $ elem c' area) ns 
{-


                preprocess area = (area, ioConnections)
                    where
                        isConnections = 

                        gates = concatMap findGates area

                        findGates (y,x) = filter
                            where
                                p =
                                g = [
                                    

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
