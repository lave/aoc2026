import Data.Function
import Data.List
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Maybe
import Text.Parsec
import Debug.Trace

import Common

main = do
    content <- readContent
    let Right wires = parse_ content
    let diags = make_diags wires
    let mid = solve1 diags
    putStrLn $ show $ mid
    let (x, y) = solve2 diags mid
    putStrLn $ show x ++ "," ++ show y

parse_ content = parse p "" content
    where
        p = (make_map . concat) <$> line_p `endBy` newline <* eof
        line_p = (\n ns -> map (n,) ns ++ map (,n) ns) <$> (num_p <* char '-') <*> (num_p `sepBy` char ',')
        num_p = readInt <$> (many1 $ oneOf ['0'..'9'])

        make_map pairs = Map.fromList $ map make_entry $ groupBy ((==) `on` fst) $ sort pairs
        make_entry pairs = (fst $ head pairs, map snd pairs)

make_diags wires = takeWhile (not . null) diags
    where
        corner = fst $ fromJust $ find ((==2) . length . snd) $ Map.toList wires
        diags = map fst $ iterate next_diag ([corner], Set.singleton(corner))

        next_diag (diag, used)
            | length diag == 1 = (diag2, Set.union used $ Set.fromList diag2)
            | otherwise = (diag'', used'')
            where
                diag2 = filter (\e -> Set.notMember e used) $ wires Map.! (head diag)

                diag' = map find_node (zip (init diag) (tail diag))
                used' = Set.union used $ Set.fromList diag'

                left = head diag
                right = last diag
                left_n = filter (\e -> Set.notMember e used') $ wires Map.! left
                right_n = filter (\e -> Set.notMember e used') $ wires Map.! right

                diag'' = left_n ++ diag' ++ right_n
                used'' = Set.union used' $ Set.fromList $ left_n ++ right_n

                find_node n@(left, top)
                    | otherwise = head $ intersect left_n top_n
                    where
                        left_n = filter (\e -> Set.notMember e used) $ wires Map.! left
                        top_n = filter (\e -> Set.notMember e used) $ wires Map.! top

solve1 diags = middle
    where
        main_diag = fst $ fromJust $ find (\(l1, l2) -> (length l1) > (length l2)) $ zip diags $ tail diags
        middle = main_diag !! (length main_diag `div` 2)

solve2 diags mid = (x0', y0')
    where
        c1 = coords 1
        c2 = coords 2
        c3 = coords 3
        c0 = coords 2026

        --   matrices for all 8 possible orientations of the grid
        matrixes = [
            (( 1, 0),
             ( 0, 1)),
            (( 0,-1),
             ( 1, 0)),
            ((-1, 0),
             ( 0,-1)),
            (( 0, 1),
             (-1, 0)),
            (( 0, 1),
             ( 1, 0)),
            (( 1, 0),
             ( 0,-1)),
            (( 0,-1),
             (-1, 0)),
            ((-1, 0),
             ( 0, 1))
            ]

        (m, dx, dy) = snd $ fromJust $ find fst $ map is_good matrixes
        (x0, y0) = mul m c0
        x0' = x0+dx
        y0' = y0+dy

        mul ((m1, m2), (m3, m4)) (x,y) = (x*m1+y*m3, x*m2+y*m4)

        --  matrix is good if, after turning the grid accordingly and shifting so that point 1
        --  is in the desired location, points 2 and 3 also are in desired locations
        is_good m = (is_good, (m, dx, dy))
            where
                (x1, y1) = mul m c1
                (x2, y2) = mul m c2
                (x3, y3) = mul m c3
                dx = 47 - x1
                dy = 30 - y1
                is_good = x2+dx == 29 && y2+dy == 59 && x3+dx == 56 && y3+dy == 35

        m_idx = length diags `div` 2
        coords n = (x, y)
            where
                line = fromJust $ findIndex (\diag -> elem n diag) diags
                col = fromJust $ elemIndex n $ diags !! line
                x = if line <= m_idx then col else col + line - m_idx
                y = line - x
