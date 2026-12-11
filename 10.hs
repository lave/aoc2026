import Data.Array
import Data.Function
import Data.Maybe
import Data.List
import qualified Data.Set as Set
import qualified Data.Map as Map
import Data.Tuple
import Text.Parsec
import Debug.Trace

import Common

main = do
    content <- readContent
    let Right regions = parse_ content
    mapM_ (putStrLn . showArray id) regions
    --putStrLn $ show $ solve1 regions
    putStrLn $ show $ solve2 regions

parse_ content = parse p "" content
    where
        p = region_p `sepBy1` sep <* optional endOfLine <* eof
        sep = try (endOfLine *> endOfLine) <* lookAhead (noneOf "\r\n")
        region_p = toArray <$> line_p `sepBy` try (endOfLine <* lookAhead (noneOf "\r\n"))
        line_p = many $ oneOf ".#@S"

solve1 regions = product $ map solve regions
    where
        solve region
            -- | trace ("Moves: " ++ show moves) False = undefined
            | otherwise = sum $ map length moves
            where
                robots = filter (\c -> region ! c == '@') $ indices region

                moves = map cover robots

                cover robot = minimumBy (compare `on` length) routes
                    where
                        routes = cover' robot []

                        cover' pos visited
                            -- | trace ("POS: " ++ show pos ++ " | " ++ show visited) False = undefined
                            | p == 'S' = [visited]
                            | otherwise = concat $ filter (not . null) $ map (\n -> cover' n visited') moves
                            where
                                p = region ! pos
                                moves = filter (\c -> let p = region ! c in (not (elem c visited)) && (elem p ".S")) $ neighbours pos
                                visited' = pos : visited


solve2 regions = product $ map solve regions
    where
        solve region
            | trace ("ROBOTS: " ++ show (length robots)) False = undefined
            | trace ("L: " ++ show l) False = undefined
            | otherwise = l
            where
                robots = filter (\c -> region ! c == '@') $ indices region

                l = fromJust $ cover [robots] 0 $ Set.singleton robots

                cover front i visited
                    | trace ("FRONT # " ++ show i ++ ": " ++ show (length front)) False = undefined
                    -- | trace ("FRONT # " ++ show i ++ ": " ++ showL front) False = undefined
                    -- | trace ("VISITED: " ++ (show $ Set.size visited)) False = undefined
                    | null front = Nothing
                    | any (\rs -> all (\r -> region ! r == 'S') rs) front = Just i
                    | otherwise = cover front' (i+1) visited'
                    where
                        front' = concatMap (\rs -> cover' rs i visited) front
                        visited' = Set.union visited $ Set.fromList front'

                        cover' robots i visited
                            -- | trace ("POS: " ++ show robots ++ " -> " ++ show robots'') False = undefined
                            | otherwise = robots''
                            where
                                moves = ['D', 'L', 'R', 'U']
                                robots' = map move moves
                                robots'' = filter (\f -> Set.notMember f visited) robots'

                                move d = map move1 robots
                                    where
                                        move1 r@(y,x)
                                            | d == 'L' = if_can (y, x-1)
                                            | d == 'R' = if_can (y, x+1)
                                            | d == 'U' = if_can (y-1, x)
                                            | d == 'D' = if_can (y+1, x)
                                            where
                                                if_can r1@(y1, x1) = if elem p ".@S" then r1 else r
                                                    where
                                                        p = region ! r1
                                            
                                        
                                    


