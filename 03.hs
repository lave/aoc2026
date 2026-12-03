import Data.Array
import Text.Parsec
import Debug.Trace

import Common

main = do
    content <- readContent
    let Right m = parse_ content
    putStrLn $ show $ solve1 m
    putStrLn $ show $ solve2 m

parse_ content = parse p "" content
    where
        p = toArray <$> line_p `endBy` newline <* eof
        line_p = many $ oneOf ".#"

solve1 m = length $ filter is_good squares
    where
        (w, h) = bounds0 m
        squares = [(x,y,x+s,y+s) | x <- [0..w-1], y <- [0..h-1], s <- [1..min (w-x-1) (h-y-1)]]
        is_good (x1, y1, x2, y2) =
            all (\c -> m ! c == '#') [(x1,y1), (x1,y2), (x2,y1), (x2,y2)]

solve2 m = length $ filter is_good squares
    where
        (w, h) = bounds0 m
        --  note that x2 can be the same as x1, but y2 can't be the same as y1 - this is needed to
        --  count 45-degree-rotated squares once; guard for `even` is needed to ensure that square
        --  has all vertices at integer coordinates
        pairs = [(x1,y1,x2,y2) | x1 <- [0..w-1], y1 <- [0..h-1], x2 <- [x1..w-1], y2 <- [y1+1..h-1], even (x2-x1+y2-y1)]
        squares = map make_square pairs
        make_square (x1,y1,x2,y2) = (
            (x1,y1),
            (x2,y2),
            (((x1+x2)+(y2-y1)) `div` 2, ((y1+y2)-(x2-x1)) `div` 2),
            (((x1+x2)-(y2-y1)) `div` 2, ((y1+y2)+(x2-x1)) `div` 2))
        is_good (c1, c2, c3, c4) =
            all (\c@(x, y) -> x >= 0 && x < w && y >= 0 && y < h && m ! c == '#') [c1, c2, c3, c4]
