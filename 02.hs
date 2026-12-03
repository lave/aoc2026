import Data.List
import Data.Maybe
import Text.Parsec
import Debug.Trace

import Common

main = do
    content <- readSingleLineFile
    let Right prg = parse_ content
    putStrLn $ show $ solve1 prg
    putStrLn $ show $ solve2 prg

parse_ content = parse p "" content
    where
        p = map toNum <$> (many1 $ oneOf "roygbv")
        toNum c = fromJust $ elemIndex c "roygbv"

move pos next
    | pos' <= pos = pos' + 6
    | otherwise = pos'
    where
        pos' = pos - pos `mod` 6 + next

solve1 prg = foldl move 0 prg

solve2 prg = foldl move' 0 counts'
    where
        counts = map (\l -> (head l, length l)) $ group $ sort prg
        counts' = if fst (head counts) == 0 then head counts : (reverse $ tail counts) else reverse counts
        move' pos (next, count) =
            move pos next + 6 * (count - 1)

