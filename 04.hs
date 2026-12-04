import Data.Array
import Data.Maybe
import Data.List
import Text.Parsec

import Debug.Trace

import Common

main = do
    content <- readContent
    let Right barcodes = parse_ content
    putStrLn $ show $ solve1 barcodes
    putStrLn $ show $ solve2 barcodes

parse_ content = parse p "" content
    where
        p = code_p `endBy` newline <* eof
        code_p = many1 $ oneOf "roygbv?"

price barcode = fromJust $ find (can_print barcode) [1..length barcode]
    where
        can_print barcode l = can_print' barcode l 0 $ listArray (0, l-1) $ repeat '?'

        can_print' [] l i ass = True
        can_print' (c:cs) l i ass
            | c == c' || c == '?' = can_print' cs l i' ass
            | c' == '?' = can_print' cs l i' (ass // [(i, c)])
            | otherwise = False
            where
                c' = ass ! i
                i' = (i+1) `mod` l
    
solve1 barcodes = sum $ map price barcodes

solve2 barcodes = price (concat barcodes)
