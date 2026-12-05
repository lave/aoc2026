import Data.Char
import Data.Function
import Data.List
import Data.Maybe
import Numeric (showOct)
import Text.Parsec

import Common

data Button = Dig Int
    | Mul Int
    | Div Int
    | Rep Int Int
    | Oct
    | Del
    deriving (Eq, Show)

main = do
    content <- readContent
    let Right buttons = parse_ content
    putStrLn $ show $ solve1 buttons
    putStrLn $ show $ solve2 buttons

parse_ content = parse p "" content
    where
        p = button_p `sepBy` (char ' ')
        button_p = (char '[') *> b_p <* (char ']')
        b_p = dig_rep_p <|> mul_p <|> div_p <|> oct_p <|> del_p
        dig_rep_p = digOrRep <$> digit_p <*> optionMaybe (string "->" *> digit_p)
        mul_p = Mul <$> (char '*' *> digit_p)
        div_p = Div <$> (char '/' *> digit_p)
        oct_p = Oct <$ string "oct"
        del_p = Del <$ string "bksp"
        digit_p = digitToInt <$> oneOf ['0'..'9']
        digOrRep first Nothing       = Dig first
        digOrRep first (Just second) = Rep first second

apply n (Dig d) = n * 10 + d
apply n (Mul d) = n * d
apply n (Div d) = n `div` d
apply n (Rep d1 d2) = readInt $ map replace $ show n 
    where
        c1 = intToDigit d1
        c2 = intToDigit d2
        replace c
            | c == c1 = c2
            | otherwise = c
apply n Oct = readInt $ showOct n ""
apply n Del = n `div` 10

solve1 buttons = sum $ nub $ concat $ take 4 $ nums
    where
        nums = iterate applyOnce [0]
        applyOnce ns = nub $ apply <$> ns <*> buttons

applyWithLimit k n op
    | length (show n') <= k = n'
    | otherwise = n
    where
        n' = apply n op

solve2 buttons = sum same
    where
        nums = iterate applyOnce [0]
        applyOnce ns = nub $ sort $ applyWithLimit 4 <$> ns <*> buttons
        same = fst $ fromJust $ find (\(x, y) -> x == y) $ zipWith (,) nums (tail nums)
