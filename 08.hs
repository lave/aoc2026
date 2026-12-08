import Data.List
import Data.Maybe
import Text.Parsec
import Debug.Trace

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
    let Right (seed, start, len) = parse_ content
    --putStrLn $ show parameters
    putStrLn $ solve1 (seed, start-1, len)
    putStrLn $ solve2 (seed, start-1, len)

parse_ content = parse p "" content
    where
        p = (,,) <$> seed_p <* newline <*> start_p <* newline <*> len_p <* newline <* eof
        seed_p = (string "Seed: ") *> (many1 $ oneOf ['a'..'z'])
        start_p = (string "Password start: ") *> number_p
        len_p = (string "Password length: ") *> number_p
        number_p = readInt <$> (many1 $ oneOf ['0'..'9'])

gen seed l
    | otherwise = take l $ password
    where
        password = fst $ fromJust $ find ((>l) . length . fst) $ iterate step (seed, 1)
        step (password, n) = (password ++ (reverse $ take n $ drop (n-1) password), n+1)

solve1 (seed, start, len) = take len $ drop start $ gen seed $ start + len

solve2 (seed, start, len) = pass (seed, start + 100000000000000, len)
    where
        pass p@(seed, start, len)
            | start < 10000 = solve1 p
            | otherwise = password
            where
                --  overall structure:
                --                                      password
                --                      s         start  |
                --                      |           |    /
                --  |SEED|| |  |   |... |-----------XXXXX-----|
                --       \_____________/\____________________/
                --       fragments 0..n       fragment n+1
                --
                --  fragnemt n+1:
                --
                --  s
                --  |---------------XXXXXXXXX++++++++|
                --   \_____________/\_______/\______/
                --      rem chars   len chars
                --
                --  in the previous part of the password fragment is in reverse order, starting at position n:
                --
                --  0                  n        s'                    n+n+1
                --  |                  |        |                       |
                --  |..................|++++++++XXXXXXXXX---------------|
                --  \_________________/\_______/\_______/\_____________/
                --         n chars              len chars    rem chars
                --
                l = start - length seed
                d = 1 + 8 * (fromIntegral l)
                x = (-1 + sqrt(d)) / 2
                n = floor x
                s = (length seed) + (n+1)*n `div` 2

                rem = start - s
                s' = n+n+1 - len - rem

                password = reverse $ pass (seed, s', len)
