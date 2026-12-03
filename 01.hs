import Data.List
import Text.Parsec

import Common

main = do
    content <- readContent
    let Right ids = parse_ content
    putStrLn $ show $ solve ids True
    putStrLn $ show $ solve ids False

parse_ content = parse p "" content
    where
        p = int_p `endBy` newline <* eof
        int_p = readInt <$> (many1 $ oneOf ['0'..'9'])

solve ids is_max = product $ take 3 sorted
    where
        counts = map (\l -> (head l, length l)) $ group $ sort ids
        sorted = map fst $ (if is_max then reverse else id) $ sortOn snd counts
