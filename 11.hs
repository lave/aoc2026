import Data.Char
import Data.Function
import Data.Maybe
import Data.List
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Maybe
import Text.Parsec
import Debug.Trace

import Common

data Cond = Gt Integer | Le Integer
    deriving (Eq, Show)
data Inst = Add Integer (Maybe Cond) | Sub Integer (Maybe Cond)
    deriving (Eq, Show)

main = do
    content <- readContent
    let Right instructions = parse_ content
    --putStrLn $ show instructions
    putStrLn $ show $ solve1 instructions
    putStrLn $ show $ solve2 instructions

readI s = read s :: Integer

parse_ content = parse p "" content
    where
        p = inst_p `endBy` newline <* eof
        inst_p = (string "acc = ") *> op_p
        op_p = add_p <|> sub_p
        add_p = Add <$> (string "acc + " *> number_p) <*> optionMaybe cond_p
        sub_p = Sub <$> (number_p <* string " - acc") <*> optionMaybe cond_p
        number_p = readI <$> (many1 $ oneOf ('-' : ['0'..'9']))
        cond_p = (string " if acc ") *> (gt_p <|> le_p)
        gt_p = Gt <$> (string "> " *> number_p)
        le_p = Le <$> (string "< " *> number_p)


check_cond (Gt x) acc = acc > x
check_cond (Le x) acc = acc < x

solve1 instructions = acc
    where
        acc = foldl apply 2026 instructions

        apply acc (Add x cond)
            -- | trace ("ADD " ++ show acc ++ " + " ++ show x) False = undefined
            | isNothing cond || check_cond (fromJust cond) acc = acc + x
            | otherwise = acc
        apply acc (Sub x cond)
            -- | trace ("SUB " ++ show x ++ " - " ++ show acc) False = undefined
            | isNothing cond || check_cond (fromJust cond) acc = x - acc
            | otherwise = acc


solve2 instructions = amount ranges
    where
        ranges = traceback [(2026,2027)] $ reverse instructions

        amount = sum . map (\(l, h) -> h - l)

        traceback ranges [] = ranges
        traceback ranges (i : is)
            -- | trace (show (length is + 1) ++ " : " ++ show i ++ " : " ++ show (amount ranges')) False = undefined
            -- | trace ("  " ++ show (take 100 ranges')) False = undefined
            | otherwise = traceback ranges' is
            where
                ranges' = compact $ sort $ concatMap (traceback' i) ranges

                compact (r : rs) = compact' r rs []
                    where
                        compact' c [] result = reverse (c : result)
                        compact' c@(l, h) (r@(l', h') : rs) result
                            | l' <= h = compact' (l, max h h') rs result
                            | otherwise = compact' r rs (c : result)

            
        traceback' (Add x cond) (l, h)
            | isNothing cond = [(l-x, h-x)]
            --                                                                    lb< 
            --                                        this part copied as it is    |  this part is copied with backward calculation
            | isJust lb' = let lb = fromJust lb' in [(min (lb+1) l, min (lb+1) h)] ++ [(max (lb+1) (l-x), max (lb+1) (h-x))]
            --                                                                    <hb
            --                       this part is copied with backward calculation |  this part copied as it is
            | isJust hb' = let hb = fromJust hb' in [(min hb (l-x), min hb (h-x))] ++ [(max hb l, max hb h)]
            where
                lb' = case fromJust cond of
                    Gt x -> Just x
                    _ -> Nothing
                hb' = case fromJust cond of
                    Le x -> Just x
                    _ -> Nothing

        traceback' (Sub x cond) (l, h)
            | isNothing cond = [(x-h+1, x-l+1)]
            --                                                                        lb< 
            --                                            this part copied as it is    |  this part is copied with backward calculation
            | isJust lb' = let lb = fromJust lb' in     [(min (lb+1) l, min (lb+1) h)] ++ [(max (lb+1) (x-h+1), max (lb+1) (x-l+1))]
            --                                                                        <hb
            --                           this part is copied with backward calculation |  this part copied as it is
            | isJust hb' = let hb = fromJust hb' in [(min hb (x-h+1), min hb (x-l+1))] ++ [(max hb l, max hb h)]
            where
                lb' = case fromJust cond of
                    Gt x -> Just x
                    _ -> Nothing
                hb' = case fromJust cond of
                    Le x -> Just x
                    _ -> Nothing


--  kept for debugging fast solution
solve2_slow instructions = length $ accs
    where
        accs = traceback [2026] $ reverse instructions

        traceback accs [] = accs
        traceback accs (i : is)
            -- | trace (show (length is + 1) ++ " : " ++ show i ++ " : " ++ show (length accs')) False = undefined
            -- | trace ("  " ++ show (sort $ take 300 accs')) False = undefined
            | otherwise = traceback accs' is
            where accs' = concatMap (traceback' i) accs
            
        traceback' (Add x cond) acc
            | isNothing cond = [acc - x]
            | otherwise = true_branch ++ false_branch
            where
                true_branch = if check_cond (fromJust cond) (acc - x) then [acc - x] else []
                false_branch = if not (check_cond (fromJust cond) (acc)) then [acc] else []

        traceback' (Sub x cond) acc
            | isNothing cond = [x - acc]
            | otherwise = true_branch ++ false_branch
            where
                true_branch = if check_cond (fromJust cond) (x - acc) then [x - acc] else []
                false_branch = if not (check_cond (fromJust cond) (acc)) then [acc] else []
