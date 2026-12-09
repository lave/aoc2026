module Common where

import qualified Data.Array
import qualified Data.Char
import qualified Data.Set
import qualified Data.Either
import qualified System.Environment
import Text.Parsec

readSingleLineFile = do
    args <- System.Environment.getArgs
    content <- readFile $ head args
    let [line] = lines content
    return line

readContent = do
    args <- System.Environment.getArgs
    readFile $ head args

readInt s = read s :: Int

readsInt s = reads s :: [(Int, String)]

readsStr s = reads s :: [(String, String)]

readsChar [] = []
readsChar (' ' : s) = readsChar s
readsChar (c : s) = [(c, s)]

charToInt c = Data.Char.ord c - Data.Char.ord '0'

maybeDo r s =
    case res of
        [] -> [(Nothing, s)]
        [(r', s')] -> [(Just r', s')]
    where
        res = case s of
            [] -> []
            otherwise -> r s

firstDup l = firstDup' l Data.Set.empty 0
    where
        firstDup' [] _ _ = Nothing
        firstDup' (x : xs) xs' i
            | Data.Set.member x xs' = Just (i, x)
            | otherwise = firstDup' xs (Data.Set.insert x xs') (i + 1)

firstRepeat (x:y:rest)
    | x == y    = Just x
    | otherwise = firstRepeat (y:rest)
firstRepeat _ = Nothing

fst3 (x, _, _) = x
snd3 (_, y, _) = y
trd3 (_, _, z) = z

drop3rd (x, y, _) = (x, y)

fromLeft_ = Data.Either.fromLeft undefined
fromRight_ = Data.Either.fromRight undefined

--int_p = readInt <$> (many1 $ oneOf ['0'..'9'])
--spaces_p = many1 $ char ' '

with_remainder p = (,) <$> p <*> getInput


toArray ls = Data.Array.listArray ((0, 0), (h-1, w-1)) (concat ls)
    where
        h = length ls
        w = length $ head ls

bounds0 array = (h+1, w+1)
    where
        ((0, 0), (h, w)) = Data.Array.bounds array

showL l = show (length l) ++ " --- " ++ show l

showArray array toChar = splitToLines (Data.Array.elems array) 0 []
    where
        (_, w) = bounds0 array
        splitToLines [] _ result = reverse result
        splitToLines (v:vs) n result
            | n == w-1 =  splitToLines vs 0     ('\n' : c : result)
            | otherwise = splitToLines vs (n+1) (       c : result)
            where
                c = toChar v


data Dir = North | South | West | East deriving (Eq, Ord, Show)

toChar dir
    | dir == North = '^'
    | dir == South = 'v'
    | dir == West = '<'
    | dir == East = '>'
    
step (y, x) dir
    | dir == North = (y-1, x  )
    | dir == South = (y+1, x  )
    | dir == West  = (y,   x-1)
    | dir == East  = (y,   x+1)

neighbours (y, x) =
    [(y-1, x), (y+1, x), (y, x-1), (y, x+1)]
