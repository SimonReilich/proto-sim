module ProtoSim.Util
  ( 
    replace,
    mostCommon,
    cartProd3,
    cartProd3self,
    splitGens,
  )
where

import Data.List (group, maximumBy, sort, unfoldr)
import Data.Ord (comparing)
import System.Random (StdGen, splitGen)

replace :: Int -> a -> [a] -> [a]
replace _ _ [] = []
replace i e (x : xs)
  | i <= 0 = e : xs
  | otherwise = x : replace (i - 1) e xs

mostCommon :: (Ord a) => [a] -> a
mostCommon [] = error "ProtoSim.Util.mostCommon: empty list"
mostCommon xs =
  case maximumBy (comparing length) (group (sort xs)) of
    (y : _) -> y
    [] -> error "ProtoSim.Util.mostCommon: unreachable empty group"

cartProd3 :: [a] -> [b] -> [c] -> [(a, b, c)]
cartProd3 xs ys zs = [(x, y, z) | x <- xs, y <- ys, z <- zs]

cartProd3self :: [a] -> [(a, a, a)]
cartProd3self xs = cartProd3 xs xs xs

splitGens :: StdGen -> [StdGen]
splitGens = unfoldr (Just . splitGen)
