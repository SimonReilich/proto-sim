module ProtoSim.Protocols.Cut
  ( 
    input,
    delta,
    output,
    minSnipes,
    spec,
    get,
  )
where

import ProtoSim.Protocol (Protocol (..))

input :: Int -> (Int, Int)
input _ = (1, 1)

delta :: Int -> (Int, Int) -> (Int, Int) -> ((Int, Int), (Int, Int))
delta t (l1, h1) (l2, h2)
  | l1 == l2 =
    let 
      h' = min t (max (l1 + 1) (max h1 h2))
    in ((l1, h'), (l1 + 1, h'))
  | otherwise =
    let 
      h' = min t (max h1 h2)
    in ((l1, h'), (l2, h'))

output :: Int -> (Int, Int) -> Int
output t (_, h) = min h t

minSnipes :: Int -> [Int] -> Int -> Maybe Int
minSnipes t [x0] result
  | x0 < 0 || result < 0 || result > t || result > x0 = Nothing
  | min t x0 == result = Just 0
  | otherwise = Just (x0 - result)
minSnipes _ _ _ = Nothing

spec :: Int -> [Int] -> Maybe Int
spec t [x0]
  | x0 < 0 = Nothing
  | otherwise = Just (min (max x0 0) t)
spec _ _ = Nothing

get :: Int -> Protocol (Int, Int) Int
get t =
  Protocol
    { protoInput = input,
      protoDelta = delta t,
      protoOutput = output t,
      protoMinSnipes = minSnipes t,
      protoSpec = spec t,
      protoDefault = min 0 t
    }
