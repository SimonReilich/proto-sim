module ProtoSim.Protocols.Pebbles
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

input :: Int -> Int
input _ = 1

delta :: Int -> Int -> Int -> (Int, Int)
delta t l1 l2
  | l1 + l2 < t = (0, l1 + l2)
  | otherwise = (t, t)

output :: Int -> Int -> Bool
output t l = l >= t

minSnipes :: Int -> [Int] -> Bool -> Maybe Int
minSnipes t [x0] result
  | x0 < 0 = Nothing
  | result =
    if x0 >= t 
      then Just 0 
      else Nothing
  | otherwise =
    if x0 < t
      then Just 0
      else if t >= 1
        then Just (x0 - t + 1)
        else Nothing
minSnipes _ _ _ = Nothing

spec :: Int -> [Int] -> Maybe Bool
spec t [x0]
  | x0 < 0 = Nothing
  | otherwise = Just (x0 >= t)
spec _ _ = Nothing

get :: Int -> Protocol Int Bool
get t =
  Protocol
    { protoInput = input,
      protoDelta = delta t,
      protoOutput = output t,
      protoMinSnipes = minSnipes t,
      protoSpec = spec t,
      protoDefault = 0 >= t
    }
