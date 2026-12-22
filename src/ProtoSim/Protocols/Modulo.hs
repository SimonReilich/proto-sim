module ProtoSim.Protocols.Modulo
  ( 
    State,
    input,
    delta,
    output,
    minSnipes,
    spec,
    agree,
    safeUpdate,
    get,
  )
where

import Data.Vector.Unboxed (Vector)
import Data.Vector.Unboxed qualified as VU
import ProtoSim.Protocol (Protocol (..))
import ProtoSim.Util (mostCommon)

type State = (Int, Vector Int, Int)

input :: Int -> Int -> State
input m _ =
  let 
    vecLen = m * m
  in (0, VU.generate vecLen (\i -> if i == 0 then 1 else 0), 1)

safeUpdate :: Vector Int -> [(Int, Int)] -> Vector Int
safeUpdate vec updates =
  let 
    len = VU.length vec
  in vec VU.// filter (\(i, _) -> i >= 0 && i < len) updates

delta :: Int -> State -> State -> (State, State)
delta m (l1, s1, h1) (l2, s2, h2)
  | l1 == l2 =
    if l1 >= 0 && l1 < VU.length s1
      then let 
        sumMod = (s1 VU.! l1 + s2 VU.! l1) `mod` m
        newSave = safeUpdate (agree s1 s2) [(l1, sumMod), (l1 + 1, 1)]
        h' = max (max h1 h2) (l1 + 2)
      in ((l1, newSave, h'), (l1 + 1, newSave, h'))
      else let 
        h' = max h1 h2
      in ((l1, s1, h'), (l2, s2, h'))
  | l1 >= 0 && l1 < VU.length s1 =
    let 
      h' = max h1 h2
    in if l2 >= 0 && l2 < VU.length s2
      then let 
        newSave = safeUpdate (agree s1 s2) [(l1, s1 VU.! l1), (l2, s2 VU.! l2)]
      in ((l1, newSave, h'), (l2, newSave, h'))
      else ((l1, s1, h'), (l2, safeUpdate s2 [(l1, s1 VU.! l1)], h'))
  | l2 >= 0 && l2 < VU.length s2 =
    let 
      h' = max h1 h2
    in ((l1, safeUpdate s1 [(l2, s2 VU.! l2)], h'), (l2, s2, h'))
  | otherwise =
    let 
      h' = max h1 h2
    in ((l1, s1, h'), (l2, s2, h'))

output :: Int -> State -> Int
output m (_, s, h)
  | h < 2 * m + 1 = h `mod` m
  | otherwise = mostCommon (VU.toList (VU.imap (\i a -> (a + i) `mod` m) s))

minSnipes :: Int -> [Int] -> Int -> Maybe Int
minSnipes m [x0] result
  | m <= 0 || x0 < 0 || result < 0 || result >= m || x0 < result = Nothing
  | otherwise = Just ((x0 - result) `mod` m)
minSnipes _ _ _ = Nothing

spec :: Int -> [Int] -> Maybe Int
spec m [x0]
  | m <= 0 || x0 < 0 = Nothing
  | otherwise = Just (x0 `mod` m)
spec _ _ = Nothing

agree :: Vector Int -> Vector Int -> Vector Int
agree = VU.zipWith (\v u -> if v == u then v else 0)

get :: Int -> Protocol State Int
get m
  | m <= 0 = error "ProtoSim.Protocols.Modulo.get: modulus m must be >= 1"
  | otherwise =
    Protocol
      { protoInput = input m,
        protoDelta = delta m,
        protoOutput = output m,
        protoMinSnipes = minSnipes m,
        protoSpec = spec m,
        protoDefault = 0
      }
