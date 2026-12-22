module ProtoSim.Protocols.Combined
  ( 
    State,
    input,
    delta,
    output,
    minSnipes,
    spec,
    get,
  )
where

import Data.Vector.Unboxed qualified as VU
import ProtoSim.Protocol (Protocol (..))
import ProtoSim.Protocols.Modulo (State, safeUpdate)
import ProtoSim.Util (mostCommon)

input :: Int -> Int -> State
input m _ =
  let vecLen = max (m * m) (2 * m + 2)
   in (0, VU.generate vecLen (\i -> if i == 0 then 1 else 0), 1)

delta :: Int -> Int -> State -> State -> (State, State)
delta m t (l1, s1, h1) (l2, s2, h2)
  | l1 == l2 =
    if l1 >= 0 && l1 <= 2 * m + 1 && l1 < VU.length s1
      then
        let 
          sumMod = (s1 VU.! l1 + s2 VU.! l1) `mod` m
          updates = [(l1, sumMod), (l1 + 1, 1)]
          h' = min t (max (max h1 h2) (l1 + 2))
        in ((l1, safeUpdate s1 updates, h'), (l1 + 1, safeUpdate s2 updates, h'))
      else
        if l1 < t
          then
            let 
              h' = min t (max (l1 + 1) (max h1 h2))
            in ((l1, s1, h'), (l1 + 1, s2, h'))
          else
            let 
              h' = min t (max h1 h2)
            in ((l1, s1, h'), (l2, s2, h'))
  | l1 >= 0 && l1 <= 2 * m + 1 && l1 < VU.length s1 =
    let 
      h' = min t (max h1 h2)
    in if l2 >= 0 && l2 <= 2 * m + 1 && l2 < VU.length s2
      then
        let 
          updates = [(l1, s1 VU.! l1), (l2, s2 VU.! l2)]
        in ((l1, safeUpdate s1 updates, h'), (l2, safeUpdate s2 updates, h'))
      else ((l1, s1, h'), (l2, safeUpdate s2 [(l1, s1 VU.! l1)], h'))
  | l2 >= 0 && l2 <= 2 * m + 1 && l2 < VU.length s2 =
    let 
      h' = min t (max h1 h2)
    in ((l1, safeUpdate s1 [(l2, s2 VU.! l2)], h'), (l2, s2, h'))
  | otherwise =
    let 
      h' = min t (max h1 h2)
    in ((l1, s1, h'), (l2, s2, h'))

output :: Int -> Int -> State -> (Int, Int)
output m t (_, s, h)
  | h < 2 * m + 1 = (h `mod` m, min h t)
  | otherwise = (mostCommon (VU.toList (VU.imap (\i a -> (a + i) `mod` m) s)), min h t)

minSnipes :: Int -> Int -> [Int] -> (Int, Int) -> Maybe Int
minSnipes m t [x0] (rMod, rCut)
  | m <= 0 || x0 < 0 || rMod < 0 || rMod >= m || rCut < 0 || rCut > t || rCut > x0 = Nothing
  | rCut < t =
    if rCut `mod` m == rMod
      then Just (x0 - rCut)
      else Nothing
  | otherwise =
    let 
      x' = x0 - ((x0 - rMod) `mod` m)
    in if x' >= t
      then Just (x0 - x')
      else Nothing
minSnipes _ _ _ _ = Nothing

spec :: Int -> Int -> [Int] -> Maybe (Int, Int)
spec m t [x0]
  | m <= 0 || x0 < 0 = Nothing
  | otherwise = Just (x0 `mod` m, min x0 t)
spec _ _ _ = Nothing

get :: Int -> Int -> Protocol State (Int, Int)
get m t
  | m <= 0 = error "ProtoSim.Protocols.Combined.get: modulus m must be >= 1"
  | otherwise =
    Protocol
      { protoInput = input m,
        protoDelta = delta m (max t (2 * m + 2)),
        protoOutput = output m t,
        protoMinSnipes = minSnipes m t,
        protoSpec = spec m t,
        protoDefault = (0, min 0 t)
      }
