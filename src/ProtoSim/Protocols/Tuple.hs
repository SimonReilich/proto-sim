module ProtoSim.Protocols.Tuple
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

input :: (Int -> a) -> (Int -> c) -> b -> d -> Int -> Either (a, d) (c, b)
input i1 i2 n1 n2 x
  | x <= 0 = Left (i1 0, n2)
  | otherwise = Right (i2 (x - 1), n1)

delta ::
  (Eq b, Eq d) => (a -> a -> (a, a)) -> (c -> c -> (c, c)) -> b -> d -> (a -> b) -> (c -> d) -> Either (a, d) (c, b) -> Either (a, d) (c, b) -> (Either (a, d) (c, b), Either (a, d) (c, b))
delta d1 _ _ n2 _ _ (Left (q1, s1)) (Left (q2, s2)) =
  let 
    (q1', q2') = d1 q1 q2
    s' = if s1 == s2 then s1 else n2
  in (Left (q1', s'), Left (q2', s'))
delta _ d2 n1 _ _ _ (Right (q1, s1)) (Right (q2, s2)) =
  let 
    (q1', q2') = d2 q1 q2
    s' = if s1 == s2 then s1 else n1
  in (Right (q1', s'), Right (q2', s'))
delta _ _ _ _ o1 o2 (Left (q1, _)) (Right (q2, _)) =
  (Left (q1, o2 q2), Right (q2, o1 q1))
delta _ _ _ _ o1 o2 (Right (q1, _)) (Left (q2, _)) =
  (Right (q1, o1 q2), Left (q2, o2 q1))

output :: (a -> b) -> (c -> d) -> Either (a, d) (c, b) -> (b, d)
output o1 _ (Left (q, s)) = (o1 q, s)
output _ o2 (Right (q, s)) = (s, o2 q)

minSnipes :: ([Int] -> b -> Maybe Int) -> ([Int] -> d -> Maybe Int) -> [Int] -> (b, d) -> Maybe Int
minSnipes _ _ [] _ = Nothing
minSnipes t1 t2 (x : xs) (r1, r2) = liftA2 (+) (t1 [x] r1) (t2 xs r2)

spec :: ([Int] -> Maybe b) -> ([Int] -> Maybe d) -> [Int] -> Maybe (b, d)
spec _ _ [] = Nothing
spec f1 f2 (x : xs) = liftA2 (,) (f1 [x]) (f2 xs)

get :: (Eq b, Eq d) => Protocol a b -> Protocol c d -> Protocol (Either (a, d) (c, b)) (b, d)
get p1 p2 =
  let 
    n1 = protoDefault p1
    n2 = protoDefault p2
  in Protocol
    { protoInput = input (protoInput p1) (protoInput p2) n1 n2,
      protoDelta = delta (protoDelta p1) (protoDelta p2) n1 n2 (protoOutput p1) (protoOutput p2),
      protoOutput = output (protoOutput p1) (protoOutput p2),
      protoMinSnipes = minSnipes (protoMinSnipes p1) (protoMinSnipes p2),
      protoSpec = spec (protoSpec p1) (protoSpec p2),
      protoDefault = (n1, n2)
    }
