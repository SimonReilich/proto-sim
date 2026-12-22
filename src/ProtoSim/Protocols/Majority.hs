module ProtoSim.Protocols.Majority
  ( 
    State (..),
    input,
    active,
    delta,
    output,
    minSnipes,
    spec,
    get,
  )
where

import ProtoSim.Protocol (Protocol (..))

data State
  = Y !Bool
  | T !Bool
  | N !Bool
  deriving (Eq, Ord)

instance Show State where
  show :: State -> String
  show (Y a) = (if a then "A" else "P") ++ "_y"
  show (T a) = (if a then "A" else "P") ++ "_t"
  show (N a) = (if a then "A" else "P") ++ "_n"

input :: Int -> State
input x = if even x then Y True else N True

active :: State -> Bool
active (Y a) = a
active (T a) = a
active (N a) = a

delta :: State -> State -> (State, State)
delta (Y True) (T True) = (Y True, Y False)
delta (Y True) (N True) = (T True, T False)
delta (T True) (N True) = (N True, N False)
delta (T True) (T True) = (T True, T False)
delta (Y True) second
  | active second = (Y True, second)
  | otherwise = (Y True, Y False)
delta (T True) second
  | active second = (T True, second)
  | otherwise = (T True, T False)
delta (N True) second
  | active second = (N True, second)
  | otherwise = (N True, N False)
delta first second = (first, second)

output :: State -> Maybe Bool
output (Y _) = Just True
output (T _) = Nothing
output (N _) = Just False

minSnipes :: [Int] -> Maybe Bool -> Maybe Int
minSnipes [x, y] target
  | x < 0 || y < 0 = Nothing
  | otherwise =
    case target of
      Just True
        | x > y -> Just 0
        | x >= 1 -> Just (y - x + 1)
        | otherwise -> Nothing
      Just False
        | x < y -> Just 0
        | y >= 1 -> Just (x - y + 1)
        | otherwise -> Nothing
      Nothing -> Just (abs (x - y))
minSnipes _ _ = Nothing

spec :: [Int] -> Maybe (Maybe Bool)
spec [x, y]
  | x < 0 || y < 0 = Nothing
  | x == y = Just Nothing
  | otherwise = Just (Just (x > y))
spec _ = Nothing

get :: Protocol State (Maybe Bool)
get =
  Protocol
    { protoInput = input,
      protoDelta = delta,
      protoOutput = output,
      protoMinSnipes = minSnipes,
      protoSpec = spec,
      protoDefault = Nothing
    }
