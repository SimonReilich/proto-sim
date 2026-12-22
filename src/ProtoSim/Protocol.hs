module ProtoSim.Protocol
  ( 
    Agent (..),
    Config,
    Protocol (..),
    deltaWrapper,
    getInitial,
    aliveStates,
    aliveCount,
    configToMultiset,
    configToList,
    configFromList,
    snipeAgent,
  )
where

import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq

data Agent a = Agent
  { 
    agentAlive :: !Bool,
    agentState :: !a
  }
  deriving (Eq, Ord, Show)

type Config a = Seq (Agent a)

data Protocol a b = Protocol
  { 
    protoInput :: Int -> a,
    protoDelta :: a -> a -> (a, a),
    protoOutput :: a -> b,
    protoMinSnipes :: [Int] -> b -> Maybe Int,
    protoSpec :: [Int] -> Maybe b,
    protoDefault :: b
  }

deltaWrapper :: (a -> a -> (a, a)) -> Agent a -> Agent a -> (Agent a, Agent a)
deltaWrapper d a1@(Agent b1 s1) a2@(Agent b2 s2)
  | b1 && b2 =
    let 
      (s1', s2') = d s1 s2
    in (Agent True s1', Agent True s2')
  | otherwise = (a1, a2)

getInitial :: Protocol a b -> [Int] -> Config a
getInitial proto = Seq.fromList . go 0
  where
    mapping = protoInput proto
    go _ [] = []
    go i (x : xs)
      | x <= 0 = go (i + 1) xs
      | otherwise = replicate x (Agent True (mapping i)) ++ go (i + 1) xs

aliveStates :: Config a -> [a]
aliveStates cfg = [agentState a | a <- toList cfg, agentAlive a]

aliveCount :: Config a -> Int
aliveCount = length . aliveStates

configToMultiset :: (Ord a) => Config a -> Map a Int
configToMultiset = foldl' step Map.empty
  where
    step acc (Agent alive st)
      | alive = Map.insertWith (+) st 1 acc
      | otherwise = acc

configToList :: Config a -> [Agent a]
configToList = toList

configFromList :: [Agent a] -> Config a
configFromList = Seq.fromList

snipeAgent :: Int -> Config a -> Maybe (Config a)
snipeAgent i cfg =
  case Seq.lookup i cfg of
    Just (Agent True st) -> Just (Seq.update i (Agent False st) cfg)
    _ -> Nothing
