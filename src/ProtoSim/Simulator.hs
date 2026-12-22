module ProtoSim.Simulator
  ( 
    SimulationResult (..),
    SimError (..),
    StepEvent (..),
    simulate,
    simulateWith,
    simulateRandom,
    isStable,
    isStableMultiset,
    getOutput,
    getMultisetOutput,
    selectAgents,
  )
where

import Data.Functor.Identity (runIdentity)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import ProtoSim.Protocol
  ( 
    Agent (..),
    Config,
    Protocol (..),
    configToMultiset,
    getInitial,
    snipeAgent,
  )
import ProtoSim.Sniper (PureSniper, Sniper (..), randomSniper)
import System.Random (StdGen, splitGen, uniformR)

data SimulationResult b = SimulationResult
  { 
    simOutput :: !b,
    simSnipes :: !Int,
    simSteps :: !Int
  }
  deriving (Eq, Show)

data SimError
  = Deadlocked
  | EmptyConfiguration
  deriving (Eq, Show)

data StepEvent a = StepEvent
  { 
    stepBefore :: !(Config a),
    stepAgent1 :: !Int,
    stepAgent2 :: !Int,
    stepAfter :: !(Config a)
  }
  deriving (Eq, Show)

simulate :: (Ord a, Eq b) => Protocol a b -> [Int] -> PureSniper a s -> StdGen -> Bool -> Either SimError (SimulationResult b)
simulate proto xs sniper gen doCheck =
  runIdentity (simulateWith proto xs sniper gen doCheck (\_ -> pure ()))

simulateRandom :: (Ord a, Eq b) => Protocol a b -> [Int] -> Float -> StdGen -> Bool -> Either SimError (SimulationResult b)
simulateRandom proto xs rate gen doCheck =
  let 
    (simGen, sniperGen) = splitGen gen
  in simulate proto xs (randomSniper sniperGen rate) simGen doCheck

simulateWith :: (Monad m, Ord a, Eq b) => Protocol a b -> [Int] -> Sniper m a s -> StdGen -> Bool -> (StepEvent a -> m ()) -> m (Either SimError (SimulationResult b))
simulateWith proto xs (Sniper initSniperState act) initialGen doCheck onStep =
  let 
    cfg0 = getInitial proto xs
    alive0 = Seq.fromList [0 .. Seq.length cfg0 - 1]
  in if Seq.null alive0
    then pure (Left EmptyConfiguration)
    else case isStable doCheck cfg0 proto of
      Just out -> pure (Right (SimulationResult out 0 0))
      Nothing -> loop cfg0 alive0 initSniperState 0 0 initialGen
  where
    delta = protoDelta proto

    loop cfg alive sniperState snipes steps gen =
      if Seq.null alive
        then pure (Left EmptyConfiguration)
        else case selectAgents cfg alive proto gen of
          Nothing ->
            case getOutput cfg proto of
              Just out -> pure (Right (SimulationResult out snipes steps))
              Nothing -> pure (Left Deadlocked)
          Just (a1, a2, nextGen) -> do
            let 
              s1 = agentState (Seq.index cfg a1)
              s2 = agentState (Seq.index cfg a2)
              (q1, q2) = delta s1 s2
              afterInteract = Seq.update a2 (Agent True q2) (Seq.update a1 (Agent True q1) cfg)
              steps' = steps + 1
            onStep (StepEvent cfg a1 a2 afterInteract)
            case isStable doCheck afterInteract proto of
              Just out -> pure (Right (SimulationResult out snipes steps'))
              Nothing -> do
                (nextSniperState, maybeKilled) <- act afterInteract sniperState
                case maybeKilled >>= \idx -> (idx,) <$> snipeAgent idx afterInteract of
                  Nothing ->
                    loop afterInteract alive nextSniperState snipes steps' nextGen
                  Just (killedIdx, afterSnipe) ->
                    let 
                      alive' = removeAliveIdx killedIdx alive
                      snipes' = snipes + 1
                    in if Seq.null alive'
                      then pure (Left EmptyConfiguration)
                      else case isStable doCheck afterSnipe proto of
                        Just out -> pure (Right (SimulationResult out snipes' steps'))
                        Nothing -> loop afterSnipe alive' nextSniperState snipes' steps' nextGen

removeAliveIdx :: Int -> Seq Int -> Seq Int
removeAliveIdx targetIdx alive =
  case Seq.elemIndexL targetIdx alive of
    Nothing -> alive
    Just pos ->
      let 
        len = Seq.length alive
      in if pos == len - 1
        then Seq.take (len - 1) alive
        else Seq.update pos (Seq.index alive (len - 1)) (Seq.take (len - 1) alive)

selectAgents :: (Eq a) => Config a -> Seq Int -> Protocol a b -> StdGen -> Maybe (Int, Int, StdGen)
selectAgents cfg alive proto initialGen
  | n < 2 = Nothing
  | otherwise = trySample maxAttempts initialGen
  where
    n = Seq.length alive
    delta = protoDelta proto
    maxAttempts = min 64 (n * n)

    isActive a1 a2 =
      let 
        s1 = agentState (Seq.index cfg a1)
        s2 = agentState (Seq.index cfg a2)
        (q1, q2) = delta s1 s2
      in not ((q1 == s1 && q2 == s2) || (q1 == s2 && q2 == s1))

    trySample 0 g = fallback g
    trySample k g =
      let 
        (r1, g1) = uniformR (0, n - 1) g
        (r2', g2) = uniformR (0, n - 2) g1
        r2 = if r2' >= r1 then r2' + 1 else r2'
        a1 = Seq.index alive r1
        a2 = Seq.index alive r2
      in if isActive a1 a2
        then Just (a1, a2, g2)
        else trySample (k - 1) g2

    fallback g =
      let 
        aliveList = foldr (:) [] alive
        pairs = [ (a1, a2) | a1 <- aliveList, a2 <- aliveList, a1 /= a2, isActive a1 a2 ]
      in case pairs of
        [] -> Nothing
        _ ->
          let 
            (idx, g1) = uniformR (0, length pairs - 1) g
            (a1, a2) = pairs !! idx
          in Just (a1, a2, g1)

getOutput :: (Ord a, Eq b) => Config a -> Protocol a b -> Maybe b
getOutput cfg proto = getMultisetOutput proto (configToMultiset cfg)

getMultisetOutput :: (Eq b) => Protocol a b -> Map a Int -> Maybe b
getMultisetOutput proto ms =
  case Map.keys ms of
    [] -> Nothing
    (s : ss) ->
      let 
        target = protoOutput proto s
      in if all (\x -> protoOutput proto x == target) ss
        then Just target
        else Nothing

isStable :: (Ord a, Eq b) => Bool -> Config a -> Protocol a b -> Maybe b
isStable doCheck cfg proto = isStableMultiset doCheck (configToMultiset cfg) proto

isStableMultiset :: (Ord a, Eq b) => Bool -> Map a Int -> Protocol a b -> Maybe b
isStableMultiset doCheck ms0 proto =
  case getMultisetOutput proto ms0 of
    Nothing -> Nothing
    Just target
      | doCheck -> if bfs (Set.singleton ms0) (Seq.singleton ms0) target then Just target else Nothing
      | otherwise -> if noActivePair ms0 then Just target else Nothing
  where
    delta = protoDelta proto
    outFn = protoOutput proto

    isSilent s1 s2 q1 q2 = (q1 == s1 && q2 == s2) || (q1 == s2 && q2 == s1)

    activeTransitions ms =
      let 
        entries = Map.toAscList ms
      in [ (s1, s1, q1, q2)
        | (s1, c1) <- entries,
          c1 >= 2,
        let 
          (q1, q2) = delta s1 s1,
        not (isSilent s1 s1 q1 q2)
      ] ++ [ (a, b, q1, q2)
        | (s1, _) : rest <- tailsNonEmpty entries,
          (s2, _) <- rest,
          (a, b) <- [(s1, s2), (s2, s1)],
        let 
          (q1, q2) = delta a b,
        not (isSilent a b q1 q2)
      ]

    tailsNonEmpty [] = []
    tailsNonEmpty xs@(_ : rest) = xs : tailsNonEmpty rest

    noActivePair ms = null (activeTransitions ms)

    decState = Map.update (\c -> if c <= 1 then Nothing else Just (c - 1))
    incState s = Map.insertWith (+) s 1

    applyTransition s1 s2 q1 q2 = incState q2 . incState q1 . decState s2 . decState s1

    bfs _ Empty _ = True
    bfs visited (cur :<| rest) target =
      stepTransitions visited rest (activeTransitions cur)
      where
        stepTransitions vis q [] = bfs vis q target
        stepTransitions vis q ((s1, s2, q1, q2) : ts)
          | outFn q1 /= target || outFn q2 /= target = False
          | otherwise =
            let 
              next = applyTransition s1 s2 q1 q2 cur
            in if Set.member next vis
              then stepTransitions vis q ts
              else stepTransitions (Set.insert next vis) (q :|> next) ts
