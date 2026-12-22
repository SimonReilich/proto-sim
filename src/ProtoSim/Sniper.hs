module ProtoSim.Sniper
  ( 
    Sniper (..),
    PureSniper,
    randomSniper,
    noSniper,
    hoistSniper,
  )
where

import Data.Functor.Identity (Identity (..), runIdentity)
import Data.Sequence qualified as Seq
import ProtoSim.Protocol (Agent (..), Config)
import System.Random (StdGen, uniformR)

data Sniper m a s = Sniper
  { 
    sniperInit :: s,
    sniperAct :: Config a -> s -> m (s, Maybe Int)
  }

type PureSniper a s = Sniper Identity a s

randomSniper :: (Applicative m) => StdGen -> Float -> Sniper m a StdGen
randomSniper initialGen chance = Sniper initialGen snipe
  where
    snipe config g =
      let 
        aliveIdxs = Seq.fromList [i | (i, Agent True _) <- zip [0 ..] (foldr (:) [] config)]
        n = Seq.length aliveIdxs
      in if n >= 2
        then let 
          (roll, g1) = uniformR (0.0 :: Float, 1.0) g
        in if roll < chance
          then let 
            (pos, g2) = uniformR (0, n - 1) g1
          in pure (g2, Just (Seq.index aliveIdxs pos))
          else pure (g1, Nothing)
        else pure (g, Nothing)

noSniper :: (Applicative m) => Sniper m a ()
noSniper = Sniper () (\_ _ -> pure ((), Nothing))

hoistSniper :: (Applicative m) => PureSniper a s -> Sniper m a s
hoistSniper (Sniper s0 act) =
  Sniper s0 (\cfg s -> pure (runIdentity (act cfg s)))
