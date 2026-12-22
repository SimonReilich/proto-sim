module ProtoSim.Stats
  ( 
    StatRow (..),
    runStatSweep,
    cutStatSweep,
    modStatSweep,
    cmbStatSweep,
    pStatSweep,
  )
where

import Control.Parallel.Strategies (Strategy, parMap)
import ProtoSim.Protocol (Protocol (..))
import ProtoSim.Protocols.Combined qualified as Combined
import ProtoSim.Protocols.Cut qualified as Cut
import ProtoSim.Protocols.Modulo qualified as Modulo
import ProtoSim.Protocols.Tuple qualified as Tuple
import ProtoSim.Simulator (SimulationResult (..), simulateRandom)
import ProtoSim.Util (cartProd3, cartProd3self, splitGens)
import System.Random (StdGen)

data StatRow = StatRow
  { 
    statSnipes :: !Int,
    statMinSnipes :: !(Maybe Int),
    statRatio :: !(Maybe Double)
  }
  deriving (Eq, Show)

runStatSweep :: (Ord a, Eq b) => [(Protocol a b, [Int])] -> Float -> StdGen -> Bool -> [Either String StatRow]
runStatSweep cases rate baseGen doCheck =
  parMap rStatResult runOne (zip cases (splitGens baseGen))
  where
    rStatResult :: Strategy (Either String StatRow)
    rStatResult res@(Right (StatRow sn mn rt)) =
      sn `seq` forceMaybe mn `seq` forceMaybe rt `seq` pure res
    rStatResult res@(Left err) =
      length err `seq` pure res

    forceMaybe :: Maybe a -> ()
    forceMaybe Nothing = ()
    forceMaybe (Just x) = x `seq` ()

    runOne ((proto, xs), gen) =
      case simulateRandom proto xs rate gen doCheck of
        Left err -> Left (show err)
        Right (SimulationResult out snipes _) ->
          let 
            minSn = protoMinSnipes proto xs out
            ratio = if snipes == 0 then Nothing else fmap (\m -> fromIntegral m / fromIntegral snipes) minSn
          in Right (StatRow snipes minSn ratio)

cutStatSweep :: Int -> Int -> Int -> Float -> StdGen -> Bool -> [Either String StatRow]
cutStatSweep x0Max tMin tMax rate gen doCheck =
  let 
    cases = [(Cut.get t, [x0]) | x0 <- [2 .. x0Max], t <- [tMin .. tMax]]
  in runStatSweep cases rate gen doCheck

modStatSweep :: Int -> Int -> Int -> Float -> StdGen -> Bool -> [Either String StatRow]
modStatSweep x0Max mMin mMax rate gen doCheck =
  let 
    cases = [(Modulo.get m, [x0]) | x0 <- [2 .. x0Max], m <- [mMin .. mMax]]
  in runStatSweep cases rate gen doCheck

cmbStatSweep :: Int -> Int -> Int -> Int -> Int -> Float -> StdGen -> Bool -> [Either String StatRow]
cmbStatSweep x0Max mMin mMax tMin tMax rate gen doCheck =
  let 
    cases = [ (Combined.get m t, [x0]) | x0 <- [2 .. x0Max], m <- [mMin .. mMax], t <- [tMin .. tMax] ]
  in runStatSweep cases rate gen doCheck

pStatSweep :: Int -> Int -> Int -> Int -> Int -> Float -> StdGen -> Bool -> [Either String StatRow]
pStatSweep xMax mMin mMax tMin tMax rate gen doCheck =
  let 
    xs = filter (\(x0, x1, x2) -> x0 <= x1 && x1 <= x2) (cartProd3self [1 .. xMax])
    ms = filter (\(m0, m1, m2) -> m0 < m1 && m1 < m2) (cartProd3self [mMin .. mMax])
    ts = filter (\(t0, t1, t2) -> t0 < t1 && t1 < t2) (cartProd3self [tMin .. tMax])
    cases = [ ( Tuple.get (Combined.get m0 t0) (Tuple.get (Combined.get m1 t1) (Combined.get m2 t2)), [x0, x1, x2] ) | ((x0, x1, x2), (m0, m1, m2), (t0, t1, t2)) <- cartProd3 xs ms ts ]
  in runStatSweep cases rate gen doCheck
