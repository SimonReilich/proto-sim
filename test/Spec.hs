module Main (main) where

import Data.Either (isLeft, isRight)
import Data.Vector.Unboxed qualified as VU
import ProtoSim
import ProtoSim.Protocols.Combined qualified as Combined
import ProtoSim.Protocols.Cut qualified as Cut
import ProtoSim.Protocols.Majority qualified as Majority
import ProtoSim.Protocols.Modulo qualified as Modulo
import ProtoSim.Protocols.Pebbles qualified as Pebbles
import ProtoSim.Protocols.Tuple qualified as Tuple
import System.Random (mkStdGen)
import Test.Hspec
import Test.QuickCheck

main :: IO ()
main = hspec $ do
  describe "Majority protocol" $ do
    it "computes majority without snipes" $ do
      simOutput <$> simulate Majority.get [5, 2] noSniper (mkStdGen 1) True
        `shouldBe` Right (Just True)
      simOutput <$> simulate Majority.get [2, 5] noSniper (mkStdGen 2) True
        `shouldBe` Right (Just False)
      simOutput <$> simulate Majority.get [3, 3] noSniper (mkStdGen 3) True
        `shouldBe` Right Nothing

    it "computes exact closed-form minSnipes" $ do
      Majority.minSnipes [5, 2] (Just True) `shouldBe` Just 0
      Majority.minSnipes [2, 5] (Just True) `shouldBe` Just 4
      Majority.minSnipes [5, 2] (Just False) `shouldBe` Just 4
      Majority.minSnipes [5, 2] Nothing `shouldBe` Just 3
      Majority.minSnipes [0, 3] (Just True) `shouldBe` Nothing

  describe "Pebbles protocol" $ do
    it "converges to threshold predicate without snipes" $ do
      simOutput <$> simulate (Pebbles.get 4) [4] noSniper (mkStdGen 1) True
        `shouldBe` Right True
      simOutput <$> simulate (Pebbles.get 4) [3] noSniper (mkStdGen 2) True
        `shouldBe` Right False

    it "handles unreachable True target without diverging" $ do
      Pebbles.minSnipes 5 [2] True `shouldBe` Nothing
      Pebbles.minSnipes 5 [7] False `shouldBe` Just 3
      Pebbles.minSnipes 5 [2] False `shouldBe` Just 0

  describe "Cut protocol" $ do
    it "computes min(x0, t) without snipes" $ do
      simOutput <$> simulate (Cut.get 4) [6] noSniper (mkStdGen 1) True
        `shouldBe` Right 4
      simOutput <$> simulate (Cut.get 4) [2] noSniper (mkStdGen 2) True
        `shouldBe` Right 2

    it "matches closed-form minSnipes property" $
      property $ \(Positive t) (NonNegative x0) ->
        let r = min x0 t
         in Cut.minSnipes t [x0] r === Just 0

    it "rejects impossible Cut targets" $ do
      Cut.minSnipes 4 [3] 4 `shouldBe` Nothing
      Cut.minSnipes 4 [5] 5 `shouldBe` Nothing

  describe "Modulo protocol" $ do
    it "computes x0 mod m without crashing for m=2 and m=3" $ do
      simOutput <$> simulate (Modulo.get 2) [5] noSniper (mkStdGen 1) False
        `shouldBe` Right 1
      simOutput <$> simulate (Modulo.get 3) [5] noSniper (mkStdGen 2) False
        `shouldBe` Right 2

    it "keeps Modulo.delta within vector bounds even at l1 == m^2" $ do
      let s = VU.replicate 4 0
          (q1, q2) = Modulo.delta 2 (4, s, 4) (4, s, 4)
      q1 `shouldBe` (4, s, 4)
      q2 `shouldBe` (4, s, 4)

    it "computes exact closed-form minSnipes" $ do
      Modulo.minSnipes 3 [5] 2 `shouldBe` Just 0
      Modulo.minSnipes 3 [5] 1 `shouldBe` Just 1
      Modulo.minSnipes 3 [5] 0 `shouldBe` Just 2
      Modulo.minSnipes 3 [1] 2 `shouldBe` Nothing

  describe "Combined protocol" $ do
    it "does not crash for m=2 (regression for 2*m+1 > m^2)" $ do
      simOutput <$> simulate (Combined.get 2 6) [5] noSniper (mkStdGen 1) False
        `shouldBe` Right (1, 5)

    it "computes exact closed-form minSnipes" $ do
      Combined.minSnipes 3 5 [7] (1, 5) `shouldBe` Just 0
      Combined.minSnipes 3 5 [7] (0, 5) `shouldBe` Just 1
      Combined.minSnipes 3 5 [7] (2, 2) `shouldBe` Just 5
      Combined.minSnipes 3 5 [7] (1, 2) `shouldBe` Nothing

  describe "Tuple composition" $ do
    it "routes 4 right-nested protocols to distinct indices (regression for div 2 bug)" $ do
      let p4 =
            Tuple.get
              (Combined.get 2 3)
              ( Tuple.get
                  (Combined.get 2 3)
                  (Tuple.get (Combined.get 2 3) (Combined.get 2 3))
              )
          cfg = getInitial p4 [1, 1, 1, 1]
          states = aliveStates cfg
      length [() | Left _ <- states] `shouldBe` 1
      length [() | Right (Left _, _) <- states] `shouldBe` 1
      length [() | Right (Right (Left _, _), _) <- states] `shouldBe` 1
      length [() | Right (Right (Right _, _), _) <- states] `shouldBe` 1

    it "simulates a 2-tuple Combined protocol purely" $ do
      let p2 = Tuple.get (Combined.get 2 3) (Combined.get 3 4)
      simOutput <$> simulate p2 [3, 4] noSniper (mkStdGen 42) False
        `shouldBe` Right ((1, 3), (1, 4))

  describe "Simulator" $ do
    it "runs deterministically with random snipers purely" $ do
      let r1 = simulateRandom (Cut.get 4) [6] 0.25 (mkStdGen 99) False
          r2 = simulateRandom (Cut.get 4) [6] 0.25 (mkStdGen 99) False
      r1 `shouldBe` r2
      r1 `shouldSatisfy` isRight

    it "returns EmptyConfiguration for empty inputs" $ do
      simulate (Cut.get 3) [0] noSniper (mkStdGen 1) True
        `shouldBe` Left EmptyConfiguration
      isLeft (simulate Majority.get [0, 0] noSniper (mkStdGen 1) True) `shouldBe` True

  describe "Stats" $ do
    it "runs parallel stat sweeps purely" $ do
      let rows = cutStatSweep 5 2 3 0.2 (mkStdGen 7) False
      length rows `shouldBe` 8
      all isRight rows `shouldBe` True
