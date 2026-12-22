{-# LANGUAGE ForeignFunctionInterface #-}
{- HLINT ignore "Use camelCase" -}

-- | C-callable FFI entry points wrapping the pure @proto-sim@ simulation library.
--
-- Return codes:
--   * @0@ - success (output pointers populated)
--   * @1@ - invalid input parameters
--   * @2@ - simulation error (deadlocked or empty configuration)
module ProtoSim.FFI
  ( 
    hs_proto_sim_maj,
    hs_proto_sim_pbl,
    hs_proto_sim_cut,
    hs_proto_sim_mod,
    hs_proto_sim_cmb,
  )
where

import Foreign.C.Types (CFloat (..), CInt (..))
import Foreign.Ptr (Ptr)
import Foreign.Storable (poke)
import ProtoSim.Protocols.Combined qualified as Combined
import ProtoSim.Protocols.Cut qualified as Cut
import ProtoSim.Protocols.Majority qualified as Majority
import ProtoSim.Protocols.Modulo qualified as Modulo
import ProtoSim.Protocols.Pebbles qualified as Pebbles
import ProtoSim.Simulator (SimulationResult (..), simulateRandom)
import System.Random (mkStdGen)

foreign export ccall "hs_proto_sim_maj"
  hs_proto_sim_maj :: CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt

foreign export ccall "hs_proto_sim_pbl"
  hs_proto_sim_pbl :: CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt

foreign export ccall "hs_proto_sim_cut"
  hs_proto_sim_cut :: CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt

foreign export ccall "hs_proto_sim_mod"
  hs_proto_sim_mod :: CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt

foreign export ccall "hs_proto_sim_cmb"
  hs_proto_sim_cmb :: CInt -> CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO CInt

hs_proto_sim_maj :: CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt
hs_proto_sim_maj x y rate seed doCheck outVal outSnipes
  | x < 0 || y < 0 || rate < 0 = pure 1
  | otherwise =
    case simulateRandom Majority.get [fromIntegral x, fromIntegral y] (realToFrac rate) (mkStdGen (fromIntegral seed)) (doCheck /= 0) of
      Left _ -> pure 2
      Right (SimulationResult out snipes _) -> do
        let 
          encoded = case out of
            Just True  -> 1
            Just False -> 0
            Nothing    -> -1
        poke outVal encoded
        poke outSnipes (fromIntegral snipes)
        pure 0

hs_proto_sim_pbl :: CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt
hs_proto_sim_pbl x0 t rate seed doCheck outVal outSnipes
  | x0 < 0 || t < 0 || rate < 0 = pure 1
  | otherwise =
    case simulateRandom (Pebbles.get (fromIntegral t)) [fromIntegral x0] (realToFrac rate) (mkStdGen (fromIntegral seed)) (doCheck /= 0) of
      Left _ -> pure 2
      Right (SimulationResult out snipes _) -> do
        poke outVal (if out then 1 else 0)
        poke outSnipes (fromIntegral snipes)
        pure 0

hs_proto_sim_cut :: CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt
hs_proto_sim_cut x0 t rate seed doCheck outVal outSnipes
  | x0 < 0 || t <= 0 || rate < 0 = pure 1
  | otherwise =
    case simulateRandom (Cut.get (fromIntegral t)) [fromIntegral x0] (realToFrac rate) (mkStdGen (fromIntegral seed)) (doCheck /= 0) of
      Left _ -> pure 2
      Right (SimulationResult out snipes _) -> do
        poke outVal (fromIntegral out)
        poke outSnipes (fromIntegral snipes)
        pure 0

hs_proto_sim_mod :: CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt
hs_proto_sim_mod x0 m rate seed doCheck outVal outSnipes
  | x0 < 0 || m <= 0 || rate < 0 = pure 1
  | otherwise =
    case simulateRandom (Modulo.get (fromIntegral m)) [fromIntegral x0] (realToFrac rate) (mkStdGen (fromIntegral seed)) (doCheck /= 0) of
      Left _ -> pure 2
      Right (SimulationResult out snipes _) -> do
        poke outVal (fromIntegral out)
        poke outSnipes (fromIntegral snipes)
        pure 0

hs_proto_sim_cmb :: CInt -> CInt -> CInt -> CFloat -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO CInt
hs_proto_sim_cmb x0 m t rate seed doCheck outMod outCut outSnipes
  | x0 < 0 || m <= 0 || t <= 0 || rate < 0 = pure 1
  | otherwise =
    case simulateRandom (Combined.get (fromIntegral m) (fromIntegral t)) [fromIntegral x0] (realToFrac rate) (mkStdGen (fromIntegral seed)) (doCheck /= 0) of
      Left _ -> pure 2
      Right (SimulationResult (rMod, rCut) snipes _) -> do
        poke outMod (fromIntegral rMod)
        poke outCut (fromIntegral rCut)
        poke outSnipes (fromIntegral snipes)
        pure 0
