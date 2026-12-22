module Render
  ( 
    hsl2Rgb,
    vec2String,
    printConfig,
    manualSniper,
    majorityChunk,
    majorityColour,
    pebblesChunk,
    pebblesColour,
    cutChunk,
    cutColour,
    moduloChunk,
    moduloColour,
    combinedChunk,
    combinedColour,
    majorityOutputColour,
    pebblesOutputColour,
    cutOutputColour,
    moduloOutputColour,
    combinedOutputColour,
  )
where

import Control.Concurrent (threadDelay)
import Data.List (intercalate)
import Data.Text qualified as T
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word8)
import ProtoSim.Protocol (Agent (..), Config, configToList)
import ProtoSim.Protocols.Combined qualified as Combined
import ProtoSim.Protocols.Cut qualified as Cut
import ProtoSim.Protocols.Majority qualified as Majority
import ProtoSim.Protocols.Modulo qualified as Modulo
import ProtoSim.Protocols.Pebbles qualified as Pebbles
import ProtoSim.Sniper (Sniper (..))
import System.IO (hFlush, stdout)
import Text.Colour
  ( Chunk,
    Colour,
    TerminalCapabilities (With24BitColours),
    back,
    bold,
    chunk,
    colorRGB,
    colourRGB,
    faint,
    fore,
    italic,
    putChunksUtf8With,
    slowBlinking,
  )
import Text.Read (readMaybe)

hsl2Rgb :: Float -> Float -> Float -> (Word8, Word8, Word8)
hsl2Rgb h s l
  | s == 0 =
    let 
      gray = round (clamp01 l * 255)
    in (gray, gray, gray)
  | otherwise =
    let 
      q = if l < 0.5 then l * (1 + s) else l + s - l * s
      p = 2 * l - q
    in ( round (hue2Rgb p q (h + 1 / 3) * 255), round (hue2Rgb p q h * 255), round (hue2Rgb p q (h - 1 / 3) * 255) )
  where
    clamp01 x = max 0 (min 1 x)

hue2Rgb :: Float -> Float -> Float -> Float
hue2Rgb p q t
  | t < 0     = hue2Rgb p q (t + 1)
  | t > 1     = hue2Rgb p q (t - 1)
  | t < 1 / 6 = p + (q - p) * 6 * t
  | t < 1 / 2 = q
  | t < 2 / 3 = p + (q - p) * (2 / 3 - t) * 6
  | otherwise = p

vec2String :: (Show a) => [a] -> String
vec2String xs = "(" ++ intercalate "|" (map show xs) ++ ")"

printConfig :: Config a -> Int -> Int -> (a -> Chunk) -> Int -> IO ()
printConfig cfg s1 s2 stringify delay = do
  threadDelay delay
  putChunksUtf8With With24BitColours (go (configToList cfg) s1 s2)
  where
    go [] _ _ = [chunk (T.pack "\n")]
    go (Agent alive st : rest) a1 a2
      | not alive = chunk (T.pack "  ") : italic (faint (stringify st)) : go rest (a1 - 1) (a2 - 1)
      | a1 == 0 || a2 == 0 = chunk (T.pack "  ") : back (colorRGB 255 255 255) (slowBlinking (bold (stringify st))) : go rest (a1 - 1) (a2 - 1)
      | otherwise = chunk (T.pack "  ") : stringify st : go rest (a1 - 1) (a2 - 1)

manualSniper :: Sniper IO a Bool
manualSniper = Sniper True snipe
  where
    snipe cfg enabled
      | not enabled || null (configToList cfg) = pure (False, Nothing)
      | otherwise = do
        putStr "\nAgent to be sniped (-1 to stop, 0 to skip): "
        hFlush stdout
        line <- getLine
        let len = length (configToList cfg)
        case readMaybe line :: Maybe Int of
          Just (-1) -> pure (False, Nothing)
          Just idx
            | idx > 0 && idx <= len -> pure (True, Just (idx - 1))
            | otherwise -> pure (True, Nothing)
          Nothing -> do
            putStrLn "Invalid input; skipping snipe."
            pure (True, Nothing)

rgbColour :: (Word8, Word8, Word8) -> Colour
rgbColour (r, g, b) = colourRGB r g b

majorityColour :: Majority.State -> Colour
majorityColour st =
  rgbColour $ case Majority.output st of
    Just True  -> hsl2Rgb 0.3 1.0 0.5
    Nothing    -> hsl2Rgb 0.5 1.0 0.5
    Just False -> hsl2Rgb 0.0 1.0 0.5

majorityChunk :: Majority.State -> Chunk
majorityChunk st = fore (majorityColour st) (chunk (T.pack (show st)))

pebblesColour :: Int -> Int -> Colour
pebblesColour t l = rgbColour (hsl2Rgb (if Pebbles.output t l then 0.3 else 0.0) 1.0 0.5)

pebblesChunk :: Int -> Int -> Chunk
pebblesChunk t l = fore (pebblesColour t l) (chunk (T.pack (show l)))

cutColour :: Int -> (Int, Int) -> Colour
cutColour t st =
  let 
    h = Cut.output t st
    hue = if t <= 0 then 0 else fromIntegral h / fromIntegral t
  in rgbColour (hsl2Rgb hue 1.0 0.5)

cutChunk :: Int -> (Int, Int) -> Chunk
cutChunk t st@(l, h) = fore (cutColour t st) (chunk (T.pack ("(" ++ show l ++ ";" ++ show h ++ ")")))

moduloColour :: Int -> Modulo.State -> Colour
moduloColour m st =
  let 
    val = Modulo.output m st
  in rgbColour (hsl2Rgb (fromIntegral val / fromIntegral m) 1.0 0.5)

moduloChunk :: Int -> Modulo.State -> Chunk
moduloChunk m st@(l, s, h) = fore (moduloColour m st) (chunk (T.pack ("(" ++ show l ++ ";" ++ vec2String (VU.toList s) ++ ";" ++ show h ++ ")")))

combinedColour :: Int -> Int -> Combined.State -> Colour
combinedColour m t st =
  let 
    (rMod, rCut) = Combined.output m t st
    sat = if t <= 0 then 1.0 else 0.75 * (fromIntegral rCut / fromIntegral t) + 0.25
  in rgbColour (hsl2Rgb (fromIntegral rMod / fromIntegral m) sat 0.5)

combinedChunk :: Int -> Int -> Combined.State -> Chunk
combinedChunk m t st@(l, s, h) = fore (combinedColour m t st) (chunk (T.pack ("(" ++ show l ++ ";" ++ vec2String (VU.toList s) ++ ";" ++ show h ++ ")")))

majorityOutputColour :: Maybe Bool -> Colour
majorityOutputColour out =
  rgbColour $ case out of
    Just True  -> hsl2Rgb 0.3 1.0 0.5
    Nothing    -> hsl2Rgb 0.5 1.0 0.5
    Just False -> hsl2Rgb 0.0 1.0 0.5

pebblesOutputColour :: Bool -> Colour
pebblesOutputColour b = rgbColour (hsl2Rgb (if b then 0.3 else 0.0) 1.0 0.5)

cutOutputColour :: Int -> Int -> Colour
cutOutputColour t h =
  let 
    hue = if t <= 0 then 0 else fromIntegral h / fromIntegral t
  in rgbColour (hsl2Rgb hue 1.0 0.5)

moduloOutputColour :: Int -> Int -> Colour
moduloOutputColour m val = rgbColour (hsl2Rgb (fromIntegral val / fromIntegral m) 1.0 0.5)

combinedOutputColour :: Int -> Int -> (Int, Int) -> Colour
combinedOutputColour m t (rMod, rCut) =
  let 
    sat = if t <= 0 then 1.0 else 0.75 * (fromIntegral rCut / fromIntegral t) + 0.25
  in rgbColour (hsl2Rgb (fromIntegral rMod / fromIntegral m) sat 0.5)
