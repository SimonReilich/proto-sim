{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE QuasiQuotes #-}

module Main (main) where

import Control.Monad (forM_, (<=<))
import Data.Text qualified as T
import ProtoSim.Protocol (Protocol (..))
import ProtoSim.Protocols.Combined qualified as Combined
import ProtoSim.Protocols.Cut qualified as Cut
import ProtoSim.Protocols.Majority qualified as Majority
import ProtoSim.Protocols.Modulo qualified as Modulo
import ProtoSim.Protocols.Pebbles qualified as Pebbles
import ProtoSim.Protocols.Tuple qualified as Tuple
import ProtoSim.Simulator
  ( 
    SimulationResult (..),
    StepEvent (..),
    simulateWith,
  )
import ProtoSim.Sniper (hoistSniper, noSniper, randomSniper)
import ProtoSim.Stats
  ( 
    StatRow (..),
    cmbStatSweep,
    cutStatSweep,
    modStatSweep,
    pStatSweep,
  )
import Render
  ( 
    combinedChunk,
    combinedOutputColour,
    cutChunk,
    cutOutputColour,
    majorityChunk,
    majorityOutputColour,
    manualSniper,
    moduloChunk,
    moduloOutputColour,
    pebblesChunk,
    pebblesOutputColour,
    printConfig,
  )
import System.Console.Docopt
  ( 
    Arguments,
    Docopt,
    Option,
    argument,
    command,
    docopt,
    getAllArgs,
    getArgOrExitWith,
    getArgWithDefault,
    isPresent,
    longOption,
    parseArgsOrExit,
    usage,
  )
import System.Environment (getArgs)
import System.Exit (die, exitSuccess)
import System.IO
  ( 
    BufferMode (LineBuffering),
    IOMode (WriteMode),
    hPutStrLn,
    hSetBuffering,
    stdout,
    withFile,
  )
import System.Random (mkStdGen, splitGen)
import Text.Colour
  ( 
    Chunk,
    Colour,
    TerminalCapabilities (With24BitColours),
    chunk,
    fore,
    putChunksUtf8With,
  )
import Text.Read (readMaybe)

patterns :: Docopt
patterns =
  [docopt|
proto-sim version 1.2.0

Usage:
  proto-sim maj [-smdrn] <x> <y>
  proto-sim pbl [-smdrn] <x0> <t>
  proto-sim cut [-smdrn] <x0> <t>
  proto-sim mod [-smdrn] <x0> <m>
  proto-sim cmb [-smdrn] <x0> <m> <t>
  proto-sim p [-smdrn] (<xi> <mi> <ti>)...
  proto-sim cutstat <x0Max> <tMin> <tMax> -srpn
  proto-sim modstat <x0Max> <mMin> <mMax> -srpn
  proto-sim cmbstat <x0Max> <mMin> <mMax> <tMin> <tMax> -srpn
  proto-sim pstat <x0Max> <mMin> <mMax> <tMin> <tMax> -srpn
  proto-sim -h

Options:
  -s=<rt>, --sniper=<rt>    Enables the sniper with rate <rt>.
  -m, --manual              Enables the manual sniper, not compatible with -d.
  -d=<dl>, --delay=<dl>     Prints the execution steps with delay <dl> [default: 0.0].
  -r=<sd>, --random=<sd>    Custom seed for random number generation.
  -p=<fl>, --path=<fl>      Path of the output file [default: out.dat].
  -n, --nocheck             Disable the check for convergence, necessary for larger inputs.
  -h, --help                Show this screen.
|]

data SomeProtocol where
  SomeProtocol :: (Ord a, Show a, Ord b, Show b) => Protocol a b -> (a -> Chunk) -> (b -> Colour) -> SomeProtocol

combineSome :: SomeProtocol -> SomeProtocol -> SomeProtocol
combineSome (SomeProtocol p1 s1 c1) (SomeProtocol p2 s2 _) =
  SomeProtocol (Tuple.get p1 p2) (either (s1 . fst) (s2 . fst)) (c1 . fst)

getArgOrExit :: Arguments -> Option -> IO String
getArgOrExit = getArgOrExitWith patterns

parseArg :: (Read a) => String -> String -> IO a
parseArg label raw =
  case readMaybe raw of
    Just val -> pure val
    Nothing  -> die ("Invalid " ++ label ++ ": " ++ show raw)

requirePositive :: String -> Int -> IO Int
requirePositive label val
  | val >= 1  = pure val
  | otherwise = die (label ++ " must be >= 1, got " ++ show val)

requireNonNegative :: String -> Int -> IO Int
requireNonNegative label val
  | val >= 0  = pure val
  | otherwise = die (label ++ " must be >= 0, got " ++ show val)

getSeed :: Arguments -> IO Int
getSeed args =
  case getArgWithDefault args "" (longOption "random") of
    ""  -> pure 0
    raw -> parseArg "seed" raw

getDelay :: Arguments -> IO Int
getDelay args =
  case getArgWithDefault args "" (longOption "delay") of
    ""  -> pure 0
    raw -> do
      secs <- parseArg "delay" raw :: IO Double
      if secs < 0
        then die "delay must be >= 0"
        else pure (round (secs * 1000000))

getSniperRate :: Arguments -> IO Float
getSniperRate args = do
  raw <- args `getArgOrExit` longOption "sniper"
  rate <- parseArg "sniper rate" raw :: IO Float
  if rate < 0
    then die "sniper rate must be >= 0"
    else pure rate

getFilePath :: Arguments -> IO FilePath
getFilePath args = args `getArgOrExit` longOption "path"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- parseArgsOrExit patterns =<< getArgs

  if args `isPresent` longOption "help"
    then putStrLn (usage patterns) >> exitSuccess
    else dispatch args

dispatch :: Arguments -> IO ()
dispatch args
  | args `isPresent` command "maj" = do
    x <- requireNonNegative "x" =<< parseArg "x" =<< args `getArgOrExit` argument "x"
    y <- requireNonNegative "y" =<< parseArg "y" =<< args `getArgOrExit` argument "y"
    runProtocol args (SomeProtocol Majority.get majorityChunk majorityOutputColour) [x, y]
  | args `isPresent` command "pbl" = do
    x0 <- requireNonNegative "x0" =<< parseArg "x0" =<< args `getArgOrExit` argument "x0"
    t <- requireNonNegative "t" =<< parseArg "t" =<< args `getArgOrExit` argument "t"
    runProtocol args (SomeProtocol (Pebbles.get t) (pebblesChunk t) pebblesOutputColour) [x0]
  | args `isPresent` command "cut" = do
    x0 <- requireNonNegative "x0" =<< parseArg "x0" =<< args `getArgOrExit` argument "x0"
    t <- requirePositive "t" =<< parseArg "t" =<< args `getArgOrExit` argument "t"
    runProtocol args (SomeProtocol (Cut.get t) (cutChunk t) (cutOutputColour t)) [x0]
  | args `isPresent` command "mod" = do
    x0 <- requireNonNegative "x0" =<< parseArg "x0" =<< args `getArgOrExit` argument "x0"
    m <- requirePositive "m" =<< parseArg "m" =<< args `getArgOrExit` argument "m"
    runProtocol args (SomeProtocol (Modulo.get m) (moduloChunk m) (moduloOutputColour m)) [x0]
  | args `isPresent` command "cmb" = do
    x0 <- requireNonNegative "x0" =<< parseArg "x0" =<< args `getArgOrExit` argument "x0"
    m <- requirePositive "m" =<< parseArg "m" =<< args `getArgOrExit` argument "m"
    t <- requirePositive "t" =<< parseArg "t" =<< args `getArgOrExit` argument "t"
    runProtocol args (SomeProtocol (Combined.get m t) (combinedChunk m t) (combinedOutputColour m t)) [x0]
  | args `isPresent` command "p" = do
    xs <- mapM (requireNonNegative "xi" <=< parseArg "xi") (args `getAllArgs` argument "xi")
    ms <- mapM (requirePositive "mi" <=< parseArg "mi") (args `getAllArgs` argument "mi")
    ts <- mapM (requirePositive "ti" <=< parseArg "ti") (args `getAllArgs` argument "ti")
    case zip3 xs ms ts of
      triples
        | length triples < 2 -> die "At least 2 protocols are required for 'p'."
        | length ms /= length xs || length ts /= length xs -> die "Each protocol requires a triple <xi> <mi> <ti>."
        | otherwise ->
          let 
            protos = [ SomeProtocol (Combined.get m t) (combinedChunk m t) (combinedOutputColour m t) | (_, m, t) <- triples ]
            combined = foldr1 combineSome protos
          in runProtocol args combined xs
  | args `isPresent` command "cutstat" = do
    x0Max <- parseArg "x0Max" =<< args `getArgOrExit` argument "x0Max"
    tMin <- requirePositive "tMin" =<< parseArg "tMin" =<< args `getArgOrExit` argument "tMin"
    tMax <- requirePositive "tMax" =<< parseArg "tMax" =<< args `getArgOrExit` argument "tMax"
    rate <- getSniperRate args
    seed <- getSeed args
    path <- getFilePath args
    let doCheck = not (args `isPresent` longOption "nocheck")
    writeStatFile path (cutStatSweep x0Max tMin tMax rate (mkStdGen seed) doCheck)
  | args `isPresent` command "modstat" = do
    x0Max <- parseArg "x0Max" =<< args `getArgOrExit` argument "x0Max"
    mMin <- requirePositive "mMin" =<< parseArg "mMin" =<< args `getArgOrExit` argument "mMin"
    mMax <- requirePositive "mMax" =<< parseArg "mMax" =<< args `getArgOrExit` argument "mMax"
    rate <- getSniperRate args
    seed <- getSeed args
    path <- getFilePath args
    let doCheck = not (args `isPresent` longOption "nocheck")
    writeStatFile path (modStatSweep x0Max mMin mMax rate (mkStdGen seed) doCheck)
  | args `isPresent` command "cmbstat" = do
    x0Max <- parseArg "x0Max" =<< args `getArgOrExit` argument "x0Max"
    mMin <- requirePositive "mMin" =<< parseArg "mMin" =<< args `getArgOrExit` argument "mMin"
    mMax <- requirePositive "mMax" =<< parseArg "mMax" =<< args `getArgOrExit` argument "mMax"
    tMin <- requirePositive "tMin" =<< parseArg "tMin" =<< args `getArgOrExit` argument "tMin"
    tMax <- requirePositive "tMax" =<< parseArg "tMax" =<< args `getArgOrExit` argument "tMax"
    rate <- getSniperRate args
    seed <- getSeed args
    path <- getFilePath args
    let doCheck = not (args `isPresent` longOption "nocheck")
    writeStatFile path (cmbStatSweep x0Max mMin mMax tMin tMax rate (mkStdGen seed) doCheck)
  | args `isPresent` command "pstat" = do
    xMax <- parseArg "x0Max" =<< args `getArgOrExit` argument "x0Max"
    mMin <- requirePositive "mMin" =<< parseArg "mMin" =<< args `getArgOrExit` argument "mMin"
    mMax <- requirePositive "mMax" =<< parseArg "mMax" =<< args `getArgOrExit` argument "mMax"
    tMin <- requirePositive "tMin" =<< parseArg "tMin" =<< args `getArgOrExit` argument "tMin"
    tMax <- requirePositive "tMax" =<< parseArg "tMax" =<< args `getArgOrExit` argument "tMax"
    rate <- getSniperRate args
    seed <- getSeed args
    path <- getFilePath args
    let doCheck = not (args `isPresent` longOption "nocheck")
    writeStatFile path (pStatSweep xMax mMin mMax tMin tMax rate (mkStdGen seed) doCheck)
  | otherwise = 
    putStrLn (usage patterns)

runProtocol :: Arguments -> SomeProtocol -> [Int] -> IO ()
runProtocol args (SomeProtocol proto toChunk outColour) xs = do
  seed <- getSeed args
  delay <- getDelay args
  let 
    doCheck = not (args `isPresent` longOption "nocheck")
    (simGen, sniperGen) = splitGen (mkStdGen seed)
    onStep (StepEvent before a1 a2 after) = do
      printConfig before a1 a2 toChunk delay
      printConfig after (-1) (-1) toChunk delay
  putStr "\nInput: "
  print xs
  putStrLn ""
  let sniperRaw = getArgWithDefault args "" (longOption "sniper")
  outcome <- case sniperRaw of
    "" 
      | args `isPresent` longOption "manual" ->
        simulateWith proto xs manualSniper simGen doCheck onStep
      | otherwise ->
        simulateWith proto xs (hoistSniper noSniper) simGen doCheck onStep
    raw -> do
      rate <- parseArg "sniper rate" raw :: IO Float
      if rate < 0
        then die "sniper rate must be >= 0"
        else simulateWith proto xs (randomSniper sniperGen rate) simGen doCheck onStep
  case outcome of
    Left err -> die ("Simulation failed: " ++ show err)
    Right (SimulationResult out snipes _) -> printEnd out (outColour out) snipes (protoMinSnipes proto xs out)

printEnd :: (Show b) => b -> Colour -> Int -> Maybe Int -> IO ()
printEnd out colour snipes maybeMin = do
  putStrLn ""
  putChunksUtf8With With24BitColours [chunk (T.pack "Output: "), fore colour (chunk (T.pack (show out)))]
  putStrLn ("\nMinimum required snipes: " ++ maybe "N/A (unreachable)" show maybeMin)
  putStrLn ("Actual amount of snipes: " ++ show snipes)

writeStatFile :: FilePath -> [Either String StatRow] -> IO ()
writeStatFile path rows =
  withFile path WriteMode $ \h -> do
    hPutStrLn h "Sn Mn Rt"
    forM_ rows $ \case
      Left err -> die ("Simulation failed during statistics sweep: " ++ err)
      Right (StatRow snipes maybeMin maybeRatio)
        | snipes == 0 -> pure ()
        | otherwise ->
            case (maybeMin, maybeRatio) of
              (Just mn, Just rt) -> hPutStrLn h (show snipes ++ " " ++ show mn ++ " " ++ show rt)
              _ -> pure ()
