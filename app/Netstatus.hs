module Main where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Data.List (intercalate)
import System.Environment (getArgs)
import System.IO
import Text.Printf (printf)

type DurationSeconds = Int

data InterfaceStats = InterfaceStats
  { txBytes :: Integer,
    rxBytes :: Integer
  }
  deriving (Show, Eq)

readInterfaceStats :: String -> IO InterfaceStats
readInterfaceStats intf = do
  let statsFile f = "/sys/class/net/" <> intf <> "/statistics/" <> f
  tx <- readFile $ statsFile "tx_bytes"
  rx <- readFile $ statsFile "rx_bytes"
  pure $ InterfaceStats (read tx) (read rx)

scaledNumber :: Int -> String
scaledNumber n = printf "%s%s" sigfigs suffix
  where
    fmt numDigits
      | numDigits > 9 = (printf "%d" (n `div` 1000000000), "G")
      | numDigits == 9 = (printf "%d" (n `div` 1000000), "M")
      | numDigits == 8 = (printf "%d" (n `div` 1000000), "M")
      | numDigits == 7 = (printf "%.1f" (fromIntegral n / (1000000 :: Double)), "M")
      | numDigits == 6 = (printf "%d" (n `div` 1000), "K")
      | numDigits == 5 = (printf "%d" (n `div` 1000), "K")
      | numDigits == 4 = (printf "%.1f" (fromIntegral n / (1000 :: Double)), "K")
      | otherwise = ("-", "")
    (sigfigs, suffix) = fmt . length . show $ n

reportTraffic :: InterfaceStats -> InterfaceStats -> DurationSeconds -> String
reportTraffic prev curr tdelta = paddedNumber rxDiff <> "/" <> paddedNumber txDiff
  where
    paddedNumber :: Int -> String
    paddedNumber = printf "%4s" . scaledNumber
    txDiff :: Int
    txDiff = fromIntegral $ (txBytes curr - txBytes prev) `div` fromIntegral tdelta
    rxDiff :: Int
    rxDiff = fromIntegral $ (rxBytes curr - rxBytes prev) `div` fromIntegral tdelta

doTheThing :: String -> DurationSeconds -> InterfaceStats -> IO ()
doTheThing intf tdelta prevStats = do
  threadDelay (tdelta * 1000000)
  newStats <- readInterfaceStats intf
  putStrLn $ reportTraffic prevStats newStats tdelta
  hFlush stdout
  doTheThing intf tdelta newStats

main :: IO ()
main = do
  args <- getArgs
  let tdelta = 2
  case args of
    (intf : _) -> do
      initialStats <- readInterfaceStats intf
      doTheThing intf tdelta initialStats
    _ -> putStrLn "Need to specify interface"
