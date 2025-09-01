{-# LANGUAGE OverloadedStrings #-}

import Control.Monad (forever)
import qualified Data.ByteString as BS
import Data.Maybe (mapMaybe)
import Data.Text (Text, splitOn)
import Data.Text.Encoding (decodeUtf8)
import qualified Data.Text.IO as TIO
import Network.Socket
import Network.Socket.ByteString (recv)
import System.Environment (getEnv)
import System.FilePath ((</>))
import System.IO

main = do
  xdgRuntimeDir <- getEnv "XDG_RUNTIME_DIR"
  hyprlandInstance <- getEnv "HYPRLAND_INSTANCE_SIGNATURE"
  let sockPath = xdgRuntimeDir </> "hypr" </> hyprlandInstance </> ".socket2.sock"
  sock <- socket AF_UNIX Stream defaultProtocol
  connect sock (SockAddrUnix sockPath)
  forever $ readMessagesAndPrintTitle sock

readMessagesAndPrintTitle :: Socket -> IO ()
readMessagesAndPrintTitle sock = printLatestTitle . titles . messages . decodeUtf8 =<< recv sock 4096
  where
    messages = splitOn "\n"
    titles = reverse . mapMaybe messageToTitle
    printLatestTitle (latestTitle : _) = TIO.putStrLn latestTitle >> hFlush stdout
    printLatestTitle [] = pure ()

messageToTitle :: Text -> Maybe Text
messageToTitle msg =
  case messageParts of
    [msg, payload] -> title msg (splitOn "," payload)
    _ -> Nothing
  where
    messageParts = splitOn ">>" msg
    title "activewindow" (_ : title : _) = Just title
    title "windowtitlev2" (_ : title : _) = Just title
    title _ _ = Nothing
