{-# LANGUAGE OverloadedStrings #-}

module Dragons.Main where

import AI (ais)
import Data.IORef (IORef)
import Data.Proxy (Proxy)
import Data.Streaming.Network (bindPortTCP, getSocketTCP)
import Dragons.KangaroosAndWombats (toAITable, rules1100, rules1130)
import Dragons.KangaroosAndWombats.CodeWorld (codeWorldUI)
import Dragons.KangaroosAndWombats.Text (textUI)
import Dragons.Game (GameConfig(..), MoveSource(..), player, runGame)
import Dragons.Game.Network (mkGameSocket, send, recv, GameSocket)
import Dragons.Game.UI.Json (jsonUI)
import Dragons.Options
import Network.Socket (accept, close)
import System.Random

appMain :: IO ()
appMain = do
  options <- parseOptions (toAITable ais)

  let
    -- Only print when running in interactive mode
    putStrLnInteractive s = case optUI options of
      Json -> pure ()
      _ -> putStrLn s

    socket :: IO (Maybe (IORef GameSocket))
    socket =
      case optNetworkMode options of
        Nothing -> pure Nothing
        Just (Host port) -> do
          server <- bindPortTCP port "*"
          putStrLnInteractive "Waiting for other player to connect..."
          (s, _) <- accept server
          close server
          s' <- mkGameSocket s
          pure $ Just s'
        Just (Connect host port) -> do
          putStrLnInteractive "Connecting to remote game..."
          (s, _) <- getSocketTCP host port
          s' <- mkGameSocket s
          pure $ Just s'

    addSocketToSource
      :: MoveSource st mv Proxy
      -> IO (MoveSource st mv IORef)
    addSocketToSource source = case source of
      Human -> pure Human
      AI name f -> pure $ AI name f
      Network _ -> case optNetworkMode options of
        Nothing -> error "appMain: Network move source but no network config."
        Just (Host _) -> do
          sckt <- socket
          case sckt of
            Nothing -> error "no socket found for host"
            (Just s) -> Network <$> pure s  
        Just (Connect _ _) -> do
          sckt <- socket
          case sckt of
            Nothing -> error "no socket found for client"
            (Just s) -> Network <$> pure s

    -- generate the pieces to remove if the game is locally run or a host.
    -- otherwise the host will tell the client what pieces to remove.
    genRemovalPieces :: IO (Int, Int)
    genRemovalPieces = do
       gen1 <- getStdGen
       gen2 <- newStdGen
       let x' = fst $ uniformR (0 :: Int, (optWidth options) - 1 :: Int) gen1
       let y' = fst $ uniformR (0 :: Int, 1 :: Int) gen2
       case optNetworkMode options of
         Nothing -> pure (x', y')
         Just (Host _) -> do
           possibleSocket <- socket
           case possibleSocket of
             Nothing -> error "host with no socket!"
             Just s -> do
               send s (x', y')
               pure (x', y')
         Just (Connect _ _) -> do
           possibleSocket <- socket
           case possibleSocket of
             Nothing -> error "client with no socket!"
             Just s -> recv s

  (x, y) <- genRemovalPieces      

  -- Set up the network sockets, if we need to.
  p1Source <- addSocketToSource $ optPlayer1 options
  p2Source <- addSocketToSource $ optPlayer2 options

  let
    config = GameConfig
      { configMoveSource = player p1Source p2Source
      , configAITimeout = optTimeout options
      , configDebugFlags = optDebugFlags options
      }

    rules = (case optMode options of
      COMP1100 -> rules1100 x y
      COMP1130 -> rules1130 x y) (optHeight options) (optWidth options)

  -- Launch the UI that the command-line asked for.
  case optUI options of
    Text -> runGame rules $ textUI config
    CodeWorld -> runGame rules =<< codeWorldUI config
    Json -> runGame rules =<< jsonUI config
