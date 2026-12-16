module Main where

import qualified Data.Map as Map
import Game.Action
import Game.World
import System.IO (hFlush, stdout)
-- import the world definition. easy to swap for a different world/game
import Worlds.Whodunit (initialState, world)

-- the main game function (tail recursive)
gameLoop :: World -> GameState -> IO ()
gameLoop world state = do
  putStr "> "
  hFlush stdout
  input <- getLine

  case parseInstruction world state (playerCharacter state) input of
    Left err -> do
      putStrLn err
      gameLoop world state
    Right Quit ->
      putStrLn "Goodbye!"
    Right instruction ->
      case execute world state instruction of
        Left err -> do
          putStrLn err
          gameLoop world state
        Right (newState, msg) -> do
          putStrLn msg
          gameLoop world newState

-- Define world and run the game
main :: IO ()
main = gameLoop world initialState
