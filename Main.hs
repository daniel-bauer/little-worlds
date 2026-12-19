module Main where

import qualified Data.Map.Strict as Map
import Game.Action
import Game.World
import System.IO (hFlush, stdout)
import Worlds.Whodunit (initialState, world)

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
      case Map.lookup (playerCharacter state) (characterStates state) of
        Nothing ->
          putStrLn "Error: Player character not found."
        Just characterState ->
          let currentRoom = characterLocation characterState
           in case execute world state currentRoom instruction of
                Left err -> do
                  putStrLn err
                  gameLoop world state
                Right (newState, msg) -> do
                  putStrLn msg
                  gameLoop world newState

main :: IO ()
main =
  case initialState of
    Left err ->
      putStrLn ("Error initializing game: " ++ err)
    Right state -> do
      case Map.lookup (playerStartingRoom world) (rooms world) of
        Nothing ->
          putStrLn "Error: Starting room not found."
        Just room -> do
          putStrLn (roomName room)
          gameLoop world state
