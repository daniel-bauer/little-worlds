module Main where

import qualified Data.Map as Map
import Game.Action
import Game.World
import System.IO (hFlush, stdout)

gameLoop :: World -> GameState -> IO ()
gameLoop world state = do
  putStr "> "
  hFlush stdout
  input <- getLine

  case parseAction input of
    Left err -> do
      putStrLn err
      gameLoop world state
    Right Quit ->
      putStrLn "Goodbye!"
    Right action ->
      case execute world state action of
        Left err -> do
          putStrLn err
          gameLoop world state
        Right (newState, msg) -> do
          putStrLn msg
          gameLoop world newState

main :: IO ()
main = do
  let entrance =
        Room
          "entrance"
          "*Entrance Hall*"
          [Destination ["e", "east", "dining", "dining room"] "dining_room"]
          "You are standing in a grand entrance hall. To the east is the dining room."

  let dining =
        Room
          "dining_room"
          "*Dining Room*"
          [Destination ["w", "west", "entrance hall"] "entrance"]
          "You are standing in a large dining room. To the west is the entrance hall."

  let umbrella =
        Item
          "umbrella"
          "Umbrella"
          "A compact black umbrella, still wet."

  let rooms =
        Map.fromList
          [ ("entrance", entrance),
            ("dining_room", dining)
          ]

  let items =
        Map.fromList
          [ ("umbrella", umbrella)
          ]

  let player =
        Character
          "player"
          "Detective"
          "You are investigating a mysterious death."

  let world =
        World
          { rooms = rooms,
            items = items,
            characters =
              Map.fromList
                [("player", player)]
          }

  let initialState =
        GameState
          { playerCharacter = "player",
            characterStates =
              Map.fromList
                [ ( "player",
                    CharacterState
                      { characterLocation = "entrance",
                        characterInventory = []
                      }
                  )
                ],
            itemLocations =
              Map.fromList
                [("umbrella", "entrance")],
            roomItems =
              Map.fromList
                [ ("entrance", ["umbrella"])
                ]
          }

  case currentRoom world initialState of
    Just room -> putStrLn (description room)
    Nothing -> putStrLn "Error: player is not in a valid room."

  gameLoop world initialState
