module Worlds.Whodunit
  ( world
  , initialState
  ) where

import Game.World
import qualified Data.Map.Strict as Map

world :: World
world =
  let entrance = Room "entrance" "*Entrance Hall*"
        [Destination ["e", "east", "dining", "dining room"] "dining_room"]
        "You are standing in a grand entrance hall. To the east is the dining room."

      dining = Room "dining_room" "*Dining Room*"
        [Destination ["w", "west", "entrance hall"] "entrance"]
        "You are standing in a large dining room. To the west is the entrance hall."

      umbrella = Item "umbrella" "Umbrella"
        "A compact black umbrella, still wet."

      player = Character "player" "Detective"
        "You are investigating a mysterious death."

  in World
      { rooms = Map.fromList
          [ ("entrance", entrance)
          , ("dining_room", dining)
          ]
      , items = Map.fromList
          [ ("umbrella", umbrella) ]
      , characters = Map.fromList
          [ ("player", player) ]
      }

initialState :: GameState
initialState =
  GameState
    { playerCharacter = "player"
    , characterStates = Map.fromList
        [ ("player", CharacterState
            { characterLocation = "entrance"
            , characterInventory = []
            })
        ]
    , itemLocations = Map.fromList
        [ ("umbrella", "entrance") ]
    , roomItems = Map.fromList
        [ ("entrance", ["umbrella"]) ]
    }