module Worlds.Whodunit
  ( world,
    initialState,
  )
where

import qualified Data.Map.Strict as Map
import Game.World

world :: World
frontDoorClosed :: StateVariable
frontDoorClosed = BoolValue True
world =
  let entrance =
        Room
          "entrance"
          "*Entrance Hall*"
          [Destination ["e", "east", "dining", "dining room"] "dining_room"]
          "You are standing in a grand entrance hall. To the east is the dining room."
          ["front_door_closed"]

          [ Command ["close door", "close front door"] [StateVariableEquals "front_door_closed" (BoolValue False)] (SetStateVariable "front_door_closed" (BoolValue True))
          , Command ["open door", "open front door"] [StateVariableEquals "front_door_closed" (BoolValue True)] (SetStateVariable "front_door_closed" (BoolValue False))
          ]

      dining =
        Room
          "dining_room"
          "*Dining Room*"
          [Destination ["w", "west", "entrance hall"] "entrance"]
          "You are standing in a large dining room. To the west is the entrance hall."
          []
          []

      umbrella =
        Item
          "umbrella"
          "Umbrella"
          "A compact black umbrella, still wet."
          []

      player =
        Character
          "player"
          "Detective"
          "You are investigating a mysterious death."
          []
   in World
        { rooms =
            Map.fromList
              [ ("entrance", entrance),
                ("dining_room", dining)
              ],
          items =
            Map.fromList
              [("umbrella", umbrella)],
          characters =
            Map.fromList
              [("player", player)]
        }

initialState :: GameState
initialState =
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
          [("entrance", ["umbrella"])],
      stateVariables =
        Map.fromList
          [("front_door_closed", frontDoorClosed)]
    }
