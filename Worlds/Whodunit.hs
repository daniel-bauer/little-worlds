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
          ( Sequence
              [ Text "You are standing in a grand entrance hall. ",
                Conditional
                  (StateVariableEquals "front_door_closed" (BoolValue True))
                  (Text "The front door is closed.")
                  (Text "The front door is standing open."),
                Text " To the east is the dining room."
              ]
          )
          [(Feature "front_door" ["front door", "door", "wooden front door"] (Text "A heavy oak door with recessed panels and an iron lock."))]
          ["front_door_closed"]
          [ Command ["close door", "close front door"] [StateVariableEquals "front_door_closed" (BoolValue False)] (SetStateVariable "front_door_closed" (BoolValue True)),
            Command ["open door", "open front door"] [StateVariableEquals "front_door_closed" (BoolValue True)] (SetStateVariable "front_door_closed" (BoolValue False))
          ]

      dining =
        Room
          "dining_room"
          "*Dining Room*"
          [Destination ["w", "west", "entrance hall"] "entrance"]
          (Text "You are standing in a large dining room. There is a long dining table. To the west is the entrance hall.")
          [(Feature "dining_table" ["dining table", "table", "long dining table"] (Text "A long oak dining table -- seats 12"))]
          []
          []

      umbrella =
        Item
          "umbrella"
          "Umbrella"
          (Text "A compact black umbrella, still wet.")
          []

      player =
        Character
          "player"
          "Detective"
          (Text "You are investigating a mysterious death.")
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
