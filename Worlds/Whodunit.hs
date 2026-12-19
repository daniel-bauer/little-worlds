module Worlds.Whodunit
  ( world,
    initialState,
  )
where

import qualified Data.Map.Strict as Map
import Game.Action
import Game.World

toggleDoor :: StateVariableId -> String -> Operation
toggleDoor stateVarId doorName =
  IfElse
    (VariableHasValue stateVarId (BoolValue False))
    ( SequenceOperation
        [ SetVariable stateVarId (BoolValue True),
          Msg ("You open the " ++ doorName ++ ".")
        ]
    )
    ( SequenceOperation
        [ SetVariable stateVarId (BoolValue False),
          Msg ("You close the " ++ doorName ++ ".")
        ]
    )

-- The front door starts locked.
-- Opening it is possible only after it has been unlocked.
unlockFrontDoor :: Operation
unlockFrontDoor =
  IfElse
    (CharacterHasItem "player" "brass_key")
    ( SequenceOperation
        [ SetVariable "front_door_locked" (BoolValue False),
          Msg "You unlock the front door."
        ]
    )
    (Msg "You don't have the key.")

openFrontDoor :: Operation
openFrontDoor =
  IfElse
    (VariableHasValue "front_door_locked" (BoolValue True))
    (Msg "The front door is locked.")
    (toggleDoor "front_door_state" "front door")

frontDoor :: Feature
frontDoor =
  Feature
    { featureId = "front_door",
      featureAliases = ["front door", "door"],
      featureDesc =
        Conditional
          (VariableHasValue "front_door_locked" (BoolValue True))
          (DescriptionText "A sturdy front door. It is locked.")
          ( Conditional
              (VariableHasValue "front_door_state" (BoolValue True))
              (DescriptionText "The front door is open.")
              (DescriptionText "The front door is closed.")
          ),
      featureStateVariables =
        ["front_door_locked", "front_door_state"],
      featureOperations =
        [ ( Use Any (Exact "brass_key") (Exact (FeatureEntity "front_door")),
            unlockFrontDoor
          ),
          ( Open Any (Exact (FeatureEntity "front_door")),
            openFrontDoor
          ),
          ( Close Any (Exact (FeatureEntity "front_door")),
            toggleDoor "front_door_state" "front door"
          )
        ]
    }

diningTable :: Feature
diningTable =
  Feature
    { featureId = "dining_table",
      featureAliases = ["table", "dining table"],
      featureDesc =
        DescriptionText
          "A large oak dining table. Its polished surface shows signs of years of use.",
      featureStateVariables = [],
      featureOperations = []
    }

brassKey :: Item
brassKey =
  Item
    { itemId = "brass_key",
      itemAliases = ["brass key", "key"],
      itemDesc =
        DescriptionText
          "A small brass key, slightly tarnished with age.",
      itemStateVariables = [],
      itemOperations = []
    }

room1 :: Room
room1 =
  Room
    { roomId = "room1",
      roomName = "The Entrance Hall",
      exits =
        [ Destination
            { aliases = ["west", "w"],
              destRoomId = "room2",
              destinationCondition = Nothing
            },
          Destination
            { aliases = ["south", "s"],
              destRoomId = "room3",
              destinationCondition =
                Just (VariableHasValue "front_door_state" (BoolValue True)),
              destinationBlockedMessage = Just (DescriptionText "The door is closed.")
            }
        ],
      roomDesc =
        DescriptionText
          "A quiet entrance hall. A front door stands to the south.",
      roomFeatures = [frontDoor],
      roomInitialItems = [],
      roomStateVariables = [],
      roomOperations = []
    }

room2 :: Room
room2 =
  Room
    { roomId = "room2",
      roomName = "The Dining Room",
      exits =
        [ Destination
            { aliases = ["east", "e"],
              destRoomId = "room1",
              destinationCondition = Nothing,
              destinationBlockedMessage = Nothing
            }
        ],
      roomDesc =
        DescriptionText
          "A long dining table dominates the room.",
      roomFeatures = [diningTable],
      roomInitialItems = ["brass_key"],
      roomStateVariables = [],
      roomOperations = []
    }

room3 :: Room
room3 =
  Room
    { roomId = "room3",
      roomName = "The Patio",
      exits =
        [ Destination
            { aliases = ["north", "n"],
              destRoomId = "room1",
              destinationCondition =
                Just (VariableHasValue "front_door_state" (BoolValue True)),
              destinationBlockedMessage = Nothing
            }
        ],
      roomDesc =
        DescriptionText "A stone patio lies outside the house.",
      roomFeatures = [],
      roomInitialItems = [],
      roomStateVariables = [],
      roomOperations = []
    }

world :: World
world =
  World
    { rooms =
        Map.fromList
          [ (roomId room1, room1),
            (roomId room2, room2),
            (roomId room3, room3)
          ],
      items =
        Map.fromList
          [ (itemId brassKey, brassKey)
          ],
      characters = Map.empty,
      stateVariableDefinitions =
        Map.fromList
          [ ("front_door_locked", BoolValue True),
            ("front_door_state", BoolValue False)
          ],
      playerStartingRoom = roomId room1
    }

initialState :: Either String GameState
initialState = makeInitialState world
