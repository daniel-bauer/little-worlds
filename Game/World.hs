module Game.World
  ( StateVariableId,
    RoomId,
    Msg,
    ItemId,
    CharacterId,
    EntityId (..),
    StateValue (..),
    Argument (..),
    Instruction (..),
    ArgPattern (..),
    InstructionPattern (..),
    Condition (..),
    checkCondition,
    Destination (..),
    Operation (..),
    Room (..),
    Feature (..),
    Item (..),
    Character (..),
    World (..),
    GameState (..),
    Description (..),
    characterInventory,
    characterLocation,
    makeInitialState,
    getStateVariable,
    setStateVariable,
    moveCharacter,
    renderDescription,
    describeRoom,
    describeInventory,
    itemName,
    findCharacterState,
    characterRoom,
  )
where

import Data.List (find)
import qualified Data.Map.Strict as Map

type StateVariableId = String

type RoomId = String

type Msg = String

type ItemId = String

type FeatureId = String

type CharacterId = String

data EntityId
  = ItemEntity ItemId
  | CharacterEntity CharacterId
  | FeatureEntity FeatureId
  deriving (Show, Eq, Ord)

data StateValue
  = BoolValue Bool
  | IntValue Int
  | StringValue String
  deriving (Show, Eq, Ord)

getStateVariable :: GameState -> StateVariableId -> Maybe StateValue
getStateVariable state sid =
  Map.lookup sid (stateVariables state)

setStateVariable ::
  GameState ->
  StateVariableId ->
  StateValue ->
  Either String GameState
setStateVariable state sid value =
  case Map.lookup sid (stateVariables state) of
    Nothing ->
      Left ("Unknown state variable: " ++ sid)
    Just oldValue ->
      if sameType oldValue value
        then
          Right
            state
              { stateVariables = Map.insert sid value (stateVariables state)
              }
        else
          Left ("Incorrect value type for state variable: " ++ sid)
  where
    sameType (BoolValue _) (BoolValue _) = True
    sameType (IntValue _) (IntValue _) = True
    sameType (StringValue _) (StringValue _) = True
    sameType _ _ = False

moveCharacter state room characterId direction =
  case find matches (exits room) of
    Nothing ->
      Left ("You cannot go " ++ direction ++ ".")
    Just destination ->
      if not (destinationAvailable destination)
        then
          Left
            ( maybe
                ("You cannot go " ++ direction ++ ".")
                (renderDescription state)
                (destinationBlockedMessage destination)
            )
        else case Map.lookup characterId (characterStates state) of
          Nothing ->
            Left ("Unknown character: " ++ characterId)
          Just characterState ->
            let updatedCharacterState =
                  characterState
                    { characterLocation = destRoomId destination
                    }
             in Right
                  state
                    { characterStates =
                        Map.insert
                          characterId
                          updatedCharacterState
                          (characterStates state)
                    }
  where
    matches destination =
      direction `elem` aliases destination

    destinationAvailable destination =
      maybe True (checkCondition state) (destinationCondition destination)

data Argument
  = Arg0
  | Arg1
  | Arg2
  | Arg3
  deriving (Show, Eq, Ord)

data Instruction
  = LookInstr CharacterId
  | InventoryInstr CharacterId
  | MoveInstr CharacterId String
  | TakeInstr CharacterId ItemId
  | DropInstr CharacterId ItemId
  | ExamineInstr CharacterId EntityId
  | OpenInstr CharacterId EntityId
  | CloseInstr CharacterId EntityId
  | UseInstr CharacterId ItemId EntityId
  | GiveInstr CharacterId ItemId CharacterId
  | Quit
  deriving (Show, Eq, Ord)

data ArgPattern a
  = Any
  | Exact a
  deriving (Show, Eq)

data InstructionPattern
  = Look (ArgPattern CharacterId)
  | Open (ArgPattern CharacterId) (ArgPattern EntityId)
  | Close (ArgPattern CharacterId) (ArgPattern EntityId)
  | Use (ArgPattern CharacterId) (ArgPattern ItemId) (ArgPattern EntityId)
  deriving (Show, Eq)

data Condition
  = VariableHasValue StateVariableId StateValue
  | CharacterHasItem CharacterId ItemId
  deriving (Show, Eq, Ord)

checkCondition :: GameState -> Condition -> Bool
checkCondition state (VariableHasValue sid value) =
  getStateVariable state sid == Just value
checkCondition state (CharacterHasItem cid iid) =
  hasItem state cid iid

data Operation
  = SetVariable StateVariableId StateValue
  | If Condition Operation
  | IfElse Condition Operation Operation
  | SequenceOperation [Operation]
  | Msg String
  deriving (Show, Eq, Ord)

data Room = Room
  { roomId :: RoomId,
    roomName :: String,
    exits :: [Destination],
    roomDesc :: Description,
    roomFeatures :: [Feature],
    roomInitialItems :: [ItemId],
    roomStateVariables :: [StateVariableId],
    roomOperations :: [(InstructionPattern, Operation)]
  }
  deriving (Show, Eq)

data Item = Item
  { itemId :: ItemId,
    itemAliases :: [String],
    itemDesc :: Description,
    itemStateVariables :: [StateVariableId],
    itemOperations :: [(InstructionPattern, Operation)]
  }
  deriving (Show, Eq)

itemName :: Item -> String
itemName item =
  case itemAliases item of
    (first : _) -> first
    [] -> itemId item

data Destination = Destination
  { aliases :: [String],
    destRoomId :: RoomId,
    destinationCondition :: Maybe Condition,
    destinationBlockedMessage :: Maybe Description
  }
  deriving (Show, Eq)

data Feature = Feature
  { featureId :: FeatureId,
    featureAliases :: [String],
    featureDesc :: Description,
    featureStateVariables :: [StateVariableId],
    featureOperations :: [(InstructionPattern, Operation)]
  }
  deriving (Show, Eq)

data Character = Character
  { characterId :: CharacterId,
    characterName :: String,
    characterAliases :: [String],
    characterDesc :: Description,
    characterStateVariables :: [StateVariableId]
  }
  deriving (Show, Eq)

data CharacterState = CharacterState
  { characterLocation :: RoomId,
    characterInventory :: [ItemId]
  }
  deriving (Show, Eq)

data Description
  = DescriptionText String
  | Sequence [Description]
  | Conditional Condition Description Description
  deriving (Show, Eq)

renderDescription :: GameState -> Description -> String
renderDescription _ (DescriptionText text) = text
renderDescription state (Sequence parts) =
  concatMap (renderDescription state) parts
renderDescription state (Conditional condition yesDesc noDesc) =
  if checkCondition state condition
    then renderDescription state yesDesc
    else renderDescription state noDesc

describeRoom :: World -> GameState -> Room -> String
describeRoom world state room =
  roomName room
    ++ "\n"
    ++ renderDescription state (roomDesc room)
    ++ describeItems
  where
    roomItemIds =
      Map.findWithDefault [] (roomId room) (roomItems state)

    describeItems =
      case roomItemIds of
        [] -> ""
        _ ->
          "\n\nYou see here:\n"
            ++ unlines
              [ "  " ++ itemName item
              | iid <- roomItemIds,
                Just item <- [Map.lookup iid (items world)]
              ]

describeInventory :: World -> GameState -> CharacterId -> String
describeInventory world state cid =
  case Map.lookup cid (characterStates state) of
    Nothing ->
      "You aren't carrying anything."
    Just characterState ->
      case characterInventory characterState of
        [] ->
          "You aren't carrying anything."
        inventory ->
          "You are carrying:\n"
            ++ unlines
              [ "  " ++ itemName item
              | iid <- inventory,
                Just item <- [Map.lookup iid (items world)]
              ]

findCharacterState :: GameState -> CharacterId -> Maybe CharacterState
findCharacterState state cid =
  Map.lookup cid (characterStates state)

characterRoom :: World -> GameState -> CharacterId -> Maybe Room
characterRoom world state cid =
  case findCharacterState state cid of
    Nothing -> Nothing
    Just charState ->
      Map.lookup (characterLocation charState) (rooms world)

characterItems :: GameState -> CharacterId -> Maybe [ItemId]
characterItems state cid =
  fmap characterInventory (findCharacterState state cid)

characterItemObjects :: World -> GameState -> CharacterId -> Maybe [Item]
characterItemObjects world state cid =
  case characterItems state cid of
    Nothing -> Nothing
    Just itemIds ->
      traverse (\iid -> Map.lookup iid (items world)) itemIds

playerItems :: GameState -> Maybe [ItemId]
playerItems state =
  characterItems state (playerCharacter state)

playerItemObjects :: World -> GameState -> Maybe [Item]
playerItemObjects world state =
  characterItemObjects world state (playerCharacter state)

hasItem :: GameState -> CharacterId -> ItemId -> Bool
hasItem state cid iid =
  maybe False (\items -> iid `elem` items) (characterItems state cid)

-- Return the item object if the character has it, otherwise Nothing --
hasItemMaybe :: World -> GameState -> CharacterId -> ItemId -> Maybe Item
hasItemMaybe world state cid iid =
  maybe
    Nothing
    (find (\item -> itemId item == iid))
    (characterItemObjects world state cid)

playerHasItem :: GameState -> ItemId -> Bool
playerHasItem state iid =
  maybe False (\items -> iid `elem` items) (playerItems state)

playerHasItemMaybe :: World -> GameState -> ItemId -> Maybe Item
playerHasItemMaybe world state iid =
  maybe
    Nothing
    (find (\item -> itemId item == iid))
    (playerItemObjects world state)

charactersInRoom :: World -> GameState -> RoomId -> [Character]
charactersInRoom world state rid =
  [ character
  | (cid, charState) <- Map.toList (characterStates state),
    characterLocation charState == rid,
    Just character <- [Map.lookup cid (characters world)]
  ]

data World = World
  { rooms :: Map.Map RoomId Room,
    items :: Map.Map ItemId Item,
    characters :: Map.Map CharacterId Character,
    stateVariableDefinitions :: Map.Map StateVariableId StateValue,
    playerStartingRoom :: RoomId
  }
  deriving (Show, Eq)

data GameState = GameState
  { playerCharacter :: CharacterId,
    characterStates :: Map.Map CharacterId CharacterState,
    itemLocations :: Map.Map ItemId RoomId,
    roomItems :: Map.Map RoomId [ItemId],
    stateVariables :: Map.Map StateVariableId StateValue
  }
  deriving (Show, Eq)

makeInitialState :: World -> Either String GameState
makeInitialState world = do
  validateInitialItems

  Right
    GameState
      { playerCharacter = "player",
        characterStates =
          Map.singleton
            "player"
            CharacterState
              { characterLocation = playerStartingRoom world,
                characterInventory = []
              },
        itemLocations =
          Map.fromList
            [ (iid, roomId room)
            | room <- Map.elems (rooms world),
              iid <- roomInitialItems room
            ],
        roomItems =
          Map.map roomInitialItems (rooms world),
        stateVariables = stateVariableDefinitions world
      }
  where
    validateInitialItems =
      case [ (roomId room, iid)
           | room <- Map.elems (rooms world),
             iid <- roomInitialItems room,
             Map.notMember iid (items world)
           ] of
        [] -> Right ()
        ((rid, iid) : _) ->
          Left
            ( "Unknown item '"
                ++ iid
                ++ "' in initial items of room '"
                ++ rid
                ++ "'."
            )
