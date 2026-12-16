module Game.World
  ( GameElement (..),
    Room (..),
    Item (..),
    Character (..),
    Feature (..),
    CharacterState (..),
    World (..),
    GameState (..),
    Destination (..),
    StateVariable (..),
    Command (..),
    Operation (..),
    Condition (..),
    Description (..),
    EntityId (..),
    Instruction (..),
    RoomId,
    ItemId,
    CharacterId,
    FeatureId,
    StateVariableId,
    characterRoom,
    currentRoom,
    roomItemObjects,
    characterItemObjects,
    playerItemObjects,
    hasItemMaybe,
    playerHasItemMaybe,
    charactersInRoom,
    setStateVariable,
    getStateVariable,
    evaluateCondition,
    conditionsMet,
    
  )
where

import Data.List (find)
import qualified Data.Map.Strict as Map

type RoomId = String

type ItemId = String

type CharacterId = String

type StateVariableId = String

type FeatureId = String

data EntityId
  = ItemEntity ItemId
  | FeatureEntity RoomId FeatureId
  | CharacterEntity CharacterId
  deriving (Show, Eq)

class GameElement a where
  name :: a -> String
  elementDescription :: a -> Description

  description :: GameState -> a -> String
  description state e =
    name e ++ "\n" ++ renderDescription state (elementDescription e)

data Destination = Destination
  { aliases :: [String],
    destRoomId :: RoomId
  }
  deriving (Show, Eq)

data Room = Room
  { roomId :: RoomId,
    roomName :: String,
    exits :: [Destination],
    roomDesc :: Description,
    roomFeatures :: [Feature],
    roomStateVariables :: [StateVariableId],
    roomCommands :: [Command]
  }
  deriving (Show, Eq)

instance GameElement Room where
  name = roomName
  elementDescription = roomDesc

data Item = Item
  { itemId :: ItemId,
    itemName :: String,
    itemDesc :: Description,
    itemStateVariables :: [StateVariableId]
  }
  deriving (Show, Eq)

instance GameElement Item where
  name = itemName
  elementDescription = itemDesc

data Feature = Feature
  { featureId :: String,
    featureAliases :: [String],
    featureDesc :: Description
  }
  deriving (Show, Eq)

instance GameElement Feature where
  name = featureId
  elementDescription = featureDesc

data Character = Character
  { characterId :: CharacterId,
    characterName :: String,
    characterDesc :: Description,
    characterStateVariables :: [StateVariableId]
  }
  deriving (Show, Eq)

data CharacterState = CharacterState
  { characterLocation :: RoomId,
    characterInventory :: [ItemId]
  }
  deriving (Show, Eq)

instance GameElement Character where
  name = characterName
  elementDescription = characterDesc

data StateVariable
  = BoolValue Bool
  | IntValue Int
  | StringValue String
  deriving (Show, Eq)

data World = World
  { rooms :: Map.Map RoomId Room,
    items :: Map.Map ItemId Item,
    characters :: Map.Map CharacterId Character
  }
  deriving (Show, Eq)

data GameState = GameState
  { playerCharacter :: CharacterId,
    characterStates :: Map.Map CharacterId CharacterState,
    itemLocations :: Map.Map ItemId RoomId,
    roomItems :: Map.Map RoomId [ItemId],
    stateVariables :: Map.Map StateVariableId StateVariable
  }
  deriving (Show, Eq)

data Instruction
  = Look CharacterId
  | Inventory CharacterId
  | Move CharacterId String
  | Take CharacterId ItemId
  | Examine CharacterId EntityId
  | Open CharacterId EntityId
  | Close CharacterId EntityId
  | Use CharacterId ItemId EntityId
  | Give CharacterId ItemId CharacterId
  | Quit
  deriving (Show, Eq)

findCharacterState :: GameState -> CharacterId -> Maybe CharacterState
findCharacterState state cid =
  Map.lookup cid (characterStates state)

characterRoom :: World -> GameState -> CharacterId -> Maybe Room
characterRoom world state cid =
  case findCharacterState state cid of
    Nothing -> Nothing
    Just charState ->
      Map.lookup (characterLocation charState) (rooms world)

currentRoom :: World -> GameState -> Maybe Room
currentRoom world state =
  characterRoom world state (playerCharacter state)

itemsInRoom :: World -> GameState -> RoomId -> Maybe [ItemId]
itemsInRoom world state rid =
  case Map.lookup rid (rooms world) of
    Nothing -> Nothing
    Just _ ->
      -- ensure the room exists
      Just (Map.findWithDefault [] rid (roomItems state))

roomItemObjects :: World -> GameState -> RoomId -> Maybe [Item]
roomItemObjects world state rid =
  case itemsInRoom world state rid of
    Nothing -> Nothing
    Just itemIds ->
      traverse (\iid -> Map.lookup iid (items world)) itemIds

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

getStateVariable ::
  GameState ->
  StateVariableId ->
  Maybe StateVariable
getStateVariable state sid =
  Map.lookup sid (stateVariables state)

setStateVariable ::
  GameState ->
  StateVariableId ->
  StateVariable ->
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

data Command = Command
  { commandAliases :: [String],
    commandConditions :: [Condition],
    commandOperation :: Operation
  }
  deriving (Show, Eq)

data Operation
  = SetStateVariable StateVariableId StateVariable
  deriving (Show, Eq)

data Condition
  = StateVariableEquals StateVariableId StateVariable
  deriving (Show, Eq)

evaluateCondition :: GameState -> Condition -> Bool
evaluateCondition state (StateVariableEquals sid value) =
  getStateVariable state sid == Just value

conditionsMet :: GameState -> [Condition] -> Bool
conditionsMet state = all (evaluateCondition state) -- note: all returns True for empty list --

-- a mini description language for room and item descriptions --
data Description
  = Text String
  | Sequence [Description]
  | Conditional Condition Description Description
  deriving (Show, Eq)

renderDescription :: GameState -> Description -> String
renderDescription _ (Text text) = text -- just return the text --
renderDescription state (Sequence parts) =
  concatMap (renderDescription state) parts -- render each sequence, then concat --
renderDescription state (Conditional condition yesdesc nodesc) =
  if evaluateCondition state condition
    then renderDescription state yesdesc
    else renderDescription state nodesc
