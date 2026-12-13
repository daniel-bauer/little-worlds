module Game.World (GameElement(..), Room(..), Item(..), Character(..), CharacterState(..), World(..), GameState(..), Destination(..), RoomId, ItemId, CharacterId,  characterRoom, currentRoom, itemsInRoom, characterItems, playerItems) 
where

import Data.List (find)

type RoomId = String
type ItemId = String
type CharacterId = String

class GameElement a where
    name :: a -> String
    elementDescription :: a -> String

    description :: a -> String
    description e = 
      name e ++ "\n" ++ elementDescription e

data Destination = Destination 
  {
    aliases        :: [String]
  , destRoomId     :: RoomId 
  } deriving (Show, Eq)

data Room = Room 
  { roomId    :: RoomId
  , roomName  :: String
  , exits     :: [Destination] 
  , roomDesc  :: String
  } deriving (Show, Eq)

instance GameElement Room where
    name = roomName
    elementDescription = roomDesc

data Item = Item
  { itemId    :: ItemId
  , itemName  :: String  
  , itemDesc  :: String
  } deriving (Show, Eq)

instance GameElement Item where
    name = itemName
    elementDescription = itemDesc

data Character = Character
    { characterId   :: CharacterId
    , characterName :: String
    , characterDesc :: String
    } deriving (Show, Eq)

data CharacterState = CharacterState
    { characterLocation :: RoomId
    , characterInventory :: [ItemId]
    } deriving (Show, Eq)


instance GameElement Character where
    name = characterName
    elementDescription = characterDesc 

data World = World 
  { rooms   :: [Room]
  , items   :: [Item]
  , characters :: [Character]  
  } deriving (Show, Eq)

data GameState = GameState
  { playerCharacter :: CharacterId
  , characterStates :: [(CharacterId, CharacterState)]
  , itemLocations :: [(ItemId, RoomId)]
  } deriving (Show, Eq)


findCharacterState :: GameState -> CharacterId -> Maybe CharacterState
findCharacterState state cid =
    fmap snd ( 
      find (\(id, _) -> id == cid) (characterStates state)
    )

characterRoom :: World -> GameState -> CharacterId -> Maybe Room
characterRoom world state cid =
    case findCharacterState state cid of
        Nothing -> Nothing
        Just charState ->
            let charLoc = characterLocation charState
            in find (\room -> roomId room == charLoc) (rooms world)

currentRoom :: World -> GameState -> Maybe Room
currentRoom world state =
  characterRoom world state (playerCharacter state) 

itemsInRoom :: World -> GameState -> RoomId -> [Item]
itemsInRoom world state rid =
    let itemIds =
            [ iid
            | (iid, location) <- itemLocations state
            , location == rid
            ]
    in filter (\item -> itemId item `elem` itemIds) (items world)


characterItems :: GameState -> CharacterId -> Maybe [ItemId]
characterItems state cid =
    fmap characterInventory (findCharacterState state cid)

playerItems :: GameState -> Maybe [ItemId]
playerItems state =
    characterItems state (playerCharacter state)

hasItem :: GameState -> CharacterId -> ItemId -> Bool
hasItem state cid iid =
    maybe False (\items -> iid `elem` items) (characterItems state cid)

playerHasItem :: GameState -> ItemId -> Bool
playerHasItem state iid = 
    maybe False (\items -> iid `elem` items) (playerItems state)
