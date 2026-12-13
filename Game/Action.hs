module Game.Action (Action(..), execute, parseAction) where

import Game.World 
import Data.Char (toLower)
import Data.List (find, intercalate)

data Action
  = Look
  | Move String 
  | Take ItemId
  | Examine ItemId
  | Inventory
  | Quit
  deriving (Show, Eq)


execute :: World -> GameState -> Action -> Either String (GameState, String)
execute world state action =
    case action of

        Look ->
          case currentRoom world state of
            Nothing ->
                Left "You are not in a valid room."

            Just room ->
                let roomItems = itemsInRoom world state (roomId room)
                    itemText =
                        case roomItems of
                            [] -> ""
                            _  -> "\n\nYou see:\n" ++
                                  unlines (map (\item -> "  " ++ itemName item) roomItems)
                    msg = description room ++ itemText
                in Right (state, msg)

        Inventory ->
          case playerItems state of 
            Nothing -> Left "Something went wrong while trying to retrieve player inventory."
            Just items -> 
              Right (state, "You have: " ++ intercalate "," items)

        Move destination_s -> do
          newState <- movePlayer world state destination_s
          let msg = case currentRoom world newState of
                      Just room -> roomName room
                      Nothing -> "You are not currently in a valid room. Something went wrong."
          Right (newState, msg)

        Take iid -> do
          newState <- takeItemPlayer world state iid
          let msg = "You picked up the " ++ iid ++ "."
          Right (newState, msg)

        _ -> Left "That action is not implemented yet."


findDestination :: [Destination] -> String -> Maybe Destination 
findDestination destinations input = 
  find (\destination -> 
    map toLower input `elem` aliases destination
  ) destinations

moveCharacter :: World -> GameState -> CharacterId -> String -> Either String GameState
moveCharacter world state cid destination_s =
    case characterRoom world state cid of
        Nothing ->
            Left "Character is not currently in a valid room."

        Just room ->
            case findDestination (exits room) destination_s of
                Nothing ->
                    Left "You cannot go there from here."

                Just destination ->
                    let newCharacterStates =
                            map (\(charId, charState) ->
                                if charId == cid
                                then (charId, charState
                                    { characterLocation = destRoomId destination })
                                else (charId, charState)
                            ) (characterStates state)
                    in Right (state
                        { characterStates = newCharacterStates })

movePlayer :: World -> GameState -> String -> Either String GameState
movePlayer world state destination_s =
    moveCharacter world state (playerCharacter state) destination_s

takeItem :: World -> GameState -> CharacterId -> ItemId -> Either String GameState

takeItem world state cid iid =
    case find (\item -> itemId item == iid) (items world) of
        Nothing ->
            Left "That item does not exist."

        Just item ->
            case characterRoom world state cid of
                Nothing ->
                    Left "Character is not in a valid room."

                Just room ->
                    case lookup iid (itemLocations state) of
                        Nothing ->
                            Left "That item is not available."

                        Just location ->
                            if location /= roomId room
                            then Left "That item is not here."
                            else
                                let newLocations =
                                        filter (\(itemId', _) -> itemId' /= iid)
                                            (itemLocations state)

                                    newCharacterStates =
                                        map (\(charId, charState) ->
                                            if charId == cid
                                            then (charId, charState
                                                { characterInventory =
                                                    iid : characterInventory charState
                                                })
                                            else (charId, charState)
                                        ) (characterStates state)

                                in Right (state
                                    { itemLocations = newLocations
                                    , characterStates = newCharacterStates
                                    })

takeItemPlayer :: World -> GameState -> ItemId
               -> Either String GameState
takeItemPlayer world state iid =
    takeItem world state (playerCharacter state) iid


parseAction :: String -> Either String Action
parseAction input =
    case words (map toLower input) of
        ["look"]                -> Right Look
        
        --go--
        ["go", destination_s]   -> Right (Move destination_s)
        ["east"]                -> Right (Move "east")
        ["e"]                   -> Right (Move "east")
        ["north"]               -> Right (Move "north")
        ["n"]                   -> Right (Move "north")
        ["south"]               -> Right (Move "south")
        ["s"]                   -> Right (Move "south")
        ["west"]                -> Right (Move "west")
        ["w"]                   -> Right (Move "west")
        ["northeast"]           -> Right (Move "northeast")
        ["ne"]                  -> Right (Move "northeast")
        ["southeast"]           -> Right (Move "southeast")
        ["se"]                  -> Right (Move "southeast")
        ["northwest"]           -> Right (Move "northwest")
        ["nw"]                  -> Right (Move "northwest")
        ["northeast"]           -> Right (Move "northeast")
        ["ne"]                  -> Right (Move "northeast")
        ["up"]                  -> Right (Move "up")
        ["down"]                -> Right (Move "down")
  
        --inventory--
        ["take", item_id]       -> Right (Take item_id)
        ["inventory"]           -> Right Inventory
        ["inv"]                 -> Right Inventory
    
        --game--
        ["quit"]                -> Right Quit
        _                       -> Left "I don't understand that command."
