module Game.Action (Action (..), execute, executeCommand, executeOperation, parseAction) where

import Data.Char (toLower)
import Data.List (find, intercalate)
import qualified Data.Map.Strict as Map
import Game.World

data Action
  = Look
  | Move String
  | Take ItemId
  | Examine ItemId
  | Inventory
  | RunCommand String
  | Quit
  deriving (Show, Eq)

examineTarget :: World -> GameState -> String -> Either String String
examineTarget world state target =
  case playerHasItemMaybe world state target of
    Just item ->
      Right (description state item)

    Nothing ->
      case currentRoom world state of
        Nothing ->
          Left "You are not in a valid room."

        Just room ->
          case roomItemObjects world state (roomId room) of
            Nothing ->
              Left "Could not retrieve room items."

            Just items ->
              case find ((== target) . itemId) items of
                Just item ->
                  Right (description state item)

                Nothing ->
                  let
                    matches feature =
                      map toLower target `elem`
                        map (map toLower) (featureAliases feature)
                  in
                    case find matches (roomFeatures room) of
                      Nothing ->
                        Left "You don't see anything like that here."

                      Just feature ->
                        Right (description state feature)

execute :: World -> GameState -> Action -> Either String (GameState, String)
execute world state action =
  case action of
    Look ->
      case currentRoom world state of
        Nothing ->
          Left "You are not in a valid room."
        Just room ->
          case roomItemObjects world state (roomId room) of
            Nothing ->
              Left "The current room does not exist in the world."
            Just roomItems ->
              let itemText = case roomItems of
                    [] -> ""
                    _ ->
                      "\n\nYou see:\n"
                        ++ unlines (map (\item -> "  " ++ itemName item) roomItems)
                  msg = description state room ++ itemText
               in Right (state, msg)
    Inventory ->
      case playerItemObjects world state of
        Nothing ->
          Left "Something went wrong while retrieving your inventory."
        Just items ->
          let msg = case items of
                [] -> "Your inventory is empty."
                _ ->
                  "You have: "
                    ++ intercalate ", " (map itemName items)
           in Right (state, msg)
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
    Examine target -> do
        msg <- examineTarget world state target
        Right (state, msg)      
    RunCommand command -> do
      newState <- executeCommand world state command
      Right (newState, "Done.")
    _ -> Left "That action is not implemented yet."

findDestination :: [Destination] -> String -> Maybe Destination
findDestination destinations input =
  find
    ( \destination ->
        map toLower input `elem` aliases destination
    )
    destinations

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
                Map.adjust
                  ( \charState ->
                      charState
                        { characterLocation = destRoomId destination
                        }
                  )
                  cid
                  (characterStates state)
           in Right
                ( state
                    { characterStates = newCharacterStates
                    }
                )

movePlayer :: World -> GameState -> String -> Either String GameState
movePlayer world state destination_s =
  moveCharacter world state (playerCharacter state) destination_s

takeItem :: World -> GameState -> CharacterId -> ItemId -> Either String GameState
takeItem world state cid iid =
  case Map.lookup iid (items world) of
    Nothing ->
      Left "That item does not exist."
    Just _ ->
      case characterRoom world state cid of
        Nothing ->
          Left "Character is not in a valid room."
        Just room ->
          case Map.lookup iid (itemLocations state) of
            Nothing ->
              Left "That item is not available."
            Just location ->
              if location /= roomId room
                then
                  Left "That item is not here."
                else
                  let newLocations =
                        Map.delete iid (itemLocations state)

                      newRoomItems =
                        Map.adjust
                          (filter (/= iid))
                          location
                          (roomItems state)

                      newCharacterStates =
                        Map.adjust
                          ( \charState ->
                              charState
                                { characterInventory =
                                    iid : characterInventory charState
                                }
                          )
                          cid
                          (characterStates state)
                   in Right
                        ( state
                            { itemLocations = newLocations,
                              roomItems = newRoomItems,
                              characterStates = newCharacterStates
                            }
                        )

takeItemPlayer ::
  World ->
  GameState ->
  ItemId ->
  Either String GameState
takeItemPlayer world state iid =
  takeItem world state (playerCharacter state) iid


executeOperation ::
  GameState ->
  Operation ->
  Either String GameState
executeOperation state (SetStateVariable sid value) =
  setStateVariable state sid value

executeCommand :: World -> GameState -> String -> Either String GameState
executeCommand world state input =
  case currentRoom world state of
    Nothing ->
      Left "Something is wrong. You are not in a valid room."
    Just room ->
      case find matches (roomCommands room) of
        Nothing ->
          Left "You cannot do that here."
        Just command ->
          if conditionsMet state (commandConditions command)
            then executeOperation state (commandOperation command)
            else Left "You cannot do this right now."
  where
    matches command =
      map toLower input
        `elem` map (map toLower) (commandAliases command)

parseAction :: String -> Either String Action
parseAction input =
  case words (map toLower input) of
    ["look"] -> Right Look
    -- go--
    ["go", destination_s] -> Right (Move destination_s)
    ["east"] -> Right (Move "east")
    ["e"] -> Right (Move "east")
    ["north"] -> Right (Move "north")
    ["n"] -> Right (Move "north")
    ["south"] -> Right (Move "south")
    ["s"] -> Right (Move "south")
    ["west"] -> Right (Move "west")
    ["w"] -> Right (Move "west")
    ["northeast"] -> Right (Move "northeast")
    ["ne"] -> Right (Move "northeast")
    ["southeast"] -> Right (Move "southeast")
    ["se"] -> Right (Move "southeast")
    ["northwest"] -> Right (Move "northwest")
    ["nw"] -> Right (Move "northwest")
    ["northeast"] -> Right (Move "northeast")
    ["ne"] -> Right (Move "northeast")
    ["up"] -> Right (Move "up")
    ["down"] -> Right (Move "down")
    -- inventory--
    ["take", item_id] -> Right (Take item_id)
    ["inventory"] -> Right Inventory
    ["inv"] -> Right Inventory
    "examine" : target -> Right (Examine (unwords target))
    -- game--
    ["quit"] -> Right Quit
    _ -> Right (RunCommand (unwords (words (map toLower input))))
