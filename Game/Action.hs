module Game.Action
  ( Instruction (..),
    execute,
    executeCommand,
    executeOperation,
    parseInstruction,
  )
where

import Data.Char (toLower)
import Data.List (find, intercalate)
import qualified Data.Map.Strict as Map
import Game.World

examineTarget
  :: World
  -> GameState
  -> CharacterId
  -> EntityId
  -> Either String String
examineTarget world state cid target =
  case characterRoom world state cid of
    Nothing ->
      Left "You are not in a valid room."
    Just room ->
      case target of
        ItemEntity iid ->
          case hasItemMaybe world state cid iid of
            Just item ->
              Right (description state item)
            Nothing ->
              case roomItemObjects world state (roomId room) of
                Nothing ->
                  Left "Could not retrieve room items."
                Just roomItems ->
                  case find ((== iid) . itemId) roomItems of
                    Just item ->
                      Right (description state item)
                    Nothing ->
                      Left "You don't see anything like that here."

        FeatureEntity rid fid ->
          if rid /= roomId room
            then Left "You don't see anything like that here."
            else
              case find ((== fid) . featureId) (roomFeatures room) of
                Just feature ->
                  Right (description state feature)
                Nothing ->
                  Left "You don't see anything like that here."

        CharacterEntity targetCid ->
          case find
            ((== targetCid) . characterId)
            (charactersInRoom world state (roomId room))
            of
              Just character ->
                Right (description state character)
              Nothing ->
                Left "You don't see anyone like that here."


execute :: World -> GameState -> Instruction -> Either String (GameState, String)
execute world state instruction =
  case instruction of
    Look cid ->
      case characterRoom world state cid of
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

    Inventory cid ->
      case characterItemObjects world state cid of
        Nothing ->
          Left "Something went wrong while retrieving your inventory."
        Just items ->
          let msg = case items of
                [] -> "Your inventory is empty."
                _ ->
                  "You have: "
                    ++ intercalate ", " (map itemName items)
           in Right (state, msg)

    Move cid destination -> do
      newState <- moveCharacter world state cid destination
      let msg = case characterRoom world newState cid of
            Just room -> roomName room
            Nothing -> "You are not currently in a valid room. Something went wrong."
      Right (newState, msg)

    Take cid iid -> do
      newState <- takeItem world state cid iid
      Right (newState, "You picked up the " ++ iid ++ ".")

    Examine cid target -> do
      msg <- examineTarget world state cid target
      Right (state, msg)

    Open _ _ ->
      Left "Open is not implemented yet."

    Close _ _ ->
      Left "Close is not implemented yet."

    Use _ _ _ ->
      Left "Use is not implemented yet."

    Give _ _ _ ->
      Left "Give is not implemented yet."

    Quit ->
      Left "Quit is not implemented yet."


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

parseInstruction
  :: World
  -> GameState
  -> CharacterId
  -> String
  -> Either String Instruction
parseInstruction world state cid input =
  case words (map toLower input) of
    ["look"] ->
      Right (Look cid)

    -- movement
    ["go", destination] -> move destination
    ["east"] -> move "east"
    ["e"] -> move "east"
    ["north"] -> move "north"
    ["n"] -> move "north"
    ["south"] -> move "south"
    ["s"] -> move "south"
    ["west"] -> move "west"
    ["w"] -> move "west"
    ["northeast"] -> move "northeast"
    ["ne"] -> move "northeast"
    ["southeast"] -> move "southeast"
    ["se"] -> move "southeast"
    ["northwest"] -> move "northwest"
    ["nw"] -> move "northwest"
    ["southwest"] -> move "southwest"
    ["sw"] -> move "southwest"
    ["up"] -> move "up"
    ["down"] -> move "down"

    -- inventory and items
    ["take", iid] ->
      Right (Take cid iid)

    ["inventory"] ->
      Right (Inventory cid)

    ["inv"] ->
      Right (Inventory cid)

    -- examination
    "examine" : target ->
      examine (unwords target)

    "look" : target ->
      examine (unwords target)

    -- game
    ["quit"] ->
      Right Quit

    _ ->
      Left "I don't understand that instruction."

  where
    move destination =
      Right (Move cid destination)

    examine target =
      case parseTarget world state cid target of
        Nothing ->
          Left "You don't see anything like that here."
        Just entityId ->
          Right (Examine cid entityId)


parseTarget :: World -> GameState -> CharacterId -> String -> Maybe EntityId
parseTarget world state cid input =
  case characterRoom world state cid of
    Nothing -> Nothing
    Just room ->
      let target = map toLower input
          matches text = target == map toLower text
       in case roomItemObjects world state (roomId room) of
            Nothing -> Nothing
            Just roomItems ->
              case find (matches . itemName) roomItems of
                Just item ->
                  Just (ItemEntity (itemId item))
                Nothing ->
                  case find
                    (\feature -> any matches (featureAliases feature))
                    (roomFeatures room)
                    of
                      Just feature ->
                        Just (FeatureEntity (roomId room) (featureId feature))
                      Nothing ->
                        case find
                          (matches . characterName)
                          (charactersInRoom world state (roomId room))
                          of
                            Just character ->
                              Just (CharacterEntity (characterId character))
                            Nothing -> Nothing