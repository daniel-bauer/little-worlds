module Game.Action
  ( runOperation,
    matchesArgPattern,
    matchesInstruction,
    findOperation,
    execute,
    parseInstruction,
  )
where

import Control.Monad (foldM)
import Data.Char (toLower)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Game.World

runOperation ::
  World ->
  GameState ->
  Operation ->
  Either String (GameState, Msg)
runOperation _ state (SetVariable sid value) = do
  newState <- setStateVariable state sid value
  Right (newState, "")
runOperation world state (If condition operation)
  | checkCondition state condition =
      runOperation world state operation
  | otherwise =
      Right (state, "")
runOperation world state (IfElse condition op1 op2) =
  runOperation
    world
    state
    (if checkCondition state condition then op1 else op2)
runOperation world state (SequenceOperation operations) =
  foldM runStep (state, "") operations
  where
    runStep (currentState, currentMsg) operation = do
      (newState, newMsg) <- runOperation world currentState operation
      let combinedMsg
            | null currentMsg = newMsg
            | null newMsg = currentMsg
            | otherwise = currentMsg ++ "\n" ++ newMsg
      Right (newState, combinedMsg)
runOperation _ state (Msg message) =
  Right (state, message)

matchesArgPattern :: (Eq a) => ArgPattern a -> a -> Bool
matchesArgPattern Any _ = True
matchesArgPattern (Exact expected) actual = expected == actual

matchesInstruction :: InstructionPattern -> Instruction -> Bool
matchesInstruction (Look pChar) (LookInstr char) =
  matchesArgPattern pChar char
matchesInstruction (Open pChar pEntity) (OpenInstr char entity) =
  matchesArgPattern pChar char
    && matchesArgPattern pEntity entity
matchesInstruction (Close pChar pEntity) (CloseInstr char entity) =
  matchesArgPattern pChar char
    && matchesArgPattern pEntity entity
matchesInstruction (Use pChar pItem pTarget) (UseInstr cid iid target) =
  matchesArgPattern pChar cid
    && matchesArgPattern pItem iid
    && matchesArgPattern pTarget target
matchesInstruction _ _ = False

findOperation ::
  World ->
  GameState ->
  Room ->
  Instruction ->
  Maybe Operation
findOperation world state room instruction =
  firstMatch
    ( [roomOperations room]
        ++ map featureOperations (roomFeatures room)
        ++ map itemOperations roomItemsFound
        ++ map itemOperations inventoryItems
    )
  where
    roomItemsFound =
      [ item
      | itemId <- Map.findWithDefault [] (roomId room) (roomItems state),
        Just item <- [Map.lookup itemId (items world)]
      ]

    inventoryItems =
      case Map.lookup (playerCharacter state) (characterStates state) of
        Nothing -> []
        Just characterState ->
          [ item
          | itemId <- characterInventory characterState,
            Just item <- [Map.lookup itemId (items world)]
          ]

    firstMatch operationLists =
      case [ operation
           | operations <- operationLists,
             (pattern, operation) <- operations,
             matchesInstruction pattern instruction
           ] of
        [] -> Nothing
        (operation : _) -> Just operation

takeItem ::
  GameState ->
  CharacterId ->
  ItemId ->
  Either String GameState
takeItem state cid iid =
  case Map.lookup cid (characterStates state) of
    Nothing ->
      Left ("Unknown character: " ++ cid)
    Just characterState ->
      let rid = characterLocation characterState
          availableItems = Map.findWithDefault [] rid (roomItems state)
       in if iid `notElem` availableItems
            then Left "You don't see that item here."
            else
              let updatedCharacterState =
                    characterState
                      { characterInventory =
                          iid : characterInventory characterState
                      }
                  updatedRoomItems =
                    filter (/= iid) availableItems
               in Right
                    state
                      { characterStates =
                          Map.insert
                            cid
                            updatedCharacterState
                            (characterStates state),
                        roomItems =
                          Map.insert rid updatedRoomItems (roomItems state),
                        itemLocations =
                          Map.delete iid (itemLocations state)
                      }

dropItem ::
  GameState ->
  CharacterId ->
  ItemId ->
  Either String GameState
dropItem state cid iid =
  case Map.lookup cid (characterStates state) of
    Nothing ->
      Left ("Unknown character: " ++ cid)
    Just characterState ->
      let rid = characterLocation characterState
          inventory = characterInventory characterState
       in if iid `notElem` inventory
            then Left "You aren't carrying that item."
            else
              let updatedCharacterState =
                    characterState
                      { characterInventory = filter (/= iid) inventory
                      }
                  updatedRoomItems =
                    iid : Map.findWithDefault [] rid (roomItems state)
               in Right
                    state
                      { characterStates =
                          Map.insert
                            cid
                            updatedCharacterState
                            (characterStates state),
                        roomItems =
                          Map.insert rid updatedRoomItems (roomItems state),
                        itemLocations =
                          Map.insert iid rid (itemLocations state)
                      }

execute ::
  World ->
  GameState ->
  RoomId ->
  Instruction ->
  Either String (GameState, Msg)
execute world state rid instruction =
  case Map.lookup rid (rooms world) of
    Nothing ->
      Left ("Unknown room: " ++ rid)
    Just room ->
      case instruction of
        LookInstr _ ->
          Right (state, describeRoom world state room)
        ExamineInstr _ entityId ->
          case entityId of
            ItemEntity iid ->
              -- examine item
              case Map.lookup iid (items world) of
                Nothing ->
                  Left "You cannot find that item."
                Just item ->
                  Right (state, renderDescription state (itemDesc item))
            FeatureEntity fid ->
              -- examine feature
              case find
                ((== fid) . featureId)
                (roomFeatures room) of
                Nothing ->
                  Left "You cannot find that feature."
                Just feature ->
                  Right (state, renderDescription state (featureDesc feature))
            CharacterEntity _ ->
              -- examine character
              Left "You cannot examine that character yet."
        MoveInstr characterId direction ->
          case moveCharacter state room characterId direction of
            Left err -> Left err
            Right newState ->
              let msg =
                    case characterRoom world newState characterId of
                      Nothing ->
                        "You are not currently in a valid room. Something went wrong."
                      Just newRoom ->
                        roomName newRoom
               in Right (newState, "You go " ++ direction ++ ".\n" ++ msg)
        TakeInstr cid iid ->
          case takeItem state cid iid of
            Left err -> Left err
            Right newState ->
              case Map.lookup iid (items world) of
                Nothing -> Left ("Unknown item: " ++ iid)
                Just item ->
                  Right (newState, "You take the " ++ itemName item ++ ".")
        DropInstr cid iid ->
          case dropItem state cid iid of
            Left err -> Left err
            Right newState ->
              case Map.lookup iid (items world) of
                Nothing -> Left ("Unknown item: " ++ iid)
                Just item ->
                  Right (newState, "You drop the " ++ itemName item ++ ".")
        InventoryInstr cid ->
          Right (state, describeInventory world state cid)
        _ ->
          -- fallback to instruction defined in room, features, or items
          case findOperation world state room instruction of
            Nothing ->
              Left "No matching operation found."
            Just operation ->
              runOperation world state operation

parseInstruction ::
  World ->
  GameState ->
  CharacterId ->
  String ->
  Either String Instruction
parseInstruction world state cid input =
  case words (map toLower input) of
    ["look"] ->
      Right (LookInstr cid)
    -- Movement
    ["go", destination] ->
      move destination
    ["east"] -> move "east"
    ["e"] -> move "e"
    ["north"] -> move "north"
    ["n"] -> move "n"
    ["south"] -> move "south"
    ["s"] -> move "s"
    ["west"] -> move "west"
    ["w"] -> move "w"
    ["northeast"] -> move "northeast"
    ["ne"] -> move "ne"
    ["southeast"] -> move "southeast"
    ["se"] -> move "se"
    ["northwest"] -> move "northwest"
    ["nw"] -> move "nw"
    ["southwest"] -> move "southwest"
    ["sw"] -> move "sw"
    ["up"] -> move "up"
    ["down"] -> move "down"
    -- Examine
    "examine" : target ->
      examine (unwords target)
    "look" : target ->
      examine (unwords target)
    -- Open / Close
    "open" : target ->
      openClose OpenInstr (unwords target)
    "close" : target ->
      openClose CloseInstr (unwords target)
    -- Take / Drop
    "take" : target ->
      takeTarget (unwords target)
    "drop" : target ->
      dropTarget (unwords target)
    -- Inventory
    ["inventory"] ->
      Right (InventoryInstr cid)
    ["inv"] ->
      Right (InventoryInstr cid)
    -- Use
    "use" : rest ->
      case break (`elem` ["on", "with"]) rest of
        (itemWords, _ : targetWords)
          | not (null itemWords) && not (null targetWords) ->
              useTarget (unwords itemWords) (unwords targetWords)
        _ ->
          Left "Use what on what?"
    -- System
    ["quit"] ->
      Right Quit
    _ ->
      Left "I don't understand that instruction."
  where
    move destination =
      Right (MoveInstr cid destination)

    examine target =
      case parseTarget world state cid target of
        Nothing ->
          Left "You don't see anything like that here."
        Just entityId ->
          Right (ExamineInstr cid entityId)

    openClose constructor target =
      case parseTarget world state cid target of
        Nothing -> Left "You don't see anything like that here."
        Just entityId -> Right (constructor cid entityId)

    takeTarget target =
      case parseTarget world state cid target of
        Just (ItemEntity iid) -> Right (TakeInstr cid iid)
        _ -> Left "You don't see that item here."

    dropTarget target =
      case parseTarget world state cid target of
        Just (ItemEntity iid) -> Right (DropInstr cid iid)
        _ -> Left "You aren't carrying that item."

    useTarget itemText targetText =
      case ( parseTarget world state cid itemText,
             parseTarget world state cid targetText
           ) of
        (Just (ItemEntity iid), Just target) ->
          Right (UseInstr cid iid target)
        _ ->
          Left "You can't use that item on that target."

parseTarget ::
  World ->
  GameState ->
  CharacterId ->
  String ->
  Maybe EntityId
parseTarget world state cid input =
  let target = map toLower input
      matches text = target == map toLower text
   in do
        characterState <- Map.lookup cid (characterStates state)
        room <- Map.lookup (characterLocation characterState) (rooms world)

        let inventory =
              [ item
              | itemId <- characterInventory characterState,
                Just item <- [Map.lookup itemId (items world)]
              ]

            roomItemsFound =
              [ item
              | itemId <- Map.findWithDefault [] (roomId room) (roomItems state),
                Just item <- [Map.lookup itemId (items world)]
              ]

        case find (any matches . itemAliases) inventory of
          Just item ->
            Just (ItemEntity (itemId item))
          Nothing ->
            case find (any matches . itemAliases) roomItemsFound of
              Just item ->
                Just (ItemEntity (itemId item))
              Nothing ->
                case find
                  (\feature -> any matches (featureAliases feature))
                  (roomFeatures room) of
                  Just feature ->
                    Just (FeatureEntity (featureId feature))
                  Nothing ->
                    Nothing
