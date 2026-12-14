module Game.WorldUtils
  ( addRoomStateVar,
  )
where

import qualified Data.Map.Strict as Map
import Game.World

addRoomStateVar ::
  World ->
  GameState ->
  RoomId ->
  StateVar ->
  Either String (World, GameState)
addRoomStateVar world state rid var =
  case Map.lookup rid (rooms world) of
    Nothing ->
      Left ("Unknown room: " ++ rid)
    Just _ ->
      let sid = stateVarId var
       in if Map.member sid (stateVars world)
            then Left ("State variable already exists: " ++ sid)
            else
              let newWorld =
                    world
                      { stateVars =
                          Map.insert sid var (stateVars world),
                        roomStateVars =
                          Map.insertWith (++) rid [sid] (roomStateVars world)
                      }

                  newState =
                    state
                      { stateVarValues =
                          Map.insert sid (initialValue var) (stateVarValues state)
                      }
               in Right (newWorld, newState)
