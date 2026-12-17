module DefsMap where

import Data.Map(Map)
import qualified Data.Map as Map

data DefsMap id d = DefsMap {
  defsCnt  :: Int,
  defsMkID :: Int -> id,
  defsMap  :: (Map id d)
}

newDef :: (Ord id) =>
  d ->
  DefsMap id d ->
  (id, DefsMap id d)
newDef d m@DefsMap{defsCnt, defsMkID, defsMap} =
  let newCnt = defsCnt + 1 in
  let newID = defsMkID newCnt in
  (newID, m{
    defsCnt = newCnt,
    defsMap = Map.insert newID d defsMap
  })

lookupDef :: (Ord id) => id -> DefsMap id d -> d
lookupDef id' DefsMap{defsMap} =
  case Map.lookup id' defsMap of
    Nothing -> error "dangling id"
    Just d -> d
