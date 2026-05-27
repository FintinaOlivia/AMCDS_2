module PFD
 ( PFDState
 , initPFD
 , markHeartbeat
 , advanceTick
 , correctPeers
 ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Types

data PFDState = PFDState
 { pfdPeers :: Set NodeId
 , pfdCorrect :: Set NodeId
 , pfdLastSeen :: Map NodeId Int
 , pfdTick :: Int
 , pfdTimeoutTicks :: Int
 }
 deriving (Show, Eq)

initPFD :: [NodeId] -> PFDState
initPFD peers =
 PFDState
  { pfdPeers = Set.fromList peers
  , pfdCorrect = Set.fromList peers
  , pfdLastSeen = Map.fromList [(peer, 0) | peer <- peers]
  , pfdTick = 0
  , pfdTimeoutTicks = 12
  }

markHeartbeat :: NodeId -> PFDState -> PFDState
markHeartbeat peer state
 | peer `Set.member` pfdPeers state =
   state {pfdLastSeen = Map.insert peer (pfdTick state) (pfdLastSeen state)}
 | otherwise = state

advanceTick :: PFDState -> (PFDState, [NodeId])
advanceTick state =
  let nextTick = pfdTick state + 1
      timedOutPeers =
        [ peer
        | peer <- Set.toList (pfdCorrect state)
        , nextTick - Map.findWithDefault 0 peer (pfdLastSeen state) > pfdTimeoutTicks state
        ]
      updatedCorrect = foldr Set.delete (pfdCorrect state) timedOutPeers
  in (state {pfdTick = nextTick, pfdCorrect = updatedCorrect}, timedOutPeers)

correctPeers :: PFDState -> [NodeId]
correctPeers = Set.toList . pfdCorrect
