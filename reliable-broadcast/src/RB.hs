module RB
	( RBState
	, initRB
	, deliver
	, crashPeer
	, deliveredValues
	) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Types

data RBState = RBState
	{ rbCorrect :: Set NodeId
	, rbFrom :: Map NodeId (Set Int)
	, rbDelivered :: Set Int
	}
	deriving (Show, Eq)

initRB :: [NodeId] -> RBState
initRB peers =
	RBState
		{ rbCorrect = Set.fromList peers
		, rbFrom = Map.fromList [(peer, Set.empty) | peer <- peers]
		, rbDelivered = Set.empty
		}

deliver :: NodeId -> Int -> RBState -> (RBState, Bool, [Int])
deliver origin message state
	| message `Set.member` rbDelivered state = (state, False, [])
	| otherwise =
			let newDelivered = Set.insert message (rbDelivered state)
			    newFrom = Map.insertWith Set.union origin (Set.singleton message) (rbFrom state)
			    rebroadcast = if origin `Set.member` rbCorrect state then [message] else []
			 in (state {rbDelivered = newDelivered, rbFrom = newFrom}, True, rebroadcast)

crashPeer :: NodeId -> RBState -> (RBState, [Int])
crashPeer peer state =
	let rebroadcast = Set.toList (Map.findWithDefault Set.empty peer (rbFrom state))
	 in (state {rbCorrect = Set.delete peer (rbCorrect state)}, rebroadcast)

deliveredValues :: RBState -> [Int]
deliveredValues = Set.toAscList . rbDelivered
