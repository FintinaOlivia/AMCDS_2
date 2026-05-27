module BEB
 ( fanoutPeers
 ) where

import Types

fanoutPeers :: NodeId -> [NodeId] -> (NodeId -> Body) -> [WireMessage]
fanoutPeers source peers mkBody =
  [WireMessage source peer (mkBody peer) | peer <- peers]
