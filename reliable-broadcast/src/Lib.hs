module Lib
 ( run
 , someFunc
 ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM (atomically, newTQueueIO, readTQueue, writeTQueue)
import Control.Monad (forever, forM_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Event (Event (..), EventQueue)
import PFD (PFDState, advanceTick, correctPeers, initPFD, markHeartbeat)
import PL (readMessage, writeMessage)
import RB (RBState, crashPeer, deliveredValues, deliver, initRB)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdin, stdout)
import Types

data NodeState = NodeState
 { selfId :: NodeId
 , peers :: [NodeId]
 , nextMsgId :: Int
 , rbState :: RBState
 , pfdState :: PFDState
 }
 deriving (Show, Eq)

data StepResult = StepResult
 { stepState :: Maybe NodeState
 , stepOutputs :: [WireMessage]
 }

run :: IO ()
run = do
 hSetBuffering stdin LineBuffering
 hSetBuffering stdout LineBuffering
 queue <- newTQueueIO
 stateRef <- newIORef Nothing
 _ <- forkIO (stdinLoop queue)
 _ <- forkIO (timerLoop queue)
 eventLoop queue stateRef

someFunc :: IO ()
someFunc = run

stdinLoop :: EventQueue -> IO ()
stdinLoop queue = do
 message <- readMessage
 case message of
  Nothing -> pure ()
  Just envelope -> do
   atomically $ writeTQueue queue (Incoming envelope)
   stdinLoop queue

timerLoop :: EventQueue -> IO ()
timerLoop queue = forever $ do
 threadDelay 250000
 atomically $ writeTQueue queue Tick

eventLoop :: EventQueue -> IORef (Maybe NodeState) -> IO ()
eventLoop queue stateRef = forever $ do
 event <- atomically $ readTQueue queue
 currentState <- readIORef stateRef
 let StepResult nextState outputs = handleEvent currentState event
 forM_ outputs writeMessage
 writeIORef stateRef nextState

handleEvent :: Maybe NodeState -> Event -> StepResult
handleEvent Nothing (Incoming (WireMessage source _ (Init identifier nodeIdentifier nodeIdentifiers))) =
 let { peerList = filter (/= nodeIdentifier) nodeIdentifiers
   ; state =
     NodeState
       { selfId = nodeIdentifier
       , peers = peerList
       , nextMsgId = 2
       , rbState = initRB nodeIdentifiers
       , pfdState = initPFD peerList
       }
   }
  in StepResult
        { stepState = Just state
        , stepOutputs = [WireMessage nodeIdentifier source (InitOk 1 identifier)]
        }
handleEvent Nothing _ = StepResult Nothing []
handleEvent (Just state) (Incoming (WireMessage source _ (Topology identifier _))) =
 let { (replyId, nextState) = allocateMsgId state
     ; reply = WireMessage (selfId state) source (TopologyOk replyId identifier)
     }
  in StepResult
        { stepState = Just nextState
        , stepOutputs = [reply]
        }
handleEvent (Just state) (Incoming (WireMessage source _ (Broadcast identifier payload))) =
 let { (replyId, stateAfterReply) = allocateMsgId state
   ; (updatedRB, _, rebroadcastValues) = deliver (selfId state) payload (rbState stateAfterReply)
   ; stateAfterDelivery = stateAfterReply {rbState = updatedRB}
   ; (rebroadcastMessages, stateAfterRb) = buildRbMessages stateAfterDelivery (selfId state) rebroadcastValues
   ; reply = WireMessage (selfId state) source (BroadcastOk replyId identifier)
   }
  in StepResult
        { stepState = Just stateAfterRb
        , stepOutputs = reply : rebroadcastMessages
        }
handleEvent (Just state) (Incoming (WireMessage source _ (Read identifier))) =
 let { (replyId, stateAfterReply) = allocateMsgId state
   ; reply = WireMessage (selfId state) source (ReadOk replyId identifier (deliveredValues (rbState stateAfterReply)))
   }
  in StepResult
        { stepState = Just stateAfterReply
        , stepOutputs = [reply]
        }
handleEvent (Just state) (Incoming (WireMessage _ _ (RBData _ origin payload))) =
 let { (updatedRB, _, rebroadcastValues) = deliver origin payload (rbState state)
   ; stateAfterDelivery = state {rbState = updatedRB}
   ; (rebroadcastMessages, nextState) = buildRbMessages stateAfterDelivery origin rebroadcastValues
   }
  in StepResult
        { stepState = Just nextState
        , stepOutputs = rebroadcastMessages
        }
handleEvent (Just state) (Incoming (WireMessage source _ (Heartbeat _))) =
 StepResult
    { stepState = Just state {pfdState = markHeartbeat source (pfdState state)}
    , stepOutputs = []
    }
handleEvent (Just state) Tick =
 let { (nextPfd, crashedPeers) = advanceTick (pfdState state)
   ; stateAfterTick = state {pfdState = nextPfd}
   ; (heartbeatMessages, stateAfterHeartbeats) = buildHeartbeatMessages stateAfterTick (correctPeers nextPfd)
   ; (crashMessages, finalState) = buildCrashMessages stateAfterHeartbeats crashedPeers
   }
  in StepResult
        { stepState = Just finalState
        , stepOutputs = heartbeatMessages ++ crashMessages
        }
handleEvent (Just state) _ = StepResult (Just state) []

allocateMsgId :: NodeState -> (Int, NodeState)
allocateMsgId state =
 let { identifier = nextMsgId state }
 in (identifier, state {nextMsgId = identifier + 1})

allocateMany :: Int -> NodeState -> ([Int], NodeState)
allocateMany count state =
 let { identifiers = [nextMsgId state .. nextMsgId state + count - 1] }
 in (identifiers, state {nextMsgId = nextMsgId state + count})

buildRbMessages :: NodeState -> NodeId -> [Int] -> ([WireMessage], NodeState)
buildRbMessages state origin payloads =
 let { targetPeers = peers state
   ; messageCount = length targetPeers * length payloads
   ; (identifiers, nextState) = allocateMany messageCount state
   ; peerPayloads = [(peer, payload) | payload <- payloads, peer <- targetPeers]
   ; messages =
     zipWith
       (\identifier (peer, payload) -> WireMessage (selfId state) peer (RBData identifier origin payload))
       identifiers
       peerPayloads
   }
 in (messages, nextState)

buildHeartbeatMessages :: NodeState -> [NodeId] -> ([WireMessage], NodeState)
buildHeartbeatMessages state heartbeatTargets =
 let { (identifiers, nextState) = allocateMany (length heartbeatTargets) state
   ; messages =
     zipWith
       (\identifier peer -> WireMessage (selfId state) peer (Heartbeat identifier))
       identifiers
       heartbeatTargets
   }
 in (messages, nextState)

buildCrashMessages :: NodeState -> [NodeId] -> ([WireMessage], NodeState)
buildCrashMessages state crashedPeers =
 foldl step ([], state) crashedPeers
 where
  step (accMessages, currentState) peer =
   let { (updatedRB, rebroadcastValues) = crashPeer peer (rbState currentState)
     ; stateAfterCrash = currentState {rbState = updatedRB}
     ; (newMessages, nextState) = buildRbMessages stateAfterCrash peer rebroadcastValues
     }
   in (accMessages ++ newMessages, nextState)
