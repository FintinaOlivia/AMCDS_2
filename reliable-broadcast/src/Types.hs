{-# LANGUAGE OverloadedStrings #-}

module Types
 ( NodeId
 , WireMessage (..)
 , Body (..)
 ) where

import Data.Aeson
import Data.Aeson.Types (Object, Parser)
import Data.Map.Strict (Map)
import Data.Text (Text)

type NodeId = String

data WireMessage = WireMessage
 { src :: NodeId
 , dest :: NodeId
 , body :: Body
 }
 deriving (Show, Eq)

data Body
 = Init
   { msg_id :: Int
   , node_id :: NodeId
   , node_ids :: [NodeId]
   }
 | InitOk
   { msg_id :: Int
   , in_reply_to :: Int
   }
 | Topology
   { msg_id :: Int
   , topology :: Map NodeId [NodeId]
   }
 | TopologyOk
   { msg_id :: Int
   , in_reply_to :: Int
   }
 | Broadcast
   { msg_id :: Int
   , message :: Int
   }
 | BroadcastOk
   { msg_id :: Int
   , in_reply_to :: Int
   }
 | Read
   { msg_id :: Int
   }
 | ReadOk
   { msg_id :: Int
   , in_reply_to :: Int
   , messages :: [Int]
   }
 | Heartbeat
   { msg_id :: Int
   }
 | RBData
   { msg_id :: Int
   , origin :: NodeId
   , value :: Int
   }
 deriving (Show, Eq)

instance ToJSON WireMessage where
 toJSON (WireMessage source destination payload) =
  object
   [ "src" .= source
   , "dest" .= destination
   , "body" .= payload
   ]

instance FromJSON WireMessage where
 parseJSON = withObject "WireMessage" $ \objectValue ->
  WireMessage
   <$> objectValue .: "src"
   <*> objectValue .: "dest"
   <*> objectValue .: "body"

instance ToJSON Body where
 toJSON (Init identifier nodeIdentifier peers) =
  object
   [ "type" .= String "init"
   , "msg_id" .= identifier
   , "node_id" .= nodeIdentifier
   , "node_ids" .= peers
   ]
 toJSON (InitOk identifier replyTo) =
  object
   [ "type" .= String "init_ok"
   , "msg_id" .= identifier
   , "in_reply_to" .= replyTo
   ]
 toJSON (Topology identifier topologyMap) =
  object
   [ "type" .= String "topology"
   , "msg_id" .= identifier
   , "topology" .= topologyMap
   ]
 toJSON (TopologyOk identifier replyTo) =
  object
   [ "type" .= String "topology_ok"
   , "msg_id" .= identifier
   , "in_reply_to" .= replyTo
   ]
 toJSON (Broadcast identifier payload) =
  object
   [ "type" .= String "broadcast"
   , "msg_id" .= identifier
   , "message" .= payload
   ]
 toJSON (BroadcastOk identifier replyTo) =
  object
   [ "type" .= String "broadcast_ok"
   , "msg_id" .= identifier
   , "in_reply_to" .= replyTo
   ]
 toJSON (Read identifier) =
  object
   [ "type" .= String "read"
   , "msg_id" .= identifier
   ]
 toJSON (ReadOk identifier replyTo seenMessages) =
  object
   [ "type" .= String "read_ok"
   , "msg_id" .= identifier
   , "in_reply_to" .= replyTo
   , "messages" .= seenMessages
   ]
 toJSON (Heartbeat identifier) =
  object
   [ "type" .= String "heartbeat"
   , "msg_id" .= identifier
   ]
 toJSON (RBData identifier sourceNode payload) =
  object
   [ "type" .= String "rb_data"
   , "msg_id" .= identifier
   , "origin" .= sourceNode
   , "value" .= payload
   ]

instance FromJSON Body where
 parseJSON = withObject "Body" parseBody

parseBody :: Object -> Parser Body
parseBody objectValue = do
 messageType <- objectValue .: "type" :: Parser Text
 case messageType of
  "init" -> Init <$> objectValue .: "msg_id" <*> objectValue .: "node_id" <*> objectValue .: "node_ids"
  "init_ok" -> InitOk <$> objectValue .: "msg_id" <*> objectValue .: "in_reply_to"
  "topology" -> Topology <$> objectValue .: "msg_id" <*> objectValue .: "topology"
  "topology_ok" -> TopologyOk <$> objectValue .: "msg_id" <*> objectValue .: "in_reply_to"
  "broadcast" -> Broadcast <$> objectValue .: "msg_id" <*> objectValue .: "message"
  "broadcast_ok" -> BroadcastOk <$> objectValue .: "msg_id" <*> objectValue .: "in_reply_to"
  "read" -> Read <$> objectValue .: "msg_id"
  "read_ok" -> ReadOk <$> objectValue .: "msg_id" <*> objectValue .: "in_reply_to" <*> objectValue .: "messages"
  "heartbeat" -> Heartbeat <$> objectValue .: "msg_id"
  "rb_data" -> RBData <$> objectValue .: "msg_id" <*> objectValue .: "origin" <*> objectValue .: "value"
  _ -> fail "unknown message type"