module Event
 ( Event (..)
 , EventQueue
 ) where

import Control.Concurrent.STM (TQueue)
import Types

data Event
 = Incoming WireMessage
 | Tick
 deriving (Show, Eq)

type EventQueue = TQueue Event
