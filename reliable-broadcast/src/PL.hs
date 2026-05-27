module PL
 ( readMessage
 , writeMessage
 ) where

import Data.Aeson (eitherDecode, encode)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as BL
import System.IO (hFlush, hIsEOF, stdin, stdout)
import Types

readMessage :: IO (Maybe WireMessage)
readMessage = do
 endOfFile <- hIsEOF stdin
 if endOfFile
  then pure Nothing
  else do
   line <- BS.hGetLine stdin
   case eitherDecode (BL.fromStrict line) of
    Left _ -> readMessage
    Right wireMessage -> pure (Just wireMessage)

writeMessage :: WireMessage -> IO ()
writeMessage wireMessage = do
 BL.putStrLn (encode wireMessage)
 hFlush stdout
