-- | A file that has fewer bytes than were asked for, or that gets shorter
-- while it is sent, must end in an EOF error, and not in an endless loop.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, try)
import Control.Monad (unless)
import qualified Data.ByteString.Char8 as C
import Data.IORef (modifyIORef', newIORef, readIORef)
import Network.Socket (Family(AF_UNIX), Socket, SocketType(Stream), close, defaultProtocol, socketPair)
import Network.Socket.ByteString (recv)
import Network.Socket.SendFile
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (exitFailure)
import System.IO
import System.IO.Error (isEOFError)
import System.Posix.Files (setFileSize)
import System.Timeout (timeout)

main :: IO ()
main =
    do hSetBuffering stdout LineBuffering
       putStrLn sendFileMode
       oks <- sequence
         [ check "a whole file" (Right 20000) $ \out fp ->
             sendFile out fp
         , check "a part of a file" (Right 300) $ \out fp ->
             sendFile' out fp 100 300
         , check "nothing, at the end" (Right 0) $ \out fp ->
             sendFile' out fp 20000 0
         , check "more than the file has" (Left 20000) $ \out fp ->
             sendFile' out fp 0 30000
         , check "from an offset past the end" (Left 0) $ \out fp ->
             sendFile' out fp 25000 10
         , check "in blocks, more than the file has" (Left 20000) $ \out fp ->
             sendFileIterWith' (stepping (return ())) out fp 8192 0 30000
         , check "a file cut while it is sent" (Left 8192) $ \out fp ->
             sendFileIterWith (stepping (setFileSize fp 50)) out fp 8192
         , checkUnsafe
         ]
       unless (and oks) exitFailure

-- | Runs the whole 'Iter', and the action after its first block.
stepping :: IO () -> IO Iter -> IO ()
stepping afterFirst iter =
    do r <- iter
       afterFirst
       case r of
         Done _           -> return ()
         Sent _ cont      -> stepping (return ()) cont
         WouldBlock _ _ _ -> ioError (userError "the socket is full")

-- | @Right n@: ends well, and n bytes arrive. @Left n@: n bytes arrive, and
-- then there is an EOF error. The file has 20000 bytes, more than the portable version reads ahead.
check :: String -> Either Int Int -> (Socket -> FilePath -> IO ()) -> IO Bool
check name expected act =
    withTestFile $ \fp ->
      bracket (socketPair AF_UNIX Stream defaultProtocol) (\(a, b) -> close a >> close b) $ \(a, b) ->
        do r <- limited (act a fp)
           close a
           n <- received b
           report name expected (outcome n r)

-- | The action's result, or Nothing after 5 seconds. It has a thread of its
-- own, because a send holds the file's handle with exceptions masked: a
-- 'timeout' around one that does not end would not end either.
limited :: IO () -> IO (Maybe (Either IOError ()))
limited act =
    do done <- newEmptyMVar
       _ <- forkIO (try act >>= putMVar done)
       timeout 5000000 (takeMVar done)

received :: Socket -> IO Int
received s =
    do count <- newIORef 0
       let go = do bs <- recv s 4096
                   unless (C.null bs) $ modifyIORef' count (+ C.length bs) >> go
       go
       readIORef count

-- | The functions that send to a 'Handle'.
checkUnsafe :: IO Bool
checkUnsafe =
    withTestFile $ \fp -> withTestFile $ \out ->
      do h <- openBinaryFile out WriteMode
         r <- limited (unsafeSendFile' h fp 0 30000)
         maybe (return ()) (const (hClose h)) r -- a send that hangs still holds it
         n <- withBinaryFile out ReadMode hFileSize
         report "to a handle, more than the file has" (Left 20000) (outcome (fromIntegral n) r)

outcome :: Int -> Maybe (Either IOError ()) -> Either String (Either Int Int)
outcome _ Nothing          = Left "no end after 5 seconds"
outcome n (Just (Right ())) = Right (Right n)
outcome n (Just (Left e))
    | isEOFError e = Right (Left n)
    | otherwise    = Left (show e)

report :: String -> Either Int Int -> Either String (Either Int Int) -> IO Bool
report name expected got
    | got == Right expected = putStrLn ("ok    " ++ name) >> return True
    | otherwise =
        do putStrLn ("FAIL  " ++ name ++ ": expected " ++ show expected ++ ", got " ++ either id show got)
           return False

withTestFile :: (FilePath -> IO a) -> IO a
withTestFile =
    bracket
      (do dir <- getTemporaryDirectory
          (fp, h) <- openBinaryTempFile dir "sendfile-test"
          C.hPut h (C.replicate 20000 'x')
          hClose h
          return fp)
      removeFile
