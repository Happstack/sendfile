module Network.Socket.SendFile.Util
    ( wrapSendFile'
    , unexpectedEOF
    ) where

import System.IO.Error (eofErrorType, mkIOError)

-- | wraps sendFile' to check arguments
wrapSendFile' :: Integral i => (a -> b -> i -> i -> i -> IO c) -> a -> b -> Integer -> Integer -> Integer -> IO c
wrapSendFile' fun outp inp blockSize off count
--    | count     == 0 = return () -- Send nothing -- why do the work? Also, Windows and FreeBSD treat '0' as 'send the whole file'.
    | count     <  0 = error "SendFile - count must be a positive integer"
    | (count /= 0) && (blockSize <= 0) = error "SendFile - blockSize must be a positive integer greater than 1"
    | off       <  0 = error "SendFile - offset must be a positive integer"
    | otherwise      = fun outp inp (fromIntegral blockSize) (fromIntegral off) (fromIntegral count)

-- | the file ended before everything was sent: it is shorter than what was
-- asked for, or was truncated while it was being sent. The system's sendfile()
-- reports that as a success which sent 0 bytes, and would do so forever.
unexpectedEOF :: Show a => a -> IO b
unexpectedEOF remaining =
    ioError (mkIOError eofErrorType ("Reached EOF but was hoping to read " ++ show remaining ++ " more byte(s).") Nothing Nothing)
