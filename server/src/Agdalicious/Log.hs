-- | Debug logging for the language server.
--
-- Messages go to stderr, which editors (such as the VS Code client and the
-- Neovim plugin's LSP client) capture in the server output log.
module Agdalicious.Log (debug) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import System.IO (hPutStr, stderr)
import System.IO.Unsafe (unsafePerformIO)

-- | Serialize writes so concurrent threads do not interleave debug lines.
debugLock :: MVar ()
debugLock = unsafePerformIO (newMVar ())
{-# NOINLINE debugLock #-}

-- | Write one debug line to stderr.
debug :: String -> IO ()
debug message =
  withMVar debugLock $ \() ->
    hPutStr stderr ("[Debug] agdalicious: " <> message <> "\n")
