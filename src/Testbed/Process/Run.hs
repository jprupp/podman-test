-- |
-- Module      : Testbed.Process.Run
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- What every run of the tests needs to know about itself and about other
-- runs, whatever starts its services: its name, whether another run is still
-- going, the start time of a process, and folders that are the user's alone.
-- Both runners use it: "Testbed.Process" for plain processes and
-- "Testbed.Container.Run" for groups. It has nothing about containers in it.
--
-- = A run
--
-- A run is one process: a test binary, or one of the processes that a tool
-- such as haskell-dev starts to run the tests in parallel. Its name is its
-- process ID and the time at which the process started, as the kernel keeps
-- it in @\/proc@. The process ID alone is not enough: the kernel gives the
-- numbers out again, and a new process with the number of a dead run would
-- keep that run's services alive for ever, or, worse, a clean-up that trusted
-- the number would kill a stranger.
--
-- = Private folders
--
-- A folder that holds the sockets and the files of the tests must be the
-- user's alone ('privateFolder'): made with no access for anyone else, and
-- refused if it is not a folder of the user, as when another user made it
-- first in @\/tmp@, or put a link to a folder of theirs there.
module Testbed.Process.Run
  ( -- * The run
    runName,
    alive,
    startTime,
    goodName,

    -- * Private folders
    privateFolder,
    UnsafeFolder (..),
  )
where

import Control.Exception (Exception, SomeException, evaluate, throwIO, try)
import Control.Monad (unless, when)
import Data.Bits ((.&.))
import Data.Char (isAsciiLower, isDigit)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (isAlreadyExistsError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Directory (createDirectory)
import System.Posix.Files
  ( fileMode,
    fileOwner,
    getSymbolicLinkStatus,
    isDirectory,
    isSymbolicLink,
    setFileMode,
  )
import System.Posix.Process (getProcessID)
import System.Posix.User (getEffectiveUserID)

-- | The name of this run: its process ID and the start time of its process,
-- joined by a dash, as in @4242-918273@. Where there is no @\/proc@ the start
-- time is @0@.
runName :: String
runName = unsafePerformIO $ do
  pid <- show <$> getProcessID
  started <- maybe "0" id <$> startTime pid
  return (pid <> "-" <> started)
{-# NOINLINE runName #-}

-- | Whether a name is made of lowercase letters, digits and dashes, and not
-- empty: the names of groups, containers, endpoints and programs.
goodName :: String -> Bool
goodName s = not (null s) && all (\c -> isAsciiLower c || isDigit c || c == '-') s

-- | The start time of a process, in the clock ticks since the boot of the
-- machine that the kernel counts, if the process exists and the system has
-- @\/proc@.
startTime :: String -> IO (Maybe String)
startTime pid = do
  r <- try (readFile ("/proc" </> pid </> "stat") >>= evaluate . fieldOf)
  return $ case r of
    Left (_ :: SomeException) -> Nothing
    Right v -> v
  where
    -- the name of the program, the second field, may hold spaces and
    -- brackets, so the fields are counted from after its last bracket: the
    -- start time is the 22nd field, the 20th after the name
    fieldOf s = case drop 19 (words (afterName s)) of
      t : _ | all isDigit t -> Just t
      _ -> Nothing
    afterName s = case break (== ')') (reverse s) of
      (rest, _ : _) -> reverse rest
      _ -> s

-- | Whether the run of this name is still going: its process exists and
-- started when the name says. Where there is no @\/proc@, every run is taken
-- to be going, so that nothing of a live run is ever removed. A name that is
-- not the name of a run is taken to be going too, for the same reason.
alive :: String -> IO Bool
alive name = case break (== '-') name of
  (pid, '-' : started)
    | not (null pid),
      all isDigit pid -> do
        proc <- doesDirectoryExist "/proc/self"
        if not proc then return True else (== Just started) <$> startTime pid
  _ -> return True

-- | A folder that cannot be made private to the user, and why.
data UnsafeFolder = UnsafeFolder !FilePath !String
  deriving (Eq)

instance Show UnsafeFolder where
  show (UnsafeFolder path why) =
    unwords
      [ "The folder",
        path,
        "of the tests is not private to this user:",
        why <> ".",
        "Remove it, or choose another:",
        "TESTBED_CONTAINER_DIR for containers, TESTBED_PROCESS_DIR for plain processes."
      ]

instance Exception UnsafeFolder

-- | Make sure that a folder is the user's alone: make it, with its parents,
-- with no access for anyone else if it is not there; take away the access
-- of others if it is a folder of the user's that others may use; and throw
-- t'UnsafeFolder' if it is a link, not a folder, or a folder of another
-- user, none of which the user can trust.
privateFolder :: FilePath -> IO ()
privateFolder dir = do
  createDirectoryIfMissing True (takeDirectory dir)
  made <- try (createDirectory dir 0o700)
  case made of
    Left e | not (isAlreadyExistsError e) -> ioError e
    _ -> return ()
  st <- getSymbolicLinkStatus dir
  me <- getEffectiveUserID
  when (isSymbolicLink st) $ throwIO (UnsafeFolder dir "it is a symbolic link")
  unless (isDirectory st) $ throwIO (UnsafeFolder dir "it is not a folder")
  when (fileOwner st /= me) $
    throwIO (UnsafeFolder dir ("it belongs to another user, of UID " <> show (fileOwner st)))
  when (fileMode st .&. 0o077 /= 0) $ setFileMode dir 0o700
