-- |
-- Module      : Testbed.Container.Run
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- What sets one run of the tests apart from every other: its name, its
-- folder of sockets, the names of its containers, and the clean-up of what
-- runs that died left behind.
--
-- = A run
--
-- A run is one process, named by its process ID and the start time of the
-- process: see "Testbed.Process.Run", which holds the name, the test of whether
-- a run is going and 'privateFolder', for both runners. Every group and
-- container of a run carries the label @testbed.run@ with its name, every
-- container of a group the label @testbed.group@ with the name of the group,
-- and every group has a folder under the folder of the run.
--
-- = Clean-up without a reaper
--
-- A run removes its containers when the tests that use them end, even when
-- they fail. A run that is killed cannot, so the first group of every run looks
-- for groups and folders of runs whose process is gone, and removes them:
-- Podman's pods, or the containers of Docker, which has no pods. A live
-- run is never touched: its process exists, with the same start time.
-- There is no reaper container to start, as the Docker world uses: the next
-- run is the reaper.
--
-- = The folder
--
-- Unix sockets have a short limit on the length of their path, 107 bytes on
-- Linux, so the folder has to be short: @$XDG_RUNTIME_DIR\/testbed@,
-- which is in memory and private to the user, or @\/tmp\/testbed-UID@
-- where there is no runtime folder. @TESTBED_CONTAINER_DIR@ chooses another.
--
-- = Private to the user
--
-- The folder of each group is open to everyone, so that a service that runs
-- as another user in its container can make its socket there, and such a
-- socket is open to everyone, so that the tests can connect to it. What
-- keeps other users of the machine out is the folder above them all, which
-- must be the user's alone ('privateFolder'). Without that, another user
-- could reach the services of the tests, which have no password, or put
-- files in the folders of their sockets.
module Testbed.Container.Run
  ( -- * The run
    runName,
    runFolder,
    baseFolder,
    privateBase,
    privateFolder,
    UnsafeFolder (..),
    nextNumber,
    runLabel,
    groupLabel,

    -- * Clean-up
    removeStale,
    removeStaleRuns,
    removeContainer,
    withNamedContainer,

    -- * Locks
    withLock,
  )
where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (SomeException, bracket, catch, finally, try)
import Control.Monad (forM_, unless, void, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Map.Strict qualified as Map
import GHC.IO.Handle.Lock (LockMode (..), hLock)
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    listDirectory,
    removeDirectoryRecursive,
  )
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (Handle, hClose)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (stdFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), defaultFileFlags, fdToHandle, openFd)
import System.Posix.User (getEffectiveUserID)
import Testbed.Container.Command (Engine (..), engine, engineStatus, engineWithin, labelsIn, whichEngine)
import Testbed.Process.Run (UnsafeFolder (..), alive, privateFolder, runName)

-- | The label that every group and container of a run carries, with the name
-- of the run as its value.
runLabel :: String
runLabel = "testbed.run"

-- | The label that every container of a group carries, with the name of the
-- group as its value: how the containers of a group are found where the
-- engine has no pods.
groupLabel :: String
groupLabel = "testbed.group"

-- | The label and the default folder of podman-test, the old name of the
-- library, whose dead runs 'removeStaleRuns' removes too. Remove this when
-- no machine has such runs left.
legacyLabel, legacyName :: String
legacyLabel = "podman-test.run"
legacyName = "podman-test"

-- | The folder under which every run has its own: @TESTBED_CONTAINER_DIR@ if
-- it is set, @$XDG_RUNTIME_DIR\/testbed@ if there is a runtime folder, and
-- @\/tmp\/testbed-UID@ otherwise.
baseFolder :: IO FilePath
baseFolder =
  lookupEnv "TESTBED_CONTAINER_DIR" >>= \case
    Just dir | not (null dir) -> return dir
    _ -> defaultFolder "testbed"

-- | @$XDG_RUNTIME_DIR\/NAME@ if there is a runtime folder, and
-- @\/tmp\/NAME-UID@ otherwise.
defaultFolder :: String -> IO FilePath
defaultFolder name =
  lookupEnv "XDG_RUNTIME_DIR" >>= \case
    Just dir | not (null dir) -> return (dir </> name)
    _ -> (("/tmp/" <> name <> "-") <>) . show <$> getEffectiveUserID

-- | 'baseFolder', made private to the user ('privateFolder').
privateBase :: IO FilePath
privateBase = do
  dir <- baseFolder
  privateFolder dir
  return dir

-- | The folder of this run, made if it is not there, in the private base
-- folder.
runFolder :: IO FilePath
runFolder = do
  dir <- (</> runName) <$> privateBase
  createDirectoryIfMissing False dir
  return dir

counter :: IORef Int
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

-- | A number that no other call in this run gets, from 1 up: what keeps the
-- names of two groups of the same run apart.
nextNumber :: IO Int
nextNumber = atomicModifyIORef' counter (\n -> (n + 1, n + 1))

cleaned :: IORef Bool
cleaned = unsafePerformIO (newIORef False)
{-# NOINLINE cleaned #-}

-- | 'removeStaleRuns' once in a run: the first call does it, and later
-- calls do nothing. 'Testbed.Container.withGroup' calls it.
removeStale :: IO ()
removeStale = do
  first <- atomicModifyIORef' cleaned (\done -> (True, not done))
  when first removeStaleRuns

-- | Remove the groups, with their containers, and the folders of runs whose
-- process is gone. Nothing of a run that is going is ever removed, and a
-- failure to remove something is not an error: a run that cannot clean up
-- still runs.
--
-- It removes those of podman-test, the old name of the library, too: pods
-- with its label, and the folders under its default folder. Under both
-- engines it removes the containers of the runs that are not in a group, as
-- those of tools and fetches: Docker has no pods, and under Podman a
-- container that was run alone is in none.
removeStaleRuns :: IO ()
removeStaleRuns = do
  whichEngine >>= \case
    Podman -> forM_ [runLabel, legacyLabel] removePods
    Docker -> return ()
  removeContainers
  privateBase >>= removeFolders
  -- the folder of podman-test, where it is the user's alone
  old <- defaultFolder legacyName
  exists <- doesDirectoryExist old
  when exists $
    try @SomeException (privateFolder old) >>= \case
      Right () -> removeFolders old
      Left _ -> return ()
  where
    -- the names of the groups of every run, and the run of each from the
    -- label: podman pod ps writes labels differently from one version of
    -- Podman to the next, but podman pod inspect keeps them in a map in every
    -- one
    removePods lbl = do
      pods <- listed ["pod", "ps", "--filter", "label=" <> lbl, "--format", "{{.Name}}"]
      runs <- runsOf ["pod", "inspect"] ".Labels" lbl pods
      forM_ runs $ \(pod, name) -> do
        going <- alive name
        unless going . void $
          try @SomeException (engine ["pod", "rm", "--force", "--time", "0", pod])
    -- every container of a run carries its label, those of groups and those
    -- of fetches alike
    removeContainers = do
      names <- listed ["ps", "--all", "--filter", "label=" <> runLabel, "--format", "{{.Names}}"]
      runs <- runsOf ["container", "inspect"] ".Config.Labels" runLabel names
      forM_ runs $ \(c, name) -> do
        going <- alive name
        unless going $ removeContainer c
    listed args = lines <$> engine args `catch` \(_ :: SomeException) -> return []
    removeFolders base = do
      exists <- doesDirectoryExist base
      when exists $ do
        names <- listDirectory base
        forM_ [n | n <- names, n /= "locks"] $ \name -> do
          going <- alive name
          unless going . void $ try @SomeException (removeDirectoryRecursive (base </> name))

-- | The run of each of these containers or pods that has one, from its
-- label, asked of the engine in one @inspect@ of them all: @inspect@ with a
-- field of labels, such as @[\"pod\", \"inspect\"]@ and @.Labels@. One that
-- went away since it was listed, which fails the call, is left out, and the
-- engine writes the others all the same ('labelsIn'). One whose label is
-- empty has no run. A call that fails for every object gives none, so that
-- nothing is removed.
runsOf :: [String] -> String -> String -> [String] -> IO [(String, String)]
runsOf _ _ _ [] = return []
runsOf inspect field lbl names = do
  let format = "{{.Name}} {{index " <> field <> " \"" <> lbl <> "\"}}"
  answer <- try @SomeException (engineStatus 120 (inspect <> ["--format", format] <> names))
  return $ case answer of
    Right (_, out, _) -> filter (not . null . snd) (labelsIn names out)
    Left _ -> []

-- | Remove a container by its name, running or not, at once. A container
-- that is not there, or that cannot be removed, is not an error: this is
-- for clean-up, and the next run removes what is left ('removeStaleRuns').
removeContainer :: String -> IO ()
removeContainer name = void . try @SomeException $ do
  e <- whichEngine
  -- Docker's rm has no --time: it kills at once
  let stop = case e of
        Podman -> ["--time", "0"]
        Docker -> []
  engineWithin 60 (["rm", "--force"] <> stop <> [name])

-- | Run an action that starts a container of this name, with @run --rm@,
-- and remove the container however the action ends: when it times out or
-- throws, only the client of the engine is killed, and the container would
-- keep running.
withNamedContainer :: String -> IO a -> IO a
withNamedContainer name act = act `finally` removeContainer name

-- | Run an action while holding the lock of this name, which every run of
-- the machine shares: for what two runs must not do at once, such as
-- building the same image. The lock is a file under the base folder, locked
-- with @flock@, which the kernel lets go of if the process dies.
--
-- The threads of one process take turns at it first, with a lock of the
-- process: GHC does not let a process open one file for writing twice, so
-- the second thread would fail to open the file instead of waiting.
--
-- The file is opened close-on-exec, in the same call. A program that another
-- thread starts while the lock is held, such as the monitor of a container
-- that the engine starts, would otherwise get the file too, and keep the
-- lock for as long as it lives: every later wait for it, in every process,
-- would last as long.
withLock :: String -> IO a -> IO a
withLock name act = do
  fresh <- newMVar ()
  turn <- atomicModifyIORef' locks $ \m -> case Map.lookup name m of
    Just old -> (m, old)
    Nothing -> (Map.insert name fresh m, fresh)
  withMVar turn $ \_ -> do
    dir <- (</> "locks") <$> privateBase
    createDirectoryIfMissing False dir
    bracket (openCloseOnExec (dir </> name)) hClose $ \h -> do
      hLock h ExclusiveLock
      act

-- | Open a file for reading and writing, made if it is missing, that no
-- program this process starts gets.
openCloseOnExec :: FilePath -> IO Handle
openCloseOnExec path = do
  fd <- openFd path ReadWrite defaultFileFlags {creat = Just stdFileMode, cloexec = True}
  fdToHandle fd

locks :: IORef (Map.Map String (MVar ()))
locks = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE locks #-}
