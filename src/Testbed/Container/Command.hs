-- |
-- Module      : Testbed.Container.Command
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- Running the command of the container engine, Podman or Docker, and
-- finding out which one can run.
--
-- = Why the command line
--
-- Both engines have a REST API on a Unix socket too, but its JSON changes
-- between versions more than the flags of the command do, and Podman's is a
-- service that has to be started. The command is there wherever the engine
-- is installed, and what this library asks of it is a handful of flags that
-- have not changed in years. Each call is a process, which costs a few
-- milliseconds: nothing next to the start of a container.
--
-- = Why every call has a deadline
--
-- A test that hangs is worse than one that fails: CI kills it after an hour
-- and says nothing about why. A call to the engine can hang when its storage
-- is locked by a crashed process, or when a registry does not answer. So
-- every call here gives up after a deadline, and throws a t'EngineError'
-- that says what it ran and what the engine printed.
--
-- = Which engine
--
-- @TESTBED_ENGINE@ chooses: @podman@ or @docker@, and nothing else. Without
-- it, Podman is taken if it can run, and Docker otherwise; if neither can, the
-- error says why for each ('findEngine'). An engine can run when its program
-- is found and its @info@ command succeeds, which it does not when rootless
-- Podman lacks subordinate IDs or the Docker daemon cannot be reached.
-- Podman comes first because it runs rootless, without a daemon, as the user
-- of the tests.
--
-- The program is the first @podman@ or @docker@ on the @PATH@, or else the
-- one of the machine: in @\/usr\/bin@, @\/usr\/local\/bin@, or
-- @\/run\/current-system\/sw\/bin@ on NixOS ('findProgram'). The last is
-- for builds in a pure Nix shell, as @stack --nix@ makes them: the shell
-- keeps the files of the machine but leaves only packages of Nix on the
-- @PATH@, so the tests would not find the engine that the machine has.
--
-- The machine's Podman cannot come from Nix: rootless Podman needs
-- @newuidmap@ and @newgidmap@, which must be setuid, and nothing in the
-- store of Nix can be. So the engine runs in an environment of its own
-- ('engineEnvironment'): the folders of the machine at the end of the
-- @PATH@, where it finds those programs and its other helpers, NixOS's
-- @\/run\/wrappers\/bin@ first among them, and no @LD_LIBRARY_PATH@ or
-- @LD_PRELOAD@, which a shell of Nix may set, and which would make a
-- program of the machine load libraries of Nix. The engine is chosen once in
-- a run.
module Testbed.Container.Command
  ( -- * Running the engine
    engine,
    engineWithin,
    engineStatus,
    EngineError (..),

    -- * Reading what it prints
    publishedPort,
    labelsIn,

    -- * Whether an engine can run
    engineUsable,
    enginePath,

    -- * Which engine
    Engine (..),
    engineName,
    whichEngine,
    userOptions,
    findEngine,
    engineChoice,
    findProgram,
    engineEnvironment,
    machineFolders,
  )
where

import Control.Exception (Exception, throwIO)
import Data.Char (isDigit, isSpace)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (dropWhileEnd, intercalate, stripPrefix)
import Data.Maybe (listToMaybe)
import System.Directory (doesFileExist, executable, getPermissions)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (searchPathSeparator, splitSearchPath, (</>))
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.User (getEffectiveGroupID, getEffectiveUserID)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

-- | A container engine.
data Engine
  = -- | Podman, rootless: root of a container is the user of the tests
    Podman
  | -- | Docker, whose daemon runs as root: containers of groups run as the
    -- user of the tests ('userOptions')
    Docker
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name of the program of an engine, which @TESTBED_ENGINE@ takes:
-- @podman@ or @docker@.
engineName :: Engine -> String
engineName Podman = "podman"
engineName Docker = "docker"

-- | A call to the engine that failed or ran out of time, with what it was
-- given and what it printed.
data EngineError
  = -- | it exited with this code, and printed this on its standard error
    EngineFailed !Engine ![String] !Int !String
  | -- | it did not end within so many seconds
    EngineTimedOut !Engine ![String] !Int
  | -- | there is no engine that can run, for this reason ('findEngine')
    EngineMissing !String
  deriving (Eq)

instance Show EngineError where
  show (EngineFailed e args code err) =
    engineName e <> " " <> unwords args <> " exited with " <> show code <> ": " <> trim err
  show (EngineTimedOut e args secs) =
    engineName e <> " " <> unwords args <> " did not end within " <> show secs <> " seconds"
  show (EngineMissing why) = why

instance Exception EngineError

-- | Run the engine with these arguments, and give what it printed on its
-- standard output, without the white space at its end. Throws a
-- t'EngineError' if it fails, or if it takes more than two minutes.
engine :: [String] -> IO String
engine = engineWithin 120

-- | 'engine' with a deadline of so many seconds, for what can take longer,
-- such as pulling or building an image.
engineWithin :: Int -> [String] -> IO String
engineWithin secs args = do
  e <- whichEngine
  engineStatus secs args >>= \case
    (ExitSuccess, out, _) -> return (trim out)
    (ExitFailure code, _, err) -> throwIO (EngineFailed e args code err)

-- | Run the engine and give its exit code and both of its outputs, whether
-- it succeeded or not, for a call whose failure is an answer, such as
-- @podman image exists@. Throws only if it does not end in time.
engineStatus :: Int -> [String] -> IO (ExitCode, String, String)
engineStatus secs args =
  found >>= \case
    Left why -> throwIO (EngineMissing why)
    Right (e, program, environment) ->
      runFor secs program environment args >>= \case
        Nothing -> throwIO (EngineTimedOut e args secs)
        Just result -> return result

-- | The port of the machine on which a TCP port of a container is published,
-- from what @port CONTAINER@ prints when it is given no port: every mapping
-- of the container, one a line, as @6379\/tcp -> 127.0.0.1:40595@, under Podman
-- and Docker alike. Docker writes the mappings of IPv6 too, as
-- @[::]:40595@, or @:::40595@ before its version 23: the port is what
-- follows the last colon either way. The first mapping of the port is taken.
--
-- One call for every port of a group, where @port CONTAINER PORT@ would
-- take one call for each.
publishedPort :: Int -> String -> Maybe Int
publishedPort port out =
  listToMaybe
    [ read digits
    | (key, rest) <- break (== ' ') <$> lines out,
      key == show port <> "/tcp",
      Just hostAddress <- [stripPrefix " -> " rest],
      let digits = reverse (takeWhile (/= ':') (reverse hostAddress)),
      not (null digits),
      all isDigit digits
    ]

-- | The value of a label of each container or pod that @inspect@ was asked
-- about, by its name, from what it prints with a format of its name, a space
-- and the value: one line an object. Docker writes the name of a container
-- with a slash before it. An object that went away before the call has no
-- line, and a line of a name that was not asked about is left out.
--
-- One @inspect@ of every object, where one of each would take a call for each.
labelsIn :: [String] -> String -> [(String, String)]
labelsIn names out =
  [ (name, drop 1 rest)
  | (written, rest) <- break (== ' ') <$> lines out,
    let name = dropWhile (== '/') written,
    name `elem` names
  ]

-- | Run a program in an environment, and give its exit code and outputs, or
-- nothing if it did not end within so many seconds.
runFor :: Int -> FilePath -> [(String, String)] -> [String] -> IO (Maybe (ExitCode, String, String))
runFor secs program environment args =
  timeout (secs * 1000000) (readCreateProcessWithExitCode (proc program args) {env = Just environment} "")

-- | The engine of this run, its program and the environment to run it in,
-- chosen at the first call and kept.
found :: IO (Either String (Engine, FilePath, [(String, String)]))
found =
  readIORef foundRef >>= \case
    Just r -> return r
    Nothing -> do
      environment <- getEnvironment
      chosen <- findEngine environment
      let r = (\(e, path) -> (e, path, engineEnvironment environment)) <$> chosen
      atomicModifyIORef' foundRef (\_ -> (Just r, r))

foundRef :: IORef (Maybe (Either String (Engine, FilePath, [(String, String)])))
foundRef = unsafePerformIO (newIORef Nothing)
{-# NOINLINE foundRef #-}

-- | The program of the engine that the calls of this run use, if one can run.
enginePath :: IO (Maybe FilePath)
enginePath = either (const Nothing) (\(_, p, _) -> Just p) <$> found

-- | The engine of this run. Throws 'EngineMissing' if none can run.
whichEngine :: IO Engine
whichEngine = found >>= either (throwIO . EngineMissing) (\(e, _, _) -> return e)

-- | The options of @run@ that make a container of a group run as the user
-- of the tests, where the engine would not: none for rootless Podman, whose
-- root of a container is that user already, and @--user UID:GID@ for
-- Docker, whose root is the root of the machine. Without them, a socket that
-- a service makes in the folder of its group would belong to root, and so
-- would every file it leaves there. An image whose program must start as
-- root can be given @--user root@ in its 'Testbed.Container.options', which
-- come later and win.
userOptions :: IO [String]
userOptions =
  whichEngine >>= \case
    Podman -> return []
    Docker -> do
      uid <- getEffectiveUserID
      gid <- getEffectiveGroupID
      return ["--user", show uid <> ":" <> show gid]

-- | The folders of the machine where its programs are, in the order in which
-- they are looked in: NixOS's setuid wrappers and its system, then those
-- of every other Linux.
machineFolders :: [FilePath]
machineFolders =
  ["/run/wrappers/bin", "/run/current-system/sw/bin", "/usr/local/bin", "/usr/bin", "/bin", "/usr/sbin", "/sbin"]

-- | The engines to try, in their order, as @TESTBED_ENGINE@ in an
-- environment says: the one it names, or Podman and then Docker when it is
-- not set or empty. Gives why, if it names something else.
engineChoice :: [(String, String)] -> Either String [Engine]
engineChoice environment = case lookup "TESTBED_ENGINE" environment of
  Nothing -> Right [minBound ..]
  Just "" -> Right [minBound ..]
  Just named -> case [e | e <- [minBound ..], engineName e == named] of
    e : _ -> Right [e]
    [] -> Left ("TESTBED_ENGINE is " <> show named <> ", which is neither podman nor docker")

-- | Choose the engine of a run, in its environment: the first of
-- 'engineChoice' whose program is found ('findProgram') and whose @info@
-- command succeeds within a minute. Gives why there is none, for each engine
-- tried, if there is none.
findEngine :: [(String, String)] -> IO (Either String (Engine, FilePath))
findEngine environment = case engineChoice environment of
  Left why -> return (Left why)
  Right engines -> go engines []
  where
    go [] whys = return (Left (explain (reverse whys)))
    go (e : es) whys =
      usable e >>= \case
        Right path -> return (Right (e, path))
        Left why -> go es (why : whys)
    explain = \case
      [why] -> why
      whys -> "no container engine can run: " <> intercalate "; " whys
    usable e =
      findProgram environment (engineName e) >>= \case
        Left why -> return (Left why)
        Right path ->
          runFor 60 path (engineEnvironment environment) (infoArgs e) >>= \case
            Just (ExitSuccess, _, _) -> return (Right path)
            Just (_, _, err) -> return (Left (engineName e <> " info failed: " <> trim err))
            Nothing -> return (Left (engineName e <> " info did not end within 60 seconds"))
    -- a field that every version has, to print little
    infoArgs Podman = ["info", "--format", "{{.Host.Arch}}"]
    infoArgs Docker = ["info", "--format", "{{.ServerVersion}}"]

-- | Find a program of this name, in an environment: the first on its
-- @PATH@, or else the first in the folders of the machine where engines are
-- installed. Gives why there is none, if there is none.
findProgram :: [(String, String)] -> String -> IO (Either String FilePath)
findProgram environment name = first (map (</> name) (onPath <> installed))
  where
    onPath = maybe [] splitSearchPath (lookup "PATH" environment)
    installed = ["/usr/bin", "/usr/local/bin", "/run/current-system/sw/bin"]
    first = \case
      [] -> return . Left $ name <> " is not on the PATH, nor in " <> intercalate ", " installed
      p : ps -> runnable p >>= \ok -> if ok then return (Right p) else first ps
    runnable p = do
      exists <- doesFileExist p
      if exists then executable <$> getPermissions p else return False

-- | The environment to run the engine in, from that of the tests: the
-- folders of the machine at the end of the @PATH@, those that it does not
-- have yet, so that the engine finds @newuidmap@ and its other helpers where the machine
-- has them; and no @LD_LIBRARY_PATH@ or @LD_PRELOAD@, which would make a
-- program of the machine load the libraries of a shell of Nix.
engineEnvironment :: [(String, String)] -> [(String, String)]
engineEnvironment environment =
  ("PATH", path) : [kv | kv@(k, _) <- environment, k `notElem` ["PATH", "LD_LIBRARY_PATH", "LD_PRELOAD"]]
  where
    current = maybe [] splitSearchPath (lookup "PATH" environment)
    path = intercalate [searchPathSeparator] (current <> [d | d <- machineFolders, d `notElem` current])

-- | Whether this machine can run the containers of the tests, and why not if
-- it cannot: @Right ()@, or @Left@ a reason to show for the tests that are
-- skipped.
--
-- It cannot when @TESTBED_NO_CONTAINERS@ is set, to any value, or when no
-- engine can run ('findEngine'). A test framework can mark the tests as
-- pending with the reason, so that a machine without an engine runs the rest
-- of the tests and says what it left out.
engineUsable :: IO (Either String ())
engineUsable =
  lookupEnv "TESTBED_NO_CONTAINERS" >>= \case
    Just _ -> return (Left "TESTBED_NO_CONTAINERS is set")
    Nothing -> either Left (const (Right ())) <$> found

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
