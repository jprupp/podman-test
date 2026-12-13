-- |
-- Module      : Testbed.Container
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Podman containers for tests: the services that a test needs, such as a
-- database, a cache or a node, run in rootless containers for as long as
-- the test does, and are reached through Unix sockets.
--
-- = Purpose
--
-- A test of code that talks to a real service finds what a mock cannot: the
-- protocol as the service speaks it, its errors, its timing. A container gives
-- every machine the same version of the service. But a test needs more than
-- @podman run@: the containers must go away with the test, even when it
-- fails; tests that run in parallel must not meet; and the test must wait
-- until the service answers. This library does that, for any test framework:
-- it is plain 'IO', in the shape of 'Control.Exception.bracket'. Where there
-- is no Podman, as in the sandbox of a Nix build, "Testbed.Process" runs the
-- program as a plain process instead, and "Testbed" chooses.
--
-- = Design
--
-- * __Unix sockets, not ports.__ Every group has a folder of its own on the
--   host, mounted into each of its containers at 'socketFolder', and every
--   endpoint of a service is a socket in it. Tests that run at once have
--   folders of their own, so they cannot meet, and no port of the machine is
--   taken. A service that can listen on a Unix socket does so ('Native'). A
--   group whose endpoints are all sockets has no network at all.
--
-- * __TCP where a client needs it.__ Some clients can only connect to a host
--   and a port. A 'Published' endpoint is published on a port of
--   @127.0.0.1@ that Podman picks, and its 'Address' says which.
--
-- * __No helper containers.__ A group runs the containers of its spec and
--   nothing else, so its tests need no image but their own.
--
-- * __Programs of flakes.__ A container runs an image of a registry, an image
--   built from a recipe, or, best, a program of a Nix flake ('Flake'): Nix
--   fetches it once into a volume, in a container, and every container of
--   the program starts it from there on a small base image, so the machine
--   needs Podman and no Nix ("Testbed.Container.Flake").
--
-- * __Clean-up.__ A group is removed when the action that uses it ends, however
--   it ends, and the groups of runs that were killed are removed by the next
--   run ("Testbed.Container.Run").
--
-- * __Ready means ready.__ 'withGroup' gives the group to the action only once
--   every 'Readiness' of its spec holds: by default, once every 'Native'
--   endpoint accepts connections. A connection from the host to a
--   'Published' port proves nothing, because the port is accepted before the
--   service listens, so a group with such an endpoint must say how it is ready
--   (see 'Accepts').
--
-- * __Failures that explain themselves.__ When a group does not become ready,
--   or the action fails, the last lines of the log of every container are
--   printed to the standard error.
--
-- * __Safe defaults.__ A container may use 512 MiB of memory unless its spec
--   says otherwise, and every call to Podman has a deadline.
--
-- = Example
--
-- A Redis that listens on a socket of the group:
--
-- @
-- import Network.Socket (Socket)
-- import Testbed.Container
--
-- redis :: GroupSpec
-- redis =
--   group
--     "redis"
--     [ (container "redis" (Registry "docker.io\/library\/redis:7-alpine"))
--         { command =
--             [ "redis-server", "--port", "0", "--save", ""
--             , "--unixsocket", socketInside "redis", "--unixsocketperm", "777" ]
--         , endpoints = [Native "redis"]
--         }
--     ]
--
-- main :: IO ()
-- main = withGroup redis $ \\p -> do
--   s <- connectTo (address p "redis")
--   ...
-- @
--
-- = Requirements and limits
--
-- * Podman 4 or later, running rootless, on Linux. 'engineUsable' says
--   whether it can run, so that a test can be skipped where it cannot.
-- * In a pure Nix shell, as @stack --nix@ makes one, the tests use the
--   Podman of the machine, which is not on the @PATH@ there: it is found in
--   the usual folders, or where @TESTBED_ENGINE@ says
--   ("Testbed.Container.Command").
-- * A 'Native' socket is made by the service, as the user that it runs as in
--   its container, which is not the user of the tests: the service must make
--   it open to everyone, as Redis does with @--unixsocketperm 777@.
-- * The folders of the groups are open to everyone, for those services, under
--   a base folder that is the user's alone: one that another user made, or a
--   link, is refused with t'UnsafeFolder'.
-- * On macOS, Podman runs its containers in a virtual machine, whose shared
--   folders do not carry sockets: use 'Published' endpoints there.
module Testbed.Container
  ( -- * Groups
    GroupSpec (..),
    containerGroup,
    withGroup,
    withContainer,

    -- * Containers
    ContainerSpec (..),
    container,
    Endpoint (..),
    socketFolder,
    socketInside,

    -- * Readiness
    Readiness (..),

    -- * A running group
    Group,
    address,
    groupName,
    containerName,
    exec,
    execWithin,
    logs,

    -- * Addresses
    Address (..),
    sockAddr,
    connectTo,

    -- * Images
    Image (..),
    ImageSpec (..),

    -- * Programs of Nix flakes
    FlakeProgram (..),
    Builds (..),
    flakeProgram,
    FlakeError (..),

    -- * Errors
    GroupError (..),
    UnsafeFolder (..),

    -- * Podman
    engineUsable,
    enginePath,
    engine,
    engineWithin,
    EngineError (..),
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, SomeException, bracket, bracketOnError, onException, throw, throwIO, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.Char (isDigit)
import Data.List (isInfixOf, nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import GHC.Clock (getMonotonicTime)
import Network.Socket (close)
import System.Directory (createDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import Testbed.Address (Address (..), connectTo, sockAddr)
import Testbed.Container.Command (EngineError (..), engine, enginePath, engineStatus, engineUsable, engineWithin)
import Testbed.Container.Flake (FlakeError (..), nixVolume, realise)
import Testbed.Container.Image (Builds (..), FlakeProgram (..), Image (..), ImageSpec (..), ensureImage, flakeProgram)
import Testbed.Container.Run (UnsafeFolder (..), nextNumber, removeStale, runFolder, runLabel, runName)
import Testbed.Process.Run (goodName)

-------------------------------------------------------------------------------
-- Specs
-------------------------------------------------------------------------------

-- | A group to run: its containers, and when it is ready.
data GroupSpec = GroupSpec
  { -- | a short name, of lowercase letters, digits and dashes, which names
    -- the group and its containers in @podman ps@
    name :: !String,
    -- | its containers, started in this order
    containers :: ![ContainerSpec],
    -- | whether its containers may reach the network beyond the group. Without
    -- it, and without 'Published' endpoints, the group has no network at all.
    outgoing :: !Bool,
    -- | what must hold before the group is given to the action, checked in
    -- this order
    ready :: ![Readiness],
    -- | how many seconds all of 'ready' may take
    readyWithin :: !Int
  }

-- | A group of these containers, of a name: ready once every endpoint of every
-- container accepts connections, within a minute, and without a network
-- beyond the group. A group with a 'Published' endpoint must set 'ready' to
-- something else than this, or 'withGroup' refuses it: see 'Accepts'.
containerGroup :: String -> [ContainerSpec] -> GroupSpec
containerGroup name cs =
  GroupSpec
    { name,
      containers = cs,
      outgoing = False,
      ready = [Accepts (endpointName e) | c <- cs, e <- c.endpoints],
      readyWithin = 60
    }

-- | A container of a group.
data ContainerSpec = ContainerSpec
  { -- | a short name, unique in the group, of lowercase letters, digits and
    -- dashes: the container is @GROUP-NAME@
    name :: !String,
    image :: !Image,
    -- | the entry point instead of that of the image, if any
    entrypoint :: !(Maybe String),
    -- | the command, which follows the entry point
    command :: ![String],
    -- | variables of its environment
    env :: ![(String, String)],
    -- | the most memory that it may use, as Podman reads it, such as
    -- @"512m"@, or no limit
    memory :: !(Maybe String),
    -- | folders in memory, each with its largest size, such as
    -- @("\/data", "256m")@
    tmpfs :: ![(FilePath, String)],
    -- | how the tests reach it
    endpoints :: ![Endpoint],
    -- | more arguments of @podman run@, put before the image
    options :: ![String]
  }
  deriving (Eq, Show)

-- | A container of a name and an image, with the command of the image, 512
-- MiB of memory and no endpoints.
container :: String -> Image -> ContainerSpec
container name image =
  ContainerSpec
    { name,
      image,
      entrypoint = Nothing,
      command = [],
      env = [],
      memory = Just "512m",
      tmpfs = [],
      endpoints = [],
      options = []
    }

-- | How the tests reach a service of a container. The name of an endpoint
-- is unique in its group, and names its socket.
data Endpoint
  = -- | the service listens on the Unix socket 'socketInside' of this name
    Native !String
  | -- | the service listens on this TCP port, which is published on a port
    -- of @127.0.0.1@ that Podman picks
    Published !String !Int
  deriving (Eq, Show)

-- | The name of an endpoint.
endpointName :: Endpoint -> String
endpointName (Native n) = n
endpointName (Published n _) = n

-- | Where the folder of sockets of the group is in each of its containers.
socketFolder :: FilePath
socketFolder = "/testbed"

-- | The path, in a container, of the socket of an endpoint: what to give a
-- service that listens on a 'Native' socket.
socketInside :: String -> FilePath
socketInside n = socketFolder </> (n <> ".sock")

-- | What must hold before a group is ready.
data Readiness
  = -- | the 'Native' endpoint of this name accepts connections from the
    -- tests. This is refused, as a 'BadSpec', for a 'Published' endpoint: the
    -- port forwarder of Podman accepts a connection from the host at once,
    -- before the service listens, and then resets it, so that a connection
    -- proves nothing. Use 'LogLine', 'Succeeds' or 'Probe' for a port.
    Accepts !String
  | -- | the log of this container has this text
    LogLine !String !String
  | -- | this command succeeds in this container, as with @podman exec@
    Succeeds !String ![String]
  | -- | this check succeeds, as it says
    Probe !String !(Group -> IO Bool)

instance Show Readiness where
  show (Accepts e) = "endpoint " <> e <> " accepts connections"
  show (LogLine c t) = "the log of " <> c <> " shows " <> show t
  show (Succeeds c cmd) = unwords cmd <> " succeeds in " <> c
  show (Probe what _) = what

-------------------------------------------------------------------------------
-- Running groups
-------------------------------------------------------------------------------

-- | A group that runs.
data Group = Group
  { full :: !String,
    folder :: !FilePath,
    endpoints :: !(Map String (Endpoint, Address)),
    short :: ![String]
  }

-- | What went wrong with a group, other than a call to Podman.
data GroupError
  = -- | the spec is not one that can run, for this reason
    BadSpec !String
  | -- | the group of this name was not ready in time: this did not hold
    NotReady !String !String
  | -- | a container of the group, of this name, stopped before it was ready
    Stopped !String
  | -- | the group has no endpoint or container of this name
    NoSuch !String
  deriving (Eq)

instance Show GroupError where
  show (BadSpec why) = "Bad group spec: " <> why
  show (NotReady p what) = "Group " <> p <> " was not ready in time: not " <> what
  show (Stopped c) = "Container " <> c <> " stopped before its group was ready"
  show (NoSuch n) = "No endpoint or container " <> n <> " in the group"

instance Exception GroupError

-- | Run an action with a group that runs and is ready, and remove the group when
-- the action ends, however it ends.
--
-- The images are pulled or built if they are not there, which only the
-- first test of the machine waits for. Then the group is made, its containers
-- started, and every 'Readiness' of its spec checked. If the group is not ready
-- in time, or the action throws, the last lines of the log of each container
-- go to the standard error before the group is removed.
withGroup :: GroupSpec -> (Group -> IO a) -> IO a
withGroup spec act = do
  either (throwIO . BadSpec) return (check spec)
  removeStale
  n <- nextNumber
  run <- runFolder
  let full = "tb-" <> runName <> "-" <> show n <> "-" <> spec.name
      dir = run </> show n
      eps = concatMap (.endpoints) spec.containers
  case [p | e <- eps, not (isPublished e), let p = dir </> (endpointName e <> ".sock"), length p > 107] of
    p : _ ->
      throwIO . BadSpec $
        "the socket " <> p <> " has a path longer than 107 bytes: use a shorter name, or TESTBED_CONTAINER_DIR"
    [] -> return ()
  refs <- mapM (ensureImage . (.image)) spec.containers
  programs <- mapM (flakeOf . (.image)) spec.containers
  bracket (create full dir eps) (const (remove full dir)) $ \_ -> do
    forM_ (zip3 spec.containers refs programs) $ \(c, ref, prog) -> start full dir c ref prog
    addresses <- forM eps $ \e -> (,) (endpointName e) . (,) e <$> addressOf full dir e
    let p =
          Group
            { full,
              folder = dir,
              endpoints = Map.fromList addresses,
              short = map (.name) spec.containers
            }
    (waitReady spec p >> act p) `onException` printLogs p

-- | 'withGroup' for a group of one container, named after it.
withContainer :: ContainerSpec -> (Group -> IO a) -> IO a
withContainer c = withGroup (containerGroup c.name [c])

-- | Why a spec cannot run, if it cannot.
check :: GroupSpec -> Either String ()
check spec
  | not (goodName spec.name) = badName "group" spec.name
  | null spec.containers = Left "a group needs a container"
  | n : _ <- filter (not . goodName) names = badName "container" n
  | n : _ <- dups names = Left ("two containers are named " <> n)
  | n : _ <- filter (not . goodName) eps = badName "endpoint" n
  | n : _ <- dups eps = Left ("two endpoints are named " <> n)
  | n : _ <- [n | Accepts n <- spec.ready, n `elem` publishedNames] = Left (acceptsPort n)
  | c : _ <- [c.name | c <- spec.containers, Flake _ <- [c.image], Just _ <- [c.entrypoint]] =
      Left
        ( unwords
            ["the container", c, "runs a program of a flake, which is its entry point: leave entrypoint empty"]
        )
  | otherwise = Right ()
  where
    names = map (.name) spec.containers
    eps = [endpointName e | c <- spec.containers, e <- c.endpoints]
    publishedNames = [endpointName e | c <- spec.containers, e <- c.endpoints, isPublished e]
    acceptsPort n =
      unwords
        [ "the endpoint",
          n,
          "is a published port, which accepts a connection from the host before the service listens:",
          "set ready to LogLine, Succeeds or Probe, not Accepts"
        ]
    badName what n = Left ("the " <> what <> " name " <> show n <> " is not lowercase letters, digits and dashes")
    dups xs = [x | x <- nub xs, length (filter (== x) xs) > 1]

isPublished :: Endpoint -> Bool
isPublished = \case
  Published _ _ -> True
  _ -> False

-- | Make the folder of a group and the group. The folder is open to everyone, so
-- that a service that runs as another user than the tests can make its
-- socket in it; it is in the folder of the run, under the base folder,
-- which is the user's alone ('Testbed.Container.Run.privateFolder'), so no other
-- user of the machine can enter it.
create :: String -> FilePath -> [Endpoint] -> IO ()
create full dir eps =
  bracketOnError (createDirectory dir >> setFileMode dir 0o777) (const (remove full dir)) $ \_ -> do
    let published = [p | Published _ p <- eps]
        network
          | null published = ["--network", "none"]
          | otherwise = concat [["--publish", "127.0.0.1::" <> show p] | p <- published]
    void . engine $ ["pod", "create", "--name", full, "--label", runLabel <> "=" <> runName] <> network

-- | Remove a group with its containers, and its folder. Nothing that fails
-- here is an error: the next run removes what is left.
remove :: String -> FilePath -> IO ()
remove full dir = do
  void $ try @SomeException (engine ["pod", "rm", "--force", "--time", "0", full])
  void $ try @SomeException (removeDirectoryRecursive dir)

-- | The arguments of @podman run@ that every container of a group has. A
-- stopped container stays until its group goes, so that its log can be read.
runArgs :: String -> FilePath -> String -> [String]
runArgs full dir n =
  [ "run",
    "--detach",
    "--pod",
    full,
    "--name",
    full <> "-" <> n,
    "--label",
    runLabel <> "=" <> runName,
    -- every container of the group shares the folder, so it is labelled for
    -- SELinux as shared (z), not as private to one container (Z)
    "--volume",
    dir <> ":" <> socketFolder <> ":z"
  ]

-- | The full path in the store of the program of a 'Flake' image, fetched
-- if this run has not fetched it yet ("Testbed.Container.Flake").
flakeOf :: Image -> IO (Maybe FilePath)
flakeOf = \case
  Flake f -> Just <$> realise f
  _ -> return Nothing

-- | Start a container of a group from its image. A program of a flake runs
-- from the volume of Nix, mounted read-only, as the entry point.
start :: String -> FilePath -> ContainerSpec -> String -> Maybe FilePath -> IO ()
start full dir c ref prog =
  void . engine $
    runArgs full dir c.name
      <> maybe [] (\m -> ["--memory", m]) c.memory
      <> concat [["--tmpfs", path <> ":rw,size=" <> size <> ",mode=1777"] | (path, size) <- c.tmpfs]
      <> concat [["--env", k <> "=" <> v] | (k, v) <- c.env]
      <> maybe [] (\e -> ["--entrypoint", e]) c.entrypoint
      <> maybe [] (\p -> ["--volume", nixVolume <> ":/nix:ro", "--entrypoint", p]) prog
      <> c.options
      <> [ref]
      <> c.command

-- | The address of an endpoint of a group that runs. The ports of a group are
-- published by the group itself, so the port of a 'Published' endpoint is
-- asked of the container that Podman keeps for the network of the group: it
-- runs for as long as the group, whatever its other containers do.
addressOf :: String -> FilePath -> Endpoint -> IO Address
addressOf full dir = \case
  Native n -> return (UnixSocket (dir </> (n <> ".sock")))
  Published _ p -> do
    infra <- engine ["pod", "inspect", full, "--format", "{{.InfraContainerID}}"]
    out <- engine ["port", infra, show p <> "/tcp"]
    case reverse (takeWhile (/= ':') (reverse (headOr "" (lines out)))) of
      digits | not (null digits), all isDigit digits -> return (TcpPort "127.0.0.1" (read digits))
      _ -> throwIO (BadSpec ("Podman published port " <> show p <> " nowhere: " <> out))
  where
    headOr d = \case
      x : _ -> x
      [] -> d

-- | Wait until every 'Readiness' of a spec holds, in their order, and give
-- up at the deadline of the spec. A container that stops on the way stops
-- the wait at once.
waitReady :: GroupSpec -> Group -> IO ()
waitReady spec p = do
  deadline <- (+ fromIntegral spec.readyWithin) <$> getMonotonicTime
  forM_ spec.ready $ \r -> poll deadline r (0.05 :: Double)
  where
    poll deadline r pause = do
      ok <- holds p r
      unless ok $ do
        stopped p >>= mapM_ (throwIO . Stopped)
        now <- getMonotonicTime
        when (now > deadline) $ throwIO (NotReady p.full (show r))
        threadDelay (round (pause * 1000000))
        poll deadline r (min 0.5 (pause * 1.5))

-- | Whether a 'Readiness' holds now.
holds :: Group -> Readiness -> IO Bool
holds p = \case
  Accepts n -> case Map.lookup n p.endpoints of
    Nothing -> throwIO (NoSuch n)
    Just (Native _, a) -> accepts a
    Just (Published _ _, _) -> throwIO (BadSpec (show (Accepts n) <> " is not allowed for a published port"))
  LogLine c text -> isInfixOf text <$> logs p c
  Succeeds c cmd -> do
    (code, _, _) <- engineStatus 120 (["exec", containerName p c] <> cmd)
    return (code == ExitSuccess)
  Probe _ f -> f p
  where
    accepts a = either (const False) (const True) <$> try @SomeException (connectTo a >>= close)

-- | The containers of a group that have stopped, if any.
stopped :: Group -> IO [String]
stopped p = do
  out <- engine ["ps", "--all", "--filter", "pod=" <> p.full, "--format", "{{.Names}} {{.State}}"]
  return [n | [n, st] <- map words (lines out), st `elem` ["exited", "stopped", "dead"]]

-- | Print the last lines of the log of every container of a group.
printLogs :: Group -> IO ()
printLogs p = forM_ p.short $ \c -> do
  r <- try @SomeException (engineStatus 60 ["logs", "--tail", "40", containerName p c])
  case r of
    Right (_, out, err) -> hPutStrLn stderr ("--- the log of " <> containerName p c <> ":\n" <> out <> err)
    Left _ -> return ()

-- | The address of an endpoint of a group, by its name. Throws 'NoSuch' if the
-- group has no endpoint of the name.
address :: Group -> String -> Address
address p n = maybe (throw (NoSuch n)) snd (Map.lookup n p.endpoints)

-- | The name of the pod, as @podman pod ps@ shows it.
groupName :: Group -> String
groupName p = p.full

-- | The name of a container of the group, as @podman ps@ shows it, from its
-- name in the spec.
containerName :: Group -> String -> String
containerName p c = p.full <> "-" <> c

-- | Run a command in a container of the group, as @podman exec@ does, and give
-- what it printed. Throws a t'EngineError' if it fails or takes more than two
-- minutes.
exec :: Group -> String -> [String] -> IO String
exec = execWithin 120

-- | 'exec' with a deadline of so many seconds.
execWithin :: Int -> Group -> String -> [String] -> IO String
execWithin secs p c cmd = engineWithin secs (["exec", containerName p c] <> cmd)

-- | The log of a container of the group, its standard output and then its
-- standard error.
logs :: Group -> String -> IO String
logs p c = (\(_, out, err) -> out <> err) <$> engineStatus 60 ["logs", containerName p c]
