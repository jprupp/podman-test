-- |
-- Module      : Testbed
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- testbed runs the external programs that tests need, such as a database or
-- a node, for as long as an action: as plain processes ("Testbed.Process") or
-- in containers ("Testbed.Container"), of Podman or Docker. A test
-- asks for a program and gets an address; this module chooses, once for the
-- run, which of the two runners stands behind it.
--
-- = How the runner is chosen
--
-- The caller names, for each program its tests need, an environment variable
-- that holds the full path of the program in the Nix store. A Nix build sets
-- them, in its check phase or in its development shell. Then:
--
-- * __all set__: plain processes, from those paths. This is what runs in the
--   sandbox of a Nix build, which has no container engine: under Nix the library starts
--   plain processes and no container.
-- * __none set__: groups of containers, as anyone without Nix runs them.
-- * __some set__: an error that names which are set and which are not. A run
--   that mixed the two would test something nobody chose.
-- * __none set and no engine__: an error, which says why no container
--   engine can run.
--   A test is never skipped for want of a runner: a missing program would
--   then go unnoticed.
--
-- The names of the variables are the caller's: nothing here knows what
-- programs a package needs.
--
-- = Why so thin
--
-- The two runners describe a program differently, a container of an image
-- or a file of the store, and a test that needs more than an address (a
-- restart, the log of a container) uses its own runner's functions after
-- matching on 'Runner'. This module only makes the choice and, for the
-- common case of one program and one address, 'withService'.
--
-- = Example
--
-- Valkey, as a plain process under Nix and in a container elsewhere (the
-- README has the same module, with the Nix lines that set the variable):
--
-- @
-- import Control.Exception (bracket)
-- import Data.ByteString.Char8 qualified as C
-- import Network.Socket (close)
-- import Network.Socket.ByteString (recv, sendAll)
-- import Testbed (Service (..), chooseRunner, withService)
-- import Testbed.Container
-- import Testbed.Process qualified as P
--
-- valkey :: Service
-- valkey =
--   Service
--     { variable = \"MYAPP_TEST_VALKEY\",
--       process = \\path ->
--         (P.process \"valkey\" path (P.AskVersion [\"--version\"] \"v=9.2.0\"))
--           { P.arguments = \\p ->
--               [\"--port\", \"0\", \"--save\", \"\", \"--unixsocket\", P.inFolder p \"valkey.sock\"]
--           },
--       group =
--         containerGroup
--           \"valkey\"
--           [ (container \"valkey\" (Flake (flakeProgram nixpkgs \"valkey\" \"bin\/valkey-server\")))
--               { command =
--                   [ \"--port\", \"0\", \"--save\", \"\"
--                   , \"--unixsocket\", socketInside \"valkey\", \"--unixsocketperm\", \"777\"
--                   ],
--                 endpoints = [Native \"valkey\"]
--               }
--           ],
--       endpoint = \"valkey\"
--     }
--   where
--     nixpkgs = \"github:NixOS\/nixpkgs\/66c57d8321982360dbdfea29dc7815778ae28b97\"
--
-- main :: IO ()
-- main = do
--   runner <- chooseRunner [\"MYAPP_TEST_VALKEY\"]
--   withService runner valkey $ \\addr ->
--     bracket (connectTo addr) close $ \\s -> do
--       sendAll s (C.pack \"PING\\r\\n\")
--       recv s 64 >>= C.putStr
-- @
module Testbed
  ( -- * Choosing
    Runner (..),
    chooseRunner,
    choose,
    RunnerError (..),

    -- * One program, either way
    Service (..),
    withService,
  )
where

import Control.Exception (Exception, throwIO)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import System.Environment (lookupEnv)
import System.FilePath (isAbsolute)
import Testbed.Address (Address)
import Testbed.Container (GroupSpec, address, engineUsable, withGroup)
import Testbed.Process (Process, processAddress, withProcess)

-- | The runner of a run.
data Runner
  = -- | plain processes, with the path of each program by the name of its
    -- variable
    Processes !(Map String FilePath)
  | -- | groups of containers
    Containers
  deriving (Eq, Show)

-- | Why no runner can be chosen.
data RunnerError
  = -- | some of the variables are set, the first list, and the others not
    SomeSet ![String] ![String]
  | -- | this variable is set, but not to an absolute path
    NotAbsolute !String !String
  | -- | none of these variables is set, and no container engine can run, for this
    -- reason
    NoRunner ![String] !String
  | -- | 'withService' was asked for a program whose variable was not named
    -- to 'chooseRunner'
    Unnamed !String
  deriving (Eq)

instance Show RunnerError where
  show = \case
    SomeSet set unset ->
      unwords
        [ "Some of the programs of the tests are named and some are not:",
          unwords set,
          "set, and",
          unwords unset,
          "not. Set all of them, to run plain processes as a Nix build does,",
          "or none, to run them in containers."
        ]
    NotAbsolute var value ->
      "The variable " <> var <> " must hold the absolute path of a program, and holds " <> show value <> "."
    NoRunner vars why ->
      unwords
        [ "The tests have no way to run their programs: none of",
          unwords vars,
          "is set, which a Nix build does, and no container engine can run:",
          why
        ]
    Unnamed var -> "The variable " <> var <> " was not named when the runner was chosen."

instance Exception RunnerError

-- | Choose the runner of a run from these variables, as the module's
-- comment says, and throw a t'RunnerError' when there is none. The engine is
-- asked whether it can run only when no variable is set.
chooseRunner :: [String] -> IO Runner
chooseRunner vars = do
  values <- mapM (\v -> (,) v <$> lookupEnv v) vars
  usable <- if all (null . snd) values then engineUsable else return (Right ())
  either throwIO return (choose values usable)

-- | The choice itself, from the value of each variable, if it is set, and
-- whether a container engine can run: what 'chooseRunner' does, without the machine.
choose :: [(String, Maybe String)] -> Either String () -> Either RunnerError Runner
choose values usable = case ([(v, p) | (v, Just p) <- values], [v | (v, Nothing) <- values]) of
  ([], unset) -> either (Left . NoRunner unset) (const (Right Containers)) usable
  (set, []) -> case [(v, p) | (v, p) <- set, not (isAbsolute p)] of
    (v, p) : _ -> Left (NotAbsolute v p)
    [] -> Right (Processes (Map.fromList set))
  (set, unset) -> Left (SomeSet (map fst set) unset)

-- | A program that a test reaches at one address, either way: as a plain
-- process from the path in its variable, or in a group.
data Service = Service
  { -- | the variable that holds the path of the program
    variable :: !String,
    -- | the program, from its path, for 'Processes'
    process :: !(FilePath -> Process),
    -- | the group of containers, for 'Containers'
    group :: !GroupSpec,
    -- | the endpoint of the group where the test reaches it
    endpoint :: !String
  }

-- | Run a service for the length of an action, which gets its address: with
-- 'Testbed.Process.withProcess' or 'Testbed.Container.withGroup', as the runner says.
withService :: Runner -> Service -> (Address -> IO a) -> IO a
withService runner s act = case runner of
  Processes paths -> case Map.lookup s.variable paths of
    Nothing -> throwIO (Unnamed s.variable)
    Just path -> withProcess (s.process path) (act . processAddress)
  Containers -> withGroup s.group (\p -> act (address p s.endpoint))
