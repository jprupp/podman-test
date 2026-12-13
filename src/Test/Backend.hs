-- |
-- Module      : Test.Backend
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- The choice between the two back ends of the library: plain processes
-- ("Test.Process") and Podman pods ("Test.Podman"). A test asks for a
-- program and gets an address; this module decides, once for the run, what
-- stands behind it.
--
-- = How the back end is chosen
--
-- The caller names, for each program its tests need, an environment variable
-- that holds the full path of the program in the Nix store. A Nix build sets
-- them, in its check phase or in its development shell. Then:
--
-- * __all set__: plain processes, from those paths. This is what runs in the
--   sandbox of a Nix build, which has no Podman: under Nix the library starts
--   plain processes and no container.
-- * __none set__: Podman pods, as anyone without Nix runs them.
-- * __some set__: an error that names which are set and which are not. A run
--   that mixed the two would test something nobody chose.
-- * __none set and no Podman__: an error, which says why Podman cannot run.
--   A test is never skipped for want of a back end: a missing program would
--   then go unnoticed.
--
-- The names of the variables are the caller's: nothing here knows what
-- programs a package needs.
--
-- = Why so thin
--
-- The two back ends describe a program differently, a container of an image
-- or a file of the store, and a test that needs more than an address (a
-- restart, the log of a container) uses its own back end's functions after
-- matching on 'Backend'. This module only makes the choice and, for the
-- common case of one program and one address, 'withService'.
module Test.Backend
  ( -- * Choosing
    Backend (..),
    chooseBackend,
    choose,
    BackendError (..),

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
import Test.Address (Address)
import Test.Podman (PodSpec, address, podmanUsable, withPod)
import Test.Process (Program, programAddress, withProgram)

-- | The back end of a run.
data Backend
  = -- | plain processes, with the path of each program by the name of its
    -- variable
    Processes !(Map String FilePath)
  | -- | Podman pods
    Containers
  deriving (Eq, Show)

-- | Why no back end can be chosen.
data BackendError
  = -- | some of the variables are set, the first list, and the others not
    SomeSet ![String] ![String]
  | -- | this variable is set, but not to an absolute path
    NotAbsolute !String !String
  | -- | none of these variables is set, and Podman cannot run, for this
    -- reason
    NoBackend ![String] !String
  | -- | 'withService' was asked for a program whose variable was not named
    -- to 'chooseBackend'
    Unnamed !String
  deriving (Eq)

instance Show BackendError where
  show = \case
    SomeSet set unset ->
      unwords
        [ "Some of the programs of the tests are named and some are not:",
          unwords set,
          "set, and",
          unwords unset,
          "not. Set all of them, to run plain processes as a Nix build does,",
          "or none, to run them in Podman."
        ]
    NotAbsolute var value ->
      "The variable " <> var <> " must hold the absolute path of a program, and holds " <> show value <> "."
    NoBackend vars why ->
      unwords
        [ "The tests have no way to run their programs: none of",
          unwords vars,
          "is set, which a Nix build does, and Podman cannot run:",
          why
        ]
    Unnamed var -> "The variable " <> var <> " was not named when the back end was chosen."

instance Exception BackendError

-- | Choose the back end of a run from these variables, as the module's
-- comment says, and throw a t'BackendError' when there is none. Podman is
-- asked whether it can run only when no variable is set.
chooseBackend :: [String] -> IO Backend
chooseBackend vars = do
  values <- mapM (\v -> (,) v <$> lookupEnv v) vars
  usable <- if all (null . snd) values then podmanUsable else return (Right ())
  either throwIO return (choose values usable)

-- | The choice itself, from the value of each variable, if it is set, and
-- whether Podman can run: what 'chooseBackend' does, without the machine.
choose :: [(String, Maybe String)] -> Either String () -> Either BackendError Backend
choose values usable = case ([(v, p) | (v, Just p) <- values], [v | (v, Nothing) <- values]) of
  ([], unset) -> either (Left . NoBackend unset) (const (Right Containers)) usable
  (set, []) -> case [(v, p) | (v, p) <- set, not (isAbsolute p)] of
    (v, p) : _ -> Left (NotAbsolute v p)
    [] -> Right (Processes (Map.fromList set))
  (set, unset) -> Left (SomeSet (map fst set) unset)

-- | A program that a test reaches at one address, either way: as a plain
-- process from the path in its variable, or in a pod.
data Service = Service
  { -- | the variable that holds the path of the program
    variable :: !String,
    -- | the program, from its path, for 'Processes'
    process :: !(FilePath -> Program),
    -- | the pod, for 'Containers'
    pod :: !PodSpec,
    -- | the endpoint of the pod where the test reaches it
    endpoint :: !String
  }

-- | Run a service for the length of an action, which gets its address: with
-- 'Test.Process.withProgram' or 'Test.Podman.withPod', as the back end says.
withService :: Backend -> Service -> (Address -> IO a) -> IO a
withService backend s act = case backend of
  Processes paths -> case Map.lookup s.variable paths of
    Nothing -> throwIO (Unnamed s.variable)
    Just path -> withProgram (s.process path) (act . programAddress)
  Containers -> withPod s.pod (\p -> act (address p s.endpoint))
