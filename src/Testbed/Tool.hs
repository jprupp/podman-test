-- |
-- Module      : Testbed.Tool
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- A program that a test runs once, with arguments and a folder of input
-- files, and whose exit code and outputs it reads: a validator, a linter,
-- a converter. The services of "Testbed" run for as long as an action
-- and are reached at an address; a tool runs and ends.
--
-- = Why a module of its own
--
-- A test that checks a file with a program written in another language (a
-- schema validator in Python, say) has the same two ways to run it as a
-- service has: from the Nix store when a Nix build or shell has the program,
-- and in a container, from the same flake, when it has not. Without this, the
-- test looks for the program on the @PATH@ and skips itself when it is not
-- there, which is how a check goes unrun for years. Here the program is
-- always found, or the test fails and says why.
--
-- Nothing in this module knows what the program is: the caller names the
-- variable that holds its path and the program of the flake that stands
-- in for it.
--
-- = How it runs
--
-- The runner is the one 'Testbed.chooseRunner' chose, as for
-- 'Testbed.withService':
--
-- * __'Processes'__: the program is the absolute path in the variable of
--   the t'Tool', run as a plain process, in the input folder, with the
--   environment of the test. The path is never looked up on the @PATH@.
-- * __'Containers'__: the program of the flake is fetched into the volume of
--   Nix ('Testbed.Container.Flake.realise', once for each process, or once
--   for the machine when the flake is pinned, building allowed unless the
--   program says otherwise) and run with @podman run
--   --rm@ (or @docker run --rm@, as the user of the test) on
--   'Testbed.Container.Image.flakeBase', the volume mounted read-only on
--   @\/nix@, no network, and the input folder mounted read-only __on the
--   same path inside__, which is also the working folder. Arguments that
--   name files of the folder therefore mean the same in both runners.
--
-- = Limits
--
-- * The input folder is read-only in a container, and the tool must not
--   expect to write there. A plain process is not so restricted, so a tool
--   that writes passes under Nix and fails in a container: put its output on its
--   standard output.
-- * A container has no environment of the test, no @PATH@ beyond BusyBox's
--   and no network. Programs that need more belong in a group.
-- * The path of the folder must not hold a colon or a comma, which
--   the engine's @--volume@ cannot carry.
-- * The container of a tool is removed however the call ends: in time or not,
--   with an error, or cancelled. Of a run that is killed, the next run removes
--   it ('Testbed.Container.Run.removeStaleRuns').
module Testbed.Tool
  ( -- * Tools
    Tool (..),
    tool,

    -- * Running
    runTool,
    ToolError (..),
  )
where

import Control.Exception (Exception, throwIO)
import Data.Map.Strict qualified as Map
import System.Directory (makeAbsolute)
import System.Exit (ExitCode)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)
import Testbed (Runner (..), RunnerError (..))
import Testbed.Container.Command (engineStatus, userOptions)
import Testbed.Container.Flake (nixVolume, realise)
import Testbed.Container.Image (FlakeProgram (..), Image (..), ensureImage, flakeBase)
import Testbed.Container.Run (nextNumber, runLabel, runName, withNamedContainer)

-- | A program to run once, in both of its forms.
data Tool = Tool
  { -- | the variable that holds the absolute path of the program in the
    -- Nix store, as the one of a 'Testbed.Service'; the same name
    -- goes to 'Testbed.chooseRunner'
    variable :: !String,
    -- | the same program in a flake, for 'Containers', made only when it is
    -- fetched: a test that runs plain processes never makes it, so it may
    -- read files that exist only outside the sandbox of a Nix build
    program :: !(IO FlakeProgram),
    -- | seconds to wait for it to end, in either runner
    within :: !Int
  }

-- | A tool of this variable and this program of a flake, given ten minutes
-- to end. Change 'within' for a program that takes longer.
tool :: String -> IO FlakeProgram -> Tool
tool variable program = Tool {variable, program, within = 600}

-- | Why a tool did not run to its end. The errors of the runners
-- (@RunnerError@, @FlakeError@ and @EngineError@) can be thrown too.
data ToolError
  = -- | the program did not end in so many seconds
    ToolTimedOut !String !Int
  | -- | the folder has a character that the engine's @--volume@ cannot carry
    UnmountableFolder !FilePath
  deriving (Eq)

instance Show ToolError where
  show = \case
    ToolTimedOut name secs -> name <> " did not end within " <> show secs <> " seconds"
    UnmountableFolder dir ->
      unwords
        [ "The folder",
          show dir,
          "has a colon or a comma in its path, which cannot be mounted in a container:",
          "use another folder."
        ]

instance Exception ToolError

-- | Run a tool once, with these arguments, on the files of this folder, and
-- give its exit code, its standard output and its standard error. A failure
-- of the program is an answer, not an exception: look at the exit code.
-- Throws a t'ToolError', or an error of the runner, if it could not be
-- run at all.
--
-- The arguments are those of the program, the paths of files of the folder
-- among them, as the program is to see them: the folder is at the same path
-- in a container. Give an absolute path, or one that 'makeAbsolute' turns
-- into the same folder; the program is run in it.
--
-- In a container, the engine's own failures (exit codes 125 to 127, when it
-- cannot start the program) come back as the exit code of the tool, as
-- those of any shell do: read the standard error. A tool that does not end
-- in time throws 'ToolTimedOut' as a plain process and
-- 'Testbed.Container.Command.EngineTimedOut' in a container.
runTool :: Runner -> Tool -> [String] -> FilePath -> IO (ExitCode, String, String)
runTool runner t args folder = do
  dir <- makeAbsolute folder
  case runner of
    Processes paths -> case Map.lookup t.variable paths of
      Nothing -> throwIO (Unnamed t.variable)
      Just path -> do
        let process = (proc path args) {cwd = Just dir}
        timeout (t.within * 1000000) (readCreateProcessWithExitCode process "") >>= \case
          Nothing -> throwIO (ToolTimedOut path t.within)
          Just result -> return result
    Containers
      | any (`elem` (":," :: String)) dir -> throwIO (UnmountableFolder dir)
      | otherwise -> do
          path <- t.program >>= realise
          _ <- ensureImage (Registry flakeBase)
          n <- nextNumber
          user <- userOptions
          let name = "tb-" <> runName <> "-" <> show n <> "-tool"
          withNamedContainer name . engineStatus t.within $
            [ "run",
              "--rm",
              "--name",
              name,
              "--label",
              runLabel <> "=" <> runName,
              "--network",
              "none",
              "--volume",
              nixVolume <> ":/nix:ro",
              -- shared (z), as every volume that more than one container may mount
              "--volume",
              dir <> ":" <> dir <> ":ro,z",
              "--workdir",
              dir,
              "--entrypoint",
              path
            ]
              <> user
              <> [flakeBase]
              <> args
