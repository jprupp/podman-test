-- |
-- Module      : Testbed.ToolSpec
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- Tests of 'runTool' with @cat@, @touch@ and @sleep@ of coreutils, under both
-- runners: as plain processes, from the programs of the machine, and in
-- a container, from coreutils of the flake in @test\/flake@, which the cache of
-- nixpkgs has. The tests in containers are pending where 'engineUsable' says
-- that no engine can run; the others need none.
module Testbed.ToolSpec (spec) where

import Control.Exception (bracket)
import Data.List (isInfixOf, isSuffixOf)
import Data.Map.Strict qualified as Map
import System.Directory (createDirectory, doesFileExist, findExecutable, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec
import Testbed (Runner (..), RunnerError (..))
import Testbed.Container (engineUsable)
import Testbed.Container.Command (EngineError (..), engine)
import Testbed.Container.Image (Builds (..), FlakeProgram (..), flakeProgram)
import Testbed.Container.Run (nextNumber, runFolder, runLabel, runName)
import Testbed.Tool

-- | A tool of coreutils, in its variable and in the flake of the tests,
-- which the cache of nixpkgs has, so that Nix must not build it.
coreutil :: String -> Tool
coreutil name =
  tool
    ("TEST_TOOL_" <> name)
    (pure (flakeProgram "test/flake" "coreutils" ("bin/" <> name)) {builds = BuildsRefused})

-- | A folder with a file @input.txt@ that holds @hello@, for an action,
-- removed after.
withInput :: (FilePath -> IO a) -> IO a
withInput act = bracket make removeDirectoryRecursive $ \dir ->
  writeFile (dir </> "input.txt") "hello" >> act dir
  where
    make = do
      base <- runFolder
      n <- nextNumber
      let dir = base </> ("tool-" <> show n)
      createDirectory dir
      return dir

-- | The plain processes of the programs of the machine, or why there are
-- none.
onMachine :: IO (Either String Runner)
onMachine = do
  found <- mapM (\n -> fmap ((,) ("TEST_TOOL_" <> n)) <$> findExecutable n) ["cat", "touch", "sleep"]
  return $ case sequence found of
    Nothing -> Left "this machine has no cat, touch and sleep in its PATH"
    Just paths -> Right (Processes (Map.fromList paths))

-- | What every runner does the same, whichever it is.
sharedTests :: Runner -> Spec
sharedTests b = do
  it "gives the output of a tool on a file of the folder, named by its path" $ do
    withInput $ \dir -> runTool b (coreutil "cat") [dir </> "input.txt"] dir `shouldReturn` (ExitSuccess, "hello", "")

  it "runs the tool in the folder" $ do
    withInput $ \dir -> runTool b (coreutil "cat") ["input.txt"] dir `shouldReturn` (ExitSuccess, "hello", "")

  it "gives the exit code and the error of a tool that fails, as an answer" $ do
    withInput $ \dir -> do
      (code, out, err) <- runTool b (coreutil "cat") [dir </> "missing.txt"] dir
      (code, out) `shouldBe` (ExitFailure 1, "")
      err `shouldSatisfy` isInfixOf "No such file"

spec :: Spec
spec = do
  describe "runTool as a plain process" $ do
    machine <- runIO onMachine
    case machine of
      Left why -> it "needs cat, touch and sleep" (pendingWith why)
      Right b -> do
        sharedTests b

        it "gives up on a tool that does not end in time, and says which" $
          withInput $ \dir ->
            runTool b ((coreutil "sleep") {within = 1}) ["30"] dir `shouldThrow` \case
              ToolTimedOut path 1 -> "sleep" `isInfixOf` path
              _ -> False

        it "refuses a tool whose variable was not named in the choice" $
          withInput $ \dir ->
            runTool (Processes Map.empty) (coreutil "cat") [] dir `shouldThrow` (== Unnamed "TEST_TOOL_cat")

  describe "runTool in a container" $ do
    usable <- runIO engineUsable
    case usable of
      Left why -> it "needs a container engine" (pendingWith why)
      Right () -> do
        sharedTests Containers

        it "mounts the folder read-only" $
          withInput $ \dir -> do
            (code, _, err) <- runTool Containers (coreutil "touch") [dir </> "new.txt"] dir
            code `shouldSatisfy` (/= ExitSuccess)
            err `shouldSatisfy` isInfixOf "Read-only"
            doesFileExist (dir </> "new.txt") `shouldReturn` False

        it "refuses a folder that the engine cannot mount" $ do
          base <- runFolder
          runTool Containers (coreutil "cat") [] (base </> "a:b") `shouldThrow` \case
            UnmountableFolder _ -> True
            _ -> False

        it "gives up on a tool that does not end in time" $
          withInput $ \dir ->
            runTool Containers ((coreutil "sleep") {within = 1}) ["2"] dir `shouldThrow` \case
              EngineTimedOut _ _ 1 -> True
              _ -> False

        it "leaves no container behind when a tool does not end in time" $
          withInput $ \dir -> do
            -- the tool would run for a minute, if it were not removed
            runTool Containers ((coreutil "sleep") {within = 1}) ["60"] dir `shouldThrow` \case
              EngineTimedOut {} -> True
              _ -> False
            left <-
              engine ["ps", "--all", "--filter", "label=" <> runLabel <> "=" <> runName, "--format", "{{.Names}}"]
            filter ("-tool" `isSuffixOf`) (lines left) `shouldBe` []
