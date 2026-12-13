-- |
-- Module      : TestbedSpec
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- Tests of the choice of a runner: every case of the rule, without the
-- machine, and a service run through the choice as a plain process. None of
-- them needs a container engine, so they run in the sandbox of a Nix build.
module TestbedSpec (spec) where

import Data.Map.Strict qualified as Map
import Test.Hspec
import Testbed
import Testbed.Container (container, containerGroup)
import Testbed.Container.Image (Image (..))
import Testbed.Process (Process (..), Ready (..))
import Testbed.ProcessSpec (echo, python)

spec :: Spec
spec = do
  describe "choose" $ do
    let both = [("A", Just "/nix/store/a/bin/a"), ("B", Just "/nix/store/b/bin/b")]
    it "runs plain processes when every variable is set" $
      choose both (Left "no podman") `shouldBe` Right (Processes (Map.fromList [(v, p) | (v, Just p) <- both]))

    it "runs groups when none is set and an engine can run" $
      choose [("A", Nothing), ("B", Nothing)] (Right ()) `shouldBe` Right Containers

    it "fails, and does not skip, when none is set and no engine can run" $
      choose [("A", Nothing), ("B", Nothing)] (Left "no podman") `shouldBe` Left (NoRunner ["A", "B"] "no podman")

    it "fails when some are set, and names which" $
      choose [("A", Just "/a"), ("B", Nothing)] (Right ()) `shouldBe` Left (SomeSet ["A"] ["B"])

    it "fails when a variable holds a path that is not absolute" $
      choose [("A", Just "bin/a")] (Right ()) `shouldBe` Left (NotAbsolute "A" "bin/a")

  describe "withService" $ do
    py <- runIO python
    let service =
          Service
            { variable = "TEST_ECHO",
              process = \p -> (echo p) {ready = ReadyOnConnect},
              group = containerGroup "echo" [container "echo" (Registry "docker.io/library/python:3-alpine")],
              endpoint = "echo"
            }
    it "runs a service as a plain process from the path of its variable" $ case py of
      Left why -> pendingWith why
      Right p ->
        withService (Processes (Map.fromList [("TEST_ECHO", p)])) service $ \_ -> return ()

    it "refuses a service whose variable was not named in the choice" $
      withService (Processes Map.empty) service (\_ -> return ()) `shouldThrow` (== Unnamed "TEST_ECHO")
