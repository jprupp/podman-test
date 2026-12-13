-- |
-- Module      : Testbed.ContainerSpec
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Tests of the library against the engine of the run, Podman or Docker: Redis, pinned by its digest, in groups
-- reached through sockets of their own and through a published port;
-- two containers of a group that talk on @localhost@; three groups at once;
-- containers that stop, groups that are never ready, stale runs, specs that
-- cannot run, images built by several processes at once, and programs of
-- the Nix flake in @test\/flake@, fetched into a volume and run on a small
-- base image.
--
-- The tests that need an engine are pending where 'engineUsable' says that
-- none can run. Each group at the top is one thing, so that a tool that runs
-- the groups in parallel processes, such as haskell-dev, may do so.
module Testbed.ContainerSpec (spec) where

import Control.Concurrent.Async (mapConcurrently, replicateConcurrently)
import Control.Exception (bracket, try)
import Control.Monad (filterM, forM_, void)
import Data.Bits ((.&.))
import Data.ByteString.Char8 qualified as C
import Data.List (isInfixOf, isPrefixOf, nub)
import Network.Socket (close)
import Network.Socket.ByteString (recv, sendAll)
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    doesPathExist,
    removePathForcibly,
  )
import System.Environment (setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus, setFileMode)
import System.Posix.Types (FileMode)
import System.Process (readProcess)
import Test.Hspec
import Testbed.Container
import Testbed.Container.Command (engineChoice, engineEnvironment, engineStatus, findProgram, machineFolders)
import Testbed.Container.Flake (fetches, realise)
import Testbed.Container.Image (ensureImage, imageReference)
import Testbed.Container.Run (baseFolder, groupLabel, privateFolder, removeStaleRuns, runFolder, runLabel, withLock)

-- | Redis, pinned by its digest.
redisImage :: Image
redisImage =
  Registry
    "docker.io/library/redis:7-alpine\
    \@sha256:ec1c2d3603c3d7d65b153bedda0248b641aa3bd7684503406b27b9e870ac0796"

-- | A Redis that listens on a TCP port, and on nothing else.
redisTcp :: ContainerSpec
redisTcp =
  (container "redis" redisImage)
    { command = ["redis-server", "--port", "6379", "--save", ""],
      memory = Just "128m"
    }

-- | A Redis that listens on a socket of its group, open to everyone.
redisNative :: ContainerSpec
redisNative =
  redisTcp
    { command =
        [ "redis-server",
          "--port",
          "0",
          "--save",
          "",
          "--unixsocket",
          socketInside "redis",
          "--unixsocketperm",
          "777"
        ],
      endpoints = [Native "redis"]
    }

-- | A group of a Redis on a published port, with the default readiness of 'group',
-- which a published port refuses.
published :: GroupSpec
published = containerGroup "published" [redisTcp {endpoints = [Published "redis" 6379]}]

-- | A program of the flake of the tests, in @test\/flake@, as the tests run
-- from the root of the package.
testFlake :: String -> FilePath -> FlakeProgram
testFlake = flakeProgram "test/flake"

-- | socat, from the cache of nixpkgs, which must not be built here: a group
-- of a name with socat on its socket @echo@, sending back what it is sent.
echoGroup :: String -> GroupSpec
echoGroup n =
  containerGroup
    n
    [ (container "socat" (Flake ((testFlake "socat" "bin/socat") {builds = BuildsRefused})))
        { command = ["UNIX-LISTEN:" <> socketInside "echo" <> ",fork,mode=777", "PIPE"],
          endpoints = [Native "echo"]
        }
    ]

-- | What a socket that sends back what it gets sends back.
echo :: Address -> String -> IO String
echo a text = bracket (connectTo a) close $ \s -> do
  sendAll s (C.pack text)
  C.unpack <$> recv s 64

-- | What Redis answers to PING at an address.
ping :: Address -> IO String
ping a = bracket (connectTo a) close $ \s -> do
  sendAll s (C.pack "PING\r\n")
  C.unpack <$> recv s 64

-- | Whether the engine has a group of this name: a pod under Podman, and
-- containers with its label under Docker.
groupExists :: String -> IO Bool
groupExists n =
  whichEngine >>= \case
    Podman -> (\(code, _, _) -> code == ExitSuccess) <$> engineStatus 60 ["pod", "exists", n]
    Docker ->
      not . null
        <$> engine ["ps", "--all", "--filter", "label=" <> groupLabel <> "=" <> n, "--format", "{{.Names}}"]

spec :: Spec
spec = do
  usable <- runIO engineUsable
  let engineIt name test = it name $ either pendingWith (const test) usable

  describe "endpoints" $ do
    engineIt "publishes a TCP port on the loopback interface" $
      withGroup (published {ready = [LogLine "redis" "Ready to accept"]}) $ \p -> do
        let a = address p "redis"
        case a of
          TcpPort host port -> do
            host `shouldBe` "127.0.0.1"
            port `shouldSatisfy` (> 0)
          UnixSocket _ -> expectationFailure "Not a port"
        ping a `shouldReturn` "+PONG\r\n"

    engineIt "reaches a published port once a probe of its own says so" $ do
      let byProbe = published {ready = [Probe "redis answers" (\p -> (== "+PONG\r\n") <$> ping (address p "redis"))]}
      withGroup byProbe $ \p -> ping (address p "redis") `shouldReturn` "+PONG\r\n"

    it "refuses to wait for a published port with Accepts, and says what to use instead" $ do
      let refused = \case
            BadSpec why -> all (`isInfixOf` why) ["LogLine", "Succeeds", "Probe"]
            _ -> False
      -- explicitly, and by the default readiness of group
      withGroup (published {ready = [Accepts "redis"]}) (\_ -> return ()) `shouldThrow` refused
      withGroup published (\_ -> return ()) `shouldThrow` refused

  describe "groups" $ do
    engineIt "lets the containers of a group reach each other on localhost" $ do
      let client =
            (container "client" redisImage)
              { entrypoint = Just "sh",
                command = ["-c", "while :; do sleep 3600; done"],
                memory = Just "64m"
              }
          spec' =
            (containerGroup "pair" [redisTcp, client])
              { ready = [Succeeds "client" ["redis-cli", "-h", "127.0.0.1", "ping"]]
              }
      withGroup spec' $ \p ->
        exec p "client" ["redis-cli", "-h", "127.0.0.1", "ping"] `shouldReturn` "PONG"

    -- two groups are enough to meet on a name or a socket; a third makes
    -- the one that starts between two others
    engineIt "runs three groups at once, each on its own socket, and removes each group and its folder after" $ do
      base <- baseFolder
      answers <- replicateConcurrently 3 . withContainer redisNative $ \p -> do
        let a = address p "redis"
        answer <- ping a
        case a of
          UnixSocket path -> do
            path `shouldSatisfy` (base `isPrefixOf`)
            return (path, answer, groupName p)
          TcpPort _ _ -> fail "Not a socket"
      [answer | (_, answer, _) <- answers] `shouldBe` replicate 3 "+PONG\r\n"
      length (nub [path | (path, _, _) <- answers]) `shouldBe` 3
      forM_ answers $ \(path, _, name) -> do
        groupExists name `shouldReturn` False
        doesDirectoryExist (takeFolder path) `shouldReturn` False

  describe "failures" $ do
    engineIt "stops waiting when a container stops, and removes the group" $ do
      r <-
        try . withContainer redisNative {command = [], entrypoint = Just "false"} $
          \p -> return (groupName p)
      case r of
        Left (Stopped c) -> c `shouldSatisfy` ("-redis" `isSuffixOf'`)
        Left e -> expectationFailure ("Another error: " <> show e)
        Right _ -> expectationFailure "The group was ready"

    engineIt "gives up on a group that is not ready in time" $ do
      let never = (containerGroup "never" [redisTcp]) {ready = [LogLine "redis" "no such line"], readyWithin = 2}
      withGroup never (\_ -> return ()) `shouldThrow` \case
        NotReady _ what -> "no such line" `isInfixOf` what
        _ -> False

    it "refuses a spec that cannot run" $ do
      let bad = containerGroup "bad" [redisNative, redisNative]
      withGroup bad (\_ -> return ()) `shouldThrow` \case
        BadSpec _ -> True
        _ -> False
      withGroup (containerGroup "Bad Name" [redisNative]) (\_ -> return ()) `shouldThrow` \case
        BadSpec _ -> True
        _ -> False

    engineIt "refuses a socket whose path is too long for Linux" $ do
      let long = redisNative {endpoints = [Native (replicate 100 'a')]}
      withContainer long (\_ -> return ()) `shouldThrow` \case
        BadSpec _ -> True
        _ -> False

  describe "flakes" $ do
    engineIt "fetches a program of a flake from the cache of nixpkgs, and runs it from its socket" $
      withGroup (echoGroup "flake") $ \p -> do
        echo (address p "echo") "ping" `shouldReturn` "ping"
        path <- realise ((testFlake "socat" "bin/socat") {builds = BuildsRefused})
        path `shouldSatisfy` isPrefixOf "/nix/store/"
        path `shouldSatisfy` isSuffixOf' "/bin/socat"

    engineIt "starts two groups at once from one fetch" $ do
      fetchedBefore <- fetches
      answers <-
        mapConcurrently
          (\n -> withGroup (echoGroup n) $ \p -> echo (address p "echo") n)
          ["flake-a", "flake-b"]
      answers `shouldBe` ["flake-a", "flake-b"]
      fetchedAfter <- fetches
      -- none if an earlier test of this process fetched socat already
      (fetchedAfter - fetchedBefore) `shouldSatisfy` (<= 1)

    engineIt "builds a program that no cache has when building is allowed" $ do
      let built =
            (containerGroup "built" [container "script" (Flake (testFlake "uncached" "bin/testbed-uncached"))])
              { ready = [LogLine "script" "built here"]
              }
      withGroup built $ \p -> logs p "script" >>= (`shouldContain` "built here")

    it "refuses an entry point for a program of a flake" $ do
      let bad = (container "socat" (Flake (testFlake "socat" "bin/socat"))) {entrypoint = Just "/bin/sh"}
      withContainer bad (const (return ())) `shouldThrow` \case
        BadSpec why -> "entrypoint" `isInfixOf` why
        _ -> False

  describe "flake builds refused" $
    engineIt "fails at once when building is refused and no cache has the program" $ do
      let refused = (testFlake "refused" "bin/testbed-refused") {builds = BuildsRefused}
      withContainer (container "refused" (Flake refused)) (const (return ())) `shouldThrow` \case
        FetchFailed _ err -> "local builds are disabled" `isInfixOf` err
        _ -> False

  describe "stale runs" $ do
    engineIt "removes the groups and folders of runs that died, and nothing of one that runs" $ do
      let dead = "999999999-1"
          stale = "tb-" <> dead <> "-1-stale"
      let labels = ["--label", runLabel <> "=" <> dead, "--label", groupLabel <> "=" <> stale]
      whichEngine >>= \case
        Podman -> do
          void $ engineStatus 60 ["pod", "rm", "--force", stale]
          void $ engineStatus 60 (["pod", "create", "--name", stale] <> labels)
        Docker -> do
          -- a group is its containers: one made and never started
          ref <- ensureImage redisImage
          void $ engineStatus 60 ["rm", "--force", stale <> "-redis"]
          void $ engine (["create", "--name", stale <> "-redis"] <> labels <> [ref])
      base <- baseFolder
      createDirectoryIfMissing True (base </> dead </> "1")
      mine <- runFolder
      removeStaleRuns
      groupExists stale `shouldReturn` False
      doesPathExist (base </> dead) `shouldReturn` False
      doesDirectoryExist mine `shouldReturn` True

    engineIt "removes the container of a dead run that is in no group, as a tool leaves" $ do
      let dead = "999999999-2"
          lone = "tb-" <> dead <> "-1-tool"
      ref <- ensureImage redisImage
      void $ engineStatus 60 ["rm", "--force", lone]
      void $ engine ["create", "--name", lone, "--label", runLabel <> "=" <> dead, ref]
      removeStaleRuns
      (code, _, _) <- engineStatus 60 ["container", "inspect", lone]
      code `shouldSatisfy` (/= ExitSuccess)

  describe "private folders" $ do
    it "makes a missing folder for the user alone, and closes one of the user's to others" $ do
      sandbox <- (</> "private-test") <$> runFolder
      createDirectoryIfMissing True sandbox
      let fresh = sandbox </> "fresh"
          open = sandbox </> "open"
      privateFolder fresh
      modeOf fresh `shouldReturn` 0o700
      createDirectoryIfMissing True open
      setFileMode open 0o755
      privateFolder open
      modeOf open `shouldReturn` 0o700

    it "refuses a link and a file in place of the folder" $ do
      sandbox <- (</> "private-test") <$> runFolder
      createDirectoryIfMissing True (sandbox </> "target")
      let link = sandbox </> "link"
          file = sandbox </> "file"
      removePathForcibly link
      createSymbolicLink (sandbox </> "target") link
      privateFolder link `shouldThrow` \(UnsafeFolder _ why) -> "link" `isInfixOf` why
      writeFile file ""
      privateFolder file `shouldThrow` \(UnsafeFolder _ why) -> "not a folder" `isInfixOf` why

    engineIt "refuses a folder of another user" $ do
      -- under rootless Podman, root of a container is the user of the tests,
      -- and another user of the container a subordinate ID on the host;
      -- under Docker, root is root, and user 999 is 999: either way, a folder
      -- that root of the container gives to 999 belongs to another user
      sandbox <- (</> "private-test") <$> runFolder
      createDirectoryIfMissing True sandbox
      ref <- ensureImage redisImage
      let script = "mkdir -p /x/theirs && chown 999:999 /x/theirs"
      void $ engine ["run", "--rm", "--volume", sandbox <> ":/x:z", "--entrypoint", "sh", ref, "-c", script]
      privateFolder (sandbox </> "theirs") `shouldThrow` \(UnsafeFolder _ why) -> "another user" `isInfixOf` why

  describe "locks" $
    it "gives no program started while a lock is held the file of the lock" $ do
      -- ls lists the files it was started with: those of the lock folder
      -- would show the name of the lock
      started <- withLock "inherited-test" (readProcess "ls" ["-l", "/proc/self/fd"] "")
      started `shouldNotContain` "inherited-test"

  describe "images" $ do
    it "names a built image by the hash of its recipe" $ do
      let recipe = ImageSpec {name = "Echo Test", containerfile = C.pack "FROM scratch\n", files = []}
          ref = imageReference (Built recipe)
      ref `shouldSatisfy` ("localhost/echo-test:" `isPrefixOf`)
      imageReference (Built recipe {files = [("a", C.pack "b")]}) `shouldNotBe` ref
      imageReference (Built recipe) `shouldBe` ref

    engineIt "builds an image once for several builds at once, and runs it" $ do
      let base = case redisImage of
            Registry r -> r
            _ -> error "not a registry image"
          recipe =
            ImageSpec
              { name = "testbed-spec",
                containerfile = C.pack ("FROM " <> base <> "\nCOPY hello.txt /hello.txt\n"),
                files = [("hello.txt", C.pack "hello")]
              }
          image = Built recipe
      void $ engineStatus 60 ["image", "rm", "--force", imageReference image]
      let reader =
            (container "reader" image)
              { entrypoint = Just "sh",
                command = ["-c", "while :; do sleep 3600; done"],
                memory = Just "64m"
              }
      let readIt _ = withContainer reader (\p -> exec p "reader" ["cat", "/hello.txt"])
      outs <- mapConcurrently readIt [1 .. 3 :: Int]
      outs `shouldBe` replicate 3 "hello"

  describe "which engine" $ do
    it "runs the engine with the folders of the machine on its PATH, and without the libraries of a shell" $ do
      let environment =
            [ ("PATH", "/nix/store/x/bin:/usr/bin"),
              ("LD_LIBRARY_PATH", "/nix/store/y/lib"),
              ("LD_PRELOAD", "z"),
              ("HOME", "/h")
            ]
          adjusted = engineEnvironment environment
      lookup "LD_LIBRARY_PATH" adjusted `shouldBe` Nothing
      lookup "LD_PRELOAD" adjusted `shouldBe` Nothing
      lookup "HOME" adjusted `shouldBe` Just "/h"
      let folders = maybe [] (splitOn ':') (lookup "PATH" adjusted)
      take 2 folders `shouldBe` ["/nix/store/x/bin", "/usr/bin"]
      filter (`elem` machineFolders) folders `shouldMatchList` machineFolders

    engineIt "finds the engine of the machine when the PATH has none, as in a pure shell of Nix" $ do
      e <- whichEngine
      let installed = [d </> engineName e | d <- ["/usr/bin", "/usr/local/bin", "/run/current-system/sw/bin"]]
      machine <- filterM doesFileExist installed
      case machine of
        [] -> pendingWith ("this machine has no " <> engineName e <> " in its usual folders")
        p : _ -> findProgram [("PATH", "/nix/store/none/bin")] (engineName e) `shouldReturn` Right p

    it "finds a program on the PATH first, and says where it looked when there is none" $ do
      sandbox <- (</> "which-test") <$> runFolder
      createDirectoryIfMissing True sandbox
      let fake = sandbox </> "testbed-fake-engine"
      writeFile fake "#!/bin/sh\n"
      setFileMode fake 0o755
      findProgram [("PATH", sandbox)] "testbed-fake-engine" `shouldReturn` Right fake
      findProgram [("PATH", "/nowhere")] "testbed-fake-engine" >>= \case
        Left why -> why `shouldSatisfy` isInfixOf "/usr/bin"
        Right p -> expectationFailure ("Found " <> p)

    it "tries Podman and then Docker, or the one that TESTBED_ENGINE names, and nothing else" $ do
      engineChoice [] `shouldBe` Right [Podman, Docker]
      engineChoice [("TESTBED_ENGINE", "")] `shouldBe` Right [Podman, Docker]
      engineChoice [("TESTBED_ENGINE", "podman")] `shouldBe` Right [Podman]
      engineChoice [("TESTBED_ENGINE", "docker")] `shouldBe` Right [Docker]
      engineChoice [("TESTBED_ENGINE", "/usr/bin/podman")] `shouldSatisfy` either (isInfixOf "neither") (const False)

  describe "engineUsable" $
    it "says why it cannot run when TESTBED_NO_CONTAINERS is set" $
      withSkip $
        engineUsable `shouldReturn` Left "TESTBED_NO_CONTAINERS is set"
  where
    splitOn c xs = case break (== c) xs of
      (a, _ : rest) -> a : splitOn c rest
      (a, []) -> [a]
    modeOf :: FilePath -> IO FileMode
    modeOf path = (.&. 0o777) . fileMode <$> getFileStatus path
    takeFolder = reverse . drop 1 . dropWhile (/= '/') . reverse
    isSuffixOf' s x = reverse s `isPrefixOf` reverse x
    withSkip act = bracket (setEnv "TESTBED_NO_CONTAINERS" "1") (const (unsetEnv "TESTBED_NO_CONTAINERS")) (const act)
