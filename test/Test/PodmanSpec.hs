-- |
-- Module      : Test.PodmanSpec
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
--
-- Tests of the library against Podman: Redis, pinned by its digest, in pods
-- reached through sockets of their own and through a published port;
-- a pod that runs only the containers of its spec;
-- two containers of a pod that talk on @localhost@; three pods at once;
-- containers that stop, pods that are never ready, stale runs, specs that
-- cannot run, images built by several processes at once, and programs of
-- the Nix flake in @test\/flake@, fetched into a volume and run on a small
-- base image.
--
-- The tests that need Podman are pending where 'podmanUsable' says that it
-- cannot run. Each group at the top is one thing, so that a tool that runs
-- the groups in parallel processes, such as haskell-dev, may do so.
module Test.PodmanSpec (spec) where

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
import Test.Hspec
import Test.Podman
import Test.Podman.Command (findPodman, machineFolders, podmanEnvironment, podmanStatus)
import Test.Podman.Flake (fetches, realise)
import Test.Podman.Image (ensureImage, imageReference)
import Test.Podman.Run (baseFolder, privateFolder, removeStaleRuns, runFolder, runLabel)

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

-- | A Redis that listens on a socket of its pod, open to everyone.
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

-- | A pod of a Redis on a published port, with the default readiness of 'pod',
-- which a published port refuses.
published :: PodSpec
published = pod "published" [redisTcp {endpoints = [Published "redis" 6379]}]

-- | A program of the flake of the tests, in @test\/flake@, as the tests run
-- from the root of the package.
testFlake :: String -> FilePath -> FlakeProgram
testFlake = flakeProgram "test/flake"

-- | socat, from the cache of nixpkgs, which must not be built here: a pod
-- of a name with socat on its socket @echo@, sending back what it is sent.
echoPod :: String -> PodSpec
echoPod n =
  pod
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

-- | Whether Podman has a pod of this name.
podExists :: String -> IO Bool
podExists n = (\(code, _, _) -> code == ExitSuccess) <$> podmanStatus 60 ["pod", "exists", n]

-- | Whether Podman has a container of this name.
containerExists :: String -> IO Bool
containerExists n = (\(code, _, _) -> code == ExitSuccess) <$> podmanStatus 60 ["container", "exists", n]

spec :: Spec
spec = do
  usable <- runIO podmanUsable
  let podmanIt name test = it name $ either pendingWith (const test) usable

  describe "endpoints" $ do
    podmanIt "publishes a TCP port on the loopback interface" $
      withPod (published {ready = [LogLine "redis" "Ready to accept"]}) $ \p -> do
        let a = address p "redis"
        case a of
          TcpPort host port -> do
            host `shouldBe` "127.0.0.1"
            port `shouldSatisfy` (> 0)
          UnixSocket _ -> expectationFailure "Not a port"
        ping a `shouldReturn` "+PONG\r\n"

    podmanIt "runs only the containers of its spec, and reaches a published port once the log says it is ready" $ do
      let byLog = published {ready = [LogLine "redis" "Ready to accept"]}
      withPod byLog $ \p -> do
        containerExists (containerName p "redis") `shouldReturn` True
        ping (address p "redis") `shouldReturn` "+PONG\r\n"

    podmanIt "reaches a published port once a probe of its own says so" $ do
      let byProbe = published {ready = [Probe "redis answers" (\p -> (== "+PONG\r\n") <$> ping (address p "redis"))]}
      withPod byProbe $ \p -> ping (address p "redis") `shouldReturn` "+PONG\r\n"

    it "refuses to wait for a published port with Accepts, and says what to use instead" $ do
      let refused = \case
            BadSpec why -> all (`isInfixOf` why) ["LogLine", "Succeeds", "Probe"]
            _ -> False
      -- explicitly, and by the default readiness of pod
      withPod (published {ready = [Accepts "redis"]}) (\_ -> return ()) `shouldThrow` refused
      withPod published (\_ -> return ()) `shouldThrow` refused

  describe "pods" $ do
    podmanIt "lets the containers of a pod reach each other on localhost" $ do
      let client =
            (container "client" redisImage)
              { entrypoint = Just "sh",
                command = ["-c", "while :; do sleep 3600; done"],
                memory = Just "64m"
              }
          spec' =
            (pod "pair" [redisTcp, client])
              { ready = [Succeeds "client" ["redis-cli", "-h", "127.0.0.1", "ping"]]
              }
      withPod spec' $ \p ->
        exec p "client" ["redis-cli", "-h", "127.0.0.1", "ping"] `shouldReturn` "PONG"

    -- two pods are enough to meet on a name or a socket; a third makes
    -- the one that starts between two others
    podmanIt "runs three pods at once, each on its own socket, and removes each pod and its folder after" $ do
      base <- baseFolder
      answers <- replicateConcurrently 3 . withContainer redisNative $ \p -> do
        let a = address p "redis"
        answer <- ping a
        case a of
          UnixSocket path -> do
            path `shouldSatisfy` (base `isPrefixOf`)
            return (path, answer, podName p)
          TcpPort _ _ -> fail "Not a socket"
      [answer | (_, answer, _) <- answers] `shouldBe` replicate 3 "+PONG\r\n"
      length (nub [path | (path, _, _) <- answers]) `shouldBe` 3
      forM_ answers $ \(path, _, name) -> do
        podExists name `shouldReturn` False
        doesDirectoryExist (takeFolder path) `shouldReturn` False

  describe "failures" $ do
    podmanIt "stops waiting when a container stops, and removes the pod" $ do
      r <-
        try . withContainer redisNative {command = [], entrypoint = Just "false"} $
          \p -> return (podName p)
      case r of
        Left (Stopped c) -> c `shouldSatisfy` ("-redis" `isSuffixOf'`)
        Left e -> expectationFailure ("Another error: " <> show e)
        Right _ -> expectationFailure "The pod was ready"

    podmanIt "gives up on a pod that is not ready in time" $ do
      let never = (pod "never" [redisTcp]) {ready = [LogLine "redis" "no such line"], readyWithin = 2}
      withPod never (\_ -> return ()) `shouldThrow` \case
        NotReady _ what -> "no such line" `isInfixOf` what
        _ -> False

    it "refuses a spec that cannot run" $ do
      let bad = pod "bad" [redisNative, redisNative]
      withPod bad (\_ -> return ()) `shouldThrow` \case
        BadSpec _ -> True
        _ -> False
      withPod (pod "Bad Name" [redisNative]) (\_ -> return ()) `shouldThrow` \case
        BadSpec _ -> True
        _ -> False

    podmanIt "refuses a socket whose path is too long for Linux" $ do
      let long = redisNative {endpoints = [Native (replicate 100 'a')]}
      withContainer long (\_ -> return ()) `shouldThrow` \case
        BadSpec _ -> True
        _ -> False

  describe "flakes" $ do
    podmanIt "fetches a program of a flake from the cache of nixpkgs, and runs it from its socket" $
      withPod (echoPod "flake") $ \p -> do
        echo (address p "echo") "ping" `shouldReturn` "ping"
        path <- realise ((testFlake "socat" "bin/socat") {builds = BuildsRefused})
        path `shouldSatisfy` isPrefixOf "/nix/store/"
        path `shouldSatisfy` isSuffixOf' "/bin/socat"

    podmanIt "starts two pods at once from one fetch" $ do
      fetchedBefore <- fetches
      answers <-
        mapConcurrently
          (\n -> withPod (echoPod n) $ \p -> echo (address p "echo") n)
          ["flake-a", "flake-b"]
      answers `shouldBe` ["flake-a", "flake-b"]
      fetchedAfter <- fetches
      -- none if an earlier test of this process fetched socat already
      (fetchedAfter - fetchedBefore) `shouldSatisfy` (<= 1)

    podmanIt "builds a program that no cache has when building is allowed" $ do
      let built =
            (pod "built" [container "script" (Flake (testFlake "uncached" "bin/podman-test-uncached"))])
              { ready = [LogLine "script" "built here"]
              }
      withPod built $ \p -> logs p "script" >>= (`shouldContain` "built here")

    it "refuses an entry point for a program of a flake" $ do
      let bad = (container "socat" (Flake (testFlake "socat" "bin/socat"))) {entrypoint = Just "/bin/sh"}
      withContainer bad (const (return ())) `shouldThrow` \case
        BadSpec why -> "entrypoint" `isInfixOf` why
        _ -> False

  describe "flake builds refused" $
    podmanIt "fails at once when building is refused and no cache has the program" $ do
      let refused = (testFlake "refused" "bin/podman-test-refused") {builds = BuildsRefused}
      withContainer (container "refused" (Flake refused)) (const (return ())) `shouldThrow` \case
        FetchFailed _ err -> "local builds are disabled" `isInfixOf` err
        _ -> False

  describe "stale runs" $
    podmanIt "removes the pods and folders of runs that died, and nothing of one that runs" $ do
      let dead = "999999999-1"
          stale = "pt-" <> dead <> "-1-stale"
      void $ podmanStatus 60 ["pod", "rm", "--force", stale]
      void $ podmanStatus 60 ["pod", "create", "--name", stale, "--label", runLabel <> "=" <> dead]
      base <- baseFolder
      createDirectoryIfMissing True (base </> dead </> "1")
      mine <- runFolder
      removeStaleRuns
      podExists stale `shouldReturn` False
      doesPathExist (base </> dead) `shouldReturn` False
      doesDirectoryExist mine `shouldReturn` True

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

    podmanIt "refuses a folder of another user" $ do
      -- root of a container is the user of the tests; another user of the
      -- container is a subordinate ID on the host, so a folder that root of
      -- the container gives to one belongs to another user of the machine
      sandbox <- (</> "private-test") <$> runFolder
      createDirectoryIfMissing True sandbox
      ref <- ensureImage redisImage
      let script = "mkdir -p /x/theirs && chown 999:999 /x/theirs"
      void $ podman ["run", "--rm", "--volume", sandbox <> ":/x:z", "--entrypoint", "sh", ref, "-c", script]
      privateFolder (sandbox </> "theirs") `shouldThrow` \(UnsafeFolder _ why) -> "another user" `isInfixOf` why

  describe "images" $ do
    it "names a built image by the hash of its recipe" $ do
      let recipe = ImageSpec {name = "Echo Test", containerfile = C.pack "FROM scratch\n", files = []}
          ref = imageReference (Built recipe)
      ref `shouldSatisfy` ("localhost/echo-test:" `isPrefixOf`)
      imageReference (Built recipe {files = [("a", C.pack "b")]}) `shouldNotBe` ref
      imageReference (Built recipe) `shouldBe` ref

    podmanIt "builds an image once for several builds at once, and runs it" $ do
      let base = case redisImage of
            Registry r -> r
            _ -> error "not a registry image"
          recipe =
            ImageSpec
              { name = "podman-test-spec",
                containerfile = C.pack ("FROM " <> base <> "\nCOPY hello.txt /hello.txt\n"),
                files = [("hello.txt", C.pack "hello")]
              }
          image = Built recipe
      void $ podmanStatus 60 ["image", "rm", "--force", imageReference image]
      let reader =
            (container "reader" image)
              { entrypoint = Just "sh",
                command = ["-c", "while :; do sleep 3600; done"],
                memory = Just "64m"
              }
      let readIt _ = withContainer reader (\p -> exec p "reader" ["cat", "/hello.txt"])
      outs <- mapConcurrently readIt [1 .. 3 :: Int]
      outs `shouldBe` replicate 3 "hello"

  describe "which podman" $ do
    it "runs podman with the folders of the machine on its PATH, and without the libraries of a shell" $ do
      let environment =
            [ ("PATH", "/nix/store/x/bin:/usr/bin"),
              ("LD_LIBRARY_PATH", "/nix/store/y/lib"),
              ("LD_PRELOAD", "z"),
              ("HOME", "/h")
            ]
          adjusted = podmanEnvironment environment
      lookup "LD_LIBRARY_PATH" adjusted `shouldBe` Nothing
      lookup "LD_PRELOAD" adjusted `shouldBe` Nothing
      lookup "HOME" adjusted `shouldBe` Just "/h"
      let folders = maybe [] (splitOn ':') (lookup "PATH" adjusted)
      take 2 folders `shouldBe` ["/nix/store/x/bin", "/usr/bin"]
      filter (`elem` machineFolders) folders `shouldMatchList` machineFolders

    podmanIt "finds the podman of the machine when the PATH has none, as in a pure shell of Nix" $ do
      let installed = ["/usr/bin/podman", "/usr/local/bin/podman", "/run/current-system/sw/bin/podman"]
      machine <- filterM doesFileExist installed
      case machine of
        [] -> pendingWith "this machine has no podman in its usual folders"
        p : _ -> findPodman [("PATH", "/nix/store/none/bin")] `shouldReturn` Right p

    it "takes the podman that PODMAN_TEST_PODMAN names, and refuses one that cannot run" $ do
      sandbox <- (</> "which-test") <$> runFolder
      createDirectoryIfMissing True sandbox
      let fake = sandbox </> "my-podman"
          missing = sandbox </> "no-podman"
      writeFile fake "#!/bin/sh\n"
      setFileMode fake 0o755
      findPodman [("PODMAN_TEST_PODMAN", fake), ("PATH", "/nowhere")] `shouldReturn` Right fake
      findPodman [("PODMAN_TEST_PODMAN", missing)] >>= \case
        Left why -> why `shouldSatisfy` isInfixOf missing
        Right p -> expectationFailure ("Took " <> p)

  describe "podmanUsable" $
    it "says why it cannot run when PODMAN_TEST_SKIP is set" $
      withSkip $
        podmanUsable `shouldReturn` Left "PODMAN_TEST_SKIP is set"
  where
    splitOn c xs = case break (== c) xs of
      (a, _ : rest) -> a : splitOn c rest
      (a, []) -> [a]
    modeOf :: FilePath -> IO FileMode
    modeOf path = (.&. 0o777) . fileMode <$> getFileStatus path
    takeFolder = reverse . drop 1 . dropWhile (/= '/') . reverse
    isSuffixOf' s x = reverse s `isPrefixOf` reverse x
    withSkip act = bracket (setEnv "PODMAN_TEST_SKIP" "1") (const (unsetEnv "PODMAN_TEST_SKIP")) (const act)
