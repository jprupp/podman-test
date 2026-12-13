-- |
-- Module      : Testbed.ProcessSpec
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- Tests of the plain-process runner, with a small server in Python: on a
-- socket and on a port, ready by a connection, a line or a probe; ports that
-- are taken; versions; secrets in files and variables; programs that end
-- early or are never ready; restarts and crashes; and the clean-up of the
-- programs of runs that died.
--
-- None of them needs Podman, so they run in the sandbox of a Nix build. The
-- Python is the one that @TESTBED_PYTHON@ names, which the flake sets
-- to its own; elsewhere it is the first @python3@ on the @PATH@, and the
-- tests are pending where there is none.
module Testbed.ProcessSpec (spec, python, echo) where

import Control.Exception (bracket, evaluate, throwIO, try)
import Control.Monad (void)
import Data.Bits ((.&.))
import Data.ByteString.Char8 qualified as C
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf)
import Network.Socket (close)
import Network.Socket.ByteString (recv)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus)
import System.Posix.Signals (nullSignal)
import System.Posix.Signals qualified as Signals
import System.Posix.Types (FileMode)
import System.Process
  ( CreateProcess (..),
    StdStream (..),
    createProcess,
    getPid,
    getProcessExitCode,
    proc,
    readProcess,
    terminateProcess,
    waitForProcess,
  )
import Test.Hspec
import Testbed.Address
import Testbed.Process
import Testbed.Process.Run (startTime)

-- | The Python of the tests, or why there is none.
python :: IO (Either String FilePath)
python =
  lookupEnv "TESTBED_PYTHON" >>= \case
    Just p -> return (Right p)
    Nothing -> maybe (Left "no python3 here: set TESTBED_PYTHON") Right <$> findExecutable "python3"

-- | A server that listens on a Unix socket or a port, says @listening@, and
-- answers every connection with its secret file and its variable @SECRET@.
-- It counts its starts in its folder, and the first ones that its third
-- argument says end at once as a program does whose port is taken.
server :: String
server =
  unlines
    [ "import os, socket, sys",
      "kind, where = sys.argv[1], sys.argv[2]",
      "fail = int(sys.argv[3]) if len(sys.argv) > 3 else 0",
      "tries = int(open('tries').read()) if os.path.exists('tries') else 0",
      "open('tries', 'w').write(str(tries + 1))",
      "if tries < fail:",
      "    print('bind: Address already in use', flush=True)",
      "    sys.exit(1)",
      "open('pid', 'w').write(str(os.getpid()))",
      "if kind == 'unix':",
      "    s = socket.socket(socket.AF_UNIX)",
      "    s.bind(where)",
      "else:",
      "    s = socket.socket()",
      "    s.bind(('127.0.0.1', int(where)))",
      "s.listen()",
      "print('listening', flush=True)",
      "while True:",
      "    c, _ = s.accept()",
      "    try:",
      "        c.sendall((open('secret').read() + '|' + os.environ.get('SECRET', '') + '\\n').encode())",
      "    except OSError:",
      "        pass  # a check of readiness that connects and goes",
      "    c.close()"
    ]

-- | The server, on a socket, with a secret in a file and one in a variable.
echo :: FilePath -> Process
echo py =
  (process "echo" py NoVersionCheck)
    { arguments = \p -> [inFolder p "server.py"] <> where_ p,
      files = \_ -> [("server.py", server), ("secret", "s3cret")],
      environment = \_ -> [("SECRET", "from-env")]
    }
  where
    where_ p = case p.address of
      UnixSocket path -> ["unix", path]
      TcpPort _ port -> ["tcp", show port]

-- | What the server answers at an address.
answer :: Address -> IO String
answer a = bracket (connectTo a) close $ \s -> C.unpack <$> recv s 256

-- | The process ID that the server wrote in its folder.
pidOf :: RunningProcess -> IO Int
pidOf r = readFile (inFolder (processPlace r) "pid") >>= evaluate . read

-- | Whether a process of this ID exists.
exists :: Int -> IO Bool
exists pid =
  either (\(_ :: IOError) -> False) (const True)
    <$> try (Signals.signalProcess nullSignal (fromIntegral pid))

modeOf :: FilePath -> IO FileMode
modeOf path = (.&. 0o777) . fileMode <$> getFileStatus path

spec :: Spec
spec = do
  py <- runIO python
  let pyIt name test = it name $ either pendingWith test py

  describe "programs" $ do
    pyIt "runs a program on a socket of its folder, with files for the user alone and variables" $ \p -> do
      (folder, pid) <- withProcess (echo p) $ \r -> do
        let place = processPlace r
        processAddress r `shouldBe` UnixSocket (inFolder place "echo.sock")
        answer (processAddress r) `shouldReturn` "s3cret|from-env\n"
        modeOf place.folder `shouldReturn` 0o700
        modeOf (inFolder place "secret") `shouldReturn` 0o600
        (,) place.folder <$> pidOf r
      doesDirectoryExist folder `shouldReturn` False
      exists pid `shouldReturn` False

    pyIt "runs a program on a port of the loopback interface, ready when its output says so" $ \p -> do
      let onPort = (echo p) {listen = ListenOnLoopback, ready = ReadyOnLine "listening"}
      withProcess onPort $ \r -> case processAddress r of
        a@(TcpPort host port) -> do
          host `shouldBe` "127.0.0.1"
          port `shouldSatisfy` (> 0)
          answer a `shouldReturn` "s3cret|from-env\n"
        UnixSocket _ -> expectationFailure "Not a port"

    pyIt "waits for a probe of the caller" $ \p -> do
      let probe = ReadyOnProbe "the server answers" (\r -> ("s3cret" `isPrefixOf`) <$> answer (processAddress r))
      withProcess (echo p) {ready = probe} $ \r ->
        answer (processAddress r) `shouldReturn` "s3cret|from-env\n"

    pyIt "stops the program and removes its folder when the action throws" $ \p -> do
      seen <- newIORef Nothing
      let failing r = do
            pid <- pidOf r
            writeIORef seen (Just (pid, (processPlace r).folder))
            throwIO (userError "the test fails")
      withProcess (echo p) failing `shouldThrow` (\(_ :: IOError) -> True)
      readIORef seen >>= \case
        Just (pid, folder) -> do
          exists pid `shouldReturn` False
          doesDirectoryExist folder `shouldReturn` False
        Nothing -> expectationFailure "The action did not run"

    pyIt "restarts a program, and starts it again after a crash, on the same address" $ \p -> do
      withProcess (echo p) $ \r -> do
        first <- pidOf r
        restartProcess r
        second <- pidOf r
        second `shouldNotBe` first
        exists first `shouldReturn` False
        answer (processAddress r) `shouldReturn` "s3cret|from-env\n"
        killProcess r
        third <- pidOf r
        third `shouldNotBe` second
        exists second `shouldReturn` False
        answer (processAddress r) `shouldReturn` "s3cret|from-env\n"

  describe "ports" $ do
    pyIt "starts a program again on another port when its port was taken" $ \p -> do
      let taken = (echo p) {listen = ListenOnLoopback, portTaken = isInfixOf "Address already in use"}
          twice = taken {arguments = \pl -> (echo p).arguments pl <> ["2"]}
      withProcess twice $ \r -> do
        readFile (inFolder (processPlace r) "tries") `shouldReturn` "3"
        answer (processAddress r) `shouldReturn` "s3cret|from-env\n"

    pyIt "gives up after five starts" $ \p -> do
      let taken = (echo p) {listen = ListenOnLoopback, portTaken = isInfixOf "Address already in use"}
          always = taken {arguments = \pl -> (echo p).arguments pl <> ["99"]}
      withProcess always (\_ -> return ()) `shouldThrow` \case
        EndedEarly _ (ExitFailure 1) ls -> any ("Address already in use" `isInfixOf`) ls
        _ -> False

  describe "versions" $ do
    pyIt "runs the version that the tests expect, and refuses another" $ \p -> do
      said <- readProcess p ["--version"] ""
      let actual = case words said of
            [_, v] -> v
            _ -> error ("Python says " <> said)
      withProcess (echo p) {version = AskVersion ["--version"] actual} $ \r ->
        answer (processAddress r) `shouldReturn` "s3cret|from-env\n"
      withProcess (echo p) {version = AskVersion ["--version"] "2.7.1"} (\_ -> return ()) `shouldThrow` \case
        WrongVersion _ path _ want -> path == p && want == "2.7.1"
        _ -> False

    it "finds a version only where it stands on its own" $ do
      versionSays "v32.1" "Bitcoin Core version v32.1.0" `shouldBe` False
      versionSays "v32.1" "Bitcoin Core version v32.10" `shouldBe` False
      versionSays "v32.1" "Bitcoin Core version v32.1\nCopyright" `shouldBe` True
      versionSays "3.13.9" "Python 3.13.9" `shouldBe` True
      versionSays "3.13.9" "Python 13.13.9" `shouldBe` False
      versionSays "9.2.0" "Valkey server v=9.2.0 sha=0" `shouldBe` True

  describe "failures" $ do
    pyIt "reports a program that ends before it is ready, with its output" $ \p -> do
      let bye = (echo p) {arguments = const ["-c", "print('bye'); import sys; sys.exit(3)"]}
      withProcess bye (\_ -> return ()) `shouldThrow` \case
        EndedEarly _ (ExitFailure 3) ls -> ls == ["bye"]
        _ -> False

    pyIt "gives up on a program that is never ready" $ \p ->
      withProcess (echo p) {ready = ReadyOnLine "never", readyWithin = 1} (\_ -> return ()) `shouldThrow` \case
        NotReady _ 1 ls -> "listening" `elem` ls
        _ -> False

    it "refuses a relative path, a bad name and a bad name of a file before it starts anything" $ do
      let bad = \case
            BadProgram _ _ -> True
            _ -> False
      withProcess (process "relative" "python3" NoVersionCheck) (\_ -> return ()) `shouldThrow` bad
      withProcess (process "Bad Name" "/bin/sh" NoVersionCheck) (\_ -> return ()) `shouldThrow` bad
      withProcess (process "missing" "/nowhere/at/all" NoVersionCheck) (\_ -> return ()) `shouldThrow` bad
      let slash = (process "slash" "/bin/sh" NoVersionCheck) {listen = ListenOnSocket "a/b"}
      withProcess slash (\_ -> return ()) `shouldThrow` bad
      let long = (process "long" "/bin/sh" NoVersionCheck) {listen = ListenOnSocket (replicate 100 'a')}
      withProcess long (\_ -> return ()) `shouldThrow` bad

  describe "stale runs" $
    pyIt "kills what a dead run left behind, and nothing that has the number of a dead process now" $ \p -> do
      let idle = (proc p ["-c", "import sys; sys.stdin.read()"]) {std_in = CreatePipe, create_group = True}
      (_, _, _, left) <- createProcess idle
      (_, _, _, stranger) <- createProcess idle
      Just leftPid <- getPid left
      Just strangerPid <- getPid stranger
      Just started <- startTime (show leftPid)
      base <- baseFolder
      let dead = base </> "999999999-1"
      createDirectoryIfMissing True dead
      writeFile (dead </> "1.pid") (show leftPid <> " " <> started <> "\n")
      -- the stranger has the number of a process of the dead run, which
      -- started at another time
      writeFile (dead </> "2.pid") (show strangerPid <> " 1\n")
      mine <- runFolder
      removeStaleRuns
      waitForProcess left `shouldReturn` ExitFailure (-9)
      getProcessExitCode stranger `shouldReturn` Nothing
      doesDirectoryExist dead `shouldReturn` False
      doesDirectoryExist mine `shouldReturn` True
      terminateProcess stranger
      void (waitForProcess stranger)
