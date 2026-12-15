-- |
-- Module      : Testbed.Process
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- The programs that a test needs, such as a database or a node, run as plain
-- processes: the other runner of the library, beside the groups of
-- "Testbed.Container". It has nothing about containers in it.
--
-- = Purpose
--
-- Nix builds a package and runs its tests in a sandbox with no network and no
-- container runtime: a test that asks for a container cannot run there. A
-- program that the build has among its inputs can, as a plain process in the
-- same sandbox. This module runs such a program for as long as an action, as
-- 'Testbed.Container.withGroup' runs a group: it starts it in a folder of its own, waits
-- until it is ready, gives the action its address, and stops it however the
-- action ends. "Testbed" chooses between the two runners, so that a
-- test is written once.
--
-- It is not a way to run whatever the machine has. A program is named by its
-- absolute path, never looked up on the @PATH@, and is asked its version
-- before it starts: a version other than the one the tests expect is an
-- error. Under Nix the path is one of the store, which names one build of the
-- program exactly.
--
-- = Design
--
-- * __A private folder.__ Every program runs in a folder of its own, open to
--   the user alone (mode 0700), which is its working folder and its @HOME@,
--   and which is removed with all that is in it when the action ends.
--
-- * __A socket first, else a random port.__ A program that can listen on a
--   Unix socket does so, in its folder ('ListenOnSocket'): no other user and
--   no other test can reach it. One that cannot is given a port of the
--   loopback interface ('ListenOnLoopback'), chosen by the system: a socket is
--   bound to port 0, the port that it gets is read and the socket closed, and
--   the port is passed to the program. Another process can take the port in
--   between; the program then fails to bind and says so, which the caller
--   recognises ('portTaken'), and the program is started again on another
--   port, up to five times in all.
--
-- * __Secrets off the command line.__ The command line of a process is open
--   to every user of the machine (@ps@). A password goes to the program in its
--   environment ('environment'), or in a file of its folder that is written
--   before it starts, open to the user alone (mode 0600, 'files'), which its
--   arguments name.
--
-- * __Ready means ready, with no sleeps.__ A program is ready when a line of
--   its output says so ('ReadyOnLine'), when its address accepts a connection
--   ('ReadyOnConnect') or when a check of the caller holds ('ReadyOnProbe').
--   A connection or a check that fails is tried again at once: there is no
--   pause, which would be a guess at how long the program takes. The trade-off
--   is a busy processor while the program starts. The only clock is an upper
--   bound ('readyWithin'), so that a program that hangs fails the test rather
--   than holding it for ever. A program that ends before it is ready is
--   reported at once, with its last lines of output.
--
-- * __Stopped with its children.__ A program runs in a process group of its
--   own. At the end its group gets @SIGTERM@, and @SIGKILL@ if it is still
--   there after 'stopWithin' seconds.
--
-- * __Clean-up of crashed runs.__ A run that is killed cannot stop its
--   programs. So every run records its programs, each one's process group and
--   start time, in a run folder ('runFolder'), and the first program of the
--   next run kills those of runs that are gone and removes their folders, as
--   "Testbed.Container.Run" does for the groups of dead runs. A process is killed only
--   if it still has the start time that was recorded, so a process that was
--   given the number of a dead one is never touched.
--
-- = Example
--
-- A Python that answers on a Unix socket of its folder:
--
-- @
-- import Network.Socket (close)
-- import Testbed.Address (connectTo)
-- import Testbed.Process
--
-- echo :: Process
-- echo =
--   (process \"echo\" \"\/nix\/store\/...-python3\/bin\/python3\" (AskVersion [\"--version\"] \"Python 3.13.9\"))
--     { listen = ListenOnSocket \"echo.sock\",
--       arguments = \\p -> [inFolder p \"echo.py\", inFolder p \"echo.sock\"],
--       files = \\_ -> [(\"echo.py\", script), (\"password\", \"4f1c...\")],
--       ready = ReadyOnConnect
--     }
--
-- script :: String
-- script = \"...\"
--
-- main :: IO ()
-- main = withProcess echo $ \\r ->
--   connectTo (processAddress r) >>= close
-- @
--
-- = Limits
--
-- * Linux only: the clean-up of crashed runs reads the start time of a
--   process in @\/proc@. Where there is no @\/proc@ it removes nothing.
-- * A run that is killed leaves its programs running until the next run of
--   the user starts a program.
-- * A child that a program puts in a process group of its own, as a daemon
--   does, escapes the clean-up of its group.
-- * The paths of sockets are at most 107 bytes on Linux: the folder is short,
--   but a long name can still pass that, which is refused before anything
--   starts.
module Testbed.Process
  ( -- * Programs
    Process (..),
    process,
    VersionCheck (..),
    Listen (..),
    Ready (..),
    Place (..),
    inFolder,

    -- * Running programs
    withProcess,
    RunningProcess,
    processAddress,
    processPlace,
    signalProcess,
    restartProcess,
    killProcess,

    -- * Errors
    ProcessError (..),

    -- * Runs and their clean-up
    baseFolder,
    runFolder,
    removeStaleRuns,

    -- * Pieces
    versionSays,
  )
where

import Control.Concurrent (yield)
import Control.Concurrent.Async (Async, async, cancel, waitCatch, waitSTM, withAsync)
import Control.Concurrent.STM (TMVar, atomically, newEmptyTMVarIO, orElse, putTMVar, readTMVar)
import Control.Exception
  ( Exception (..),
    IOException,
    SomeAsyncException,
    SomeException,
    bracket,
    finally,
    handle,
    mask_,
    onException,
    throwIO,
    try,
  )
import Control.Monad (forM_, unless, void, when)
import Data.Char (isDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf, stripPrefix, tails)
import Network.Socket
  ( Family (AF_INET),
    SockAddr (SockAddrInet),
    SocketType (Stream),
    bind,
    close,
    defaultProtocol,
    getSocketName,
    socket,
    tupleToHostAddress,
  )
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    executable,
    getPermissions,
    getTemporaryDirectory,
    listDirectory,
    removeDirectoryRecursive,
    removeFile,
  )
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode)
import System.FilePath (isAbsolute, (</>))
import System.IO (Handle, char8, hClose, hGetLine, hPutStr, hPutStrLn, hSetEncoding, stderr, utf8)
import System.IO.Error (isEOFError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Directory (createDirectory)
import System.Posix.Files (setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), defaultFileFlags, fdToHandle, openFd)
import System.Posix.Signals (Signal, sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Signals qualified as Signals
import System.Posix.Types (ProcessID)
import System.Posix.User (getEffectiveUserID)
import System.Process
  ( CreateProcess (..),
    ProcessHandle,
    StdStream (..),
    createPipe,
    createProcess,
    getPid,
    proc,
    readCreateProcessWithExitCode,
    waitForProcess,
  )
import System.Timeout (timeout)
import Testbed.Address (Address (..), connectTo)
import Testbed.Process.Run (alive, goodName, privateFolder, runName, startTime)

-------------------------------------------------------------------------------
-- Programs
-------------------------------------------------------------------------------

-- | A program to run, and how.
data Process = Process
  { -- | a short name, of lowercase letters, digits and dashes, which names
    -- its folder and the messages about it
    name :: !String,
    -- | the absolute path of the program. A relative path is refused: the
    -- program is never looked up on the @PATH@.
    executable :: !FilePath,
    -- | how to check that it is the version that the tests expect
    version :: !VersionCheck,
    -- | where it listens
    listen :: !Listen,
    -- | its arguments, which may name its address and the files of its folder
    arguments :: !(Place -> [String]),
    -- | variables of its environment, over those of the tests: the place for
    -- a password, which a command line would show to every user
    environment :: !(Place -> [(String, String)]),
    -- | files written into its folder, open to the user alone, before it
    -- starts: a name in the folder, without a @\/@, and the text
    files :: !(Place -> [(String, String)]),
    -- | when it is ready
    ready :: !Ready,
    -- | how many seconds it may take to be ready, and to say its version
    readyWithin :: !Int,
    -- | how many seconds it may take to end after @SIGTERM@, before its
    -- group is killed
    stopWithin :: !Int,
    -- | whether a line of its output says that it could not bind the port
    -- that it was given, so that it is started again on another one (for
    -- 'ListenOnLoopback' only). Programs say it in their own words, such as
    -- @Address already in use@.
    portTaken :: !(String -> Bool)
  }

-- | A program of a name and a path, with a check of its version: it listens
-- on a socket named after it, takes no arguments, variables or files, and is
-- ready when the socket accepts a connection, within a minute. It has 30
-- seconds to end, and no line of its output says that a port is taken.
process :: String -> FilePath -> VersionCheck -> Process
process name path version =
  Process
    { name,
      executable = path,
      version,
      listen = ListenOnSocket (name <> ".sock"),
      arguments = const [],
      environment = const [],
      files = const [],
      ready = ReadyOnConnect,
      readyWithin = 60,
      stopWithin = 30,
      portTaken = const False
    }

-- | How to check that a program is the one that the tests expect.
data VersionCheck
  = -- | run it with these arguments, and its output (with its errors) must
    -- name this version, as in @AskVersion [\"--version\"] \"v32.1\"@. The
    -- version must stand on its own: @v32.1@ is not found in @v32.10@ nor in
    -- @v32.1.1@ ('versionSays').
    AskVersion ![String] !String
  | -- | no check, for a program that cannot say its version. The caller says
    -- so explicitly: no check is the exception.
    NoVersionCheck
  deriving (Eq, Show)

-- | Where a program listens.
data Listen
  = -- | on a Unix socket of this name in its folder
    ListenOnSocket !String
  | -- | on a port of the loopback interface that the system hands out, for a
    -- program that cannot listen on a socket
    ListenOnLoopback
  deriving (Eq, Show)

-- | When a program is ready.
data Ready
  = -- | a line of its output has this text: the program's own signal
    ReadyOnLine !String
  | -- | its address accepts a connection, tried again at once while it does
    -- not
    ReadyOnConnect
  | -- | this check, which this text describes, returns 'True', tried again at
    -- once while it does not. An exception of the check counts as not yet.
    ReadyOnProbe !String !(RunningProcess -> IO Bool)

instance Show Ready where
  show (ReadyOnLine t) = "a line of the output shows " <> show t
  show ReadyOnConnect = "the address accepts a connection"
  show (ReadyOnProbe what _) = what

-- | What a program is given to start: its folder, and the address where it
-- must listen.
data Place = Place
  { -- | the private folder of the program, which is its working folder
    folder :: !FilePath,
    -- | where it must listen: a socket of its folder or a port of the loopback
    -- interface
    address :: !Address
  }
  deriving (Eq, Show)

-- | The path of a file or socket of this name in the folder of a program.
inFolder :: Place -> String -> FilePath
inFolder p n = p.folder </> n

-------------------------------------------------------------------------------
-- Errors
-------------------------------------------------------------------------------

-- | Why a program did not run.
data ProcessError
  = -- | the program of this name cannot run, for this reason, which is known
    -- before anything starts
    BadProgram !String !String
  | -- | the program of this name and path says another version than the
    -- tests expect: what it said and what they expect
    WrongVersion !String !FilePath !String !String
  | -- | the program of this name ended, with this code, before it was ready,
    -- with its last lines of output
    EndedEarly !String !ExitCode ![String]
  | -- | the program of this name was not ready within so many seconds, with
    -- its last lines of output
    NotReady !String !Int ![String]
  deriving (Eq)

instance Show ProcessError where
  show = \case
    BadProgram n why -> "The program " <> n <> " cannot run: " <> why
    WrongVersion n path said want ->
      unlines
        [ "The program " <> n <> " is not the version that the tests expect: " <> path <> " says",
          said,
          "and the tests expect " <> want <> "."
        ]
    EndedEarly n code ls -> "The program " <> n <> " ended (" <> show code <> ") before it was ready:\n" <> unlines ls
    NotReady n s ls -> "The program " <> n <> " was not ready in " <> show s <> " seconds:\n" <> unlines ls

instance Exception ProcessError

-------------------------------------------------------------------------------
-- Running programs
-------------------------------------------------------------------------------

-- | A program that runs, and may be signalled and started again.
data RunningProcess = RunningProcess
  { spec :: !Process,
    place :: !Place,
    -- | where it is recorded for the clean-up of a crashed run
    record :: !FilePath,
    -- | its process, if one runs
    current :: !(IORef (Maybe Child))
  }

-- | A process of a program, with what watches it.
data Child = Child
  { handle :: !ProcessHandle,
    pid :: !ProcessID,
    -- | set when the process has ended
    ended :: !(Async ExitCode),
    -- | what reads its output
    reader :: !(Async ()),
    -- | the last lines of its output, the newest first
    recent :: !(IORef [String]),
    -- | set when the line of readiness came
    signalled :: !(TMVar ())
  }

-- | The address where a running program listens.
processAddress :: RunningProcess -> Address
processAddress r = r.place.address

-- | The folder and address of a running program.
processPlace :: RunningProcess -> Place
processPlace r = r.place

-- | The last lines of the output of a running program, its standard output
-- and its errors together, the oldest first: the last 40 at most.
processOutput :: RunningProcess -> IO [String]
processOutput r =
  readIORef r.current >>= \case
    Nothing -> return []
    Just p -> reverse <$> readIORef p.recent

-- | The most that is kept of the output of a program.
linesKept :: Int
linesKept = 40

-- | Run a program for the length of an action, and stop it, with every
-- process of its group, and remove its folder when the action ends, however
-- it ends. If the action throws, the last lines of the output of the program
-- go to the standard error first.
--
-- Before it starts, the program is checked ('BadProgram') and asked its
-- version ('WrongVersion'); then it is started and the action waits until it
-- is ready ('EndedEarly', 'NotReady'). The first program of a run kills what
-- crashed runs left behind ('removeStaleRuns').
withProcess :: Process -> (RunningProcess -> IO a) -> IO a
withProcess spec act = do
  either (throwIO . BadProgram spec.name) return =<< check spec
  removeStale
  n <- nextNumber
  run <- runFolder
  let dir = run </> (show n <> "-" <> spec.name)
      record = run </> (show n <> ".pid")
  bracket (makeFolder dir) (const (removeQuietly dir)) $ \_ -> do
    case spec.listen of
      ListenOnSocket s
        | length (dir </> s) > 107 ->
            throwIO . BadProgram spec.name $
              unwords
                [ "the socket",
                  dir </> s,
                  "has a path longer than 107 bytes: use a shorter name, or TESTBED_PROCESS_DIR"
                ]
      _ -> return ()
    checkVersion spec dir
    ref <- newIORef Nothing
    let use = do
          r <- start spec dir record ref
          act r `onException` printOutput r
    use `finally` stopCurrent spec ref record

-- | Why a program cannot run, if that is known before it starts.
check :: Process -> IO (Either String ())
check spec
  | not (goodName spec.name) = bad ("its name " <> show spec.name <> " is not lowercase letters, digits and dashes")
  | not (isAbsolute spec.executable) =
      bad ("its path " <> spec.executable <> " is not absolute, and the PATH is never searched")
  | ListenOnSocket s <- spec.listen,
    not (goodFile s) =
      bad ("the name " <> show s <> " of its socket is not a file name")
  | otherwise = do
      exists <- doesFileExist spec.executable
      if not exists
        then bad ("there is no file " <> spec.executable)
        else do
          runnable <- executable <$> getPermissions spec.executable
          if runnable then return (Right ()) else bad (spec.executable <> " may not be run")
  where
    bad = return . Left

-- | Whether a name is the name of a file in a folder: not empty, without a
-- @\/@, and neither @.@ nor @..@.
goodFile :: String -> Bool
goodFile s = not (null s) && '/' `notElem` s && s `notElem` [".", ".."]

-- | Make the folder of a program, for the user alone.
makeFolder :: FilePath -> IO ()
makeFolder dir = do
  createDirectory dir 0o700
  setFileMode dir 0o700

-- | Start a program in its folder and wait until it is ready. A program on a
-- port of the loopback interface that ends saying that the port is taken is
-- started again on another port, five times in all.
start :: Process -> FilePath -> FilePath -> IORef (Maybe Child) -> IO RunningProcess
start spec dir record ref = case spec.listen of
  ListenOnSocket s -> attempt (UnixSocket (dir </> s)) >>= either throwIO return
  ListenOnLoopback -> onPort (5 :: Int)
  where
    onPort tries = do
      port <- freePort
      attempt (TcpPort "127.0.0.1" port) >>= \case
        Right r -> return r
        Left e@(EndedEarly _ _ ls)
          | tries > 1, any spec.portTaken ls -> onPort (tries - 1)
          | otherwise -> throwIO e
        Left e -> throwIO e
    attempt addr = do
      let r = RunningProcess {spec, place = Place {folder = dir, address = addr}, record, current = ref}
      p <- launch r
      outcome <- try (awaitReady r p)
      case outcome of
        Right () -> return (Right r)
        Left (e :: ProcessError) -> do
          stopCurrent spec ref record
          return (Left e)

-- | Start a process of a program, record it, and make it the current one.
-- The output, with the errors, is read by a thread of ours, and the process
-- has a group of its own, so that it can be stopped with its children.
launch :: RunningProcess -> IO Child
launch r = do
  writeFiles r.spec r.place
  -- the socket of a process that was killed is still there, and a program
  -- cannot bind a path that exists
  case r.place.address of
    UnixSocket path -> void (try @IOException (removeFile path))
    TcpPort _ _ -> return ()
  inherited <- getEnvironment
  let extra = r.spec.environment r.place
      ours = map fst extra
      environment =
        extra
          <> [("HOME", r.place.folder) | "HOME" `notElem` ours]
          <> [kv | kv@(k, _) <- inherited, k `notElem` ("HOME" : ours)]
  (out, w) <- createPipe
  -- one byte a character: a program writes what it likes, and a reader that
  -- decodes in the locale of the machine, which is plain ASCII in a sandbox,
  -- would stop at the first byte that the locale does not have
  hSetEncoding out char8
  recent <- newIORef []
  signalled <- newEmptyTMVarIO
  mask_ $ do
    (_, _, _, h) <-
      createProcess
        (proc r.spec.executable (r.spec.arguments r.place))
          { cwd = Just r.place.folder,
            env = Just environment,
            std_in = NoStream,
            std_out = UseHandle w,
            std_err = UseHandle w,
            create_group = True
          }
    -- nothing has waited for the process yet, so it has its number
    pid <-
      getPid h >>= \case
        Just pid -> return pid
        Nothing -> throwIO (BadProgram r.spec.name "the system gave its process no number")
    ended <- async (waitForProcess h)
    reader <- async (readOutput r.spec out recent signalled)
    let p = Child {handle = h, pid, ended, reader, recent, signalled}
    writeIORef r.current (Just p)
    started <- startTime (show pid)
    -- a process that has ended already has no start time, and nothing to
    -- kill after a crash
    forM_ started $ \t -> writeFile r.record (show pid <> " " <> t <> "\n")
    return p

-- | Write the files of a program into its folder, each open to the user
-- alone, before it starts.
writeFiles :: Process -> Place -> IO ()
writeFiles spec p = forM_ (spec.files p) $ \(n, text) -> do
  unless (goodFile n) $ throwIO (BadProgram spec.name ("the name " <> show n <> " of a file is not a file name"))
  let path = inFolder p n
  fd <- openFd path WriteOnly defaultFileFlags {creat = Just 0o600, trunc = True}
  h <- fdToHandle fd
  (do setFileMode path 0o600; hSetEncoding h utf8; hPutStr h text) `finally` hClose h

-- | Read the output of a process to its end, keeping its last lines, and say
-- when a line holds the text that the program names as its signal.
readOutput :: Process -> Handle -> IORef [String] -> TMVar () -> IO ()
readOutput spec out recent signalled = loop `finally` hClose out
  where
    loop =
      try (hGetLine out) >>= \case
        Left e | isEOFError e -> return ()
        Left e -> throwIO e
        Right l -> do
          -- forced, so that a chain of unevaluated takes does not keep every line
          atomicModifyIORef' recent (\ls -> let kept = take linesKept (l : ls) in length kept `seq` (kept, ()))
          case spec.ready of
            ReadyOnLine text | text `isInfixOf` l -> atomically (void (tryPut signalled))
            _ -> return ()
          loop
    tryPut v = (Just <$> readTMVar v) `orElse` (Nothing <$ putTMVar v ())

-- | Wait until a process is ready, as its program says: no sooner, and no
-- later than it ends, which is an error with its last lines, or than the
-- bound passes.
awaitReady :: RunningProcess -> Child -> IO ()
awaitReady r p = do
  outcome <- timeout (r.spec.readyWithin * 1000000) $ case r.spec.ready of
    ReadyOnLine _ -> atomically ((Right <$> readTMVar p.signalled) `orElse` (Left <$> waitSTM p.ended))
    ReadyOnConnect -> untilEnded (retry (connected r.place.address))
    ReadyOnProbe _ f -> untilEnded (retry (f r))
  case outcome of
    Just (Right _) -> return ()
    Just (Left code) -> do
      -- the reader may not have read the last lines yet: it ends with the
      -- output, when the process and its children have ended
      _ <- timeout 1000000 (waitCatch p.reader)
      final <- readIORef p.recent
      throwIO (EndedEarly r.spec.name code (reverse final))
    Nothing -> do
      final <- readIORef p.recent
      throwIO (NotReady r.spec.name r.spec.readyWithin (reverse final))
  where
    untilEnded act = withAsync act $ \a -> atomically ((Right <$> waitSTM a) `orElse` (Left <$> waitSTM p.ended))
    retry act = do
      ok <- holds act
      unless ok (yield >> retry act)
    holds act =
      try act >>= \case
        Right ok -> return ok
        Left (e :: SomeException)
          | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
          | otherwise -> return False
    connected a = True <$ (connectTo a >>= close)

-- | Stop the current process of a program, if there is one, and forget its
-- record.
stopCurrent :: Process -> IORef (Maybe Child) -> FilePath -> IO ()
stopCurrent spec ref record =
  readIORef ref >>= \case
    Nothing -> return ()
    Just p -> do
      stopChild spec p
      writeIORef ref Nothing
      void (try @IOException (removeFile record))

-- | Stop a process and its children: @SIGTERM@ to its group, which a program
-- takes as the order to end cleanly, then @SIGKILL@ to the group, which
-- reaches what is still there when the process has ended or the bound has
-- passed.
stopChild :: Process -> Child -> IO ()
stopChild spec p = do
  quietly (signalProcessGroup sigTERM p.pid)
  _ <- timeout (spec.stopWithin * 1000000) (waitCatch p.ended)
  quietly (signalProcessGroup sigKILL p.pid)
  _ <- waitCatch p.ended
  cancel p.reader

-- | Run an action that fails when its process or group is gone already.
quietly :: IO () -> IO ()
quietly = handle (\(_ :: IOException) -> return ())

-- | Print the last lines of the output of a program to the standard error.
printOutput :: RunningProcess -> IO ()
printOutput r = do
  ls <- processOutput r
  hPutStrLn stderr ("--- the output of " <> r.spec.name <> ":\n" <> unlines ls)

-- | Send a signal to the process of a program, not to its children: to stop
-- it in its tracks (@SIGSTOP@) and let it go on (@SIGCONT@), for example.
signalProcess :: RunningProcess -> Signal -> IO ()
signalProcess r sig =
  readIORef r.current >>= \case
    Nothing -> throwIO (BadProgram r.spec.name "it does not run")
    Just p -> Signals.signalProcess sig p.pid

-- | Stop a program as 'withProcess' does at the end, start it again with the
-- same arguments, in the same folder and on the same address, and wait until
-- it is ready.
restartProcess :: RunningProcess -> IO ()
restartProcess r = do
  stopCurrent r.spec r.current r.record
  again r

-- | Kill a program's group with @SIGKILL@, as a machine that fails does, so
-- that it flushes nothing, start it again with the same arguments, in the
-- same folder and on the same address, and wait until it is ready.
killProcess :: RunningProcess -> IO ()
killProcess r = do
  readIORef r.current >>= mapM_ (\p -> quietly (signalProcessGroup sigKILL p.pid))
  stopCurrent r.spec r.current r.record
  again r

-- | Start a program again where it ran, and wait until it is ready.
again :: RunningProcess -> IO ()
again r = do
  p <- launch r
  awaitReady r p `onException` stopCurrent r.spec r.current r.record

-- | Ask a program its version, and compare the answer with the one that the
-- tests expect.
checkVersion :: Process -> FilePath -> IO ()
checkVersion spec dir = case spec.version of
  NoVersionCheck -> return ()
  AskVersion args want -> do
    inherited <- getEnvironment
    let environment = ("HOME", dir) : filter ((/= "HOME") . fst) inherited
        asking = (proc spec.executable args) {env = Just environment, cwd = Just dir, std_in = NoStream}
    answer <- timeout (spec.readyWithin * 1000000) (readCreateProcessWithExitCode asking "")
    case answer of
      Nothing ->
        throwIO $
          WrongVersion spec.name spec.executable ("nothing in " <> show spec.readyWithin <> " seconds") want
      Just (_, out, err) ->
        unless (versionSays want (out <> err)) $
          throwIO (WrongVersion spec.name spec.executable (take 300 (out <> err)) want)

-- | Whether a text names a version: the version is in it, and stands on its
-- own, with no digit just before it, and no digit, nor a dot and a digit,
-- just after it. @v32.1@ is not found in @v32.10@ nor in @v32.1.1@.
versionSays :: String -> String -> Bool
versionSays want text = any at (zip ('\n' : text) (tails text))
  where
    at (before, rest) = case stripPrefix want rest of
      Just after -> not (isDigit before && startsWithDigit want) && ends after
      Nothing -> False
    startsWithDigit = \case
      c : _ -> isDigit c
      [] -> False
    ends = \case
      c : _ | isDigit c -> False
      '.' : c : _ | isDigit c -> False
      _ -> True

-- | A port of the loopback interface that nothing has now: the one that the
-- system gives to a socket bound to port 0.
freePort :: IO Int
freePort = do
  s <- socket AF_INET Stream defaultProtocol
  a <- (bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1))) >> getSocketName s) `finally` close s
  case a of
    SockAddrInet port _ -> return (fromIntegral port)
    other -> fail ("The system gave no port: " <> show other)

-------------------------------------------------------------------------------
-- Runs and their clean-up
-------------------------------------------------------------------------------

-- | The folder under which every run has its own: @TESTBED_PROCESS_DIR@ if it
-- is set, @$XDG_RUNTIME_DIR\/test-process@ if there is a runtime folder, and
-- @test-process-UID@ in the temporary folder otherwise (@$TMPDIR@ or
-- @\/tmp@). It is made private to the user ('privateFolder').
baseFolder :: IO FilePath
baseFolder = do
  dir <-
    lookupEnv "TESTBED_PROCESS_DIR" >>= \case
      Just dir | not (null dir) -> return dir
      _ ->
        lookupEnv "XDG_RUNTIME_DIR" >>= \case
          Just dir | not (null dir) -> return (dir </> "test-process")
          _ -> do
            tmp <- getTemporaryDirectory
            uid <- getEffectiveUserID
            return (tmp </> ("test-process-" <> show uid))
  privateFolder dir
  return dir

-- | The folder of this run, made if it is not there: the folders of its
-- programs, and the record of each of its processes, its number and start
-- time in a file @N.pid@.
runFolder :: IO FilePath
runFolder = do
  dir <- (</> runName) <$> baseFolder
  createDirectoryIfMissing False dir
  return dir

counter :: IORef Int
counter = unsafePerformIO (newIORef 0)
{-# NOINLINE counter #-}

-- | A number that no other program of this run gets, from 1 up.
nextNumber :: IO Int
nextNumber = atomicModifyIORef' counter (\n -> (n + 1, n + 1))

cleaned :: IORef Bool
cleaned = unsafePerformIO (newIORef False)
{-# NOINLINE cleaned #-}

-- | 'removeStaleRuns' once in a run: the first program does it.
removeStale :: IO ()
removeStale = do
  first <- atomicModifyIORef' cleaned (\done -> (True, not done))
  when first removeStaleRuns

-- | Kill the processes that runs which are gone left behind, with their
-- groups, and remove the folders of those runs. A process is killed only if
-- it has the start time that its record holds, so a process that has the
-- number of a dead one now is left alone. Nothing of a run that is going is
-- touched, and a failure here is not an error: a run that cannot clean up
-- still runs.
removeStaleRuns :: IO ()
removeStaleRuns = do
  base <- baseFolder
  names <- listDirectory base
  forM_ names $ \run -> do
    going <- alive run
    let dir = base </> run
    folder <- doesDirectoryExist dir
    unless (going || not folder) $ do
      entries <- either (const []) id <$> try @IOException (listDirectory dir)
      forM_ [e | e <- entries, ".pid" `isSuffixOf` e] $ \e ->
        try @IOException (readFile (dir </> e) >>= \t -> length t `seq` return t) >>= \case
          Right text
            | [pid, started] <- words text,
              not (null pid),
              all isDigit pid -> do
                now <- startTime pid
                when (now == Just started) $ quietly (signalProcessGroup sigKILL (read pid))
          _ -> return ()
      removeQuietly dir

-- | Remove a folder with all that is in it, if it is there.
removeQuietly :: FilePath -> IO ()
removeQuietly = void . try @IOException . removeDirectoryRecursive
