-- |
-- Module      : Testbed.Container.Flake
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- Programs of Nix flakes, run in a container engine by a machine that need not have Nix:
-- Nix runs inside a container, once, and the program runs from what it
-- fetched in as many containers as the tests start.
--
-- = Why a flake
--
-- A test that needs a service names a binary. An image of a registry names
-- one that somebody else built; an image built from a Containerfile has to
-- be written, and usually downloads the binary from somewhere. A flake names
-- a derivation, pinned by its lock file, and Nix gives the same path in its
-- store for it everywhere. The same flake serves the tests that run under
-- Nix, where the program is a plain process and no container runs, and the
-- tests that run from Stack or Cabal, which need Podman or Docker and nothing else.
--
-- = Fetch once, start many
--
-- Nix is slow to start and its image is large, so it runs once:
--
-- 1. __Fetch.__ A container of 'nixImage' mounts the named volume
--    'nixVolume' on @\/nix@, and a folder of the machine that holds the
--    flake, read-only, on @\/flake@. On its first mount the empty volume
--    takes a copy of the image's own @\/nix@, with Nix in it. Nix builds the
--    attribute into the volume, which mostly means downloading it from the
--    binary caches, and prints its path in the store.
-- 2. __Start.__ Each container of the program runs 'flakeBase', a small
--    image, with the volume mounted read-only on @\/nix@, and the program
--    from its path in the store as its entry point. There is no Nix step:
--    a start costs what any container start costs.
--
-- The volume stays between runs, and so does the record of what was
-- fetched from a pinned flake (below), so the network is needed on the
-- first run only. Its size is what the programs need. Remove it with
-- @podman volume rm@ or @docker volume rm@ to take the space back; the
-- next run fills it again.
--
-- = Several processes at once
--
-- Test processes that start together would all fetch at once into the one
-- volume. Nix's own locks keep its store sound under that, but the first
-- mount of an empty volume, which copies the image's @\/nix@ into it, has no
-- lock: two containers could both copy, each over the other. So a fetch
-- takes a lock of the machine for the volume ('Testbed.Container.Run.withLock'),
-- and each process remembers what it has fetched: the first fetch of a
-- program in a process runs Nix, and later ones in the same process run
-- nothing.
--
-- A program of a pinned flake ('pinned') is also remembered by the
-- machine: a fetch writes its path in a record, a small file of the cache
-- folder of the user (@~\/.cache\/testbed\/flakes@). A process that finds a
-- record checks that the program is in the volume, with a container that
-- lists it, and runs no Nix and takes no lock. That container lists every
-- program that the records give for the volume, so that a process runs one
-- such container for all of its programs, not one for each: under the load
-- of many processes, each container costs seconds. Without the record, every
-- process of a test suite ran Nix once for each of its programs, one
-- process after the other under the lock: each fetch took a second or two,
-- and downloaded the flake again, so that a suite of many processes spent
-- minutes in a queue, and needed the network on every run.
--
-- Only a pinned flake is recorded: the program of a folder of the machine,
-- or of a branch, can change between two runs, and Nix is asked again each
-- time. A record that is wrong, because the volume was removed, is found
-- out by the check, and the program is fetched again. A fetch is harmless
-- to repeat, so that is all the coordination it needs.
--
-- = Caches and building
--
-- Nix takes its binary caches from the flake's own @nixConfig@
-- (@substituters@, @extra-substituters@ and their trusted public keys),
-- which it is told to accept, and the cache of nixpkgs is there by default.
-- Nothing here names a cache. With 'BuildsRefused', Nix is told it has no
-- builder at all (@--max-jobs 0@ and no remote builders), so a derivation
-- that no cache holds fails at once; with 'BuildsAllowed', the default, it
-- is built in the container, however long that takes.
--
-- = Limits
--
-- * A folder of the machine is fetched as a @path:@ flake: every file in it,
--   whether git tracks it or not. A program built from the files of the
--   flake itself may then have another path in the store than a @nix build@
--   of a git checkout gives. Programs of nixpkgs and of other flakes are not
--   affected. Keep the folder small: it is labelled for SELinux (@:z@), which
--   visits every file in it.
-- * The flake must have a lock file that is up to date: it is mounted
--   read-only, and Nix is told not to change the lock.
module Testbed.Container.Flake
  ( -- * Fetching
    realise,
    FlakeError (..),
    fetches,
    pinned,

    -- * Records of fetches
    readRecord,
    recordedPaths,
    writeRecord,

    -- * Settings
    nixImage,
    nixVolume,
    flakeMount,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (Exception, IOException, throwIO, try)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as C
import Data.Char (isAlphaNum, isHexDigit)
import Data.Functor ((<&>))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import System.Directory
  ( XdgDirectory (..),
    createDirectoryIfMissing,
    getXdgDirectory,
    listDirectory,
    makeAbsolute,
    renameFile,
  )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (readFile')
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Process (getProcessID)
import Testbed.Container.Command (engineStatus)
import Testbed.Container.Image (Builds (..), FlakeProgram (..), Image (..), ensureImage, flakeBase)
import Testbed.Container.Run (nextNumber, runLabel, runName, withLock, withNamedContainer)
import Text.Printf (printf)

-- | The image in which Nix fetches programs: the official image of Nix
-- 2.36.0, pinned by the digest of its list of platforms.
nixImage :: String
nixImage =
  "docker.io/nixos/nix:2.36.0\
  \@sha256:746280551ddc1c72177d1a597c05eacac86dfaa18d5d649bf86411278bcd5470"

-- | The named volume that holds the store of Nix: @testbed-nix-@ and the
-- start of the digest of 'nixImage'. It holds a copy of the image's own
-- Nix, so another image needs another volume: an old volume would hide the
-- new image's Nix behind the old one.
nixVolume :: String
nixVolume = "testbed-nix-" <> take 12 (drop 1 (dropWhile (/= ':') (dropWhile (/= '@') nixImage)))

-- | Where a folder that holds a flake is mounted in the fetch container.
flakeMount :: FilePath
flakeMount = "/flake"

-- | Why a program of a flake could not be had.
data FlakeError
  = -- | Nix failed to fetch or build it: the last lines it printed
    FetchFailed !FlakeProgram !String
  | -- | the attribute has no such program: the outputs of the attribute
    NoProgram !FlakeProgram ![FilePath]
  deriving (Eq)

instance Show FlakeError where
  show (FetchFailed p err) =
    unlines
      [ "Nix could not fetch " <> p.attribute <> " of the flake " <> p.flake <> ":",
        err
      ]
  show (NoProgram p outs) =
    unwords
      [ "The attribute",
        p.attribute,
        "of the flake",
        p.flake,
        "has no program",
        p.program,
        "in its outputs:",
        unwords outs
      ]

instance Exception FlakeError

-- | The programs that this process has fetched, by their full paths in the
-- store, and the number of fetch containers it has run.
fetched :: IORef (Map FlakeProgram FilePath, Int)
fetched = unsafePerformIO (newIORef (Map.empty, 0))
{-# NOINLINE fetched #-}

-- | How many fetch containers this process has run: one for each program
-- the first time it is asked for, and none after that.
fetches :: IO Int
fetches = snd <$> readIORef fetched

-- | The full path of a program of a flake in the store of 'nixVolume',
-- fetched into it if this process has not done so yet, and no record of
-- the machine says that it is there already (the head of the module).
-- Throws a t'FlakeError' if Nix fails or the program is not in the output.
--
-- 'Testbed.Container.withGroup' calls this for every container whose image is a
-- 'Flake'; call it first to pay for the fetch before the tests start.
realise :: FlakeProgram -> IO FilePath
realise p = do
  -- under the lock, another thread or process may have fetched it while
  -- this one waited
  path <- known p >>= maybe (withLock lockName (known p >>= maybe fetchNow return)) return
  atomicModifyIORef' fetched (\(m, n) -> ((Map.insert p path m, n), ()))
  return path
  where
    lockName = "nix-" <> filter isAlphaNum nixVolume
    fetchNow = do
      path <- fetch p
      atomicModifyIORef' fetched (\(m, n) -> ((m, n + 1), ()))
      folder <- recordFolder
      writeRecord folder p path
      return path

-- | Where the program is known to be: fetched by this process, or by
-- another one of the machine that recorded it, if it is still in the volume
known :: FlakeProgram -> IO (Maybe FilePath)
known p =
  Map.lookup p . fst <$> readIORef fetched >>= \case
    Just path -> return (Just path)
    Nothing -> do
      folder <- recordFolder
      readRecord folder p >>= \case
        Just path -> (\there -> if there then Just path else Nothing) <$> recordedInVolume folder path
        Nothing -> return Nothing

-- | The recorded paths that this process has found in the volume.
seen :: MVar (Set FilePath)
seen = unsafePerformIO (newMVar Set.empty)
{-# NOINLINE seen #-}

-- | Whether a path that a record of the folder gives is in the volume. A
-- process that has not found it there yet lists it, and with it every other
-- path that the records give for the volume and that it has not found yet,
-- in one container: the next program that the process asks for is then
-- known without a container of its own. A path that is not in the volume is
-- listed again the next time it is asked for, as a fetch may have put it
-- there since. The threads of a process take turns, so that one listing
-- serves them all.
recordedInVolume :: FilePath -> FilePath -> IO Bool
recordedInVolume folder path = modifyMVar seen $ \found ->
  if Set.member path found
    then return (found, True)
    else do
      others <- recordedPaths folder
      listed <- inVolume (nub (path : filter (`Set.notMember` found) others))
      let found' = Set.union found (Set.fromList listed)
      return (found', Set.member path found')

{- Records of fetches -}

-- | Whether a reference of a flake names content that never changes, so
-- that a program fetched from it is the same for every process, and the
-- machine may remember it: a commit given in full, as the revision of
-- @github:owner\/repo\/REV@ (or of @gitlab:@ or @sourcehut:@) or as a
-- @rev=@ parameter, or a @narHash=@ parameter. A folder of the machine, a
-- branch or a tag can change.
pinned :: String -> Bool
pinned flake = case break (== ':') flake of
  (scheme, ':' : rest) ->
    let (path, query) = break (== '?') rest
        parameters = [(key, drop 1 value) | (key, value) <- break (== '=') <$> splitOn '&' (drop 1 query)]
        inPath =
          scheme `elem` ["github", "gitlab", "sourcehut"] && case splitOn '/' path of
            [_, _, rev] -> isCommit rev
            _ -> False
     in inPath || any isCommit (lookupAll "rev" parameters) || not (null (lookupAll "narHash" parameters))
  _ -> False
  where
    isCommit rev = length rev == 40 && all isHexDigit rev
    lookupAll key = map snd . filter ((== key) . fst)
    splitOn c s = case break (== c) s of
      (part, _ : more) -> part : splitOn c more
      (part, []) -> [part]

-- | The folder of the records: @testbed\/flakes@ in the cache folder of the
-- user, which @XDG_CACHE_HOME@ chooses
recordFolder :: IO FilePath
recordFolder = getXdgDirectory XdgCache ("testbed" </> "flakes")

-- | What a record says of the program: the volume, the flake, the
-- attribute and the program, one a line. A record names them in full, so
-- that two programs whose records have the same file name cannot be taken
-- for each other.
recordKey :: FlakeProgram -> [String]
recordKey p = [nixVolume, p.flake, p.attribute, p.program]

-- | The file of the record of a program in the folder: the first 32 hex
-- digits of the SHA-256 of what it says of the program
recordFile :: FilePath -> FlakeProgram -> FilePath
recordFile folder p = folder </> concatMap (printf "%02x") (B.unpack (B.take 16 digest))
  where
    digest = SHA256.hash (C.pack (unlines (recordKey p)))

-- | The path of the program that a fetch recorded in the folder, if the
-- flake is pinned and the record is there and names this program. A record
-- that cannot be read is no record.
readRecord :: FilePath -> FlakeProgram -> IO (Maybe FilePath)
readRecord folder p
  | not (pinned p.flake) = return Nothing
  | otherwise =
      readRecordFile (recordFile folder p) <&> \case
        Just (key, path) | key == recordKey p -> Just path
        _ -> Nothing

-- | The paths that the records of the folder give for programs of
-- 'nixVolume', in no order: what 'realise' lists in the volume at once.
recordedPaths :: FilePath -> IO [FilePath]
recordedPaths folder = do
  files <- either (const []) id <$> (try (listDirectory folder) :: IO (Either IOException [FilePath]))
  records <- mapM (readRecordFile . (folder </>)) files
  return [path | Just (volume : _, path) <- records, volume == nixVolume]

-- | What a file of a record says ('recordKey'), and the path that it
-- gives: the last of its lines. A file that cannot be read, or that is
-- empty, is no record.
readRecordFile :: FilePath -> IO (Maybe ([String], FilePath))
readRecordFile file = do
  content <- try (readFile' file) :: IO (Either IOException String)
  return $ case lines <$> content of
    Right said@(_ : _) -> Just (init said, last said)
    _ -> Nothing

-- | Record in the folder the path of a program that a fetch found, if its
-- flake is pinned. The file is written aside and then renamed, so that a
-- process that reads it meanwhile finds it whole or not at all.
writeRecord :: FilePath -> FlakeProgram -> FilePath -> IO ()
writeRecord folder p path
  | not (pinned p.flake) = return ()
  | otherwise = do
      createDirectoryIfMissing True folder
      process <- getProcessID
      let file = recordFile folder p
          aside = file <> "." <> show process
      writeFile aside (unlines (recordKey p <> [path]))
      renameFile aside file

-- | Run Nix in a container to fetch a program into the volume, and find the
-- program in the outputs.
fetch :: FlakeProgram -> IO FilePath
fetch p = do
  _ <- ensureImage (Registry nixImage)
  _ <- ensureImage (Registry flakeBase)
  (ref, mount) <- reference p.flake
  n <- nextNumber
  let name = "tb-" <> runName <> "-" <> show n <> "-fetch"
      args =
        ["run", "--rm", "--name", name, "--label", runLabel <> "=" <> runName, "--volume", nixVolume <> ":/nix"]
          <> mount
          <> [nixImage]
          <> nixBuild p (ref <> "#" <> p.attribute)
  (code, out, err) <- withNamedContainer name (engineStatus 3600 args)
  case code of
    ExitFailure _ -> throwIO (FetchFailed p (unlines (lastLines 15 err)))
    ExitSuccess -> do
      let outs = lines out
          candidates = [o </> p.program | o <- outs]
      found <- inVolume candidates
      case found of
        path : _ -> return path
        [] -> throwIO (NoProgram p outs)
  where
    lastLines k = reverse . take k . reverse . lines

-- | Those of the paths that are in the volume, which a container of
-- 'flakeBase' lists, with the volume read-only and no network
inVolume :: [FilePath] -> IO [FilePath]
inVolume paths = do
  _ <- ensureImage (Registry flakeBase)
  m <- nextNumber
  let lister = "tb-" <> runName <> "-" <> show m <> "-fetch"
  -- ls prints the ones that exist, and complains of the others
  (_, found, _) <-
    withNamedContainer lister . engineStatus 120 $
      ["run", "--rm", "--name", lister, "--label", runLabel <> "=" <> runName]
        <> ["--network", "none", "--volume", nixVolume <> ":/nix:ro", flakeBase, "ls", "-1d"]
        <> paths
  return (filter (`elem` paths) (lines found))

-- | The reference of a flake as Nix in the container sees it, and the
-- arguments that mount its folder there if it is one of the machine. Every
-- fetch container mounts the folder, so it is labelled for SELinux as shared
-- (@z@), not as private to one container (@Z@).
reference :: String -> IO (String, [String])
reference flake
  | isUrl flake = return (flake, [])
  | otherwise = do
      dir <- makeAbsolute flake
      return ("path:" <> flakeMount, ["--volume", dir <> ":" <> flakeMount <> ":ro,z"])
  where
    -- a scheme such as github or git+https, then a colon, before any slash
    isUrl s = case break (== ':') s of
      (scheme@(_ : _), ':' : _) -> all (\c -> isAlphaNum c || c `elem` ("+-." :: String)) scheme
      _ -> False

-- | The command of Nix that fetches the attribute of a flake into its store
-- and prints the paths of its outputs.
nixBuild :: FlakeProgram -> String -> [String]
nixBuild p installable =
  [ "nix",
    "--extra-experimental-features",
    "nix-command flakes",
    "build",
    -- the caches of the flake's nixConfig
    "--accept-flake-config",
    -- the lock pins the flake; a lock that would change is an error
    "--no-update-lock-file",
    "--no-link",
    "--print-out-paths"
  ]
    <> refuse
    <> [installable]
  where
    refuse = case p.builds of
      BuildsAllowed -> []
      -- no local builds and no remote builders: Nix fails at once, saying
      -- that local builds are disabled
      BuildsRefused -> ["--max-jobs", "0", "--builders", ""]
