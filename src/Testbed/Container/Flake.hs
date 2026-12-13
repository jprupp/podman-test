-- |
-- Module      : Testbed.Container.Flake
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : POSIX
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
-- The volume stays between runs, so the network is needed on the first run
-- only: later fetches find everything there. Its size is what the programs
-- need. Remove it with @podman volume rm@ or @docker volume rm@ to take the space back; the next
-- run fills it again.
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
-- nothing. A fetch in a second process, after the lock, finds the program in
-- the volume. A fetch is harmless to repeat, so that is all the coordination
-- it needs.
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
-- * A fetch container that a killed run left running is not removed by the
--   next run, as groups are; it ends when Nix does.
module Testbed.Container.Flake
  ( -- * Fetching
    realise,
    FlakeError (..),
    fetches,

    -- * Settings
    nixImage,
    nixVolume,
    flakeMount,
  )
where

import Control.Exception (Exception, throwIO)
import Data.Char (isAlphaNum)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import System.Directory (makeAbsolute)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import Testbed.Container.Command (engineStatus)
import Testbed.Container.Image (Builds (..), FlakeProgram (..), Image (..), ensureImage, flakeBase)
import Testbed.Container.Run (nextNumber, runLabel, runName, withLock, withNamedContainer)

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
-- fetched into it if this process has not done so yet. Throws a
-- t'FlakeError' if Nix fails or the program is not in the output.
--
-- 'Testbed.Container.withGroup' calls this for every container whose image is a
-- 'Flake'; call it first to pay for the fetch before the tests start.
realise :: FlakeProgram -> IO FilePath
realise p = do
  known <- Map.lookup p . fst <$> readIORef fetched
  case known of
    Just path -> return path
    Nothing -> withLock ("nix-" <> filter isAlphaNum nixVolume) $ do
      -- another thread of this process may have fetched it while this one
      -- waited for the lock
      again <- Map.lookup p . fst <$> readIORef fetched
      case again of
        Just path -> return path
        Nothing -> do
          path <- fetch p
          atomicModifyIORef' fetched (\(m, n) -> ((Map.insert p path m, n + 1), ()))
          return path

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
      -- ls prints the ones that exist, and complains of the others
      m <- nextNumber
      let lister = "tb-" <> runName <> "-" <> show m <> "-fetch"
      (_, found, _) <-
        withNamedContainer lister . engineStatus 120 $
          ["run", "--rm", "--name", lister, "--label", runLabel <> "=" <> runName]
            <> ["--network", "none", "--volume", nixVolume <> ":/nix:ro", flakeBase, "ls", "-1d"]
            <> candidates
      case filter (`elem` candidates) (lines found) of
        path : _ -> return path
        [] -> throwIO (NoProgram p outs)
  where
    lastLines k = reverse . take k . reverse . lines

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
