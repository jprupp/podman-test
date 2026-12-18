-- |
-- Module      : Testbed.Container.Image
-- Copyright   : (c) 2026 JP Rupp
-- License     : MIT
-- Maintainer  : jprupp@protonmail.ch
-- Stability   : experimental
-- Portability : Linux
--
-- The images that containers run: one of a registry, one built from a
-- recipe that the tests carry, or a small base image that runs a program of
-- a Nix flake ("Testbed.Container.Flake").
--
-- = Pinned, so that a test means the same thing every time
--
-- A tag of a registry, such as @redis:7@, points at another image whenever
-- its owner pushes one, and a test that passed yesterday fails today with no
-- change of its own. Name an image of a registry by its digest, as in
-- @docker.io\/library\/redis:7-alpine\@sha256:…@, and it is the same image
-- for ever.
--
-- An image built here is tagged by a hash of its recipe and its files, as in
-- @localhost\/regtest:3f2a…@. A change of the recipe is a new tag, so a test
-- never runs an image built from an older recipe, and the old one is still
-- there for an older branch.
--
-- = Once, whatever runs at once
--
-- Eight test processes that start together would pull the same image eight
-- times, or build it eight times, each with a fresh layer cache. So pulling
-- and building take a lock of the machine for the image ("Testbed.Container.Run"),
-- and look again whether the image is there once they have it: the first
-- process does the work, and the others find it done.
--
-- = Asked once in a process
--
-- Under load, each call of the engine waits for its locks, and costs up to
-- seconds. So a process asks the engine about an image once: when it has
-- found the image, or pulled or built it, it remembers the reference, and
-- 'ensureImage' asks nothing more for it. An image that is removed while the
-- process runs is not pulled again: the containers of the image fail to start.
module Testbed.Container.Image
  ( Image (..),
    ImageSpec (..),
    FlakeProgram (..),
    Builds (..),
    flakeProgram,
    flakeBase,
    imageReference,
    ensureImage,
  )
where

import Control.Exception (finally)
import Control.Monad (forM_, unless)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as C
import Data.Char (isAlphaNum, toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Set (Set)
import Data.Set qualified as Set
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Unsafe (unsafePerformIO)
import Testbed.Container.Command (Engine (..), engineStatus, engineWithin, whichEngine)
import Testbed.Container.Run (nextNumber, runFolder, withLock)

-- | The image of a container.
data Image
  = -- | an image of a registry, by its full reference, best pinned by its
    -- digest: @docker.io\/library\/redis:7-alpine\@sha256:…@. An image that
    -- the machine has already, such as one that a script built, is named
    -- the same way, as @localhost\/NAME:TAG@: nothing is pulled when the engine
    -- has the image.
    Registry !String
  | -- | an image built from a recipe
    Built !ImageSpec
  | -- | a program of a Nix flake, run on 'flakeBase' from a volume of Nix
    -- that "Testbed.Container.Flake" fills: the way to name a program that the
    -- tests also run without containers, under Nix
    Flake !FlakeProgram
  deriving (Eq, Show)

-- | The recipe of an image to build: what @podman build@ or @docker build@ is given.
data ImageSpec = ImageSpec
  { -- | the name of the image, without a registry or a tag, such as
    -- @regtest@: it is built as @localhost\/NAME:HASH@
    name :: !String,
    -- | the Containerfile
    containerfile :: !ByteString,
    -- | the files of the context of the build, by their paths in it, for the
    -- @COPY@ and @ADD@ of the Containerfile
    files :: ![(FilePath, ByteString)]
  }
  deriving (Eq, Show)

-- | A program of a Nix flake: which flake, which of its attributes, and
-- where the program is in the output of the attribute.
--
-- A flake is pinned by its lock file, so the program is the same binary,
-- with the same path in the Nix store, on every machine and under every
-- way of running the tests: in a container here, and as a plain process
-- when the tests run under Nix. Nobody has to build or publish an image of
-- their own for it.
data FlakeProgram = FlakeProgram
  { -- | the flake: a folder of the machine, as a path such as
    -- @test\/flake@, or a reference that Nix fetches, such as
    -- @github:owner\/repo\/REV@. A reference starts with a scheme and a
    -- colon, as in @github:owner\/repo@; anything else is a folder.
    flake :: !String,
    -- | the attribute of the flake, such as @valkey@ or
    -- @packages.x86_64-linux.valkey@, as @nix build FLAKE#ATTRIBUTE@ takes
    -- it
    attribute :: !String,
    -- | the program, by its path in the output of the attribute, such as
    -- @bin\/valkey-server@
    program :: !FilePath,
    -- | whether Nix may compile what the binary caches lack
    builds :: !Builds
  }
  deriving (Eq, Ord, Show)

-- | Whether Nix may compile a program, or what it needs, that no binary
-- cache has.
data Builds
  = -- | it may: the program is built, however long that takes. For
    -- derivations of one's own that no cache holds.
    BuildsAllowed
  | -- | it may not: a program missing from the caches fails at once, with
    -- Nix's \"local builds are disabled\", instead of turning a test run
    -- into an hour of compiling. For programs that a cache is expected to
    -- hold.
    BuildsRefused
  deriving (Eq, Ord, Show)

-- | A program of a flake, from the flake, its attribute and the path of the
-- program in the output, which Nix may build if no cache has it. Set
-- 'builds' to 'BuildsRefused' for a program that must come from a cache.
flakeProgram :: String -> String -> FilePath -> FlakeProgram
flakeProgram flake attribute program =
  FlakeProgram {flake, attribute, program, builds = BuildsAllowed}

-- | The image that runs every 'Flake' program: BusyBox, pinned by its
-- digest. The program and every library it uses come from the volume of
-- Nix, so the base needs nothing but a shell for 'Testbed.Container.exec'. A small
-- base starts faster than the image of Nix, and is a few MB, not hundreds, on
-- a machine that only runs programs.
flakeBase :: String
flakeBase =
  "docker.io/library/busybox:1.37.0\
  \@sha256:a7dbc319b1438115a207e11930dc4bb3e643dcb3ec0bdd694bb36cd8fad289ec"

-- | The reference by which the engine knows an image: the one given for an image
-- of a registry, and @localhost\/NAME:HASH@ for one to build, where the hash
-- is that of the Containerfile and every file of the context. The image of
-- a 'Flake' program is 'flakeBase'.
imageReference :: Image -> String
imageReference (Registry ref) = ref
imageReference (Flake _) = flakeBase
imageReference (Built spec) = "localhost/" <> map clean spec.name <> ":" <> take 16 (hex digest)
  where
    clean c = if isAlphaNum c || c `elem` ("-_." :: String) then toLower c else '-'
    digest =
      SHA256.hash . B.concat $
        part spec.containerfile : concat [[part (C.pack path), part bytes] | (path, bytes) <- spec.files]
    -- each piece with its length, so that two recipes never hash the same by
    -- moving bytes from one piece to the next
    part bytes = C.pack (show (B.length bytes) <> ":") <> bytes
    hex = concatMap (\w -> let s = showHex w "" in if length s < 2 then '0' : s else s) . B.unpack

-- | Make sure that the engine has the image, pulling or building it if it does
-- not, and give its reference. One process of the machine does the work
-- while the others wait for it. For a 'Flake' program this is 'flakeBase'
-- alone: the program is fetched by "Testbed.Container.Flake". The engine is
-- asked once for each reference in a process (the head of the module).
ensureImage :: Image -> IO String
ensureImage image = do
  let ref = imageReference image
  known <- Set.member ref <$> readIORef present
  unless known $ do
    have <- exists ref
    unless have . withLock (lockName ref) $ do
      -- another process may have made it while this one waited
      again <- exists ref
      unless again $ case image of
        Built spec -> build ref spec
        _ -> () <$ engineWithin 1800 ["pull", "--quiet", ref]
    atomicModifyIORef' present (\refs -> (Set.insert ref refs, ()))
  return ref
  where
    -- Docker has no image exists; its image inspect fails the same way
    exists ref = do
      ask <-
        whichEngine >>= \case
          Podman -> return ["image", "exists", ref]
          Docker -> return ["image", "inspect", "--format", "{{.Id}}", ref]
      (\(code, _, _) -> code == ExitSuccess) <$> engineStatus 60 ask
    lockName ref = "image-" <> take 32 (concatMap (\w -> showHex w "") (B.unpack (SHA256.hash (C.pack ref))))

-- | The references of the images that this process found, pulled or built.
present :: IORef (Set String)
present = unsafePerformIO (newIORef Set.empty)
{-# NOINLINE present #-}

-- | Build an image from its recipe, in a context folder of its own in the
-- folder of this run, which is removed afterwards.
build :: String -> ImageSpec -> IO ()
build ref spec = do
  n <- nextNumber
  dir <- (</> ("build-" <> show n)) <$> runFolder
  flip finally (removeDirectoryRecursive dir) $ do
    createDirectoryIfMissing True dir
    B.writeFile (dir </> "Containerfile") spec.containerfile
    forM_ spec.files $ \(path, bytes) -> do
      createDirectoryIfMissing True (takeDirectory (dir </> path))
      B.writeFile (dir </> path) bytes
    _ <- engineWithin 1800 ["build", "--quiet", "--tag", ref, "--file", dir </> "Containerfile", dir]
    return ()
