module Testbed.Container.FlakeSpec (spec) where

import Control.Exception (bracket)
import Data.List (sort)
import System.Directory (createDirectory, getTemporaryDirectory, listDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.Posix.Process (getProcessID)
import Test.Hspec
import Testbed.Container.Flake (pinned, readRecord, recordedPaths, writeRecord)
import Testbed.Container.Image (FlakeProgram (..), flakeProgram)

-- | Bitcoin Core of the flake of haskoin-store at one commit
bitcoind :: FlakeProgram
bitcoind =
  flakeProgram
    "github:jprupp/haskoin-store/154efffbd041fb2d0d37d78a2bce4513f06d667b"
    ".legacyPackages.x86_64-linux.test-programs.bitcoind"
    "bin/bitcoind"

-- | Where a fetch found that program
bitcoindPath :: FilePath
bitcoindPath = "/nix/store/w0gnzpbhimd50isrwbdixcpfr88dqqkf-bitcoind-32.1/bin/bitcoind"

-- | An empty folder of its own for the records of a test, removed after it
withRecords :: (FilePath -> IO a) -> IO a
withRecords = bracket made removeDirectoryRecursive
  where
    made = do
      dir <- (</>) <$> getTemporaryDirectory <*> (("testbed-records-" <>) . show <$> getProcessID)
      createDirectory dir
      return dir

spec :: Spec
spec = do
  describe "pinned flakes" $ do
    it "takes a flake of GitHub at a commit given in full as pinned" $
      pinned "github:jprupp/haskoin-store/154efffbd041fb2d0d37d78a2bce4513f06d667b" `shouldBe` True

    it "does not take a flake of GitHub at a branch, at a short commit, or with no revision as pinned" $
      map
        pinned
        [ "github:jprupp/haskoin-store/master",
          "github:jprupp/haskoin-store/154efff",
          "github:jprupp/haskoin-store"
        ]
        `shouldBe` [False, False, False]

    it "takes a flake with a full commit in its rev parameter, or with a narHash, as pinned" $
      map
        pinned
        [ "git+https://example.org/repo.git?ref=main&rev=154efffbd041fb2d0d37d78a2bce4513f06d667b",
          "https://example.org/flake.tar.gz?narHash=sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU="
        ]
        `shouldBe` [True, True]

    it "does not take a folder of the machine as pinned: its files can change" $
      map pinned ["test/flake", "./nix", "/home/someone/flake"] `shouldBe` [False, False, False]

  describe "records of fetches" $ do
    it "gives back the path that a fetch of a pinned flake recorded" $
      withRecords $ \dir -> do
        writeRecord dir bitcoind bitcoindPath
        readRecord dir bitcoind `shouldReturn` Just bitcoindPath

    it "keeps no record of a program of a flake that is not pinned" $
      withRecords $ \dir -> do
        let local = bitcoind {flake = "test/flake"}
        writeRecord dir local bitcoindPath
        listDirectory dir `shouldReturn` []
        readRecord dir local `shouldReturn` Nothing

    it "does not give the record of one program for another of the same flake" $
      withRecords $ \dir -> do
        writeRecord dir bitcoind bitcoindPath
        readRecord dir bitcoind {program = "bin/bitcoin-cli"} `shouldReturn` Nothing

    it "gives no path where no fetch recorded one" $
      withRecords $
        \dir -> readRecord dir bitcoind `shouldReturn` Nothing

    it "lists the paths that every record of the folder gives for the volume, and nothing else" $
      withRecords $ \dir -> do
        writeRecord dir bitcoind bitcoindPath
        writeRecord dir bitcoind {program = "bin/bitcoin-cli"} bitcoinCliPath
        -- a record of another volume, as an older image of Nix left it
        writeFile (dir </> "0123") (unlines ["testbed-nix-000000000000", "f", "a", "bin/x", "/nix/store/x"])
        writeFile (dir </> "empty") ""
        sort <$> recordedPaths dir `shouldReturn` [bitcoinCliPath, bitcoindPath]

    it "lists no paths in a folder that is not there" $
      recordedPaths "/nonexistent/testbed-records" `shouldReturn` []
  where
    bitcoinCliPath = "/nix/store/w0gnzpbhimd50isrwbdixcpfr88dqqkf-bitcoind-32.1/bin/bitcoin-cli"
