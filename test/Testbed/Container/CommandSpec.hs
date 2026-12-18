module Testbed.Container.CommandSpec (spec) where

import Test.Hspec
import Testbed.Container.Command (labelsIn, publishedPort)

spec :: Spec
spec = do
  describe "published ports" $ do
    -- what podman port INFRA prints for a pod that publishes two ports
    let podman = "6379/tcp -> 127.0.0.1:40595\n18443/tcp -> 127.0.0.1:40837\n"

    it "finds each port of a container in one listing of Podman" $
      map (`publishedPort` podman) [6379, 18443] `shouldBe` [Just 40595, Just 40837]

    it "finds the port in a listing of Docker that has lines of IPv6, old and new" $ do
      publishedPort 80 "80/tcp -> 0.0.0.0:32768\n80/tcp -> [::]:32768\n" `shouldBe` Just 32768
      publishedPort 80 "80/tcp -> 0.0.0.0:49153\n80/tcp -> :::49153\n" `shouldBe` Just 49153

    it "gives no port for a port that the listing does not publish" $
      publishedPort 5432 podman `shouldBe` Nothing

    it "does not take a port of UDP, or one whose number only starts the same, for the port of TCP" $
      publishedPort 6379 "6379/udp -> 127.0.0.1:40001\n63790/tcp -> 127.0.0.1:40002\n" `shouldBe` Nothing

    it "gives no port for a line that names no port of the machine" $
      publishedPort 6379 "6379/tcp -> 127.0.0.1:\n" `shouldBe` Nothing

  describe "labels of inspect" $ do
    it "gives the label of each object asked about, by its name" $
      labelsIn ["tb-1-1-a", "tb-2-1-b"] "tb-1-1-a 1-100\ntb-2-1-b 2-200\n"
        `shouldBe` [("tb-1-1-a", "1-100"), ("tb-2-1-b", "2-200")]

    it "takes the name of a container of Docker without its slash" $
      labelsIn ["tb-1-1-a"] "/tb-1-1-a 1-100\n" `shouldBe` [("tb-1-1-a", "1-100")]

    it "leaves out an object that went away before the call, and keeps the others" $
      labelsIn ["tb-1-1-a", "gone", "tb-2-1-b"] "tb-1-1-a 1-100\ntb-2-1-b 2-200\n"
        `shouldBe` [("tb-1-1-a", "1-100"), ("tb-2-1-b", "2-200")]

    it "leaves out a line of a name that was not asked about" $
      labelsIn ["tb-1-1-a"] "other 9-900\ntb-1-1-a 1-100\n" `shouldBe` [("tb-1-1-a", "1-100")]

    it "gives an empty value for an object whose label is empty, where it is first or last" $
      labelsIn ["a", "b", "c"] "a \nb 1-100\nc \n" `shouldBe` [("a", ""), ("b", "1-100"), ("c", "")]
