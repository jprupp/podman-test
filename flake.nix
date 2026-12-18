{
  description = "testbed built with Nix, for its tests and documentation";

  # The binary cache of the project (haskoin-store's docs/nix.md, "The binary
  # cache for development"). Nix reads it only from the flake itself.
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
  };

  inputs = {
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    # lib.haskellFlake, which makes the outputs
    tools.url = "github:jprupp/tools";
  };

  outputs = { self, nixpkgs, tools }: tools.lib.haskellFlake {
    inherit nixpkgs;
    name = "testbed";
    root = ./.;
    library = [ ./README.md ./CHANGELOG.md ./src ];
    tests = [ ./test ];
    perSystem = pkgs: {
      cabalTools = hs: [ hs.hspec-discover ];
      # The sandbox has no container engine, so the tests of containers are
      # pending there (TESTBED_NO_CONTAINERS says so without asking one). The
      # tests of plain processes run, with the Python that TESTBED_PYTHON
      # names: naming it here makes it an input of the build.
      checkEnv = {
        TESTBED_NO_CONTAINERS = "1";
        TESTBED_PYTHON = "${pkgs.python3}/bin/python3";
      };
    };
  };
}
