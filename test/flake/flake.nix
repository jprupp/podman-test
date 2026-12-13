{
  # The flake of the tests of flake programs in Testbed.ContainerSpec: a program
  # of the binary cache of nixpkgs, one that no cache has and Nix may build,
  # and one that no cache has and Nix must not build.
  description = "programs for the tests of testbed";

  # nixpkgs of the flake of the package, pinned by flake.lock
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" ];
      perSystem = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in {
      packages = perSystem (pkgs: {
        # in the cache of nixpkgs: fetched, never built
        socat = pkgs.socat;
        # in the cache of nixpkgs too: the tools of the tests of Testbed.Tool
        coreutils = pkgs.coreutils;
        # in no cache: built in the container, as building is allowed
        uncached = pkgs.writeShellScriptBin "testbed-uncached" ''
          echo "built here"
          exec ${pkgs.coreutils}/bin/sleep infinity
        '';
        # in no cache, and never built: the tests refuse to build it
        refused = pkgs.writeShellScriptBin "testbed-refused" ''
          echo "this was never meant to be built"
        '';
      });
    };
}
