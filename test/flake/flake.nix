{
  # The flake of the tests of flake programs in Test.PodmanSpec: a program
  # of the binary cache of nixpkgs, one that no cache has and Nix may build,
  # and one that no cache has and Nix must not build.
  description = "programs for the tests of podman-test";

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
        # in the cache of nixpkgs too: the tools of the tests of Test.Tool
        coreutils = pkgs.coreutils;
        # in no cache: built in the container, as building is allowed
        uncached = pkgs.writeShellScriptBin "podman-test-uncached" ''
          echo "built here"
          exec ${pkgs.coreutils}/bin/sleep infinity
        '';
        # in no cache, and never built: the tests refuse to build it
        refused = pkgs.writeShellScriptBin "podman-test-refused" ''
          echo "this was never meant to be built"
        '';
      });
    };
}
