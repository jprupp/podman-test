# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/)
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## [0.3.1] - Unreleased

### Added
- `Test.Tool`: a program run once, with arguments and a folder of input files,
  giving its exit code, standard output and standard error (`runTool`). It runs
  on the back end that `Test.Backend` chose: with the variable of the `Tool`
  set, as a plain process from that absolute path, in the folder; with none
  set, as the program of a flake, fetched by `Test.Podman.Flake.realise` and
  run with `podman run --rm` on `flakeBase`, with the volume of Nix read-only
  on `/nix`, no network, and the folder read-only at the same path inside,
  which is also the working folder. The flake program is an `IO` action, run
  only for `Containers`. Nothing in it is specific to a language or a program.
- Tests of `runTool` with `cat` and `touch` of coreutils, in both back ends;
  `test/flake` has coreutils for them.

### Removed
- `programOutput` and `endpointName` are no longer exported (nothing outside
  the package used them).

## [0.3.0] - Unreleased

### Added
- `Test.Process`, a second back end: a program run as a plain process for as
  long as an action, for the sandbox of a Nix build, which has no Podman. The
  program is named by its absolute path and asked its version first
  (`AskVersion`, or an explicit `NoVersionCheck`). It runs in a folder of its
  own, open to the user alone; listens on a socket there or on a random port of
  the loopback interface (started again on another port, five times at most,
  when the port was taken); gets its secrets in variables or in files of its
  folder, never on its command line; and is ready by a line of its output, a
  connection or a probe, with no sleeps. Its process group is stopped however
  the action ends, and the next run kills what a crashed run left behind,
  checking the start time of each process first. Linux only. The module
  imports nothing about Podman.
- `Test.Backend`: the choice between the two back ends from environment
  variables that the caller names, one for each program, holding its path in
  the Nix store. All set gives plain processes, none set gives Podman, some set
  is an error, and none set without Podman is an error too, never a skip.
  `withService` runs one program either way and gives its address.
- `Test.Address` holds `Address`, `sockAddr` and `connectTo`, for both back
  ends; `Test.Podman` still exports them.
- `Test.Process.Run` holds the name of a run, the test of whether a run is going
  and `privateFolder`, shared by both back ends; `Test.Podman.Run` still
  exports them.
- A third way to say what a container runs, and the recommended one: a program
  of a Nix flake, `Flake (flakeProgram FLAKE ATTRIBUTE PROGRAM)`, with
  `FlakeProgram`, `Builds` and `FlakeError`, and the module
  `Test.Podman.Flake`. A container of the official Nix image, pinned by its
  digest, fetches the program once per process into the named volume
  `podman-test-nix-…`, under a lock of the machine; every container of the
  program then runs it from the volume, mounted read-only, on BusyBox, pinned
  by its digest, with no Nix step. The machine needs Podman and no Nix.
- `BuildsAllowed` (the default) lets Nix compile what no cache has;
  `BuildsRefused` makes a missing cache entry fail at once with `FetchFailed`.
  The binary caches are those of the flake's own `nixConfig`, plus the cache of
  nixpkgs.
- Tests of flake programs against the flake in `test/flake`. They need the
  network on their first run.
- The README says that a port of the loopback interface is open to every user
  of the machine, so a service without authentication of its own has no
  protection there.

### Changed
- The message of `UnsafeFolder` names both variables that choose another
  folder, `PODMAN_TEST_DIR` and `TEST_PROCESS_DIR`.
- The Nix build runs the tests of plain processes and of the choice of a back
  end, with the Python of nixpkgs (`TEST_PROCESS_PYTHON`), and leaves the tests
  of pods pending (`PODMAN_TEST_SKIP`).
- `Image` has a third constructor, `Flake`: a `case` on an `Image` that names
  only `Registry` and `Built` needs a third branch.
- `withPod` refuses, with `BadSpec`, a container of a flake program that sets
  `entrypoint`: the program is the entry point, and `command` its arguments.

## [0.2.0] - Unreleased

### Removed
- Breaking: the `Bridged` endpoint, `bridgeImage` and the container of socat.
  A pod now runs the containers of its spec and nothing else. A service that
  only listens on TCP uses a `Published` endpoint.

### Changed
- Breaking: `Accepts` is for `Native` endpoints only. Podman publishes a port
  with a forwarder that accepts a connection from the host at once, before the
  service listens, so a connection proves nothing. `withPod` refuses a spec that
  waits with `Accepts` for a `Published` endpoint, with a `BadSpec` that says to
  use `LogLine`, `Succeeds` or `Probe`. The default of `pod` is still `Accepts`
  for every endpoint, so a pod with a `Published` endpoint and no readiness of
  its own is refused too.
- containers 0.8 is allowed: the upper bound is now `< 0.9`, so that a Stackage
  snapshot whose GHC ships containers 0.8 keeps the package.
- The test of pods that run at once starts three pods, not eight; each is
  checked on its own socket and removed with its folder.

## [0.1.0] - 2026-11-25

### Added
- `withPod` and `withContainer`: run a pod of containers for as long as an
  action, ready before the action starts, and removed when it ends,
  however it ends.
- Endpoints of three kinds: a Unix socket of the service (`Native`), a TCP
  port bridged to a Unix socket by a container of socat (`Bridged`), and a
  TCP port published on a port of `127.0.0.1` that Podman picks
  (`Published`). A pod with sockets only has no network. The container of
  socat runs only in a pod that needs it: one with a `Bridged` endpoint, or
  one that waits for a `Published` endpoint to accept connections.
- Readiness: an endpoint accepts connections, a line in a log, a command
  that succeeds in a container, or a check of your own, within a deadline.
- Every run has its own pods and its own folder of sockets, so test
  processes run in parallel. The pods and folders of runs that died are
  removed by the next run.
- Images of a registry, pinned by their digest, and images built from a
  recipe, tagged by its hash; each pulled or built once for every process
  of the machine.
- `podmanUsable`, to skip the tests where Podman cannot run, or when
  `PODMAN_TEST_SKIP` is set.
- The Podman of the machine is found in a pure Nix shell, as `stack --nix`
  makes one: in `/usr/bin`, `/usr/local/bin` or NixOS's
  `/run/current-system/sw/bin` when it is not on the `PATH`, or where
  `PODMAN_TEST_PODMAN` says. It runs with the folders of the machine on its
  `PATH`, where it finds its setuid helpers, and without `LD_LIBRARY_PATH`
  or `LD_PRELOAD`. `podmanPath` says which one a run uses.
- The base folder of the sockets is private to the user: made with no
  access for anyone else, closed to others if they could use it, and
  refused with `UnsafeFolder` if it is a link or belongs to another user.
  The folders of the pods, and native sockets, are open to everyone, for
  services that run as another user in their containers, so this folder is
  what keeps the other users of the machine out.
- The last lines of the log of every container on the standard error when a
  pod is not ready or the action fails.

[0.3.1]: https://github.com/jprupp/podman-test/compare/abce7fb...HEAD
[0.3.0]: https://github.com/jprupp/podman-test/compare/0096509...abce7fb
[0.2.0]: https://github.com/jprupp/podman-test/compare/v0.1.0...0096509
[0.1.0]: https://github.com/jprupp/podman-test/releases/tag/v0.1.0
