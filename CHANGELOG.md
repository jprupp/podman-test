# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/)
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## [0.3.1] - 2026-12-18

### Added
- `publishedPort`, `labelsIn` and `recordedPaths`: what reads the output of
  `port`, of `inspect`, and the records of fetches.

### Changed
- Far fewer calls of the engine for each group, which matter when many test
  processes run at once and each call waits for the engine's locks: the
  clean-up of dead runs reads the labels of all pods, and of all containers,
  in one `inspect` each; a group reads all its published ports in one `port`
  call, of an infra container that it names (`GROUP_infra`); `ensureImage`
  asks the engine once for each image in a process; and the first check of a
  recorded flake program lists every recorded program in one container, so
  that a process runs one such container, not one for each program.

## [0.3.0] - 2026-12-15

### Added
- The machine remembers a program fetched from a pinned flake (a full commit,
  or a `narHash`): its path is recorded in `~/.cache/testbed/flakes`, and every
  later process checks it in the volume with a listing, without Nix and
  without the lock of the volume. A test suite of many processes no longer
  runs Nix once per process and program, one after the other, and no longer
  downloads the flake each time. `pinned`, `readRecord` and `writeRecord`.
- Docker as a second container engine. `TESTBED_ENGINE=podman` or
  `TESTBED_ENGINE=docker` chooses one; without it, Podman is taken if it can
  run, and Docker otherwise, and the error says why for each when neither can.
  Under Docker the first container of a group holds its network and the others
  join it (`--network container:FIRST`); containers of groups and tools run as
  the user of the tests (`--user UID:GID`); the clean-up of dead runs removes
  their containers by label.
- `Engine` (`Podman`, `Docker`), `engineName`, `whichEngine`, `userOptions`,
  `engineChoice`, `findProgram`; `groupLabel`, the label `testbed.group` that
  every container of a group carries.
- `removeContainer` and `withNamedContainer` in `Testbed.Container.Run`.

### Changed
- `TESTBED_ENGINE` takes `podman` or `docker`, no longer the path of a program:
  the program is looked for on the `PATH` and in the usual folders.
- `findEngine` chooses the engine and gives it with its program; it runs the
  engine's `info`.
- `EngineFailed` and `EngineTimedOut` carry the `Engine`.
- Images are built without `--layers`, which is Podman's default and which
  Docker does not have.
- Documentation: the README leads with the Nix way and the container way of one
  test, has one example that runs both, and tells each fact once; the Haddock
  examples compile; every module says `Linux` for portability.

### Fixed
- The containers of tools and of fetches (`run --rm --name tb-RUN-N-tool` or
  `-fetch`) are removed whenever the call ends, in time or not, with an error or
  cancelled. A tool that timed out left its container running (a fetch, up to
  an hour, holding the lock of the machine), because only the client of the
  engine was killed. Under Podman the clean-up of dead runs swept only pods, so
  such a container was never removed; it removes the containers of dead runs
  that are in no group, as it did under Docker.
- `outgoing = True` gives a group with only sockets a network; it had none.
- A program started while a lock of the machine is held no longer gets the file
  of the lock. The monitor of a container that another thread started during a
  fetch of Nix kept the lock as long as the container ran, and every later
  fetch, in every process, waited for it.

## [0.2.0] - 2026-12-13

The first release of testbed. It starts at 0.2.0 because version 0.1.0 and the
tag v0.1.0 belong to podman-test, which testbed replaces: it replaces podman-test
0.3.1 (unreleased) and 0.1.0 (Hackage). The package runs external programs for
tests, as plain processes or in containers; Podman is its one container engine
for now. Its history is that of podman-test, in git.

### Changed
- Package and repository: `podman-test` → `testbed`.
- Modules: `Test.Backend` → `Testbed`; `Test.Process` → `Testbed.Process`;
  `Test.Process.Run` → `Testbed.Process.Run`; `Test.Podman` →
  `Testbed.Container`; `Test.Podman.{Command,Flake,Image,Run}` →
  `Testbed.Container.{Command,Flake,Image,Run}`; `Test.Address` →
  `Testbed.Address`; `Test.Tool` → `Testbed.Tool`.
- Runners: `Backend`, `chooseBackend`, `BackendError` (`NoBackend`) →
  `Runner`, `chooseRunner`, `RunnerError` (`NoRunner`).
- Processes: `Program`, `program`, `withProgram`, `Running`, `ProgramError` →
  `Process`, `process`, `withProcess`, `RunningProcess`, `ProcessError`;
  `programAddress`, `programPlace`, `signalProgram`, `restartProgram`,
  `crashProgram` → `processAddress`, `processPlace`, `signalProcess`,
  `restartProcess`, `killProcess`.
- Groups of containers: `PodSpec`, `pod`, `withPod`, `Pod`, `podName`,
  `PodError` → `GroupSpec`, `containerGroup`, `withGroup`, `Group`,
  `groupName`, `GroupError`; the field `pod` of `Service` → `group`.
- The engine: `podman`, `podmanWithin`, `podmanStatus`, `podmanUsable`,
  `podmanPath`, `findPodman`, `podmanEnvironment`, `PodmanError`
  (`PodmanMissing`, `PodmanFailed`, `PodmanTimedOut`) → `engine`,
  `engineWithin`, `engineStatus`, `engineUsable`, `enginePath`, `findEngine`,
  `engineEnvironment`, `EngineError` (`EngineMissing`, `EngineFailed`,
  `EngineTimedOut`).
- Environment variables: `PODMAN_TEST_PODMAN` → `TESTBED_ENGINE`,
  `PODMAN_TEST_SKIP` → `TESTBED_NO_CONTAINERS`, `PODMAN_TEST_DIR` →
  `TESTBED_CONTAINER_DIR`, `TEST_PROCESS_DIR` → `TESTBED_PROCESS_DIR`.
- On disk: the label `podman-test.run` → `testbed.run`, the folder
  `$XDG_RUNTIME_DIR/podman-test` (or `/tmp/podman-test-UID`) → `testbed`
  (`/tmp/testbed-UID`), the socket folder in containers `/podman-test` →
  `/testbed`, the Nix volume `podman-test-nix-…` → `testbed-nix-…`, and the
  names of pods and containers `pt-…` → `tb-…`. The first group of a run also
  removes the pods and folders that dead runs of podman-test left behind.
