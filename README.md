# podman-test

[![CI](https://github.com/jprupp/podman-test/actions/workflows/ci.yml/badge.svg)](https://github.com/jprupp/podman-test/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://github.com/jprupp/podman-test/blob/master/LICENSE)

Podman containers for the tests of Haskell programs. The services that a test
needs, such as a database, a cache or a node, run in rootless containers for
as long as the test does, and the test reaches them through Unix sockets. Tests
that run in parallel never meet, a container never outlives its test, and a
test starts only once its services answer. It works with any test framework:
it is plain `IO`, in the shape of `bracket`.

Under Nix there is no container: the sandbox of a Nix build has no Podman, so
there the library starts the program as a plain process, from its path in the
Nix store, with the same care: a private folder, readiness, clean-up. One test
runs either way: see [Plain processes](#plain-processes) and
[Choosing the back end](#choosing-the-back-end).

- [Changelog](https://github.com/jprupp/podman-test/blob/master/CHANGELOG.md)
- [Report a bug](https://github.com/jprupp/podman-test/issues)

## Contents

- [Why podman-test](#why-podman-test)
- [Design](#design)
- [Installation](#installation)
- [Quick start](#quick-start)
- [Endpoints](#endpoints)
- [Pods of several containers](#pods-of-several-containers)
- [Readiness](#readiness)
- [What to run: a flake or an image](#what-to-run-a-flake-or-an-image)
- [Parallel runs and clean-up](#parallel-runs-and-clean-up)
- [Plain processes](#plain-processes)
- [Choosing the back end](#choosing-the-back-end)
- [A program run once](#a-program-run-once)
- [With hspec](#with-hspec)
- [Requirements and limits](#requirements-and-limits)
- [Nix](#nix)
- [Troubleshooting](#troubleshooting)
- [Module overview](#module-overview)
- [Building and testing](#building-and-testing)
- [Development](#development)
- [License](#license)

## Why podman-test

A test of code that talks to a real service finds what a mock cannot: the
protocol as the service speaks it, its errors, its timing. A container gives
every test the same version of the service, on every machine. But a test needs
more than `podman run`:

- **The container must go away with the test**, also when the test fails, and
  also when the test binary is killed.
- **Tests that run at once must not meet.** Fixed ports collide, and random
  ports collide too, now and then, and fail a test for no reason of its own.
- **The test must wait until the service answers**, not until its container
  has started.
- **A failure must explain itself**: what the service printed is often the
  only clue.

[testcontainers](https://hackage.haskell.org/package/testcontainers) does much
of this for Docker. This library is for Podman, rootless, with Unix sockets in
place of ports, and with no helper container left running to clean up.

## Design

- **Unix sockets, not ports.** Each pod has a folder of its own on the host,
  mounted into each of its containers at `/podman-test`, and each endpoint of a
  service is a socket in it. Tests that run at once have folders of their own,
  so their names never meet, and no port of the machine is taken. A pod whose
  endpoints are all sockets has no network at all.
- **TCP where a client needs it.** A service that only speaks TCP has its port
  published on `127.0.0.1`, on a port that Podman picks, for a client that only
  takes a host and a port. A pod runs the containers of its spec and nothing
  else: no helper container, no image but your own.
- **The next run is the reaper.** Every pod carries the name of its run: the
  process ID and the start time of its process. A run removes its pods when its
  tests end, and the first pod of every run removes the pods of runs whose
  process is gone. No container is left running to watch.
- **Ready means ready.** A test gets its pod once every socket accepts
  connections, or once whatever else you name holds. A published port cannot
  be tested by connecting to it from the host, so it needs a readiness that
  you name.
- **Programs of Nix flakes.** A test can name a program as an attribute of a
  Nix flake, pinned by its lock file, instead of an image. Nix runs once, in a
  container, and fetches the program into a volume; every container of the
  program then starts from that volume on a small base image. Only Podman is
  needed, and the binary is the one that a `nix build` of the flake gives.
- **Pinned images.** An image of a registry is named by its digest; one built
  from a recipe is tagged by the hash of the recipe. Eight processes that need
  the same image pull or build it once.
- **Safe defaults.** A container may use 512 MiB of memory unless you say
  otherwise, every call to Podman has a deadline, and the logs of the
  containers go to the standard error when something fails.

## Installation

Add it to the dependencies of your test suite:

```yaml
tests:
  spec:
    dependencies:
      - podman-test
```

It needs Podman 4 or later, rootless, on Linux: see
[Requirements and limits](#requirements-and-limits).

## Quick start

A Redis that listens on a socket of its pod, and a test that talks to it:

```haskell
import Control.Exception (bracket)
import qualified Data.ByteString.Char8 as C
import Network.Socket (close)
import Network.Socket.ByteString (recv, sendAll)
import Test.Podman

redis :: ContainerSpec
redis =
  (container "redis" (Registry "docker.io/library/redis:7-alpine"))
    { command =
        [ "redis-server", "--port", "0", "--save", ""
        , "--unixsocket", socketInside "redis", "--unixsocketperm", "777"
        ]
    , endpoints = [Native "redis"]
    }

main :: IO ()
main = withContainer redis $ \p ->
  bracket (connectTo (address p "redis")) close $ \s -> do
    sendAll s (C.pack "PING\r\n")
    recv s 64 >>= C.putStrLn
```

It prints `+PONG`. `withContainer` pulls the image if Podman does not have it,
starts the container, waits until the socket accepts connections, runs the
action, and removes the container, whatever the action does. In a real test,
name the program as an attribute of a flake, or pin the image by its digest:
see [What to run](#what-to-run-a-flake-or-an-image).

## Endpoints

An endpoint is how a test reaches a service, and its name names its socket.
`address` gives where it is on the host:

| Endpoint | The service | The test reaches it at |
| --- | --- | --- |
| `Native "db"` | listens on the socket `socketInside "db"`, which is `/podman-test/db.sock` | `UnixSocket` in the folder of the pod |
| `Published "db" 5432` | listens on TCP port 5432 | `TcpPort "127.0.0.1"` and a port that Podman picked |

`connectTo` opens a socket to an `Address`, and `sockAddr` gives it as the
`network` package takes it, for a client library that takes a `SockAddr`. A
client that takes the path of a Unix socket, such as hedis, takes the
`FilePath` of a `UnixSocket`.

**Native** is the best when the service can do it: nothing stands between the
test and the service. The service makes the socket as the user that it runs as
in its container, which is not the user of the tests, so it has to make it open
to everyone, as Redis does with `--unixsocketperm 777`.

**Published** is for services that only listen on TCP, and for clients that
only take a host and a port. The pod then has a network, which it does not
need otherwise. Podman publishes the port on `127.0.0.1`, on a port that it
picks, and `address` says which. The pod must say how it is ready, with
`LogLine`, `Succeeds` or `Probe`: see [Readiness](#readiness).

## Pods of several containers

The containers of a pod share its network, so they reach each other on
`localhost`, and its folder of sockets. A client next to a server:

```haskell
pair :: PodSpec
pair =
  (pod "pair" [server, client])
    { ready = [Succeeds "client" ["redis-cli", "-h", "127.0.0.1", "ping"]] }
  where
    server = (container "server" redisImage) {command = ["redis-server", "--save", ""]}
    client =
      (container "client" redisImage)
        { entrypoint = Just "sh", command = ["-c", "while :; do sleep 3600; done"] }
```

`exec p "client" [...]` runs a command in a container of the pod and gives what
it printed, and `logs p "server"` gives the log of one. Without `outgoing =
True`, a pod with sockets only has no network beyond itself, so a test cannot
reach the Internet by mistake.

## Readiness

`withPod` gives the pod to the action once every `Readiness` of its spec holds,
in their order, within `readyWithin` seconds, 60 by default. `pod` sets
`ready` to `Accepts` for every endpoint, which is right for `Native` sockets.
A pod with a `Published` endpoint must set `ready` itself: `withPod` refuses it
with `BadSpec` otherwise.

| Readiness | Holds when |
| --- | --- |
| `Accepts "db"` | the `Native` endpoint accepts a connection from the tests. Refused for a `Published` endpoint: the port forwarder of Podman accepts a connection from the host at once, before the service listens, and then resets it, so a connection proves nothing |
| `LogLine "db" "ready to accept"` | the log of the container has the text |
| `Succeeds "db" ["pg_isready"]` | the command succeeds in the container |
| `Probe "the schema is loaded" check` | `check :: Pod -> IO Bool` says so |

A container that stops before its pod is ready stops the wait at once, with
`Stopped`. A pod that is not ready in time throws `NotReady`, which says what
did not hold. Either way, the last lines of the log of each container go to the
standard error.

## What to run: a flake or an image

A container runs one of three things:

1. **A program of a Nix flake** (`Flake`), the recommended way: the program is
   defined once, pinned by the flake's lock file.
2. **An image of a registry** (`Registry`), pinned by its digest.
3. **An image built from a Containerfile** (`Built`), tagged by the hash of
   its recipe.

The two ways with images need nothing but Podman, and know nothing of Nix.

### A program of a flake

```haskell
-- Valkey of the flake in test/flake, which must come from a binary cache
valkey :: ContainerSpec
valkey =
  ( container
      "valkey"
      (Flake (flakeProgram "test/flake" "valkey" "bin/valkey-server") {builds = BuildsRefused})
  )
    { command = ["--port", "0", "--unixsocket", socketInside "valkey", "--unixsocketperm", "777"]
    , endpoints = [Native "valkey"]
    }
```

The flake is a folder of the machine (`test/flake`) or a reference that Nix
fetches (`github:owner/repo/REV`). The attribute is what `nix build
FLAKE#ATTRIBUTE` takes, and the program is its path in the output. The
program is the entry point of the container, and `command` holds its
arguments.

How it runs, without Nix on the machine:

- **Fetch once.** The first pod of a run that needs the program starts a
  container of the official Nix image, pinned by its digest, with the flake's
  folder mounted read-only and a named volume, `podman-test-nix-…`, on
  `/nix`. Nix fetches the program into the volume from the binary caches. A
  process does this once for each program; processes that start together take
  turns, and the later ones find the program there.
- **Start many.** Every container of the program runs a small BusyBox image,
  pinned by its digest, with the volume mounted read-only, and starts the
  program from its path in the Nix store, with no Nix step. Endpoints and
  readiness are those of any container.

The store path is the one that `nix build` of the flake gives, so the tests
run the same binary on every machine.

**The binary caches** are the flake's own: Nix accepts the `substituters`,
`extra-substituters` and trusted public keys of its `nixConfig`, and the cache
of nixpkgs is there by default. The library names no cache.

**Building.** By default Nix may compile what no cache has, for derivations of
your own. Set `builds = BuildsRefused` for programs that a cache must hold:
then a missing cache entry fails at once, with `FetchFailed` and Nix's "local
builds are disabled", and never turns a test run into an hour of compiling.

**The costs.** The Nix image is 626 MB, pulled once. The volume holds a copy of
the image's own `/nix`, the flake's inputs and the programs: around 1.3 GB
with two Bitcoin nodes and Valkey. The network is needed on the first run
only: later fetches take about a second. `podman volume rm` gives the space
back, and the next run fills the volume again.

**Limits.** A folder is fetched as a `path:` flake, with all its files, so
keep it small: it is labelled for SELinux as shared (`:z`), which visits every
file. Its lock file must be up to date, as the folder is read-only to Nix.

### Images

```haskell
-- an image of a registry, pinned by its digest: the same image for ever
redisImage :: Image
redisImage =
  Registry
    "docker.io/library/redis:7-alpine\
    \@sha256:ec1c2d3603c3d7d65b153bedda0248b641aa3bd7684503406b27b9e870ac0796"

-- an image built from a recipe that the tests carry
nodeImage :: Image
nodeImage =
  Built
    ImageSpec
      { name = "regtest"
      , containerfile = C.pack "FROM ...\nCOPY install.sh /\nRUN sh /install.sh\n"
      , files = [("install.sh", installScript)]
      }
```

An image that the machine has already, such as one that a script of the
package built, is named like one of a registry, by its reference:
`Registry "localhost/NAME:TAG"`. Podman has it, so nothing is pulled. When it
is missing, the pull fails and so does the pod: check with
`podman image exists` first to skip the tests instead.

A built image is tagged `localhost/NAME:HASH`, with a hash of the recipe and its
files: a change of the recipe is a new image, and an old branch still finds its
own. Pulling and building take a lock of the machine, so processes that start
together wait for the first instead of doing the work again. Images are never
removed by the library; `podman image prune` removes the old ones.

## Parallel runs and clean-up

Every process that uses the library is a run, named after its process ID and
the start time of its process. Its pods are `pt-RUN-N-NAME`, its containers
`pt-RUN-N-NAME-CONTAINER`, and its sockets are in its own folder:

```
$XDG_RUNTIME_DIR/podman-test/RUN/N/ENDPOINT.sock
```

So a test binary can run its tests in several threads, and a tool can run it as
several processes at once, as
[haskell-dev](https://github.com/jprupp/tools) does: nothing is shared. A pod is
removed when its action ends. When a run is killed, its pods stay until the
first pod of a later run removes them, with their folders. Nothing of a run
whose process still exists is ever removed.

## Plain processes

`Test.Process` runs a program as a plain process for as long as an action, as
`withPod` runs a pod. It is the back end for the sandbox of a Nix build, which
has the program among its inputs but has no Podman, and it imports nothing
about Podman. Under Nix, the library starts plain processes and no container.

```haskell
import Test.Address (connectTo)
import Test.Process

echo :: FilePath -> Program
echo python =
  (program "echo" python (AskVersion ["--version"] "Python 3.13.9"))
    { listen = ListenOnSocket "echo.sock"
    , arguments = \p -> [inFolder p "echo.py", inFolder p "echo.sock"]
    , files = \_ -> [("echo.py", script), ("password", "4f1c...")]
    , ready = ReadyOnConnect
    }

main :: IO ()
main = withProgram (echo "/nix/store/...-python3/bin/python3") $ \r -> do
  s <- connectTo (programAddress r)
  ...
```

- **The program is named by its absolute path**, never looked up on the
  `PATH`: under Nix, a path of the store, which names one build exactly. It is
  asked its version first, and a version other than the one you expect is an
  error (`WrongVersion`). `NoVersionCheck` says, explicitly, that a program
  cannot be asked.
- **A private folder.** Each program runs in a folder of its own, open to you
  alone, which is its working folder and its `HOME`, and is removed when the
  action ends.
- **A socket first, else a random port.** `ListenOnSocket` puts the socket in
  the folder. `ListenOnLoopback` gives the program a port of `127.0.0.1` that
  the system chose a moment before; if another process took it meanwhile, the
  program fails to bind, says so in its output, which `portTaken` recognises,
  and is started again on another port, five times at most.
- **Secrets off the command line**, which every user of the machine can read
  with `ps`: give a password in the program's `environment`, or in one of its
  `files`, which are written into its folder before it starts, open to you
  alone, and named in its `arguments`.
- **Ready means ready, with no sleeps.** `ReadyOnLine` waits for a line of its
  output, `ReadyOnConnect` for its address to accept a connection, and
  `ReadyOnProbe` for a check of yours. A connection or a check that fails is
  tried again at once, with no pause to guess at; the only clock is
  `readyWithin`, the most it may take. A program that ends before it is ready
  is reported at once, with its last lines.
- **Stopped with its children**: it runs in a process group of its own, which
  gets `SIGTERM`, and `SIGKILL` after `stopWithin` seconds. If the action
  throws, the last lines of its output go to the standard error.
- **Restarts and crashes**: `restartProgram` and `crashProgram` start it again
  on the same address, after a clean stop or after `SIGKILL`.
- **Crashed runs.** A run records each of its processes, with its start time,
  in its folder under `$XDG_RUNTIME_DIR/test-process` (or `test-process-UID`
  in the temporary folder, or `TEST_PROCESS_DIR`). The first program of the
  next run kills the processes of runs that are gone, if they still have the
  recorded start time, so a process that got the number of a dead one is
  never touched, and removes their folders. This reads `/proc`: it is for
  Linux.

## Choosing the back end

`Test.Backend` chooses, once for a run, between plain processes and pods. You
name, for each program your tests need, an environment variable that holds its
path in the Nix store; your flake sets them in its check phase and its
development shell.

| The variables | The back end |
| --- | --- |
| all set | plain processes, from those paths |
| none set | Podman pods |
| some set | an error that names which are set and which are not |
| none set, and Podman cannot run | an error that says why: never a skip |

```haskell
import Test.Backend

spec :: Spec
spec = do
  backend <- runIO (chooseBackend ["MYAPP_TEST_REDIS"])
  it "answers PING" $
    withService backend redis $ \address -> ...
```

A `Service` holds both ways of running one program, the program from its path
and the pod, and `withService` gives the action its address either way. A test
that needs more of its back end, such as a restart, matches on the `Backend`
and calls that back end itself. The names of the variables are yours: the
library knows nothing about the programs of a package.

## A program run once

A service runs for as long as an action. A tool runs and ends: a validator, a
linter, a converter that a test calls on a file and whose verdict it reads.
`Test.Tool` runs one the way `withService` runs a service, from the `Backend`
that `chooseBackend` chose, so that the test needs neither a program on the
`PATH` nor a skip when it is missing.

```haskell
import Test.Backend
import Test.Podman (flakeProgram)
import Test.Tool

validator :: Tool
validator =
  tool "MYAPP_TEST_VALIDATOR" $
    pure (flakeProgram "nix" "packages.x86_64-linux.validator" "bin/validate")

spec :: Spec
spec = do
  backend <- runIO (chooseBackend ["MYAPP_TEST_VALIDATOR"])
  it "validates the file" $
    withSystemTempDirectory "validate" $ \dir -> do
      writeFile (dir </> "input.json") "{}"
      runTool backend validator [dir </> "input.json"] dir `shouldReturn` (ExitSuccess, "", "")
```

| The back end | How the program runs |
| --- | --- |
| plain processes | the absolute path in the variable, as a process in the folder |
| Podman | the program of the flake, fetched once, with `podman run --rm` on the small base image: the volume of Nix read-only on `/nix`, no network, and the folder read-only at the same path inside, which is also the working folder |

The folder is at the same path in both, so the arguments that name its files
mean the same. It is read-only in a container: a tool puts its answer on its
standard output. A tool that fails is an answer: read its exit code. A tool
that does not end in `within` seconds (ten minutes unless you change the
field) throws `ToolTimedOut`, or `PodmanTimedOut` in a container.

## With hspec

`podmanUsable` says whether Podman can run here, and why not, so that a machine
without it runs the other tests and says what it left out:

```haskell
spec :: Spec
spec = do
  usable <- runIO podmanUsable
  describe "Redis" $
    it "answers PING" $ case usable of
      Left why -> pendingWith why
      Right () -> withContainer redis $ \p -> ...
```

Set `PODMAN_TEST_SKIP` to skip them on purpose. To share one pod between the
tests of a group, use hspec's `aroundAll`:

```haskell
aroundAll (withContainer redis) $
  it "answers PING" $ \p -> ...
```

## Requirements and limits

- **Podman 4 or later, rootless, on Linux.** The user needs subordinate IDs
  (`/etc/subuid` and `/etc/subgid`), as every rootless Podman does.
- **SELinux** is fine: the folder of sockets is mounted with the shared label.
- **Nix builds** work: see [Nix](#nix).
- **Programs of flakes** need the network on their first run, to fetch the
  Nix image and the programs, and room for the volume of Nix: see
  [A program of a flake](#a-program-of-a-flake).
- **macOS**: Podman runs its containers in a virtual machine, whose shared
  folders do not carry sockets. Use `Published` endpoints there.
- **Permissions.** Rootless Podman maps root of a container to you, and its
  other users to subordinate IDs that are not you. A native socket is made by
  the service as its own user, so it must be open to everyone, and the folder of
  each pod is open to everyone so that the service can make it there. Other
  users of the machine are kept out by the base folder above them all,
  which is yours alone: made with no access for anyone else, and refused,
  with `UnsafeFolder`, if another user made it first or it is a link. That
  matters for `/tmp/podman-test-UID` and for `PODMAN_TEST_DIR`; the default,
  under `$XDG_RUNTIME_DIR`, is private already.
- **Services without passwords.** A port of `127.0.0.1` can be reached by any
  user of the machine, whether Podman publishes it or a plain process listens
  on it. Give each service that has authentication a password of its own,
  chosen at random by the test, in a variable or a file, never on a command
  line. A service with no authentication of its own has no such protection:
  prefer a socket for it.
- **Paths of sockets** are at most 107 bytes on Linux. The folder is short, but
  a long name of an endpoint can still pass it; the library says so before it
  starts anything.

## Troubleshooting

- **`podman is not on the PATH, nor in …`**: there is no Podman where the
  library looks. Install it, or name it with `PODMAN_TEST_PODMAN`.
- **`podman info failed`**: rootless Podman is not set up for the user. Run
  `podman info` to see why.
- **A pod is not ready**: the logs of its containers are on the standard error.
  `readyWithin` gives a slow service more time.
- **Connection refused on a `Native` socket**: the service made it for its own
  user only. Make it open to everyone, or use a `Published` port.
- **Another folder for the sockets**: set `PODMAN_TEST_DIR`. It is made
  private to you, and refused if it belongs to someone else.
- **`UnsafeFolder`**: the base folder is not yours alone, as when another
  user made `/tmp/podman-test-UID` before you. Remove it, or choose another
  with `PODMAN_TEST_DIR`.
- **`FetchFailed`**: Nix could not fetch a program of a flake; the last lines
  it printed follow. "local builds are disabled" means that no cache has the
  program and `builds` is `BuildsRefused`: add the cache to the flake's
  `nixConfig`, or allow building.
- **What a run left**: `podman pod ps --filter label=podman-test.run`.
- **`WrongVersion`**: the program is not the build your tests expect. Under
  Nix, the flake's input changed; elsewhere, the variable names another file.
- **`SomeSet`**: a shell sets some of the variables of the programs and not
  the others. Set all of them, or none.
- **`NoBackend`**: no variable is set and Podman cannot run. Run the tests
  under the flake (`nix build`, or `nix develop`), or set up Podman.

## Nix

`stack --nix` builds and tests in a pure Nix shell: it keeps the files of
the machine, but leaves only packages of Nix on the `PATH`, so a test would
not find the machine's Podman there. The machine's Podman is the one to use:
rootless Podman needs `newuidmap` and `newgidmap`, which must be setuid, and
nothing in the store of Nix can be.

So the library looks for `podman` on the `PATH`, then in `/usr/bin`,
`/usr/local/bin` and NixOS's `/run/current-system/sw/bin`, and
`PODMAN_TEST_PODMAN` names another. It runs it with the folders of the
machine at the end of its `PATH`, NixOS's setuid wrappers in
`/run/wrappers/bin` first, so that Podman finds its helpers, and without
`LD_LIBRARY_PATH` and `LD_PRELOAD`, so that a program of the machine does not
load the libraries of the shell. Nothing has to change in `stack.yaml`:
the tests run in the Nix job of CI as in the other. `podmanPath` says which
Podman a run uses.

## Module overview

| Module | What it has |
| --- | --- |
| `Test.Podman` | pods, containers, endpoints, readiness, addresses: all that a test needs |
| `Test.Podman.Image` | images of a registry, built images and programs of flakes, pulled or built once |
| `Test.Podman.Flake` | programs of flakes, fetched once into the volume of Nix |
| `Test.Podman.Run` | the name and folder of a run, the clean-up of dead runs, locks of the machine |
| `Test.Podman.Command` | running `podman` with a deadline, and `podmanUsable` |
| `Test.Process` | programs run as plain processes, for the sandbox of a Nix build |
| `Test.Process.Run` | what both back ends know of a run: its name, whether a run is going, private folders |
| `Test.Backend` | the choice between plain processes and pods, from the variables of the programs |
| `Test.Tool` | a program run once on a folder of files: its exit code and outputs, either back end |
| `Test.Address` | `Address`, where a test reaches a service, the same for both back ends |

## Building and testing

The package builds with Nix, Stack and Cabal. Its tests of pods start containers, so they run for real only where Podman is: in the development shell, with Stack or with Cabal on your machine. Its tests of plain processes and of the choice of a back end need no Podman, and run everywhere.

In the sandbox of a Nix build, the flake sets `PODMAN_TEST_SKIP`, so the tests of pods are pending there without asking Podman, and `TEST_PROCESS_PYTHON`, the Python of nixpkgs that the tests of plain processes run, which makes it an input of the build. Elsewhere those tests take the first `python3` on the `PATH`, and are pending where there is none.

**With Nix.**

```sh
nix build             # podman-test: builds the library and runs its tests
nix flake check       # the same, as the flake's check
nix develop           # a shell: GHC with every dependency, cabal-install, hpack
nix develop -c cabal test      # build and test with Cabal in it, offline
nix develop -c cabal haddock   # the Haddock pages
```

`nix build` builds the library and runs its test suite in Nix's sandbox (nixpkgs' default `doCheck`). There, the tests of plain processes run, and those of pods are pending: see above. To use the package from another flake, add `inputs.podman-test.url = "github:jprupp/podman-test";` and take `podman-test.packages.${system}.default`. `flake.nix` names the project's binary cache, `https://packages.haskoin.com/nix`; Nix uses it only for a user it trusts, or with `--accept-flake-config`. Nix sees only the files that git knows: `git add -N` a new file before a build.

**With Stack.** `stack build` and `stack test`, on the snapshot of `stack.yaml`.

**With Cabal.** `cabal build` and `cabal test`: the `.cabal` file is in the repository (generated from `package.yaml` by hpack).

**The project's own checks** run in the development shell of the flake, because `haskell-dev.toml` says `builder = "nix"`: `haskell-dev test` and `haskell-dev docs` of [haskell-dev](https://github.com/jprupp/tools) build with Cabal there, run the tests on real containers and check the comments. Between releases that is the one pass of the tests to run. Stack, plain Cabal and `nix build` run the suite only before a release: `--stack` and `--cabal` on the command line select them.

## Development

The loop between two commits is `haskell-dev`, from
[jprupp/tools](https://github.com/jprupp/tools), on your `PATH`. It runs in
the Nix development shell of the flake:

```sh
haskell-dev build          # build without optimisation
haskell-dev test           # the tests in several processes at once
haskell-dev docs           # build the documentation and check its comments
```

Before a release, build and test with Stack as well (`stack build`,
`stack test`: the tests run real containers and processes).

Do not mix the two kinds of build in one folder: the flags differ, so each
switch compiles everything again. CI builds and tests every change with Stack,
against the libraries of Ubuntu, through the workflow that the Haskell packages
of jprupp share. Format the code with `haskell-format`
(ormolu). Changes are described in [CHANGELOG.md](CHANGELOG.md), and
contributions are welcome as pull requests on GitHub.

## License

MIT; see [LICENSE](LICENSE).
