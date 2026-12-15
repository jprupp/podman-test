# Instructions for Claude

## Build and test

`haskell-dev` is a script of [jprupp/tools](https://github.com/jprupp/tools),
shared by the packages. It is not in this repository and must be on the `PATH`.
Its settings here are in `haskell-dev.toml`; it builds with Cabal in the Nix
development shell. Do not mix it with `stack` in one session: each switch
compiles everything again.

- Build: `haskell-dev build`
- All tests: `haskell-dev test`. The tests of groups need Podman or Docker
  (`TESTBED_ENGINE` chooses; Podman first) and are pending
  where `engineUsable` says it cannot run. The tests of plain processes
  (`Testbed.ProcessSpec`, `TestbedSpec`, `Testbed.Container.FlakeSpec`, the
  plain half of `Testbed.ToolSpec`)
  need only `python3` (and `cat`, `touch`, `sleep`), and run in the sandbox of
  `nix build` too, which leaves the groups pending.
- One group: `haskell-dev test --match "/Testbed.Container/endpoints/"`
- Documentation: `haskell-dev docs`
- Each group at the top of `Testbed.ContainerSpec` is one thing with groups of its own,
  so that `haskell-dev` runs the groups in parallel processes. Put a new test
  in a group of that kind.
- A test leaves no group behind: check with
  `podman pod ps --filter label=testbed.run` (`docker ps -a --filter label=testbed.run`).
- Run hpack (or any `stack build`) before `haskell-format` when a module is
  new: ormolu reads a module's extensions from the cabal file, and rewrites
  record dots of a module it does not find there into compositions.

## Documentation

Update the documentation a change affects in the same commit, and say so when a
change needs none:

- `README.md`: installation, examples (they must compile), the tables of what the
  library offers and of settings, limits, troubleshooting. One home for each
  fact: the README says how to use the library, Haddock says how each piece
  behaves and why; do not repeat a module header in the README, link to it.
- `CHANGELOG.md`: under the next version, in
  [Keep a Changelog](https://keepachangelog.com/en/1.0.0/) format.
- Haddock in `src`: every new declaration, and any comment the change made
  wrong.

Explain the purpose of each module and significant declaration: what problem it
solves, why it is designed so, which alternatives it rejects. A reader should
know when to use it and when not. Put new material in the README section where
a reader would look for it.

## Line length

Every line of code is shorter than 120 columns: Haskell, tests, `package.yaml`,
cabal files, workflows, scripts and the examples in the documentation.

- **Long strings:** `unwords [...]` or `unlines [...]` for messages, one piece
  per line; string gaps for a literal that must stay one piece (a backslash at
  the end of one line and at the start of the next); `<>` only when neither
  reads better.
- **Long constants** (hex vectors, keys, hashes, base64): cut into pieces of
  equal width and join them with string gaps or `mconcat`.
- **Exceptions:** lines that a tool reads only whole (generated files such as
  `stack.yaml.lock`, URLs). Keep them rare, with a comment where the format
  allows one.

## Embedded scripts

Put multi-line scripts in their own files (for example under `scripts/`, called
from a workflow), where they can be read, linted and run alone. A script that
must stay embedded gets one command per line, indentation that shows its
structure, and a comment for each step that is not obvious.

## Checks

- `haskell-dev docs` must report nothing: no broken markup, no comment problem.
  CI builds the documentation too, with `stack haddock` on the libraries of the
  OS.
- Format with `haskell-format` (ormolu, from jprupp/tools).
- List long lines with
  `git ls-files '*.hs' '*.yaml' '*.cabal' '*.md' | xargs grep -n '.\{120,\}'`
  and fix each one that is code and not an exception.
