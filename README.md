# larch

Haskell's package manager and toolchain: **cargo + rustup for Haskell**, with
no dependency on cabal-install or stack. One binary manages GHC toolchains,
builds packages, and proxies HLS for editors.

larch is written in Haskell, uses only libraries bundled with GHC, and builds
itself.

## Getting started

```sh
./bootstrap.sh                     # needs: curl, tar, xz, sha256sum, cc, ar
fish_add_path ~/.larch/bin         # or: export PATH="$HOME/.larch/bin:$PATH"

larch new hello && cd hello
larch run
```

`bootstrap.sh` compiles a stage0 larch with a temporary GHC. That larch
installs the real toolchain, installs itself, and rebuilds itself
(`larch build --release`). Re-running it is safe, and downloads are cached and
verified. While hacking on larch, `LARCH_BOOTSTRAP_KEEP=1 ./bootstrap.sh`
keeps stage0 around and stops after compiling it.

## Commands

| command | what it does |
|---|---|
| `larch new <path> [--lib]` / `larch init` | create a package (and `git init`) |
| `larch build [--release]` | compile; no-op builds skip GHC entirely |
| `larch check` | typecheck only (`-fno-code`) |
| `larch run [--bin name] [-- args]` | build and run a binary |
| `larch test [filter] [--test name] [--doc]` | run `tests/` suites and doctests |
| `larch fmt [--check]` | format with fourmolu (installed by larch on first use) |
| `larch doc [--open] [--no-deps]` | HTML docs with haddock, linked to dependencies and `base` |
| `larch repl [--bin name]` | ghci with the package loaded from source |
| `larch clean` | remove `target/` |
| `larch add <name>[@ver]` / `--path <dir>` / `--git <url> [--tag/--branch/--rev]` | add a dependency (edits `larch.toml`, keeps formatting); `--dev` for tests, `--build` for Build.hs |
| `larch remove <name> [--dev \| --build]` | remove a dependency |
| `larch update [name]` | re-resolve, ignoring the lock (for everything or one package) |
| `larch tree` | show the resolved dependency graph |
| `larch publish --index <dir>` | add this package's HEAD to a local clone of a registry index |
| `larch toolchain install/uninstall/list/default/show/override` | rustup-style toolchain management |
| `larch component add hls` | add HLS to the active toolchain |
| `larch +9.10.3 <cmd>` | run with a specific toolchain |

## Packages

```toml
# larch.toml
[package]
name = "hello"
version = "0.1.0"
edition = "GHC2024"          # Haskell2010 | GHC2021 | GHC2024

[dependencies]
containers = "0.7"                                   # toolchain-bundled (PVP caret: >=0.7 && <0.8)
json-lite = "1.2"                                    # from the registry
mylib = { path = "../mylib" }                        # local package
other = { git = "https://github.com/me/other", tag = "v1.0" }   # or branch / rev

[build]
extensions = ["OverloadedStrings"]
ghc-options = ["-Wall"]
```

Targets are discovered from the layout, so there are no module lists to keep up to date:

```
src/**/*.hs            library (every module is exposed)
src/Main.hs            binary named after the package
src/bin/tool.hs        binary `tool`
src/bin/tool/Main.hs   binary `tool`, with private modules next to it
```

```
tests/arith.hs         test suite `arith`
tests/parser/Main.hs   test suite `parser`, with private modules next to it
tests/Common/*.hs      helper modules shared by suites
Build.hs               build script, run before compiling (like build.rs)
```

Build output follows cargo's layout: `target/{debug,release}/<bin>`. The
library is compiled once, registered in `target/<profile>/package.db`, and
linked into every binary. Binaries link gmp statically, so they depend only
on glibc.

## Tests

Each top-level file in `tests/` is a test suite and compiles to its own
executable. A suite can see the library, `[dependencies]` and
`[dev-dependencies]`. A suite can be written in one of two ways:

* **Discovered tests** (no `main`): every top-level `test_*` binding of type
  `Assertion` (that is, `IO ()`) or `Bool` is found and run. The assertions
  come from `Larch.Test`, a module larch generates, so you need no test
  library:

  ```haskell
  import Calc
  import Larch.Test

  test_adds :: Assertion
  test_adds = add 1 2 @?= 3

  test_positive :: Bool
  test_positive = add 1 1 > 0
  ```

* **Custom harness**: if the file defines `main`, it is run as-is and its exit
  code decides the result. Use this to plug in QuickCheck, hspec and similar
  libraries once they are dependencies.

**Doctests**: `-- >>> expr` lines in library comments (`{- ... -}` blocks work
too), followed by the expected output. They run in ghci with the module loaded
from source, so internal names are in scope. `<BLANKLINE>` stands for an empty
output line.

`larch test add` filters by test name, `--test arith` runs one suite, and
`--doc` runs only the doctests. Arguments after `--` go to the suites.

## Native code and build scripts

Simple C code is declarative:

```toml
[build]
c-sources = ["cbits/*.c"]       # compiled and archived into the library
include-dirs = ["include"]
extra-libraries = ["z"]         # -lz, also for everything that depends on the package
cc-options = ["-O2"]
```

For anything else, add a `Build.hs` next to `larch.toml`. It works like cargo's
`build.rs`: larch compiles it, runs it before building the package (with the
package root as the working directory), and reads directives from its output.
`Larch.BuildScript` (generated, nothing to install) wraps the directives:

```haskell
import Larch.BuildScript
import System.FilePath ((</>))

main :: IO ()
main = do
  out <- outDir
  -- modules written under out/hs become part of the library
  writeFileIfChanged (out </> "hs" </> "Config.hs") "module Config where\nfoo = 1\n"
  cSource "vendor/sqlite3.c"
  linkLib "pthread"
  rerunIfChanged "vendor"
```

| directive (`larch:key=value` on stdout) | effect |
|---|---|
| `rerun-if-changed=PATH` / `rerun-if-env-changed=VAR` | when to rerun; by default any change in the package reruns it |
| `c-source=` / `include-dir=` / `cc-option=` | extra C code for the library |
| `link-lib=` / `link-search=` | system libraries; dependents link them too |
| `ghc-option=` | extra GHC flag for this package |
| `warning=` | shown for local packages |

The script gets `LARCH_OUT_DIR`, `LARCH_MANIFEST_DIR`, `LARCH_PKG_NAME`,
`LARCH_PKG_VERSION`, `LARCH_PROFILE`, `LARCH_TARGET`, `LARCH_GHC`,
`LARCH_GHC_VERSION` and `LARCH_CC`. It may import `base`, `directory`,
`filepath`, `process` and any toolchain package listed in
`[build-dependencies]` (`larch add --build containers`).

## Tools

* `larch fmt` runs [fourmolu](https://github.com/fourmolu/fourmolu), pinned and
  sha256-verified, in `~/.larch/tools/`. Configure the style with a
  `fourmolu.yaml`, and pass extra arguments after `--`.
* `larch doc` writes `target/doc/<pkg>/index.html` for the package and its
  dependencies. Links to toolchain packages point at the toolchain's
  bundled, offline docs.
* `larch repl` starts ghci with the library (or `--bin x`) interpreted and its
  dependencies, including dev-dependencies, compiled.

GHCi, Template Haskell and doctests use GHC's *external interpreter*. The
bindist GHC is dynamically linked, while larch builds static libraries, and
the static `ghc-iserv` loads those directly. So larch never builds shared
libraries.

## Dependencies

Each package name appears once in a build. Dependencies come from four sources:

* **toolchain**: packages bundled with GHC (base, containers, text, bytestring, mtl,
  parsec, process, directory, stm, time, …). They are fixed by the toolchain
  and cannot be replaced.
* **path**: another larch package on disk. Its warnings are shown, as for your own code.
* **git**: a larch package in a git repository. It is pinned to a commit in
  `larch.lock`, and the package can sit anywhere in the repository (monorepos work).
* **registry**: a version from a *git index*, described below.

`larch.lock` records the exact version and commit of every dependency, plus
the GHC version (`[toolchain] ghc = ...`), which pins the toolchain packages.
larch warns when a different GHC is active. Builds
reuse it without touching the network, and `larch update` refreshes it. Every
dependency is compiled into `target/<profile>/` and registered in the
package.db there. Warnings from fetched (git or registry) packages are silenced.

### Registries are git repositories

There is no central server. A registry is an *index*, a git repository with
one file per package that points at source repositories:

```toml
# packages/json-lite.toml
[[version]]
version = "1.2.0"
git = "https://github.com/me/json-lite"
rev = "4f1c…e9"                      # full commit sha; doubles as the checksum
dependencies = { containers = "0.7", text = "2.1" }
```

Because dependencies are listed in the index, version resolution reads only
the index. Only the chosen versions are fetched. To publish, commit and push
your package, then run `larch publish --index ~/src/my-index`. That appends an
entry for `HEAD` and commits it, and you push the index yourself. Packages in
the index may depend only on the same registry and the toolchain.

Configure the default registry (or named ones) in `~/.larch/config.toml`, or
set `LARCH_REGISTRY=<url>`:

```toml
[registry]
default = "https://github.com/me/larch-index"

[registries.work]                      # used as: foo = { version = "1", registry = "work" }
index = "git@github.com:corp/larch-index.git"
```

Caches follow cargo: `~/.larch/git/db` (bare mirrors), `~/.larch/git/checkouts`
(one tree per commit), `~/.larch/registry/index`. git operations shell out to
your `git`, so credentials and ssh config just work.

## Workspaces

A virtual workspace is a `larch.toml` with only a `[workspace]` table:

```toml
[workspace]
members = ["cli", "compiler/frontend"]
```

Members share one `target/` and one `larch.lock` at the workspace root. From
the root, `build`, `check`, `test`, `fmt`, `doc`, `tree` and `update` run for
every member; `run`, `repl`, `add`, `remove` and `publish` run inside a
member. Each member is still resolved on its own; the lock keeps every
member's part of the graph.

## Toolchains (rustup model)

```
~/.larch/
  bin/          larch + proxies: ghc ghci ghc-pkg haddock hsc2hs runghc runhaskell hpc hp2ps larch-analyzer
  toolchains/   ghc-9.12.4-x86_64-linux/  (official GHC bindist, used in place)
                  larch-sys/lib/      vendored libgmp.so.10, libtinfo.so.6
                  larch-sys/static/   libgmp.a
                  hls/                HLS component
  downloads/    sha256-verified cache
  settings.toml default toolchain + directory overrides
```

* Proxies are symlinks to `larch`. larch checks the name it was invoked
  under (argv[0]) and forwards to the active toolchain, the same way rustup does.
* The active toolchain is chosen in this order: `+ver` argument →
  `LARCH_TOOLCHAIN` → `larch-toolchain.toml` (searched upward) → directory
  override → default. A pinned toolchain, and any components it lists, is
  installed automatically on first use.
* **Host requirements** are glibc and a C toolchain, like rustup. GHC's
  bindists also need libgmp and libtinfo, so larch vendors both (Debian 12
  builds, matching the deb12 bindists) and puts them on `LD_LIBRARY_PATH` for
  toolchain programs. This also makes larch work on NixOS (with nix-ld) and on
  minimal distros.
* larch replaces `./configure && make install`: it rewrites the bindist's
  `lib/settings` to drop the deprecated gold linker and runs
  `ghc-pkg recache`. `make` is not needed.

```toml
# larch-toolchain.toml
[toolchain]
ghc = "9.12.4"
components = ["hls"]
```

## Editors: larch-analyzer

Point your editor's Haskell language server command at `larch-analyzer`
(it uses LSP over stdio, with `--lsp` as the default argument). It:

1. resolves the project's toolchain,
2. checks that the HLS build matching that exact GHC is installed (if not,
   it reports the problem inside the editor),
3. writes a `hie.yaml` (gitignored) whose hie-bios cradle asks
   `larch analyzer-flags <file>` for each file's GHC flags,
4. execs HLS with the right library paths.

Example for VS Code (Haskell extension): set `haskell.serverExecutablePath` to
`~/.larch/bin/larch-analyzer`.

## Roadmap

1. **Registry, continued.** Done: path, git and git-index dependencies,
   `larch.lock`, `add/remove/update/tree/publish`. Next: a shared
   build cache across projects (`~/.larch/store/ghc-<ver>/`), PubGrub-style
   conflict explanations, `yank`, and a Hackage-to-larch converter that fills
   an index with packages that convert cleanly.
2. **Hackage converter.** Archive (tarball + sha256) sources in the index,
   `[lib]` source-dirs/modules overrides, `MIN_VERSION_*` macros, and a
   converter that writes an index from Hackage for packages that convert
   cleanly.
3. **More testing.** `prop_*` discovery once QuickCheck is available from the
   registry, output capturing, and parallel test runs.
4. **Workspaces, continued**: one resolution for the whole workspace, a root
   package alongside `[workspace]`, and builds across members using GHC's
   multiple home units; plus `larch install` and `larch script` for
   single-file scripts with inline dependencies.
5. **Wider support.** Toolchains served from a larch dist server instead of
   being assembled on the client, macOS and aarch64, and `larch publish`.
