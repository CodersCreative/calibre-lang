# TinyExpr native binding

## Prerequisites

- Initialize the TinyExpr Git submodule (see below).
- Install the native compiler and archiver for the selected target. The Linux
  recipe uses `clang` and `ar`; macOS uses `clang` and `libtool`; MSVC uses
  `cl.exe` and `lib.exe`.

## Run the example

Run these commands from `examples/tinycalexpr`:

```sh
cargo run -p calibre -- run
cargo run -p calibre -- run --backend jit
cargo run -p calibre -- run --backend aot
```

Each prints `25`, `5`, and approximately `62.83185307179586`.

`BuildContext.default()` selects a recipe matching the host target triple.
Targets may use an exact triple or the selectors `android`, `linux`, `macos`, `windows`,
`unix`, and `*`. The most specific match wins: exact triple, Android, Linux or
macOS, Unix, then `*`. A binding must declare at least one matching recipe. The first two
commands prepare the dynamic recipe. AOT follows `NativeAotPolicy`: the sample's
`PreferStatic` uses its static recipe and uses the dynamic recipe only if no
static recipe is declared. A build or link failure for a selected recipe is an
error; it does not trigger fallback.

## TinyExpr submodule

`vendor/tinyexpr` is a Git submodule pinned by this repository. Clone with:

```sh
git clone --recurse-submodules <repository>
```

Or initialize it after cloning:

```sh
git submodule update --init --recursive
```

The upstream license is included in the submodule.
