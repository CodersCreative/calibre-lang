# TinyExpr example

### Note : This example is not yet functional. I'm just experimenting wit

- [`build.cal`](./build.cal) describes the `tinyexpr` binding.
- Each command is a program plus argv list. The BuildContext
  would expand `{target}`, `{source}`, and `{output}`; source paths are
  relative to the project root, and output paths are target-specific.
- Recipes would run when building or running a project that uses the binding,
  with outputs reused from a target-specific build cache when up to date.
- VM/JIT would select the dynamic artifact. `NativeAotPolicy.PreferStatic` makes AOT choose a
  static recipe when one is configured.
- [`src/main.cal`](./src/main.cal) uses `extern "c" ... from "tinyexpr"`; the
  binding name is meant to resolve to the declaration in `build.cal`.

TinyExpr is a Git submodule at `vendor/tinyexpr`, pinned by the parent
repository. Clone it with:

```sh
git clone --recurse-submodules <repository>
```

Or initialize it after cloning:

```sh
git submodule update --init --recursive
```

The upstream license is included in the submodule.
