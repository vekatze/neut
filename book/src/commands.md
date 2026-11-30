# Commands

The `neut` command has subcommands like `neut build`, `neut get`, etc. This section describes those subcommands.

## Table of Contents

- [neut build](#neut-build)
- [neut describe](#neut-describe)
- [neut check](#neut-check)
- [neut clean](#neut-clean)
- [neut archive](#neut-archive)
- [neut create](#neut-create)
- [neut get](#neut-get)
- [neut format](#neut-format)
- [neut zen](#neut-zen)
- [neut lsp](#neut-lsp)
- [neut version](#neut-version)
- [Common Notes](#common-notes)

## `neut build`

`neut build` builds the current module and creates executables. It also writes cache files for faster subsequent builds.

`neut build TARGET` builds the target `TARGET` defined in `module.ens`. For example, suppose that the `module.ens` of a module contains the following section:

```ens
{
  // ..
  target {
    foo {
      main "foo.nt",
    },
    bar {
      main "item/bar.nt",
    },
  },
  // ..
}
```

In this case, running `neut build foo` creates the executable `foo` by building the current module, using the `main` in `foo.nt` as the entry point.

The resulting binaries are put inside the module's build directory. You might want to use the option `--install` to copy those binaries.

### Example

```sh
# creates a sample project
neut create hello
cd hello

# build and run
neut build hello --execute # => "Hello, world!"

# build the module, copy the resulting binary, and execute the binary
neut build hello --install ./bin
./bin/hello #=> "Hello, world!"
```

### `--execute`

If you pass `--execute` to `neut build`, the resulting binary is executed after the build.

Any extra positional arguments are forwarded to the executable:

```sh
neut build hello --execute Alice
```

### `--install DIR`

If you pass `--install DIR` to `neut build`, the resulting binaries are copied to the specified directory.

### `--skip-link`

By default, `neut build` builds all the source files into object files and then links them all to create an executable. You can pass `--skip-link` to `neut build` to skip the last linking phase.

### `--emit`

By default, `neut build` emits object files.

You can control the emitted artifacts by passing a comma-separated list to `--emit`:

- `--emit object` emits object files
- `--emit llvm` emits LLVM IR
- `--emit object,llvm` emits both

If `--emit` does not include `object`, you must also pass `--skip-link`.

## `neut describe`

`neut describe TARGET` writes a description of `TARGET` to stdout, without building it:

```sh
neut describe hello
#=> {
#     module-root "/path/to/app/",
#     executable "/path/to/app/cache/build/(..)/executable/hello",
#     input [
#       "/path/to/app/module.ens",
#       "/path/to/app/source/hello.nt",
#       "/path/to/app/source/lib.nt",
#     ],
#     foreign [
#       {
#         digest "(..)",
#         directory "/path/to/app/cache/dependency/(..)/cache/build/(..)/foreign/",
#         output [
#           "foreign.o",
#         ],
#         link [
#           "foreign.o",
#         ],
#       },
#       {
#         directory "/path/to/app/cache/build/(..)/foreign/",
#         output [],
#         link [],
#       },
#     ],
#   }
```

The description has the following keys:

| Key           | Value                                                               |
| ------------- | ------------------------------------------------------------------- |
| `module-root` | the root directory of the current module                            |
| `executable`  | the path at which `neut build TARGET` places the executable         |
| `input`       | the files in the current module that `neut build TARGET` depends on |
| `foreign`     | foreign build information for each module used by `TARGET`          |

The `input` holds the following files:

- `module.ens`
- sources reached from the entry point of `TARGET`, including missing sources and sources with parse errors
- [static files](./modules.md#static-file)
- the `input` of [`foreign`](./modules.md#foreign); a directory is listed along with everything under it

Each entry in `foreign` describes a module, with dependencies listed first:

| Field       | Value                                                |
| ----------- | ---------------------------------------------------- |
| `digest`    | the module's digest; omitted for the current module  |
| `directory` | the module's foreign directory                       |
| `output`    | the module's [`foreign.output`](./modules.md#output) |
| `link`      | the module's [`foreign.link`](./modules.md#link)     |

Paths in `output` and `link` are relative to `directory`. All other paths are absolute. Directory paths end with `/`.

Output paths depend on `module.ens`. The files need not exist.

If source traversal fails (e.g. an `import` is malformed), `input` contains the files reached so far and `foreign` is empty. The command reports the error to stderr and exits with a nonzero status.

## `neut check`

`neut check` type-checks all the files in the current module. It also creates cache files for faster compilation.

`neut check` enforces [universal](./modules.md#universal), walking every file in the module.

### `--full`

If you pass `--full` to `neut check`, the caches of all dependencies are refreshed as well.

### `--target TARGET`

`neut check` doesn't take a target, so it checks under the platform of `zen`. If you pass `--target TARGET`, it checks under the platform of `TARGET` instead.

The platform decides which branch of a [conditional import](./statements.md#import) is taken.

`--target TARGET` also reports a [`require`](./statements.md#require) that the platform of `TARGET` doesn't provide, over the files that `TARGET` reaches, as `neut build TARGET` would.

## `neut clean`

`neut clean` removes generated build files and unused dependencies.

For each [target platform](./modules.md#platform), it removes the directory for the current compiler version.

```text
(cache-directory)/build/(target-platform)/compiler-(version)/
```

With compiler version `0.8.0`, this includes paths like these.

```text
cache/build/arm64-darwin/compiler-0.8.0/
cache/build/wasm32-wasip1/compiler-0.8.0/
```

`neut clean` also removes unused dependencies from the current module's cache. Here, a dependency is treated as used if it is reachable from the current module by following dependency declarations.

## `neut archive`

`neut archive [NAME]` creates a module tarball that can be used by `neut get`.

### Notes on Versions

If specified, `NAME` must be a dot-separated sequence of non-negative integers. Each component is written without leading zeros, and at least one component must be non-zero.

For example, the following are valid versions:

- `1.0`
- `0.1.0`
- `2.1.3`
- `0.0.0.3`

If you omit `NAME`, `neut archive` automatically selects the next version number by incrementing the newest existing archive. If no archive exists yet, it starts from `0.1.0`.

`neut archive NAME` searches the archive directory for all compatible versions older than `NAME`.

Two versions are compatible if they have the same number of leading zero components and the same first non-zero component. The remaining components are compared lexicographically to determine which version is older.

For example, suppose the archive directory contains the following files:

- `1.0.tar.zst`
- `1.1.tar.zst`
- `2.0.tar.zst`
- `2.1.tar.zst`

In this case, the command `neut archive 2.2` searches the `archive` directory and finds `2.0` and `2.1` as the older compatible versions of `2.2`.

This command then does the following:

1. Computes all the digests of these older compatible tarballs
2. Creates a new `module.ens` that contains the list of the older digests
3. Packs the ens file and the other required files to create a tarball `2.2.tar.zst`

The digest information inside `module.ens` of `2.2.tar.zst` should look as follows:

```ens
{
  target {..},
  dependency {..},
  antecedent [
    "Bp8RulJ-XGTL9Eovre0yQupJpeS3lGNk8Q6QQYua7ag", // ← digest of 2.0.tar.zst
    "zptXghmyD5druBl8kx2Qrei6O6fDsKCA7z2KoHp1aqA", // ← digest of 2.1.tar.zst
  ],
}
```

This information is then used when resolving dependencies.

You can extract a resulting tarball to see that `antecedent` information is indeed there.

### Using the Newest Compatible Version

Consider the following dependency relation:

- Module `A` depends on `B` and `C`.
- Module `B` depends on `D (version 1.1)`.
- Module `C` depends on `D (version 1.2)`.

```text
A ──> B ──> D (1.1)
│
└───> C ──> D (1.2)
```

Thanks to the `antecedent` information inside `D (1.2)`, the compiler can detect that `D (1.2)` is a newer compatible version of `D (1.1)`. The compiler utilizes this knowledge to rewrite the above relation into:

```text
A ──> B ──┐
│         │
└───> C ──┴──> D (1.2)
```

The compiler uses this procedure to select the newest compatible modules in the dependency relation.

<div class="info-block">

This rewriting won't work if the minor "compatible" version `D (1.2)` isn't compatible with `D (1.1)`. This incompatibility is a bug in the library `D (1.2)` and should be fixed by the module author.

</div>

### Utilizing the Compatibility Relation

Suppose the following:

1. Serious bugs were discovered in `D (1.1)` and `D (1.2)`.
2. The author of `D` released a bug-fix version `D (1.3)`.
3. The authors of `B` and `C` have not yet updated their dependencies.

In this case, we do not have to wait for the authors of `B` and `C` to update their dependencies. We can simply add `D (1.3)` to our module's dependencies:

```text
A ──> B ──┐
│         │
├───> C ──┴──> D (1.2)
│
└────────────> D (1.3)
```

Then, the compiler automatically rewrites the above relation into:

```text
A ──> B ───┐
│          │
├───> C ───┤
│          │
└──────────┴──> D (1.3)
```

So we can adopt the fixed version immediately.

## `neut create`

`neut create NAME` creates a directory `./NAME/` and adds files there to start a new project.

You can also specify `--target TARGET_NAME` to choose the initial target name. By default, the initial target name is the same as the module name.

## `neut get`

`neut get ALIAS URL` fetches the external module archive specified by `URL` and adds it to the current module under the name `ALIAS`.

```sh
neut get some-name https://github.com/USER_NAME/REPO_NAME/raw/main/archive/0.1.tar.zst
```

Here, the `URL` must be the URL of an archive that was created by `neut archive`.

When installing a dependency, Neut sets the modification time of every file and directory in the extracted tree to the Unix epoch.

After executing `neut get`, the new dependency information is saved to `module.ens`:

```ens
{
  target {
    // ..
  },
  dependency {
    // ..
    // ↓ something like this is added automatically
    some-name {
      digest "xNmQu6It81lGBy1sKvk5_jE4Qt8w8KgkVgGj0RBbbrk",
      mirror [
        "https://github.com/USER_NAME/REPO_NAME/raw/main/archive/0.1.tar.zst",
      ],
    },
    // ..
  },
}
```

Then, the compiler type-checks all the related modules, including the fetched module.

The `digest` is the base64url-encoded checksum of the tarball.

The `mirror` is a list of URLs that can be used to obtain the tarball.

<div class="info-block">

Modules in Neut are distinguished by their digests (checksums).

</div>

`neut get` can be used to "update" dependencies. Suppose you specify an existing `ALIAS` when running `neut get ALIAS URL`. In this case, if the digest of the new tarball isn't the same as the existing one, the existing dependency in the ens file is replaced by the newer one. If the digest is the same as the existing one, the `URL` is added to the list `mirror`.

You can remove a dependency in the ens file to "remove" the module from your module.

You can import dependencies from source files. See the notes on `import` in [Statements](./statements.md#import) for information on how to use definitions in external dependencies.

## `neut format`

`neut format [INPUT ...]` formats source files and ens files:

```sh
neut format path/to/file.nt path/to/dir/
```

Each `INPUT` can be a file or a directory.

By default, `neut format` just checks whether the given files are already formatted. If some files aren't, their paths are printed and the command exits with a nonzero status.

Formatting a source file also removes an item of `import {..}` that an enabled [`preset`](./modules.md#preset) already provides, since the name is available without it. An item that is given an alias with `as` is kept, and an `import {..}` left with no items at all is removed.

### `--mode MODE`

`--mode` / `-m` controls what `neut format` does with the formatting result. `MODE` must be one of the following:

- `check` checks if the given files are formatted. If some files aren't, their paths are printed and the command exits with a nonzero status.
- `stdout` prints the formatted result to stdout.
- `write` performs an in-place update.

The default value of `--mode` is `check`.

### `--stdin FILEPATH`

`--stdin FILEPATH` reads the content to format from stdin instead of `FILEPATH` itself. `FILEPATH` still decides the file type (`.nt` or `.ens`) and is the path that `check` reports; `write` prints the result to stdout instead of updating it.

### `--minimize-imports`

When the option `--minimize-imports` is set, `neut format` removes all the unused items in `import {..}` of the given source files.

## `neut zen`

`neut zen path/to/source/file.nt` builds and executes the specified file as if it were an entry point.

The subcommand `zen` treats the function `zen` inside the given file as its entry point (that is, `main`).

Thus, the type of the function `zen` must be `() -> unit`:

```neut
define zen() -> unit {
  print("hello, world!\n");
}
```

This command is intended for rapid prototyping.

Trailing positional arguments are forwarded to the generated executable, just as with `neut build --execute`.

Please see [Rapid Prototyping](./rapid-prototyping.md) for an example of `neut zen` in action.

### Zen Experience

Suppose that you created a new function deep inside your module.

You can create a test function for it and check its behavior, or modify the main function to call it, but either approach can be cumbersome.

In such cases, `zen` lets you iterate quickly. Suppose that a file `some-file.nt` contains a function `foo` defined as follows:

```neut
define foo(x: int) -> int {
  do-complex-calculation(x)
}
```

The behavior of `foo` can be inspected rapidly by defining a function named `zen` in the file:

```neut
define zen() -> unit {
  print-int(foo(10));
}
```

Then, execute the following command:

```sh
neut zen path/to/some-file.nt # => (the result of `foo(10)` is printed)
```

This can be done even if `some-file.nt` isn't an entry point of the module. You can think of functions named `zen` as alternative `main`s.

## `neut lsp`

`neut lsp` starts the LSP server. The LSP server has features like linting, jump to definition, etc. More specifically, the LSP server supports the following LSP capabilities:

- `textDocument/didOpen` (lint on open)
- `textDocument/didSave` (lint on save)
- `textDocument/completion` (complete)
- `textDocument/definition` (jump to definition)
- `textDocument/documentHighlight` (highlight symbols)
- `textDocument/references` (find references)
- `textDocument/formatting` (format)
- `textDocument/hover` (show the type of a symbol)
- `textDocument/codeAction` (code actions such as minimizing imports)
- `workspace/executeCommand` (execute code actions)

For more information, please see [LSP Showcase](./lsp-showcase.md) and [Editor Setup](./editor-setup.md).

## `neut version`

`neut version` prints the version of the compiler.

### Example

```sh
neut version
#=> X.Y.Z
```

## Common Notes

### Subcommands and Modules

Most `neut` subcommands must be executed inside a module. Otherwise, the command emits an error such as:

```sh
neut build foo
#=> Error: Could not find a module file (Context: /Users/foo/Desktop)
```

Only the following subcommands can be used outside a module:

- `neut create`
- `neut version`

### Shared Command-Line Options

Most subcommands share the following command-line options:

- `--no-color` can be used to turn off ANSI colors
- `--report MODE` sets report mode (`none`, `plain`, `fancy`, or `trace=ITEMS`)
- `--local-archives FILE` sets where to look for the tarballs of dependencies before downloading them

`--report` decides what a command says about its own progress, which it writes to standard error:

- `none` says nothing
- `plain` prints one line per phase
- `fancy` draws a progress bar that redraws in place
- `trace=ITEMS` prints the selected intermediate representations, as described below

Without `--report`, a command uses `fancy` when both of its streams are an ANSI-capable terminal, and `plain` otherwise. Errors and warnings are printed whatever the mode is.

### `--local-archives FILE`

`FILE` is an ens file that lists directories and tarballs:

```ens
[
  "../some-module/archive/",
  "../downloads/0.3.1.tar.zst",
]
```

When a dependency must be installed, the compiler first looks for a tarball with the same digest among them. If one is found, the compiler uses it instead of downloading the tarball from the mirrors.

Relative paths are resolved from the directory of `FILE`. An entry that ends with `/` is a directory, and contributes the files ending with `.tar.zst` directly under it.

Since tarballs are found by their digests, this option doesn't change the result of a command.

### `--report trace=ITEMS`

You can trace selected definitions using `--report trace=ITEMS`:

```sh
# print terms for `myfile` in source/myfile.nt
neut build app --report trace=this::myfile,@term

# print terms for `read` and `write` in source/parser.nt
neut build app --report trace=this::parser::read,this::parser::write,@term

# print low-level code and LLVM IR for `encode` in source/codec.nt
neut build app --report trace=this::codec::encode,@lowcomp,@llvm

# print polarized terms for `map` in the `core` dependency
neut build app --report trace=core::list::map,@comp

# print terms before elaboration for `validate` in source/checker.nt
neut check --report trace=this::checker::validate,@preterm
```

Each locator item selects a module, source, or body prefix; list multiple locator items to select multiple prefixes.

The available intermediate representations are:

- `@preterm`: terms before elaboration
- `@term`: terms
- `@precomp`: polarized terms before optimization
- `@comp`: polarized terms
- `@lowcomp`: low-level code
- `@llvm`: LLVM IR

You can also specify `@activity` to print compiler activity logs.

Selecting an intermediate representation bypasses source caches.
