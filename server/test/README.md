# Build-layout smoke test

This runs the bundled Node language server over the extension's IPC protocol.
It tests the watch command, nested namespaced .cmi lookup and interface
generation, go-to-definition and unsaved autocomplete for a local module and
the stdlib, and diagnostics
both before and after saving. It checks the LSP watcher registration and sends
the file-change notification that a client would normally deliver.

Build the extension with `npm run bundle`, then make two disposable fixtures
outside the checkout. Use Node 22 or later. Each fixture needs the following
files (do not create `Main.resi`):

`package.json`:

```json
{ "name": "test-layout", "private": true }
```

`rescript.json`:

```json
{
  "name": "test-layout",
  "namespace": true,
  "sources": [{ "dir": "src", "subdirs": true }],
  "package-specs": { "module": "esmodule", "in-source": true },
  "suffix": ".res.mjs"
}
```

`src/nested/Helper.res`:

```rescript
let value = 42
```

`src/nested/Main.res`:

```rescript
let value = Helper.value + 1
let length = String.length("abc")
```

Install `rescript@12.3.1` in the first fixture. In the second fixture, install a
compiler that creates `lib/rescript`; alpha.7 does not. When using a compiler
preview, install the matching compiler, platform and runtime packages from the
same preview. For example, on Linux x64 the [flat-layout compiler PR's
preview](https://github.com/rescript-lang/rescript/pull/9245#issuecomment-6678610457)
provides the following packages:

```sh
npm install https://pkg.pr.new/rescript@9245 \
  https://pkg.pr.new/@rescript/runtime@9245 \
  https://pkg.pr.new/@rescript/linux-x64@9245
```

Run `npx rescript build` in both fixtures, then from the extension checkout:

```sh
node server/test/build-layout.cjs /path/to/v12-fixture /path/to/v13-fixture
```

The test temporarily edits the fixture source and starts a watcher, so use
scratch projects and don't run other build commands in them concurrently.
