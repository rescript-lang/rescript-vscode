const assert = require("node:assert/strict");
const { fork, spawnSync } = require("node:child_process");
const fs = require("node:fs");
const os = require("node:os");
const path = require("node:path");
const { pathToFileURL } = require("node:url");
const { setTimeout: delay } = require("node:timers/promises");
const { createHash } = require("node:crypto");
const {
  createMessageConnection,
  IPCMessageReader,
  IPCMessageWriter,
} = require("vscode-jsonrpc/node");

// After npm run bundle-server, pass a project with an installed v13 compiler
// supporting module variants and physical scratch-CMT analysis.
async function main() {
  const root = fs.mkdtempSync(path.join(os.tmpdir(), "variant-editor-"));
  const file = (name) => path.join(root, name);
  const uri = (name) => pathToFileURL(file(name)).href;
  const put = (name, value) => fs.writeFileSync(file(name), value);
  const read = (name) => fs.readFileSync(file(name), "utf8");
  const exists = (name) => fs.existsSync(file(name));
  const real = "lib/rescript/",
    scratch = real + "incremental/";
  const cmt = (label) => "__variants/" + label + "/Shared.cmt";
  const ios = "src/Shared.ios.res",
    android = "src/Shared.android.res",
    fallback = "src/Shared.res",
    intf = "src/Shared.resi",
    ordinary = "src/Consumer.res";
  const body = (name, value) =>
    `let answer = n => {\n  let ${name} = n + ${value}\n  ${name}\n}\n`;
  const unsaved =
    'let answer = n => {\n  let onlyUnsavedIos = "fresh"\n  n + String.length(onlyUnsavedIos)\n}\n';
  const tracked = [
    ios,
    android,
    fallback,
    intf,
    ordinary,
    "src/Shared.ios.mjs",
    "src/Shared.android.mjs",
    "src/Shared.mjs",
    "src/Consumer.mjs",
    ...[
      "Shared.cmi",
      "Shared.cmj",
      "Shared.cmti",
      "Consumer.cmi",
      "Consumer.cmj",
      "Consumer.cmt",
    ].map((f) => real + f),
    ...["v-ios", "v-android", "default"].flatMap((label) => [
      real + cmt(label),
      real + cmt(label).replace(/\.cmt$/, ".cmj"),
    ]),
  ];
  const snapshot = () =>
    Object.fromEntries(
      tracked.map((name) => [
        name,
        {
          hash: createHash("sha256")
            .update(fs.readFileSync(file(name)))
            .digest("hex"),
          mtime: fs.statSync(file(name), { bigint: true }).mtimeNs,
        },
      ]),
    );
  function run(bin, args, env = {}) {
    const result = spawnSync(bin, args, {
      cwd: root,
      env: { ...process.env, ...env },
      encoding: "utf8",
      timeout: 30000,
    });
    assert.equal(result.status, 0, result.stdout + result.stderr);
    return result.stdout;
  }
  async function until(predicate, message) {
    for (let i = 0; i < 250; i++) {
      if (predicate()) return;
      await delay(40);
    }
    assert.fail(message);
  }
  let server, connection;
  try {
    fs.symlinkSync(
      path.resolve(process.argv[2], "node_modules"),
      file("node_modules"),
      process.platform === "win32" ? "junction" : "dir",
    );
    fs.mkdirSync(file("src"));
    put(
      "package.json",
      '{"name":"variant-editor-test","version":"0.0.1","type":"module"}',
    );
    put(
      "rescript.json",
      JSON.stringify({
        name: "variant-editor-test",
        sources: ["src"],
        "module-variants": ["ios", "android"],
        "package-specs": { module: "esmodule", "in-source": true },
        suffix: ".mjs",
      }),
    );
    put(intf, "let answer: int => int\n");
    put(ios, body("onlyIos", 1));
    put(android, body("onlyAndroid", 2));
    put(fallback, body("onlyDefault", 3));
    put(
      ordinary,
      "let result = Shared.answer(41)\nlet localConsumer = 9\nlet ordinary = localConsumer\n",
    );
    const bins = require(file("node_modules/rescript/cli/common/bins.cjs"));
    const build = () => run(bins.rescript_exe, ["build"]);
    build();
    const baseline = snapshot();
    server = fork(path.join(__dirname, "../out/cli.js"), ["--node-ipc"], {
      cwd: root,
      silent: true,
    });
    connection = createMessageConnection(
      new IPCMessageReader(server),
      new IPCMessageWriter(server),
    );
    const configuration = {
      askToStartBuild: false,
      incrementalTypechecking: { enable: true, acrossFiles: false },
      cache: { projectConfig: { enable: false } },
    };
    const diagnostics = new Map();
    let watcher = false;
    connection.onRequest("workspace/configuration", () => [configuration]);
    connection.onRequest("client/registerCapability", (params) => {
      watcher = JSON.stringify(params).includes("__variants/*/*.cmt");
      return null;
    });
    connection.onNotification("textDocument/publishDiagnostics", (params) =>
      diagnostics.set(params.uri, params.diagnostics),
    );
    connection.listen();
    await connection.sendRequest("initialize", {
      rootUri: uri(""),
      workspaceFolders: [{ uri: uri(""), name: "scratch" }],
      capabilities: {},
      initializationOptions: { extensionConfiguration: configuration },
    });
    connection.sendNotification("initialized", {});
    await until(() => watcher, "Missing saved private CMT watcher");
    async function change(name, method, params) {
      diagnostics.delete(uri(name));
      connection.sendNotification(method, params);
      await until(
        () => diagnostics.has(uri(name)),
        "Missing diagnostics: " + name,
      );
      assert.deepEqual(diagnostics.get(uri(name)), []);
    }
    const open = (name) =>
      change(name, "textDocument/didOpen", {
        textDocument: {
          uri: uri(name),
          languageId: "rescript",
          version: 1,
          text: read(name),
        },
      });
    const edit = (name, text) =>
      change(name, "textDocument/didChange", {
        textDocument: { uri: uri(name), version: 2 },
        contentChanges: [{ text }],
      });
    const close = (name) =>
      connection.sendNotification("textDocument/didClose", {
        textDocument: { uri: uri(name) },
      });
    const request = (method, name, line, character) =>
      connection.sendRequest("textDocument/" + method, {
        textDocument: { uri: uri(name) },
        position: { line, character },
      });
    const dump = (label) =>
      run(bins.rescript_editor_analysis_exe, [
        "cmt",
        file("rescript.json"),
        file(scratch + cmt(label)),
      ]);

    await open(ios);
    await edit(ios, unsaved);
    await open(android);
    await edit(android, body("onlyUnsavedAndroid", 100));
    await open(fallback);
    await open(intf);
    await open(ordinary);
    await edit(
      ordinary,
      "let result = Shared.answer(41)\nlet onlyUnsavedOrdinary = 100\nlet ordinary = onlyUnsavedOrdinary\n",
    );
    assert.deepEqual(
      snapshot(),
      baseline,
      "Unsaved edit touched real build artifacts",
    );
    assert.match(dump("v-ios"), /onlyUnsavedIos/);
    assert.doesNotMatch(dump("v-ios"), /onlyUnsavedAndroid/);
    assert.match(dump("v-android"), /onlyUnsavedAndroid/);
    assert.doesNotMatch(dump("v-android"), /onlyUnsavedIos/);
    assert.match(dump("default"), /onlyDefault/);
    assert.ok(exists(scratch + "Shared.cmti"));
    assert.match(
      (await request("hover", ordinary, 2, 22)).contents.value,
      /int/,
    );
    assert.ok(
      (await request("completion", ordinary, 2, 22)).some(
        (i) => i.label === "onlyUnsavedOrdinary" && i.detail === "int",
      ),
    );
    assert.match((await request("hover", ios, 2, 27)).contents.value, /string/);
    const definition = await request("definition", ios, 2, 27);
    assert.equal(definition.uri, uri(ios));
    assert.deepEqual(definition.range, {
      start: { line: 1, character: 6 },
      end: { line: 1, character: 20 },
    });
    const completion = await request("completion", ios, 2, 27);
    assert.ok(
      completion.some(
        (i) => i.label === "onlyUnsavedIos" && i.detail === "string",
      ),
    );
    assert.ok(!completion.some((i) => i.label === "onlyUnsavedAndroid"));

    // Save one body: its real private CMT invalidates only its scratch.
    put(ios, unsaved);
    assert.match(build(), /Compiled 1 module/);
    let saved = snapshot();
    const savedCmt = real + cmt("v-ios");
    // On a very fast build, the AST and CMT timestamps can be equal. The
    // build system conservatively retries that body before reporting a no-op.
    // Establish a stable saved baseline before the editor discard checks.
    if (
      fs.statSync(file(real + "Shared.ios.ast"), { bigint: true }).mtimeNs ===
      saved[savedCmt].mtime
    ) {
      const log = file("saved-retry.calls");
      const retry = run(bins.rescript_exe, ["build"], {
        RESCRIPT_COMPILER_CALL_LOG: log,
      });
      assert.match(retry, /Parsed 0 source files/);
      assert.match(retry, /Compiled 1 module/);
      const calls = read("saved-retry.calls")
        .trim()
        .split(/\r?\n/)
        .map((line) => {
          const [phase, , input] = line.split("\t");
          return phase + ":" + path.basename(input);
        });
      assert.deepEqual(calls, ["implementation:Shared.ios.ast"]);
      const retried = snapshot();
      for (const name of tracked) {
        if (name === savedCmt)
          assert.equal(retried[name].hash, saved[name].hash);
        else assert.deepEqual(retried[name], saved[name], name);
      }
      saved = retried;
      console.log(
        "Settled equal AST/CMT timestamp with one private body retry",
      );
    }
    assert.match(build(), /Compiled 0 modules/);
    assert.deepEqual(snapshot(), saved);
    for (const name of tracked.filter(
      (n) =>
        n !== ios &&
        n !== "src/Shared.ios.mjs" &&
        !n.includes("__variants/v-ios/"),
    ))
      assert.deepEqual(saved[name], baseline[name], name);
    assert.equal(
      run(process.execPath, [
        "--input-type=module",
        "-e",
        `import {answer} from ${JSON.stringify(uri("src/Shared.ios.mjs"))};console.log(answer(41))`,
      ]).trim(),
      "46",
    );
    connection.sendNotification("workspace/didChangeWatchedFiles", {
      changes: [{ uri: uri(real + cmt("v-ios")), type: 2 }],
    });
    await until(
      () => !exists(scratch + cmt("v-ios")),
      "Save did not invalidate iOS scratch",
    );
    assert.ok(exists(scratch + cmt("v-android")));
    assert.ok(exists(scratch + cmt("default")));
    close(ios);
    close(android);
    await until(
      () => !exists(scratch + cmt("v-android")),
      "Close did not clean Android scratch",
    );
    assert.ok(exists(scratch + cmt("default")));
    close(fallback);
    await until(
      () => !exists(scratch + cmt("default")),
      "Close did not clean fallback scratch",
    );
    assert.ok(exists(scratch + "Shared.cmti"));
    close(intf);
    close(ordinary);
    await until(
      () => !exists(scratch),
      "Discard did not clear scratch directory",
    );
    assert.match(build(), /Compiled 0 modules/);
    assert.deepEqual(snapshot(), saved);
    await connection.sendRequest("shutdown", null);
    connection.sendNotification("exit");
    await until(() => server.exitCode === 0, "Server exit");
    console.log("Module variant incremental output isolation passed");
  } finally {
    connection?.dispose();
    if (server?.exitCode === null) server.kill();
    fs.rmSync(root, { recursive: true, force: true });
  }
}
main().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
