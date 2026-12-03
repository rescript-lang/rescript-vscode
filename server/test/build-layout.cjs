// Run with two built fixtures (v12, then a compiler using lib/rescript).
// See server/test/README.md for fixture setup.
const assert = require("node:assert/strict");
const { fork } = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const { fileURLToPath, pathToFileURL } = require("node:url");

const wait = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
const uri = (file) => pathToFileURL(file).href;

async function smokeTest(root, flat) {
  const relative = flat ? "lib/rescript" : "lib/bs";
  const log = path.join(root, relative, ".compiler.log");
  const lock = path.join(
    root,
    flat ? "lib/rescript/watch.lock" : "lib/watch.lock",
  );
  const file = path.join(root, "src/nested/Main.res");
  const interfaceFile = file + "i";
  const document = { uri: uri(file) };
  const cleanSource = fs.readFileSync(file, "utf8");
  const badSource = cleanSource + '\nlet invalid: int = "wrong"\n';
  const configuration = {
    askToStartBuild: false,
    logLevel: "log",
    incrementalTypechecking: { enable: true },
    cache: { projectConfig: { enable: false } },
  };
  const server = fork(path.join(__dirname, "../out/cli.js"), ["--node-ipc"], {
    cwd: root,
    silent: true,
  });
  const messages = [];
  let output = "";
  server.stdout.on("data", (chunk) => (output += chunk));
  server.stderr.on("data", (chunk) => (output += chunk));
  const send = (payload) => server.send({ jsonrpc: "2.0", ...payload });
  server.on("message", (m) => {
    messages.push(m);
    if (m.method && m.id !== undefined) {
      send({
        id: m.id,
        result: m.method === "workspace/configuration" ? [configuration] : null,
      });
    }
  });
  async function until(predicate, description) {
    for (let i = 0; i < 250; i++) {
      const match = predicate();
      if (match) return match;
      if (server.exitCode !== null) break;
      await wait(40);
    }
    throw new Error(
      description +
        "\n" +
        output +
        "\n" +
        JSON.stringify(messages.slice(-20), null, 2),
    );
  }
  let counter = 0;
  async function request(method, params) {
    const id = ++counter;
    send({ id, method, params });
    const m = await until(
      () => messages.find((x) => x.id === id && !x.method),
      "No response for " + method,
    );
    assert.ok(!m.error, JSON.stringify(m.error));
    return m.result;
  }
  const notify = (method, params) => send({ method, params });
  const diagnostics = (from, hasError) =>
    messages
      .slice(from)
      .find(
        (m) =>
          m.method === "textDocument/publishDiagnostics" &&
          m.params.uri === document.uri &&
          (hasError
            ? m.params.diagnostics.some((d) => d.severity === 1)
            : m.params.diagnostics.length === 0),
      );

  try {
    assert.ok(fs.existsSync(log), "Fixture must be built before running");
    assert.ok(!fs.existsSync(interfaceFile), "Use a fixture with no Main.resi");
    await request("initialize", {
      processId: process.pid,
      rootUri: uri(root),
      workspaceFolders: [{ uri: uri(root), name: path.basename(root) }],
      capabilities: {},
      initializationOptions: { extensionConfiguration: configuration },
    });
    notify("initialized", {});
    const registration = await until(
      () => messages.find((m) => m.method === "client/registerCapability"),
      "Server never registered file watchers",
    );
    const patterns =
      registration.params.registrations[0].registerOptions.watchers.map(
        (watcher) => watcher.globPattern.pattern,
      );
    assert.ok(patterns.includes(relative + "/.compiler.log"));
    if (flat) assert.ok(patterns.includes("**/lib/rescript/.sourcedirs.json"));

    assert.equal(
      (await request("rescript/startBuild", document)).success,
      true,
    );
    await until(
      () => fs.existsSync(lock),
      "Build watcher did not create its lock",
    );

    notify("textDocument/didOpen", {
      textDocument: {
        ...document,
        languageId: "rescript",
        version: 1,
        text: cleanSource,
      },
    });
    const result = await request("textDocument/createInterface", document);
    assert.equal(result?.uri, uri(interfaceFile));
    assert.match(fs.readFileSync(interfaceFile, "utf8"), /let value: int/);
    fs.unlinkSync(interfaceFile);
    await until(
      () =>
        messages.find((m) =>
          m.params?.message?.includes("Recompiled Main.res"),
        ),
      "No incremental compile on open",
    );

    const definition = async (line, symbol) => {
      const character = cleanSource.split("\n")[line].lastIndexOf(symbol) + 1;
      const result = await request("textDocument/definition", {
        textDocument: document,
        position: { line, character },
      });
      return Array.isArray(result) ? result[0]?.uri : result?.uri;
    };
    assert.equal(
      await definition(0, "Helper.value"),
      uri(path.join(root, "src/nested/Helper.res")),
    );
    const stdlib = await definition(1, "length");
    assert.ok(stdlib, "Expected a stdlib definition");
    const stdlibPath = fileURLToPath(stdlib);
    assert.ok(fs.existsSync(stdlibPath), stdlibPath);
    assert.equal(
      path.dirname(stdlibPath),
      path.join(
        root,
        "node_modules/@rescript/runtime",
        flat ? "" : "lib/ocaml",
      ),
    );

    for (const [j, [prefix, expected]] of [
      ["Helper.va", "value"],
      ["String.len", "length"],
    ].entries()) {
      const row = `let smoke = ${prefix}`;
      const body = cleanSource.trimEnd() + "\n" + row;
      const line = body.split("\n").length - 1;
      notify("textDocument/didChange", {
        textDocument: { ...document, version: 2 + j },
        contentChanges: [{ text: body }],
      });
      const result = await request("textDocument/completion", {
        textDocument: document,
        position: { line, character: row.length },
      });
      const items = Array.isArray(result) ? result : (result?.items ?? []);
      const match = items.find((item) => item.label === expected);
      assert.ok(match, JSON.stringify(result));
      assert.equal(
        fs.readFileSync(file, "utf8"),
        cleanSource,
        "Original file was changed",
      );
      console.log(
        `Matched ${prefix} → ${match.label}: ${match.detail} (${relative})`,
      );
    }

    let start = messages.length;
    notify("textDocument/didChange", {
      textDocument: { ...document, version: 4 },
      contentChanges: [{ text: badSource }],
    });
    await until(
      () => diagnostics(start, true),
      "No diagnostic for an unsaved type error",
    );
    assert.ok(
      fs.existsSync(
        path.join(
          root,
          relative,
          flat ? "incremental" : "___incremental",
          "Main.res",
        ),
      ),
    );

    start = messages.length;
    notify("textDocument/didChange", {
      textDocument: { ...document, version: 5 },
      contentChanges: [{ text: cleanSource }],
    });
    await until(
      () => diagnostics(start, false),
      "Unsaved diagnostic did not clear",
    );

    start = messages.length;
    fs.writeFileSync(file, badSource);
    await until(
      () => /wrong/.test(fs.readFileSync(log, "utf8")),
      "Watch build did not report the saved type error",
    );
    notify("workspace/didChangeWatchedFiles", {
      changes: [{ uri: uri(log), type: 2 }],
    });
    await until(
      () => diagnostics(start, true),
      "No diagnostic from the new compiler log",
    );

    await request("shutdown", null);
    notify("exit");
    await until(() => server.exitCode === 0, "Server did not exit cleanly");
    if (flat) {
      await until(
        () => !fs.existsSync(lock),
        "Build watcher lock was not cleared on shutdown",
      );
    }
    console.log(
      `Passed ${relative}: watcher, interface, local and stdlib definitions, unsaved and saved diagnostics`,
    );
  } finally {
    if (server.exitCode === null) {
      send({ id: ++counter, method: "shutdown", params: null });
      await wait(100);
      notify("exit");
      await wait(100);
      if (server.exitCode === null) server.kill();
    }
    fs.writeFileSync(file, cleanSource);
    fs.rmSync(interfaceFile, { force: true });
  }
}

async function main() {
  const roots = process.argv.slice(2);
  assert.equal(
    roots.length,
    2,
    "Usage: node server/test/build-layout.cjs V12_FIXTURE V13_FIXTURE",
  );
  for (const [i, root] of roots.entries())
    await smokeTest(path.resolve(root), i === 1);
}

main().catch((e) => {
  console.error(e);
  process.exitCode = 1;
});
