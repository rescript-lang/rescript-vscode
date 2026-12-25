// Run npm run bundle first. With two built scratch projects and no running
// watchers, run: node server/test/build-layout.cjs /path/to/12.3.1 /path/to/flat-v13
// Each project needs rescript.json and src/Main.res (e.g. let value = 42).
const assert = require("node:assert/strict");
const { fork } = require("node:child_process");
const fs = require("node:fs");
const path = require("node:path");
const { pathToFileURL } = require("node:url");
const { setTimeout: delay } = require("node:timers/promises");

const uri = (file) => pathToFileURL(file).href;
const configuration = {
  askToStartBuild: false,
  logLevel: "info",
  cache: { projectConfig: { enable: false } },
};

async function checkWatcher(root, lockPath) {
  const lock = path.join(root, lockPath);
  assert.ok(!fs.existsSync(lock), `Start with no watch lock: ${lock}`);
  const server = fork(path.join(__dirname, "../out/cli.js"), ["--node-ipc"], {
    cwd: root,
    silent: true,
  });
  let output = "";
  let watcherStarts = 0;
  server.stdout.on("data", (chunk) => (output += chunk));
  server.stderr.on("data", (chunk) => (output += chunk));
  const responses = new Map();
  const send = (msg) => server.send({ jsonrpc: "2.0", ...msg });
  server.on("message", (msg) => {
    if (
      msg.method === "window/logMessage" &&
      msg.params.message.startsWith("Running build watcher:")
    ) {
      watcherStarts++;
    }
    if (msg.id === undefined) return;
    if (msg.method) {
      send({
        id: msg.id,
        result:
          msg.method === "workspace/configuration" ? [configuration] : null,
      });
    } else {
      responses.set(msg.id, msg);
    }
  });

  async function until(predicate, what) {
    for (let i = 0; i < 250; i++) {
      if (predicate()) return;
      if (server.exitCode !== null || server.signalCode !== null) break;
      await delay(40);
    }
    assert.fail(`${what}\n${output}`);
  }

  let counter = 0;
  async function request(method, params) {
    const id = ++counter;
    send({ id, method, params });
    await until(() => responses.has(id), `No response to ${method}`);
    const response = responses.get(id);
    assert.ok(!response.error, JSON.stringify(response.error));
    return response.result;
  }

  try {
    await request("initialize", {
      rootUri: uri(root),
      workspaceFolders: [{ uri: uri(root), name: path.basename(root) }],
      capabilities: {},
      initializationOptions: { extensionConfiguration: configuration },
    });
    send({ method: "initialized", params: {} });
    const file = path.join(root, "src/Main.res");
    assert.ok(fs.existsSync(file), `Missing fixture source: ${file}`);
    const start = () => request("rescript/startBuild", { uri: uri(file) });
    const results = await Promise.all([start(), start()]);
    assert.ok(results.every((result) => result.success));
    await until(() => fs.existsSync(lock), `Watcher did not create ${lock}`);
    await request("shutdown", null);
    send({ method: "exit" });
    await until(() => server.exitCode === 0, "Server did not exit cleanly");
    assert.equal(watcherStarts, 1, `Started multiple watchers: ${lockPath}`);
    assert.ok(!fs.existsSync(lock), `Watcher left a stale lock: ${lock}`);
    console.log(`Passed concurrent watcher startup and shutdown: ${lockPath}`);
  } finally {
    if (server.connected) {
      send({ id: ++counter, method: "shutdown", params: null });
      await delay(200);
      if (server.connected) send({ method: "exit" });
      await delay(200);
    }
    if (server.exitCode === null && server.signalCode === null) server.kill();
  }
}

async function main() {
  const [legacy, flat] = process.argv.slice(2);
  assert.ok(
    legacy && flat,
    "Pass a built v12 project and a built flat v13 project",
  );
  await checkWatcher(path.resolve(legacy), "lib/watch.lock");
  await checkWatcher(path.resolve(flat), "lib/rescript/watch.lock");
}

main().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
