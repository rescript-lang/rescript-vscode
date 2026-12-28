// Opt-in: RESCRIPT_CONFIG_TEST_ROOT=/path/to/fixtures npm test -- --config .vscode-test.config-schema.mjs
// Fixtures contain v12 (rescript@12.3.1), v13 (rescript@13.0.0-alpha.8) and
// missing (no compiler); the test creates their config documents.
import { defineConfig } from "@vscode/test-cli";
import * as fs from "node:fs";
import * as path from "node:path";

const root = path.resolve(process.env.RESCRIPT_CONFIG_TEST_ROOT);
const workspace = path.join(root, "schema.code-workspace");
fs.writeFileSync(
  workspace,
  JSON.stringify({
    folders: ["v12", "v13", "missing"].map((path) => ({ path })),
  }),
);
export default defineConfig({
  label: "config-schema",
  files: "out/client/src/test/suite/configSchema.test.js",
  version: "stable",
  extensionDevelopmentPath: path.resolve(import.meta.dirname, ".."),
  workspaceFolder: workspace,
  mocha: { ui: "tdd", timeout: 60000 },
  launchArgs: ["--disable-extensions"],
});
