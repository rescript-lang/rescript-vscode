import * as assert from "node:assert/strict";
import * as fs from "node:fs/promises";
import * as path from "node:path";
import * as vscode from "vscode";

const partial = '{"name":"test","sources":["src"],\n  \n}';
const config = (folder: string, name = "rescript.json") =>
  path.join(
    vscode.workspace.workspaceFolders.find(
      (candidate) => candidate.name === folder,
    ).uri.fsPath,
    name,
  );
async function open(file: string, content: string) {
  await fs.writeFile(file, content);
  return vscode.workspace.openTextDocument(file);
}
async function until(predicate: () => boolean, message: string) {
  for (let i = 0; i < 200; i++) {
    if (predicate()) return;
    await new Promise((resolve) => setTimeout(resolve, 50));
  }
  assert.fail(message);
}
async function completion(
  document: vscode.TextDocument,
  position = new vscode.Position(1, 2),
) {
  const result = await vscode.commands.executeCommand<vscode.CompletionList>(
    "vscode.executeCompletionItemProvider",
    document.uri,
    position,
  );
  return result.items.map((item) =>
    typeof item.label === "string" ? item.label : item.label.label,
  );
}

suite("Config schema in VS Code", () => {
  test("each config gets its own installed version even when another root is active", async () => {
    const v12 = await open(config("v12", "bsconfig.json"), partial);
    const v13 = await open(config("v13"), partial);
    await vscode.window.showTextDocument(v12);
    await until(
      () =>
        vscode.extensions.getExtension("chenglou92.rescript-vscode").isActive,
      "extension did not activate for JSON",
    );
    // isActive can be true even when activation has failed.
    await vscode.extensions
      .getExtension("chenglou92.rescript-vscode")
      .activate();
    const old = await completion(v12);
    const next = await completion(v13);
    assert.ok(old.includes("ignored-dirs"), JSON.stringify(old));
    assert.ok(!old.includes("features"));
    assert.ok(next.includes("features"), JSON.stringify(next));
    assert.ok(!next.includes("ignored-dirs"));
    assert.equal(next.filter((label) => label === "features").length, 1);
    // JSON's own provider may finish activating between these requests and
    // add its generic $schema suggestion. The compiler-specific keys must
    // remain identical regardless of which root was queried last.
    const compilerKeys = (labels: string[]) =>
      labels.filter((label) => label !== "$schema");
    assert.deepEqual(compilerKeys(await completion(v12)), compilerKeys(old));
  });

  test("an installed schema validates values and leaves JSON syntax diagnostics to VS Code", async () => {
    const file = config("v13", "bsconfig.json");
    const document = await open(
      file,
      '{"name":"test","sources":["src"],"package-specs":{"module":"es6"}}',
    );
    await vscode.window.showTextDocument(document);
    const diagnostics = () => vscode.languages.getDiagnostics(document.uri);
    await until(
      () =>
        diagnostics().some(
          (d) =>
            d.source === "ReScript configuration" &&
            d.message.includes("esmodule"),
        ),
      "v13 schema diagnostic missing",
    );
    assert.equal(
      diagnostics().filter((d) => d.message.includes("esmodule")).length,
      1,
    );
    const hover = await vscode.commands.executeCommand<vscode.Hover[]>(
      "vscode.executeHoverProvider",
      document.uri,
      new vscode.Position(0, 45),
    );
    assert.ok(hover.length, "schema hover missing");
    const editor = vscode.window.activeTextEditor;
    await editor.edit((edit) =>
      edit.replace(
        new vscode.Range(
          new vscode.Position(0, 0),
          document.positionAt(document.getText().length),
        ),
        '{"name":"test","sources":["src"],,}',
      ),
    );
    await until(
      () =>
        diagnostics().length > 0 &&
        diagnostics().every((d) => d.source !== "ReScript configuration"),
      "duplicate or missing syntax diagnostic",
    );
  });

  test("explicit $schema takes precedence and an absent compiler uses the web schema", async () => {
    const missing = await open(config("missing"), partial);
    await vscode.window.showTextDocument(missing);
    const web = await completion(missing);
    assert.ok(web.includes("features"), JSON.stringify(web));
    await fs.writeFile(
      config("v12", "custom-schema.json"),
      JSON.stringify({
        type: "object",
        properties: { onlyCustom: { type: "boolean" } },
      }),
    );
    const override = await open(
      config("v12"),
      '{"$schema":"./custom-schema.json",\n  \n}',
    );
    await vscode.window.showTextDocument(override);
    const custom = await completion(override);
    assert.ok(custom.includes("onlyCustom"), JSON.stringify(custom));
    assert.ok(!custom.includes("ignored-dirs"));
  });
});
