// Run after npm run compile: node --test client/out/client/src/test/configSchema.test.js
// RESCRIPT_CONFIG_TEST_ROOT points to fixture folders v12, v13 and missing.
import * as assert from "node:assert/strict";
import * as fs from "node:fs/promises";
import * as path from "node:path";
import { test } from "node:test";
import { pathToFileURL } from "node:url";
import { TextDocument } from "vscode-json-languageservice";
import { configDocument, webSchemaUrl } from "../configSchema";

const root = process.env.RESCRIPT_CONFIG_TEST_ROOT;
const config = (project: string, name = "rescript.json") =>
  path.resolve(root!, project, name);
const document = (file: string, text: string) =>
  TextDocument.create(pathToFileURL(file).href, "json", 1, text);
const failDownload = async () => {
  throw new Error("must not download a schema for an installed compiler");
};
const partial = '{"name":"test","sources":["src"],\n  \n}';

async function labels(project: string, fileName?: string) {
  const file = config(project, fileName);
  const data = await configDocument(
    file,
    document(file, partial),
    [],
    null,
    failDownload,
  );
  assert.ok(data);
  return (
    await data.service.doComplete(
      data.text,
      { line: 1, character: 2 },
      data.parsed,
    )
  ).items.map((item) => item.label);
}

test(
  "installed compiler schemas are isolated, including legacy config and hoisted installs",
  { skip: !root },
  async () => {
    const v12 = await labels("v12", "bsconfig.json");
    const v13 = await labels("v13");
    assert.ok(v12.includes("ignored-dirs"));
    assert.ok(!v12.includes("features"));
    assert.ok(v13.includes("features"));
    assert.ok(!v13.includes("ignored-dirs"));
    // Re-resolve the nearest enclosing installation for nested packages.
    assert.ok((await labels("v13/packages/app")).includes("features"));
    assert.deepEqual(await labels("v12", "bsconfig.json"), v12);
    const file = config("v13");
    const invalid =
      '{"name":"test","sources":["src"],"package-specs":{"module":"es6"}}';
    const data = await configDocument(
      file,
      document(file, invalid),
      [],
      null,
      failDownload,
    );
    const errors = await data.service.doValidation(
      data.text,
      data.service.newJSONDocument(data.parsed.root),
    );
    assert.ok(
      errors.some((d) => String(d.message).includes("esmodule")),
      JSON.stringify(errors),
    );
    const h = await data.service.doHover(
      data.text,
      { line: 0, character: 45 },
      data.parsed,
    );
    assert.ok(h, "schema hover missing");
  },
);

test(
  "the web schema is only used without an installed compiler",
  { skip: !root },
  async () => {
    const file = config("missing");
    let requests = 0;
    // A real downloaded public schema is passed by the test setup.
    const download = async () => {
      requests++;
      return fs.readFile(path.join(root!, "web-schema.json"), "utf8");
    };
    const data = await configDocument(
      file,
      document(file, partial),
      [],
      null,
      download,
    );
    assert.ok(data);
    assert.deepEqual(
      data.service.getLanguageStatus(data.text, data.parsed).schemas,
      [webSchemaUrl],
    );
    assert.equal(requests, 1);
    const broken = config("broken");
    await fs.mkdir(path.join(path.dirname(broken), "node_modules/rescript"), {
      recursive: true,
    });
    assert.equal(
      await configDocument(
        broken,
        document(broken, partial),
        [],
        null,
        download,
      ),
      undefined,
    );
    assert.equal(requests, 1);
  },
);

test(
  "explicit and configured schemas belong to the built-in JSON service; no duplicate syntax diagnostics",
  { skip: !root },
  async () => {
    const file = config("v13");
    assert.equal(
      await configDocument(
        file,
        document(file, '{"$schema":"./custom.json"}'),
        [],
        null,
        failDownload,
      ),
      undefined,
    );
    assert.equal(
      await configDocument(
        file,
        document(file, partial),
        [{ uri: "file:///custom.json", fileMatch: ["rescript.json"] }],
        null,
        failDownload,
      ),
      undefined,
    );
    const malformed = '{"name":"test","sources":["src"],,}';
    const data = await configDocument(
      file,
      document(file, malformed),
      [],
      null,
      failDownload,
    );
    const schemaOnly = await data.service.doValidation(
      data.text,
      data.service.newJSONDocument(data.parsed.root),
    );
    assert.equal(schemaOnly.length, 0, JSON.stringify(schemaOnly));
    assert.ok(
      (await data.service.doValidation(data.text, data.parsed)).length > 0,
    );
  },
);
