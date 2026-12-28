import * as fs from "fs/promises";
import * as path from "path";
import { pathToFileURL } from "url";
import {
  ClientCapabilities,
  getLanguageService,
  SchemaConfiguration,
  TextDocument,
} from "vscode-json-languageservice";
import { findRescriptPackageDirectory } from "../../shared/src/findBinary";

export const webSchemaUrl =
  "https://raw.githubusercontent.com/rescript-lang/rescript/master/docs/docson/build-schema.json";
const schemaPath = path.join("docs", "docson", "build-schema.json");

export function isConfigFile(filePath: string) {
  const name = path.basename(filePath);
  return name === "rescript.json" || name === "bsconfig.json";
}

// A configured platform binary may not belong to the npm package in this
// project. Look for its own schema instead of applying an unrelated version.
async function customSchemaPath(platformPath: string): Promise<string | null> {
  let directory = path.resolve(platformPath);
  for (;;) {
    const candidate = path.join(directory, schemaPath);
    try {
      await fs.access(candidate);
      return candidate;
    } catch {}
    const parent = path.dirname(directory);
    if (parent === directory) return null;
    directory = parent;
  }
}

export async function configDocument(
  filePath: string,
  text: TextDocument,
  userSchemas: SchemaConfiguration[],
  platformPath: string | null,
  downloadWebSchema: () => Promise<string | undefined>,
) {
  const service = getLanguageService({
    clientCapabilities: ClientCapabilities.LATEST,
  });
  const parsed = service.parseJSONDocument(text);
  // Leave explicit schemas (also when the property is being edited) and
  // matching json.schemas settings to VS Code's built-in JSON service.
  if (
    parsed.root?.type === "object" &&
    parsed.root.properties.some((p) => p.keyNode.value === "$schema")
  )
    return;
  service.configure({ schemas: userSchemas });
  if (service.getLanguageStatus(text, parsed).schemas.length > 0) return;

  const compiler = findRescriptPackageDirectory(path.dirname(filePath));
  const local = platformPath
    ? await customSchemaPath(platformPath)
    : compiler && path.join(compiler, schemaPath);
  // An installed compiler without a readable schema is not a reason to use
  // the latest online schema: it may reject valid older configuration.
  try {
    const contents = local
      ? await fs.readFile(local, "utf8")
      : compiler || platformPath
        ? undefined
        : await downloadWebSchema();
    if (!contents) return;
    const schema = JSON.parse(contents);
    if (!schema || typeof schema !== "object" || Array.isArray(schema)) return;
    service.configure({
      schemas: [
        {
          uri: local ? pathToFileURL(local).href : webSchemaUrl,
          fileMatch: ["*"],
          schema,
        },
      ],
    });
    return { service, text, parsed };
  } catch {
    // Missing, unreadable or offline schemas must not break JSON editing.
  }
}
