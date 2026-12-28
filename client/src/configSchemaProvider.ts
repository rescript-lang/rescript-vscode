import * as vscode from "vscode";
import { TextDocument, SchemaConfiguration } from "vscode-json-languageservice";
import { createConverter } from "vscode-languageclient/lib/common/protocolConverter";
import { configDocument, isConfigFile, webSchemaUrl } from "./configSchema";

const selector: vscode.DocumentSelector = [
  "rescript.json",
  "bsconfig.json",
].flatMap((name) =>
  ["json", "jsonc"].map((language) => ({
    scheme: "file",
    language,
    pattern: `**/${name}`,
  })),
);

export function registerConfigSchema(context: vscode.ExtensionContext) {
  const converter = createConverter(undefined, false, false);
  const diagnostics =
    vscode.languages.createDiagnosticCollection("rescript-config");
  let webSchema: Promise<string | undefined> | undefined;
  const downloadWebSchema = () =>
    (webSchema ??= fetch(webSchemaUrl, { signal: AbortSignal.timeout(10000) })
      .then((response) => (response.ok ? response.text() : undefined))
      .catch(() => undefined)
      .then((contents) => {
        if (!contents) webSchema = undefined;
        return contents;
      }));

  function supported(document: vscode.TextDocument) {
    return (
      document.uri.scheme === "file" &&
      isConfigFile(document.uri.fsPath) &&
      (document.languageId === "json" || document.languageId === "jsonc")
    );
  }

  async function load(document: vscode.TextDocument) {
    if (!supported(document)) return;
    const json = vscode.workspace.getConfiguration("json", document.uri);
    const settings =
      json.inspect<Array<Omit<SchemaConfiguration, "uri"> & { url?: string }>>(
        "schemas",
      );
    const userSchemas = [
      ...(settings?.globalValue ?? []),
      ...(settings?.workspaceValue ?? []),
      ...(settings?.workspaceFolderValue ?? []),
    ]
      .filter((setting) => setting?.url || setting?.schema)
      .map((setting, index) => ({
        ...setting,
        uri: setting.url || `vscode://schemas/custom/${index}`,
      }));
    return configDocument(
      document.uri.fsPath,
      TextDocument.create(
        document.uri.toString(),
        document.languageId,
        document.version,
        document.getText(),
      ),
      userSchemas,
      vscode.workspace
        .getConfiguration("rescript.settings", document.uri)
        .get<string | null>("platformPath", null),
      json.get("schemaDownload.enable", true)
        ? downloadWebSchema
        : async () => undefined,
    );
  }

  // Validation is schema-only. VS Code still reports JSON syntax errors,
  // duplicate keys, comments and other JSON-language diagnostics itself.
  const pending = new Map<string, ReturnType<typeof setTimeout>>();
  function validate(document: vscode.TextDocument) {
    if (!supported(document)) return;
    const key = document.uri.toString();
    clearTimeout(pending.get(key));
    const handle = setTimeout(async () => {
      let converted: vscode.Diagnostic[] = [];
      try {
        const data = vscode.workspace
          .getConfiguration("json", document.uri)
          .get("validate.enable", true)
          ? await load(document)
          : undefined;
        const result = data
          ? await data.service.doValidation(
              data.text,
              data.service.newJSONDocument(data.parsed.root),
            )
          : [];
        converted = await converter.asDiagnostics(
          result.map((d) => ({
            ...d,
            message:
              typeof d.message === "string" ? d.message : d.message.value,
            source: "ReScript configuration",
          })),
        );
      } catch {
        // A bad schema should never generate an unhandled editor error.
      }
      if (!document.isClosed && pending.get(key) === handle) {
        diagnostics.set(document.uri, converted);
        pending.delete(key);
      }
    }, 150);
    pending.set(key, handle);
  }
  const refresh = () => vscode.workspace.textDocuments.forEach(validate);
  const schemaWatcher = vscode.workspace.createFileSystemWatcher(
    "**/node_modules/rescript/docs/docson/build-schema.json",
  );
  context.subscriptions.push(
    diagnostics,
    vscode.languages.registerCompletionItemProvider(
      selector,
      {
        async provideCompletionItems(document, position, token) {
          const data = await load(document);
          if (!data || token.isCancellationRequested) return;
          return converter.asCompletionResult(
            await data.service.doComplete(data.text, position, data.parsed),
            undefined,
            token,
          );
        },
      },
      '"',
      ":",
    ),
    vscode.languages.registerHoverProvider(selector, {
      async provideHover(document, position, token) {
        const data = await load(document);
        if (!data || token.isCancellationRequested) return;
        return converter.asHover(
          await data.service.doHover(data.text, position, data.parsed),
        );
      },
    }),
    vscode.workspace.onDidOpenTextDocument(validate),
    vscode.workspace.onDidChangeTextDocument(({ document }) =>
      validate(document),
    ),
    vscode.workspace.onDidCloseTextDocument((document) => {
      const key = document.uri.toString();
      clearTimeout(pending.get(key));
      pending.delete(key);
      diagnostics.delete(document.uri);
    }),
    vscode.window.onDidChangeActiveTextEditor((editor) => {
      if (editor) validate(editor.document);
    }),
    vscode.workspace.onDidChangeConfiguration((event) => {
      if (
        event.affectsConfiguration("json") ||
        event.affectsConfiguration("rescript.settings.platformPath")
      )
        refresh();
    }),
    schemaWatcher,
    schemaWatcher.onDidCreate(refresh),
    schemaWatcher.onDidChange(refresh),
    schemaWatcher.onDidDelete(refresh),
    {
      dispose: () => {
        pending.forEach(clearTimeout);
        pending.clear();
      },
    },
  );
  refresh();
}
