import * as fs from "fs";
import * as path from "path";
import * as semver from "semver";

const makeLayout = (flat: boolean) => {
  // Use slash-separated paths so the same strings can be used in LSP glob patterns.
  const artifacts = flat ? "lib/rescript" : "lib/bs";
  return {
    flat,
    artifacts,
    compilerInfo: `${artifacts}/compiler-info.json`,
    compilerLog: `${artifacts}/.compiler.log`,
    projectGraph: `${artifacts}/${flat ? ".sourcedirs.json" : "build.ninja"}`,
    incremental: `${artifacts}/${flat ? "incremental" : "___incremental"}`,
    watchLocks: flat
      ? [`${artifacts}/watch.lock`]
      : [
          ".bsb.lock",
          "lib/rescript.lock",
          "lib/rewatch.lock",
          "lib/watch.lock",
        ],
  };
};

export const legacyBuildLayout = makeLayout(false);
export const flatBuildLayout = makeLayout(true);

export function findRescriptPackageDirectory(directory: string): string | null {
  for (;;) {
    const candidate = path.join(directory, "node_modules", "rescript");
    if (fs.existsSync(candidate)) return candidate;
    const parent = path.dirname(directory);
    if (parent === directory) return null;
    directory = parent;
  }
}

function installedCompilerVersion(root: string): string | undefined {
  const pkgDir = findRescriptPackageDirectory(root);
  if (pkgDir !== null) {
    try {
      return JSON.parse(
        fs.readFileSync(path.join(pkgDir, "package.json"), "utf8"),
      ).version;
    } catch {}
  }
}

export function buildLayout(root: string, version?: string) {
  // Alpha.7 shipped before the layout change; alpha.8 and later use the
  // flat layout even before the project has been built.
  const parsed = semver.parse(version ?? installedCompilerVersion(root) ?? "");
  if (parsed) {
    return semver.gte(parsed, "13.0.0-alpha.8")
      ? flatBuildLayout
      : legacyBuildLayout;
  }

  // Custom compiler installs may not have a discoverable npm package.
  return fs.existsSync(path.join(root, flatBuildLayout.artifacts))
    ? flatBuildLayout
    : legacyBuildLayout;
}

export function compiledArtifact(
  root: string,
  source: string,
  namespace: string | null,
  extension: ".cmi" | ".cmt" | ".cmti",
  layout: ReturnType<typeof buildLayout>,
) {
  const relative = path.relative(root, source);
  const name = path.basename(relative, path.extname(relative));
  return path.join(
    root,
    layout.artifacts,
    layout.flat ? "" : path.dirname(relative),
    `${name}${namespace ? `-${namespace}` : ""}${extension}`,
  );
}
