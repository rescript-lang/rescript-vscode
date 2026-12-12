import * as childProcess from "child_process";
import * as p from "vscode-languageserver-protocol";
import * as path from "path";
import * as t from "vscode-languageserver-types";
import {
  RequestMessage,
  ResponseMessage,
} from "vscode-languageserver-protocol";
import fs from "fs";
import fsAsync from "fs/promises";
import * as os from "os";
import { createRequire } from "node:module";
import semver from "semver";
import { fileURLToPath, pathToFileURL } from "url";
import { getLogger } from "./logger";

import {
  findBinary as findSharedBinary,
  getMonorepoRootFromBinaryPath as getMonorepoRootFromBinaryPathShared,
  type BinaryName,
} from "../../shared/src/findBinary";
import { findProjectRootOfFileInDir as findProjectRootOfFileInDirShared } from "../../shared/src/projectRoots";
import * as codeActions from "./codeActions";
import * as c from "./constants";
import * as lookup from "./lookup";
import { reportError } from "./errorReporter";
import config from "./config";
import { filesDiagnostics, projectsFiles, projectFiles } from "./projectFiles";
import { workspaceFolders } from "./server";
import { buildLayout } from "../../shared/src/buildLayout";
import { findRescriptRuntimesInProject } from "./find-runtime";

/**
 * Branded type for normalized file paths.
 *
 * All paths stored as keys in `projectsFiles` are normalized to ensure
 * consistent lookups and prevent path format mismatches (e.g., trailing
 * slashes, symlinks, relative vs absolute paths).
 *
 * Use `normalizePath()` to convert a regular path to a `NormalizedPath`.
 */
export type NormalizedPath = string & { __brand: "NormalizedPath" };

/**
 * Branded type for file URIs (e.g., `file:///path/to/file.res`).
 *
 * This represents a URI as used in the Language Server Protocol.
 * Use `uriToNormalizedPath()` to convert a URI to a normalized file path.
 */
export type FileURI = string & { __brand: "FileURI" };

/**
 * Normalizes a file path and returns it as a `NormalizedPath`.
 *
 * This function should be used whenever storing a path as a key in `projectsFiles`
 * or when comparing paths that need to match exactly.
 *
 * @param filePath - The path to normalize (can be null)
 * @returns The normalized path, or null if input was null
 */
export function normalizePath(filePath: string | null): NormalizedPath | null {
  // `path.normalize` ensures we can assume string is now NormalizedPath
  return filePath != null ? (path.normalize(filePath) as NormalizedPath) : null;
}

/**
 * Converts a file URI (e.g., `file:///path/to/file.res`) to a normalized file path.
 *
 * This is the preferred way to convert LSP DocumentUri values to file paths,
 * as it ensures the resulting path is normalized for consistent use throughout
 * the codebase.
 *
 * @param uri - The file URI to convert
 * @returns The normalized file path
 * @throws If the URI cannot be converted to a file path
 */
export function uriToNormalizedPath(uri: FileURI): NormalizedPath {
  const filePath = fileURLToPath(uri);
  // fileURLToPath always returns a string (throws on invalid URI), so we can directly normalize
  return path.normalize(filePath) as NormalizedPath;
}

let tempFilePrefix = "rescript_format_file_" + process.pid + "_";
let tempFileId = 0;

export function getExtension(filePath: NormalizedPath): string {
  return path.extname(filePath);
}

export let createFileInTempDir = (extension = ""): NormalizedPath => {
  let tempFileName = tempFilePrefix + tempFileId + extension;
  tempFileId = tempFileId + 1;
  // `os.tmpdir` returns an absolute path, so `path.join` ensures we can assume string is now NormalizedPath
  return path.join(os.tmpdir(), tempFileName) as NormalizedPath;
};

function findProjectRootOfFileInDir(
  source: NormalizedPath,
): NormalizedPath | null {
  return normalizePath(findProjectRootOfFileInDirShared(source));
}

/**
 * Searches for a project root path in projectsFiles that contains the given file path.
 * Excludes exact matches - the source must be a file inside a project, not the project root itself.
 */
function findProjectRootContainingFile(
  source: NormalizedPath,
): NormalizedPath | null {
  let foundRootFromProjectFiles: NormalizedPath | null = null;
  for (const rootPath of projectsFiles.keys()) {
    // Both are normalized, so direct comparison works
    // For files, we exclude exact matches (source !== rootPath)
    if (source.startsWith(rootPath) && source !== rootPath) {
      // Prefer the longest path (most nested)
      if (
        foundRootFromProjectFiles == null ||
        rootPath.length > foundRootFromProjectFiles.length
      ) {
        foundRootFromProjectFiles = rootPath;
      }
    }
  }

  return foundRootFromProjectFiles;
}

/**
 * Searches for a project root path in projectsFiles that matches the given directory path.
 * Allows exact matches - the source can be the project root directory itself.
 */
function findProjectRootMatchingDir(
  source: NormalizedPath,
): NormalizedPath | null {
  let foundRootFromProjectFiles: NormalizedPath | null = null;
  for (const rootPath of projectsFiles.keys()) {
    // Both are normalized, so direct comparison works
    // For directories, we allow exact matches
    if (source.startsWith(rootPath)) {
      // Prefer the longest path (most nested)
      if (
        foundRootFromProjectFiles == null ||
        rootPath.length > foundRootFromProjectFiles.length
      ) {
        foundRootFromProjectFiles = rootPath;
      }
    }
  }

  return foundRootFromProjectFiles;
}

/**
 * Finds the project root for a given file path.
 * This is the main function used throughout the codebase for finding project roots.
 */
export function findProjectRootOfFile(
  source: NormalizedPath,
): NormalizedPath | null {
  // First look in project files - exclude exact matches since we're looking for a file
  let foundRoot = findProjectRootContainingFile(source);

  if (foundRoot != null) {
    return foundRoot;
  }

  // Fallback: search the filesystem
  const foundPath = findProjectRootOfFileInDir(source);
  return foundPath;
}

/**
 * Finds the project root for a given directory path.
 * This allows exact matches and is used for workspace/lockfile detection.
 */
export function findProjectRootOfDir(
  source: NormalizedPath,
): NormalizedPath | null {
  // First look in project files - allow exact matches since we're looking for a directory
  let foundRoot = findProjectRootMatchingDir(source);

  if (foundRoot != null) {
    return foundRoot;
  }

  // Fallback: search the filesystem
  const foundPath = findProjectRootOfFileInDir(source);
  return foundPath;
}

/**
 * Gets the project file for a given project root path.
 *
 * All keys in `projectsFiles` are normalized (see `openedFile` in server.ts).
 * This function accepts a normalized project root path (or null) and performs a direct lookup.
 * The path must already be normalized before calling this function.
 *
 * @param projectRootPath - The normalized project root path to look up (or null)
 * @returns The project file if found, null otherwise
 */
export let getProjectFile = (
  projectRootPath: NormalizedPath | null,
): projectFiles | null => {
  if (projectRootPath == null) {
    return null;
  }
  return projectsFiles.get(projectRootPath) ?? null;
};

// If ReScript < 12.0.0-alpha.13, then we want `{project_root}/node_modules/rescript/{c.platformDir}/{binary}`.
// Otherwise, we want to dynamically import `{project_root}/node_modules/rescript` and from `binPaths` get the relevant binary.
// We won't know which version is in the project root until we read and parse `{project_root}/node_modules/rescript/package.json`
let findBinary = async (
  projectRootPath: NormalizedPath | null,
  binary: BinaryName,
): Promise<NormalizedPath | null> => {
  const result = await findSharedBinary({
    projectRootPath,
    binary,
    platformPath: config.extensionConfiguration.platformPath ?? null,
  });
  return normalizePath(result);
};

export let findRescriptBinary = (projectRootPath: NormalizedPath | null) =>
  findBinary(projectRootPath, "rescript");

export let getMonorepoRootFromBinaryPath = (
  binaryPath: string | null,
): NormalizedPath | null =>
  normalizePath(getMonorepoRootFromBinaryPathShared(binaryPath));

export let findBscExeBinary = (projectRootPath: NormalizedPath | null) =>
  findBinary(projectRootPath, "bsc.exe");

export let findEditorAnalysisBinary = (
  projectRootPath: NormalizedPath | null,
) => findBinary(projectRootPath, "rescript-editor-analysis.exe");

export let findRewatchBinary = (projectRootPath: NormalizedPath | null) =>
  findBinary(projectRootPath, "rewatch.exe");

export let findRescriptExeBinary = (projectRootPath: NormalizedPath | null) =>
  findBinary(projectRootPath, "rescript.exe");

type execResult<T = string> =
  | {
      kind: "success";
      result: T;
    }
  | {
      kind: "error";
      error: string;
    };

type formatCodeResult = execResult<string>;

export let formatCode = (
  bscPath: p.DocumentUri | null,
  filePath: string,
  code: string,
): formatCodeResult => {
  let extension = path.extname(filePath);
  let formatTempFileFullPath = createFileInTempDir(extension);
  fs.writeFileSync(formatTempFileFullPath, code, {
    encoding: "utf-8",
  });
  try {
    // It will try to use the user formatting binary.
    // If not, use the one we ship with the analysis binary in the extension itself.
    if (bscPath != null) {
      let result = childProcess.execFileSync(bscPath, [
        "-color",
        "never",
        "-format",
        formatTempFileFullPath,
      ]);
      return {
        kind: "success",
        result: result.toString(),
      };
    } else {
      throw new Error("Could not find ReScript compiler for project.");
    }
  } catch (e) {
    return {
      kind: "error",
      error: e instanceof Error ? e.message : String(e),
    };
  } finally {
    // async close is fine. We don't use this file name again
    fs.unlink(formatTempFileFullPath, () => null);
  }
};

export async function findReScriptVersionForProjectRoot(
  projectRootPath: NormalizedPath | null,
): Promise<string | undefined> {
  if (projectRootPath == null) {
    return undefined;
  }

  const bscExe = await findBscExeBinary(projectRootPath);

  if (bscExe == null) {
    return undefined;
  }

  try {
    let version = childProcess.execFileSync(bscExe, ["-v"]);
    return version
      .toString()
      .replace(/rescript/gi, "")
      .trim();
  } catch (e) {
    return undefined;
  }
}

// This is the path for the _builtin_ legacy analysis, that works for versions 11 and below.
let builtinBinaryPath: string | null = null;
if (fs.existsSync(c.builtinAnalysisDevPath)) {
  builtinBinaryPath = c.builtinAnalysisDevPath;
} else if (fs.existsSync(c.builtinAnalysisProdPath)) {
  builtinBinaryPath = c.builtinAnalysisProdPath;
}

export let runAnalysisAfterSanityCheck = async (
  filePath: NormalizedPath,
  args: Array<any>,
  projectRequired = false,
) => {
  let projectRootPath = findProjectRootOfFile(filePath);
  if (projectRootPath == null && projectRequired) {
    return null;
  }
  let rescriptVersion =
    (projectRootPath
      ? projectsFiles.get(projectRootPath)?.rescriptVersion
      : null) ?? (await findReScriptVersionForProjectRoot(projectRootPath));

  let binaryPath = builtinBinaryPath;

  let project = projectRootPath ? projectsFiles.get(projectRootPath) : null;

  /**
   * All versions including 12.0.0-alpha.5 and above should use the analysis binary
   * that now ships with the compiler. Previous versions use the legacy one we ship
   * with the extension itself.
   */
  let shouldUseBuiltinAnalysis =
    semver.valid(rescriptVersion) &&
    semver.lt(rescriptVersion as string, "12.0.0-alpha.5");

  if (!shouldUseBuiltinAnalysis && project != null) {
    binaryPath = project.editorAnalysisLocation;
  } else if (!shouldUseBuiltinAnalysis && project == null) {
    // TODO: Warn user about broken state?
    return null;
  } else {
    binaryPath = builtinBinaryPath;
  }

  let runtime: string | undefined = undefined;
  if (semver.gt(rescriptVersion as string, "12.0.0-rc.1")) {
    const runtimePath = await getRuntimePathFromProjectRoot(projectRootPath);
    runtime = runtimePath ?? undefined;
  }

  let options: childProcess.ExecFileSyncOptions = {
    cwd: projectRootPath || undefined,
    maxBuffer: Infinity,
    env: {
      ...process.env,
      RESCRIPT_VERSION: rescriptVersion,
      RESCRIPT_INCREMENTAL_TYPECHECKING:
        config.extensionConfiguration.incrementalTypechecking?.enable === true
          ? "true"
          : undefined,
      RESCRIPT_PROJECT_CONFIG_CACHE:
        config.extensionConfiguration.cache?.projectConfig?.enable === true
          ? "true"
          : undefined,
      RESCRIPT_RUNTIME: runtime,
    },
  };

  if (binaryPath == null) {
    return null;
  }

  let stdout = "";
  try {
    stdout = childProcess.execFileSync(binaryPath, args, options).toString();
    // The flat-layout compiler prints interface source directly, rather than
    // returning a JSON-encoded string like the legacy analysis binary.
    if (
      args[0] === "createInterface" &&
      projectRootPath != null &&
      buildLayout(projectRootPath, rescriptVersion).flat
    ) {
      return stdout;
    }
    return JSON.parse(stdout);
  } catch (e) {
    console.error(e);
    console.error("Original response: ", stdout);
    console.error("Args: ", args);
    // Element 0 is the action we're performing
    reportError(String(args[0]), String(e));
    return null;
  }
};

export let runAnalysisCommand = async (
  filePath: NormalizedPath,
  args: Array<any>,
  msg: RequestMessage,
  projectRequired = true,
) => {
  let result = await runAnalysisAfterSanityCheck(
    filePath,
    args,
    projectRequired,
  );
  let response: ResponseMessage = {
    jsonrpc: c.jsonrpcVersion,
    id: msg.id,
    result,
  };
  return response;
};

export let getReferencesForPosition = async (
  filePath: NormalizedPath,
  position: p.Position,
) =>
  await runAnalysisAfterSanityCheck(filePath, [
    "references",
    filePath,
    position.line,
    position.character,
  ]);

export const toCamelCase = (text: string): string => {
  return text
    .replace(/(?:^\w|[A-Z]|\b\w)/g, (s: string) => s.toUpperCase())
    .replace(/(\s|-)+/g, "");
};

/**
 * Computes the workspace root path from a project root path by checking for rewatch/rescript lockfiles.
 * In a monorepo, this finds the parent project root that contains the workspace.
 * If a rewatch/rescript lockfile is found in the project root, it's a local package
 * in the workspace, so we return null (which will default to projectRootPath).
 */
export function computeWorkspaceRootPathFromLockfile(
  projectRootPath: NormalizedPath | null,
): NormalizedPath | null {
  if (projectRootPath == null) {
    return null;
  }

  const roots = new Set([projectRootPath, ...workspaceFolders]);
  const foundRewatchLockfileInProjectRoot = Array.from(roots).some((root) =>
    buildLayout(root, projectsFiles.get(root)?.rescriptVersion).watchLocks.some(
      (lock) => lock !== c.bsbLock && fs.existsSync(path.join(root, lock)),
    ),
  );

  // if we find a rewatch.lock in the project root, it's a compilation of a local package
  // in the workspace.
  return !foundRewatchLockfileInProjectRoot
    ? findProjectRootOfDir(projectRootPath)
    : null;
}

// Native watch bypasses the compiler's JS wrapper, so resolve the same
// runtime that the wrapper would use before falling back to project discovery.
export async function getRuntimePathForNativeWatch(
  projectRootPath: NormalizedPath,
  rescriptWrapperPath: NormalizedPath,
): Promise<NormalizedPath | null> {
  const override = config.extensionConfiguration.runtimePath;
  if (override != null) return normalizePath(override);

  try {
    const wrapper = await fsAsync.realpath(rescriptWrapperPath);
    const runtimeManifest = createRequire(wrapper).resolve(
      "@rescript/runtime/package.json",
    );
    return normalizePath(path.dirname(await fsAsync.realpath(runtimeManifest)));
  } catch {
    // Older and custom installations may not expose this package to Node.
    return await getRuntimePathFromProjectRoot(projectRootPath);
  }
}

// Shared cache: key is either workspace root path or project root path
const runtimePathCache = new Map<NormalizedPath, NormalizedPath | null>();

/**
 * Gets the runtime path from a workspace root path.
 * This function is cached per workspace root path.
 */
export async function getRuntimePathFromWorkspaceRoot(
  workspaceRootPath: NormalizedPath,
): Promise<NormalizedPath | null> {
  // Check cache first
  if (runtimePathCache.has(workspaceRootPath)) {
    return runtimePathCache.get(workspaceRootPath)!;
  }

  // Compute and cache
  let rescriptRuntime: NormalizedPath | null = normalizePath(
    config.extensionConfiguration.runtimePath ?? null,
  );

  if (rescriptRuntime !== null) {
    runtimePathCache.set(workspaceRootPath, rescriptRuntime);
    return rescriptRuntime;
  }

  const rescriptRuntimes =
    await findRescriptRuntimesInProject(workspaceRootPath);

  const result = rescriptRuntimes.at(0) ?? null;
  runtimePathCache.set(workspaceRootPath, result);
  return result;
}

/**
 * Gets the runtime path from a project root path.
 * Computes the workspace root path and then resolves the runtime.
 * This function is cached per project root path.
 */
export async function getRuntimePathFromProjectRoot(
  projectRootPath: NormalizedPath | null,
): Promise<NormalizedPath | null> {
  if (projectRootPath == null) {
    return null;
  }

  // Check cache first (keyed by projectRootPath)
  if (runtimePathCache.has(projectRootPath)) {
    return runtimePathCache.get(projectRootPath)!;
  }

  // Compute workspace root and resolve runtime
  const workspaceRootPath: NormalizedPath =
    computeWorkspaceRootPathFromLockfile(projectRootPath) ?? projectRootPath;

  // Check cache again with workspace root (might have been cached from a previous call)
  if (runtimePathCache.has(workspaceRootPath)) {
    const result = runtimePathCache.get(workspaceRootPath)!;
    // Cache it under projectRootPath too for faster lookup next time
    runtimePathCache.set(projectRootPath, result);
    return result;
  }

  // Compute and cache
  const result = await getRuntimePathFromWorkspaceRoot(workspaceRootPath);
  // Cache it under both keys
  runtimePathCache.set(workspaceRootPath, result);
  runtimePathCache.set(projectRootPath, result);
  return result;
}

/**
 * Returns a snapshot of the runtime path cache as a plain object.
 * Useful for debugging and state dumps.
 */
export function getRuntimePathCacheSnapshot(): Record<string, string | null> {
  return Object.fromEntries(runtimePathCache);
}

export const getNamespaceNameFromConfigFile = (
  projDir: NormalizedPath,
): execResult<string> => {
  let config = lookup.readConfig(projDir);
  let result = "";

  if (!config) {
    return {
      kind: "error",
      error: "Could not read ReScript config file",
    };
  }

  if (config.namespace === true) {
    result = toCamelCase(config.name);
  } else if (typeof config.namespace === "string") {
    result = toCamelCase(config.namespace);
  }

  return {
    kind: "success",
    result,
  };
};

export let getCompiledFilePath = (
  filePath: string,
  projDir: NormalizedPath,
): execResult<NormalizedPath> => {
  let error: execResult<NormalizedPath> = {
    kind: "error",
    error: "Could not read ReScript config file",
  };
  let partialFilePath = filePath.split(projDir)[1];
  let compiledPath = lookup.getFilenameFromBsconfig(projDir, partialFilePath);

  if (!compiledPath) {
    return error;
  }

  let result = compiledPath;

  // If the file is not found, lookup a possible root bsconfig that may contain
  // info about the possible location of the file.
  if (!fs.existsSync(result)) {
    let compiledPath = lookup.getFilenameFromRootBsconfig(
      projDir,
      partialFilePath,
    );

    if (!compiledPath) {
      return error;
    }

    result = compiledPath;
  }

  // Normalize the path before returning
  const normalizedResult = normalizePath(result)!;

  return {
    kind: "success",
    result: normalizedResult,
  };
};

export let runBuildWatcherUsingValidBuildPath = (
  buildPath: p.DocumentUri,
  projectRootPath: p.DocumentUri,
  rescriptVersion?: string | null,
  runtimePath?: string,
) => {
  const cwdEnv = {
    cwd: projectRootPath,
    ...(runtimePath == null
      ? {}
      : { env: { ...process.env, RESCRIPT_RUNTIME: runtimePath } }),
  };
  // ReScript >= 12.0.0 uses "rescript watch" instead of "rescript build -w"
  let useWatchCommand =
    rescriptVersion != null &&
    semver.valid(rescriptVersion) != null &&
    semver.gte(rescriptVersion, "12.0.0");
  let args = useWatchCommand ? ["watch"] : ["build", "-w"];

  getLogger().info(
    `Running build watcher: ${buildPath} ${args.join(" ")} in ${projectRootPath}`,
  );

  let proc: childProcess.ChildProcess;
  if (process.platform === "win32" && !buildPath.endsWith(".exe")) {
    /*
      - a node.js script in node_modules/.bin on windows is wrapped in a
        batch script wrapper (there's also a regular binary of the same name on
        windows, but that one's a shell script wrapper for cygwin). More info:
        https://github.com/npm/cmd-shim/blob/c5118da34126e6639361fe9706a5ff07e726ed45/index.js#L1
      - a batch script adds the suffix .cmd to the script
      - you can't call batch scripts through the regular `execFile`:
        https://nodejs.org/api/child_process.html#child_process_spawning_bat_and_cmd_files_on_windows
      - So you have to use `exec` instead, and make sure you quote the path
        (since the path might have spaces), which `execFile` would have done
        for you under the hood
    */
    proc = childProcess.exec(`"${buildPath}".cmd ${args.join(" ")}`, cwdEnv);
  } else {
    // Use spawn with detached:true so we can kill the entire process group later
    // This ensures child processes (like native rescript binary) are also killed
    // Use "pipe" for stdin instead of "ignore" because older ReScript versions (9.x, 10.x, 11.x)
    // have a handler that exits when stdin closes: `process.stdin.on("close", exitProcess)`
    proc = childProcess.spawn(buildPath, args, {
      ...cwdEnv,
      detached: process.platform !== "win32",
      stdio: ["pipe", "pipe", "pipe"],
    });
  }

  proc.on("error", (err) => {
    getLogger().error(`Build watcher error: ${err.message}`);
  });

  proc.on("exit", (code, signal) => {
    getLogger().info(
      `Build watcher exited with code ${code}, signal ${signal}`,
    );
  });

  if (proc.stdout) {
    proc.stdout.on("data", (data) => {
      getLogger().log(`[build stdout] ${data.toString().trim()}`);
    });
  }

  if (proc.stderr) {
    proc.stderr.on("data", (data) => {
      getLogger().log(`[build stderr] ${data.toString().trim()}`);
    });
  }

  return proc;
};

/**
 * Kill a build watcher process and all its children, and clean up the lock file.
 * On Unix, kills the entire process group if the process was started with detached:true.
 * Also removes the lock file since the rescript compiler doesn't clean it up on SIGTERM.
 */
export let killBuildWatcher = (
  proc: childProcess.ChildProcess,
  buildRootPath?: string,
): void => {
  if (proc.pid == null) {
    return;
  }
  try {
    if (process.platform !== "win32") {
      // Kill the entire process group (negative PID)
      // This ensures child processes spawned by the JS wrapper are also killed
      process.kill(-proc.pid, "SIGTERM");
    } else {
      proc.kill();
    }
  } catch (e) {
    // Process might already be dead
    getLogger().log(`Error killing build watcher: ${e}`);
  }

  // Clean up lock files since the rescript compiler doesn't remove them on SIGTERM
  if (buildRootPath != null) {
    const layout = buildLayout(buildRootPath);
    for (const lock of layout.watchLocks) {
      const lockFilePath = path.join(buildRootPath, lock);
      try {
        // Do not remove a PID-bearing watch lock belonging to another process.
        if (
          lock.endsWith("/watch.lock")
            ? fs.readFileSync(lockFilePath, "utf8").trim() === String(proc.pid)
            : lock !== "lib/rewatch.lock" && fs.existsSync(lockFilePath)
        ) {
          fs.unlinkSync(lockFilePath);
          getLogger().log(`Removed lock file: ${lockFilePath}`);
        }
      } catch (e) {
        getLogger().log(`Error removing lock file: ${e}`);
      }
    }
  }
};

// Logic for parsing .compiler.log
/* example .compiler.log content:

#Start(1600519680823)

  Syntax error!
  /Users/chenglou/github/reason-react/src/test.res:1:8-2:3

  1 │ let a =
  2 │ let b =
  3 │

  This let-binding misses an expression


  Warning number 8
  /Users/chenglou/github/reason-react/src/test.res:3:5-8

  1 │ let a = j`😀`
  2 │ let b = `😀`
  3 │ let None = None
  4 │ let bla: int = "
  5 │   hi

  You forgot to handle a possible case here, for example:
  Some _


  We've found a bug for you!
  /Users/chenglou/github/reason-react/src/test.res:3:9

  1 │ let a = 1
  2 │ let b = "hi"
  3 │ let a = b + 1

  This has type: string
  Somewhere wanted: int

#Done(1600519680836)
*/

// parser helpers
export let pathToURI = (file: NormalizedPath): FileURI => {
  // `pathToFileURL` ensures we can assume string is now FileURI
  return pathToFileURL(file).toString() as FileURI;
};
let parseFileAndRange = (fileAndRange: string) => {
  // https://github.com/rescript-lang/rescript-compiler/blob/0a3f4bb32ca81e89cefd5a912b8795878836f883/jscomp/super_errors/super_location.ml#L15-L25
  /* The file + location format can be:
    a/b.res <- fallback, no location available (usually due to bad ppx...)
    a/b.res:10:20
    a/b.res:10:20-21     <- last number here is the end char of line 10
    a/b.res:10:20-30:11
  */
  let regex = /(.+)\:(\d+)\:(\d+)(-(\d+)(\:(\d+))?)?$/;
  /*            ^^ file
                      ^^^ start line
                             ^^^ start character
                                  ^ optional range
                                    ^^^ end line or chararacter
                                            ^^^ end character
  */
  // for the trimming, see https://github.com/rescript-lang/rescript-vscode/pull/71#issuecomment-769160576
  let trimmedFileAndRange = fileAndRange.trim();
  let match = trimmedFileAndRange.match(regex);
  if (match === null) {
    // no location! Though LSP insist that we provide at least a dummy location
    const normalizedPath = normalizePath(trimmedFileAndRange)!;
    return {
      file: pathToURI(normalizedPath),
      range: {
        start: { line: 0, character: 0 },
        end: { line: 0, character: 0 },
      },
    };
  }

  let [
    _source,
    file,
    startLine,
    startChar,
    optionalEndGroup,
    endLineOrChar,
    _colonPlusEndCharOrNothing,
    endCharOrNothing,
  ] = match;

  // language-server position is 0-based. Ours is 1-based. Convert
  // also, our end character is inclusive. Language-server's is exclusive
  let range;
  if (optionalEndGroup == null) {
    let start = {
      line: parseInt(startLine) - 1,
      character: parseInt(startChar),
    };
    range = {
      start: start,
      end: start,
    };
  } else {
    let isSingleLine = endCharOrNothing == null;
    let [endLine, endChar] = isSingleLine
      ? [startLine, endLineOrChar]
      : [endLineOrChar, endCharOrNothing];
    range = {
      start: {
        line: parseInt(startLine) - 1,
        character: parseInt(startChar) - 1,
      },
      end: { line: parseInt(endLine) - 1, character: parseInt(endChar) },
    };
  }
  const normalizedFile = normalizePath(file)!;
  return {
    file: pathToURI(normalizedFile),
    range,
  };
};

// main parsing logic
type parsedCompilerLogResult = {
  done: boolean;
  result: filesDiagnostics;
  codeActions: codeActions.filesCodeActions;
  linesWithParseErrors: string[];
};
export let parseCompilerLogOutput = async (
  content: string,
): Promise<parsedCompilerLogResult> => {
  type parsedDiagnostic = {
    code: number | undefined;
    severity: t.DiagnosticSeverity;
    tag: t.DiagnosticTag | undefined;
    content: string[];
  };
  let parsedDiagnostics: parsedDiagnostic[] = [];
  let linesWithParseErrors: string[] = [];
  let lines = content.split(os.EOL);
  let done = false;

  for (let i = 0; i < lines.length; i++) {
    let line = lines[i];
    if (line.startsWith("  We've found a bug for you!")) {
      parsedDiagnostics.push({
        code: undefined,
        severity: t.DiagnosticSeverity.Error,
        tag: undefined,
        content: [],
      });
    } else if (
      line.startsWith("FAILED: cannot make progress due to previous errors.")
    ) {
      // skip
    } else if (line.startsWith("FAILED: dependency cycle")) {
      // skip as we can't extract a filepath from this error message
    } else if (line.startsWith("FAILED:")) {
      parsedDiagnostics.push({
        code: undefined,
        severity: t.DiagnosticSeverity.Error,
        tag: undefined,
        content: [line],
      });
    } else if (line.startsWith("Fatal error:")) {
      parsedDiagnostics.push({
        code: undefined,
        severity: t.DiagnosticSeverity.Error,
        tag: undefined,
        content: [line],
      });
    } else if (line.startsWith("  Warning number ")) {
      let warningNumber = parseInt(line.slice("  Warning number ".length));
      let tag: t.DiagnosticTag | undefined = undefined;
      switch (warningNumber) {
        case 11:
        case 20:
        case 26:
        case 27:
        case 32:
        case 33:
        case 34:
        case 35:
        case 36:
        case 37:
        case 38:
        case 39:
        case 60:
        case 66:
        case 67:
        case 101:
          tag = t.DiagnosticTag.Unnecessary;
          break;
        case 3:
          tag = t.DiagnosticTag.Deprecated;
          break;
      }
      let severity = line.includes("(configured as error)")
        ? t.DiagnosticSeverity.Error
        : t.DiagnosticSeverity.Warning;
      parsedDiagnostics.push({
        code: Number.isNaN(warningNumber) ? undefined : warningNumber,
        severity,
        tag: tag,
        content: [],
      });
    } else if (line.startsWith("  Syntax error!")) {
      parsedDiagnostics.push({
        code: undefined,
        severity: t.DiagnosticSeverity.Error,
        tag: undefined,
        content: [],
      });
    } else if (line.startsWith("  Warning genType")) {
      parsedDiagnostics.push({
        code: undefined,
        severity: t.DiagnosticSeverity.Error,
        tag: undefined,
        content: [],
      });
    } else if (line.startsWith("#Start(")) {
      // do nothing for now
    } else if (line.startsWith("#Done(")) {
      done = true;
    } else if (
      line.startsWith("File ") &&
      i + 1 < lines.length &&
      lines[i + 1].startsWith("Warning ")
    ) {
      // OCaml warning: skip
      i++;
    } else if (
      line.startsWith("File ") &&
      i + 1 < lines.length &&
      lines[i + 1].startsWith("Error: Syntax error")
    ) {
      // OCaml Syntax Error
      parsedDiagnostics.push({
        code: undefined,
        severity: t.DiagnosticSeverity.Error,
        tag: undefined,
        content: [lines[i], lines[i + 1]],
      });
      i++;
    } else if (/^  +([0-9]+| +|\.) (│|┆)/.test(line)) {
      //         ^^ indent
      //           ^^^^^^^^^^^^^^^ gutter
      //                           ^^^^^   separator
      // swallow code display. Examples:
      //   10 │
      //    . │
      //      │
      //   10 ┆
    } else if (line.startsWith("  ")) {
      // part of the actual diagnostics message
      if (parsedDiagnostics[parsedDiagnostics.length - 1] == null) {
        linesWithParseErrors.push(line);
      } else {
        parsedDiagnostics[parsedDiagnostics.length - 1].content.push(
          line.slice(2),
        );
      }
    } else if (line.trim() != "") {
      // We'll assume that everything else is also part of the diagnostics too.
      // Most of these should have been indented 2 spaces; sadly, some of them
      // aren't (e.g. outcome printer printing badly, and certain old ocaml type
      // messages not printing with indent). We used to get bug reports and fix
      // the messages, but that strategy turned out too slow. One day we should
      // revert to not having this branch...
      if (parsedDiagnostics[parsedDiagnostics.length - 1] == null) {
        linesWithParseErrors.push(line);
      } else {
        parsedDiagnostics[parsedDiagnostics.length - 1].content.push(line);
      }
    }
  }

  let result: filesDiagnostics = {};
  let foundCodeActions: codeActions.filesCodeActions = {};

  for (const parsedDiagnostic of parsedDiagnostics) {
    let [fileAndRangeLine, ...diagnosticMessage] = parsedDiagnostic.content;
    let { file, range } = parseFileAndRange(fileAndRangeLine);

    if (result[file] == null) {
      result[file] = [];
    }

    // remove start and end whitespaces/newlines
    let message = diagnosticMessage.join("\n").trim();

    // vscode.Diagnostic throws an error if `message` is a blank string
    if (message != "") {
      let diagnostic: p.Diagnostic = {
        severity: parsedDiagnostic.severity,
        tags: parsedDiagnostic.tag === undefined ? [] : [parsedDiagnostic.tag],
        code: parsedDiagnostic.code,
        range,
        source: "ReScript",
        message,
      };

      // Check for potential code actions
      await codeActions.findCodeActionsInDiagnosticsMessage({
        addFoundActionsHere: foundCodeActions,
        diagnostic,
        diagnosticMessage,
        file,
        range,
      });

      result[file].push(diagnostic);
    }
  }

  return {
    done,
    result,
    codeActions: foundCodeActions,
    linesWithParseErrors,
  };
};

export let rangeContainsRange = (
  range: p.Range,
  otherRange: p.Range,
): boolean => {
  if (
    otherRange.start.line < range.start.line ||
    otherRange.end.line < range.start.line
  ) {
    return false;
  }
  if (
    otherRange.start.line > range.end.line ||
    otherRange.end.line > range.end.line
  ) {
    return false;
  }
  if (
    otherRange.start.line === range.start.line &&
    otherRange.start.character < range.start.character
  ) {
    return false;
  }
  if (
    otherRange.end.line === range.end.line &&
    otherRange.end.character > range.end.character
  ) {
    return false;
  }
  return true;
};
