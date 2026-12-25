import * as path from "path";
import * as utils from "../utils";
import * as cp from "node:child_process";
import * as p from "vscode-languageserver-protocol";
import semver from "semver";
import { IncrementallyCompiledFileInfo } from "../incrementalCompilation";
import type { projectFiles } from "../projectFiles";
import { jsonrpcVersion } from "../constants";
import { getLogger } from "../logger";

export type RewatchCompilerArgs = {
  compiler_args: Array<string>;
  parser_args: Array<string>;
};

async function getRuntimePath(
  entry: IncrementallyCompiledFileInfo,
): Promise<utils.NormalizedPath | null> {
  const { workspaceRootPath } = entry.project;
  if (entry.flatLayout) {
    const wrapper = await utils.findRescriptBinary(workspaceRootPath);
    if (wrapper != null) {
      return utils.getRuntimePathForNativeCompiler(workspaceRootPath, wrapper);
    }
  }
  return utils.getRuntimePathFromWorkspaceRoot(workspaceRootPath);
}

export async function getRewatchBscArgs(
  send: (msg: p.Message) => void,
  bscBinaryLocation: utils.NormalizedPath | null,
  projectsFiles: Map<utils.NormalizedPath, projectFiles>,
  entry: IncrementallyCompiledFileInfo,
): Promise<RewatchCompilerArgs | null> {
  const rewatchCacheEntry = entry.buildRewatch;

  if (
    rewatchCacheEntry != null &&
    rewatchCacheEntry.lastFile === entry.file.sourceFilePath
  ) {
    return Promise.resolve(rewatchCacheEntry.compilerArgs);
  }

  try {
    const project = projectsFiles.get(entry.project.rootPath);
    if (project?.rescriptVersion == null) return null;
    let rewatchPath = path.resolve(
      entry.project.workspaceRootPath,
      "node_modules/@rolandpeelen/rewatch/rewatch",
    );
    let rescriptRewatchPath = null;
    if (
      semver.valid(project.rescriptVersion) &&
      semver.satisfies(project.rescriptVersion as string, ">11", {
        includePrerelease: true,
      })
    ) {
      rescriptRewatchPath = await utils.findRewatchBinary(
        entry.project.workspaceRootPath,
      );
    }

    if (
      semver.valid(project.rescriptVersion) &&
      semver.satisfies(project.rescriptVersion as string, ">=12.0.0-beta.1", {
        includePrerelease: true,
      })
    ) {
      rescriptRewatchPath = await utils.findRescriptExeBinary(
        entry.project.workspaceRootPath,
      );
    }

    if (rescriptRewatchPath != null) {
      rewatchPath = rescriptRewatchPath;
      getLogger().log(
        `Found rewatch binary bundled with v12: ${rescriptRewatchPath}`,
      );
    } else {
      getLogger().log("Did not find rewatch binary bundled with v12");
    }

    const rewatchArguments = semver.satisfies(
      project.rescriptVersion,
      ">=12.0.0-beta.2",
      { includePrerelease: true },
    )
      ? ["compiler-args", entry.file.sourceFilePath]
      : [
          "--rescript-version",
          project.rescriptVersion,
          "--compiler-args",
          entry.file.sourceFilePath,
        ];

    const env: NodeJS.ProcessEnv = entry.flatLayout ? { ...process.env } : {};
    if (bscBinaryLocation != null) {
      env["RESCRIPT_BSC_EXE"] = bscBinaryLocation;
    }

    // For ReScript >= 12.0.0-beta.11 we need to set RESCRIPT_RUNTIME
    if (
      semver.satisfies(project.rescriptVersion, ">=12.0.0-beta.11", {
        includePrerelease: true,
      })
    ) {
      let rescriptRuntime: utils.NormalizedPath | null =
        await getRuntimePath(entry);

      if (rescriptRuntime !== null) {
        env["RESCRIPT_RUNTIME"] = rescriptRuntime;
      } else {
        // If no runtime was found, we should let the user know.
        let params: p.ShowMessageParams = {
          type: p.MessageType.Error,
          message:
            `[Incremental type checking] The @rescript/runtime package was not found in your project. ` +
            `It is normally included with ReScript, but either it's missing or could not be detected. ` +
            `Check that it exists in your dependencies, or configure 'rescript.settings.runtimePath' to point to it. ` +
            `Without this package, incremental type checking may not work as expected.`,
        };
        let message: p.NotificationMessage = {
          jsonrpc: jsonrpcVersion,
          method: "window/showMessage",
          params: params,
        };
        send(message);
      }
    }

    const compilerArgs = JSON.parse(
      cp
        .execFileSync(rewatchPath, rewatchArguments, {
          env,
          ...(entry.flatLayout ? { cwd: entry.project.rootPath } : {}),
        })
        .toString()
        .trim(),
    ) as RewatchCompilerArgs;

    entry.buildRewatch = {
      lastFile: entry.file.sourceFilePath,
      compilerArgs: compilerArgs,
    };

    return compilerArgs;
  } catch (e) {
    console.error(e);
    return null;
  }
}
