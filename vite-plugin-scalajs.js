// Vite plugin resolving `scalajs:<file>` imports to the output of the Scala.js linker.
//
// Adapted from @scala-js/vite-plugin-scalajs 1.1.0 (Apache-2.0, https://github.com/scala-js/vite-plugin-scalajs).
// The published plugin takes the last line printed by `sbt print …` as the output directory; the sbt 2
// thin client (the default for sbt 2, and not switchable off with the 1.13 runner of the build images)
// ends that output with an ANSI "erase to end of screen" sequence, so the plugin resolved `\x1b[0J/main.js`.
// This copy strips ANSI escapes and sbt log banners before taking the last line.
import { spawn } from "child_process";

const ansiEscape = /\x1B\[[0-?]*[ -/]*[@-~]/g;

/** Runs `sbt print <task>` and resolves to the printed value. */
function printSbtTask(task, cwd) {
  const args = ["--batch", "-no-colors", "-Dsbt.supershell=false", `print ${task}`];
  const options = { cwd, stdio: ["ignore", "pipe", "inherit"] };
  const child = process.platform === "win32"
    ? spawn("sbt.bat", args.map(x => `"${x}"`), { shell: true, ...options })
    : spawn("sbt", args, options);

  let fullOutput = "";
  child.stdout.setEncoding("utf-8");
  child.stdout.on("data", data => {
    fullOutput += data;
    process.stdout.write(data); // tee on our own stdout
  });

  return new Promise((resolve, reject) => {
    child.on("error", err => {
      reject(new Error(`sbt invocation for Scala.js compilation could not start. Is it installed?\n${err}`));
    });
    child.on("close", code => {
      if (code !== 0) {
        reject(new Error(`sbt invocation for Scala.js compilation failed with exit code ${code}.`));
        return;
      }
      const lines = fullOutput
        .replace(ansiEscape, "")
        .split("\n")
        .map(line => line.trim())
        .filter(line => line.length > 0 && !line.startsWith("["));
      const value = lines.at(-1);
      if (value === undefined) reject(new Error(`sbt printed no value for ${task}.`));
      else resolve(value);
    });
  });
}

export default function scalaJSPlugin(options = {}) {
  const { cwd, projectID, uriPrefix } = options;
  const fullURIPrefix = uriPrefix ? uriPrefix + ":" : "scalajs:";
  let isDev = undefined;
  let scalaJSOutputDir = undefined;

  return {
    name: "scalajs:sbt-scalajs-plugin",

    configResolved(resolvedConfig) {
      isDev = resolvedConfig.mode === "development";
    },

    async buildStart() {
      if (isDev === undefined) throw new Error("configResolved must be called before buildStart");
      const task = isDev ? "fastLinkJSOutput" : "fullLinkJSOutput";
      scalaJSOutputDir = await printSbtTask(projectID ? `${projectID}/${task}` : task, cwd);
    },

    resolveId(source) {
      if (scalaJSOutputDir === undefined) throw new Error("buildStart must be called before resolveId");
      if (!source.startsWith(fullURIPrefix)) return null;
      return `${scalaJSOutputDir}/${source.substring(fullURIPrefix.length)}`;
    },
  };
}
