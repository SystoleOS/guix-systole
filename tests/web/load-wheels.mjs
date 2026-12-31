// Install wheels in Pyodide, in Node.js, and run a Python script.
//
// usage: node load-wheels.mjs PYODIDE-DIRECTORY SCRIPT WHEEL...
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

// Without this, Node.js prints a line of Pyodide of 700 kB before the error.
process.on("uncaughtException", (error) => {
  console.error(String(error?.stack ?? error));
  process.exit(1);
});

const [directory, script, ...wheels] = process.argv.slice(2).map((p) => resolve(p));
const { loadPyodide } = await import(pathToFileURL(`${directory}/pyodide.mjs`));
const pyodide = await loadPyodide({ indexURL: directory });

const start = performance.now();
// One by one: a wheel may need libraries of those before it.
for (const wheel of wheels) {
  await pyodide.loadPackage(pathToFileURL(wheel).href,
                            { messageCallback: () => {}, checkIntegrity: false });
}
const seconds = ((performance.now() - start) / 1000).toFixed(1);
console.log(`Pyodide ${pyodide.version}, wheels loaded in ${seconds} s`);
pyodide.runPython(readFileSync(script, "utf8"));
