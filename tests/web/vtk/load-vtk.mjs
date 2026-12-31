// Install the VTK wheel in Pyodide, in Node.js, and run a Python script.
//
// usage: node load-vtk.mjs PYODIDE-DIRECTORY WHEEL SCRIPT
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

const [directory, wheel, script] = process.argv.slice(2).map((p) => resolve(p));
const { loadPyodide } = await import(pathToFileURL(`${directory}/pyodide.mjs`));
const pyodide = await loadPyodide({ indexURL: directory });

const start = performance.now();
await pyodide.loadPackage(pathToFileURL(wheel).href,
                          { messageCallback: () => {}, checkIntegrity: false });
const seconds = ((performance.now() - start) / 1000).toFixed(1);
console.log(`Pyodide ${pyodide.version}, wheel loaded in ${seconds} s`);
pyodide.runPython(readFileSync(script, "utf8"));
