// Install a wheel in Pyodide, in Node.js, and use its extension module.
//
// usage: node load-wheel.mjs PYODIDE-DIRECTORY WHEEL
import assert from "node:assert/strict";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

const [directory, wheel] = process.argv.slice(2).map((p) => resolve(p));
const { loadPyodide } = await import(pathToFileURL(`${directory}/pyodide.mjs`));
const pyodide = await loadPyodide({ indexURL: directory });

await pyodide.loadPackage(pathToFileURL(wheel).href,
                          { messageCallback: () => {}, checkIntegrity: false });
const result = pyodide.runPython(`
import sys
from importlib.metadata import version

import guix_wasm_probe

try:
    guix_wasm_probe.mean([])
except ValueError as error:
    message = str(error)

f"{sys.version.split()[0]} {version('guix_wasm_probe')} " \
f"{guix_wasm_probe.mean([1, 2, 6])} {message}"
`);
assert.equal(result, "3.14.2 1.0 3.0 mean of an empty sequence");
console.log(`Pyodide ${pyodide.version}, Python ${result}`);
