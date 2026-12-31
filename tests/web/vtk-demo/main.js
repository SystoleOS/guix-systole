import { loadPyodide } from "./pyodide/pyodide.mjs";

const status = document.getElementById("status");
const canvas = document.getElementById("view");
canvas.addEventListener("contextmenu", (event) => event.preventDefault());

try {
  const start = performance.now();
  status.textContent = "Loading Python…";
  const pyodide = await loadPyodide({ indexURL: "./pyodide/" });
  status.textContent = "Loading VTK…";
  const wheel = (await (await fetch("wheel.txt")).text()).trim();
  await pyodide.loadPackage(new URL(wheel, location.href).href,
                            { checkIntegrity: false });
  status.textContent = "Computing…";
  await pyodide.runPythonAsync(await (await fetch("scene.py")).text());
  const seconds = ((performance.now() - start) / 1000).toFixed(1);
  status.textContent =
    `Ready after ${seconds} s: ${pyodide.globals.get("summary")}`;

  // Give VTK the mouse events, once per frame.
  const processEvents = pyodide.runPython("interactor.ProcessEvents");
  const frame = () => { processEvents(); requestAnimationFrame(frame); };
  requestAnimationFrame(frame);
} catch (error) {
  status.className = "error";
  status.textContent = `Failed: ${error}`;
  throw error;
}
