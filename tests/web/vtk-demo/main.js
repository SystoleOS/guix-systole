// Run the scene step by step.  A step is named on the page before it starts:
// VTK runs in the thread of the page, so a step that hangs freezes the page.

const LIMIT = 60; // seconds until a step that does not freeze counts as stuck
const page = (id) => document.getElementById(id);

function log(text) {
  page("log").textContent += `${String(text).slice(0, 2000)}\n`;
}

function finish(kind, text) {
  if (page("result").className !== "error") {
    page("result").className = kind;
    page("result").textContent = text;
  }
}

// An error in WebGL ends Pyodide, and then the promise of the Python code is
// never settled.  Such an error only arrives here.
let fail;
const failure = new Promise((_, reject) => { fail = reject; });
failure.catch(() => {});
let current = "start";
function report(error) {
  const text = error?.message ?? String(error);
  log(`ERROR in step “${current}”: ${error?.stack ?? text}`);
  finish("error", `Failed in step “${current}”: ${text.trim().split("\n").pop()}`);
  fail(error);
}
addEventListener("error", (event) => report(event.error ?? event.message));
addEventListener("unhandledrejection", (event) => report(event.reason));

// Let the browser show the page.  A hidden page gets no animation frames.
const paint = () => Promise.race([
  new Promise((done) => requestAnimationFrame(() => setTimeout(done))),
  new Promise((done) => setTimeout(done, 300))]);

async function step(name, action) {
  current = name;
  const line = document.createElement("li");
  line.textContent = `${name}: running…`;
  page("steps").append(line);
  finish("", `${name}…`);
  await paint();
  const start = performance.now();
  const seconds = () => ((performance.now() - start) / 1000).toFixed(1);
  const timer = setTimeout(() => report(
    new Error(`no answer after ${LIMIT} s`)), LIMIT * 1000);
  try {
    const result = await Promise.race([failure, (async () => action())()]);
    line.className = "ok";
    line.textContent = `${name}: done in ${seconds()} s${result ? `, ${result}` : ""}`;
  } catch (error) {
    line.className = "error";
    line.textContent = `${name}: FAILED after ${seconds()} s`;
    throw error;
  } finally {
    clearTimeout(timer);
  }
}

function checkWebGL() {
  const gl = document.createElement("canvas").getContext("webgl2");
  if (!gl) {
    throw new Error("this browser gives no WebGL 2, which VTK needs to draw. " +
      "In LibreWolf or Firefox see webgl.disabled in about:config; " +
      "or try another browser");
  }
  const info = gl.getExtension("WEBGL_debug_renderer_info");
  const renderer = gl.getParameter(info ? info.UNMASKED_RENDERER_WEBGL : gl.RENDERER);
  gl.getExtension("WEBGL_lose_context")?.loseContext();
  return `renderer: ${renderer}`;
}

// Part of the canvas that differs from its corner.  To be read right after
// drawing: later the browser may have cleared it.
function drawnPart() {
  const copy = document.createElement("canvas");
  copy.width = 80;
  copy.height = 60;
  const context = copy.getContext("2d");
  context.drawImage(page("view"), 0, 0, copy.width, copy.height);
  const { data } = context.getImageData(0, 0, copy.width, copy.height);
  let count = 0;
  for (let i = 0; i < data.length; i += 4) {
    if ([0, 1, 2].some((c) => Math.abs(data[i + c] - data[c]) > 12)) count += 1;
  }
  return Math.round(100 * count / (data.length / 4));
}

async function run() {
  log(navigator.userAgent);
  page("view").addEventListener("contextmenu", (event) => event.preventDefault());
  page("view").addEventListener("webglcontextlost",
    () => report(new Error("the browser took the WebGL context away")));

  let pyodide, drawn;
  await step("Check WebGL 2", checkWebGL);
  await step("Load Python", async () => {
    const { loadPyodide } = await import("./pyodide/pyodide.mjs");
    pyodide = await loadPyodide({ indexURL: "./pyodide/", stdout: log, stderr: log });
  });
  await step("Load the VTK wheel", async () => {
    const wheel = (await (await fetch("wheel.txt", { cache: "no-cache" })).text()).trim();
    await pyodide.loadPackage(new URL(wheel, location.href).href, {
      checkIntegrity: false, messageCallback: log, errorCallback: log });
  });
  await step("Read the scene", async () => {
    pyodide.runPython(await (await fetch("scene.py", { cache: "no-cache" })).text());
  });
  for (const [name, action] of pyodide.runPython("steps").toJs()) {
    await step(name, () => {
      const result = action();
      if (!name.startsWith("Draw")) return result;
      drawn = drawnPart();
      return `${drawn} % of the picture is not background`;
    });
  }

  // Give VTK the mouse events, once per frame.
  const processEvents = pyodide.runPython("process_events");
  const frame = () => { processEvents(); requestAnimationFrame(frame); };
  current = "Mouse events";
  requestAnimationFrame(frame);
  if (drawn > 5) {
    finish("ok", `Ready: ${pyodide.runPython("summary()")}`);
  } else {
    finish("error", "All steps ran without an error, but the picture is empty");
  }
}

run().catch(report);
