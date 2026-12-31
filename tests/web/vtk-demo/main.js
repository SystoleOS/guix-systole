// Run the scene step by step.  A step is named on the page before it starts:
// VTK runs in the thread of the page, so a step that hangs freezes the page.

const LIMIT = 60; // seconds until a step that does not freeze counts as stuck
const page = (id) => document.getElementById(id);

const problems = []; // what VTK and WebGL complained about
let browser = navigator.userAgent;

function log(text) {
  page("log").textContent += `${String(text).slice(0, 2000)}\n`;
  const error = /ERR\|\s*(.*)/.exec(text);
  if (error) problems.push(`VTK: ${error[1]}`);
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

// VTK only prints a message when the browser refuses a shader, and draws
// nothing.  Note the reason that the browser gives.
const refused = []; // reasons
function watchShaders(gl) {
  const { compileShader, linkProgram } = gl;
  const note = (kind, text) => {
    refused.push(`${kind}: ${(text || "no reason given").trim()}`);
    problems.push(`refused ${refused.at(-1)}`);
  };
  gl.compileShader = function (shader) {
    compileShader.call(this, shader);
    if (!this.getShaderParameter(shader, 0x8b81)) { // COMPILE_STATUS
      note("shader", this.getShaderInfoLog(shader));
    }
  };
  gl.linkProgram = function (program) {
    linkProgram.call(this, program);
    if (!this.getProgramParameter(program, 0x8b82)) { // LINK_STATUS
      note("shader program", this.getProgramInfoLog(program));
    }
  };
}

// Let the browser show the page.  A hidden page gets no animation frames.
const paint = () => Promise.race([
  new Promise((done) => requestAnimationFrame(() => setTimeout(done))),
  new Promise((done) => setTimeout(done, 300))]);

async function step(name, action) {
  current = name;
  log(`— ${name}`);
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
    // All that is needed to find the cause, to copy in one go.
    const details = document.createElement("pre");
    details.textContent = [error?.message?.trim().split("\n").pop() ?? String(error),
      ...new Set(problems), browser].join("\n").slice(0, 1500);
    line.append(details);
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
  const limits = `renderer: ${renderer}, ${gl.getParameter(gl.MAX_VARYING_VECTORS)} ` +
    `varying vectors, textures up to ${gl.getParameter(gl.MAX_TEXTURE_SIZE)}`;
  gl.getExtension("WEBGL_lose_context")?.loseContext();
  browser += `\n${limits}`;
  return limits;
}

// Part of the picture that differs from its corner, in percent.
function differing(source) {
  const copy = document.createElement("canvas");
  copy.width = 80;
  copy.height = 60;
  const context = copy.getContext("2d");
  if (typeof source === "string") {
    context.fillStyle = source;
    context.fillRect(0, 0, copy.width, copy.height);
  } else {
    context.drawImage(source, 0, 0, copy.width, copy.height);
  }
  const { data } = context.getImageData(0, 0, copy.width, copy.height);
  let count = 0;
  for (let i = 0; i < data.length; i += 4) {
    if ([0, 1, 2].some((c) => Math.abs(data[i + c] - data[c]) > 12)) count += 1;
  }
  return Math.round(100 * count / (data.length / 4));
}

// Look at what VTK drew.  To be done right after drawing: later the browser
// may have cleared it.
let drawn; // percent, or undefined if the browser does not let us see it
function checkDrawing(refusedBefore) {
  const error = page("view").getContext("webgl2").getError();
  if (error) problems.push(`WebGL error 0x${error.toString(16)}`);
  if (refused.length > refusedBefore) {
    throw new Error(`the browser refused a shader of VTK: ${refused.at(-1)}`);
  }
  // Protection against fingerprinting gives a page noise instead of a picture.
  // Then a plain picture is not plain either.
  const plain = document.createElement("canvas").getContext("2d");
  plain.fillStyle = "#804020";
  plain.fillRect(0, 0, 1, 1);
  const [red, green, blue] = plain.getImageData(0, 0, 1, 1).data;
  const honest = red === 0x80 && green === 0x40 && blue === 0x20;
  drawn = honest && differing("#804020") === 0 ? differing(page("view")) : undefined;
  const note = error ? `, WebGL error 0x${error.toString(16)}` : "";
  return (drawn === undefined
    ? "this browser hides the picture from the page, so look yourself"
    : `${drawn} % of the picture is not background`) + note;
}

async function run() {
  log(navigator.userAgent);
  page("view").addEventListener("contextmenu", (event) => event.preventDefault());
  page("view").addEventListener("webglcontextlost",
    () => report(new Error("the browser took the WebGL context away")));

  await step("Check WebGL 2", checkWebGL);
  watchShaders(WebGL2RenderingContext.prototype);

  let pyodide;
  await step("Load Python", async () => {
    const { loadPyodide } = await import("./pyodide/pyodide.mjs");
    pyodide = await loadPyodide({ indexURL: "./pyodide/", stdout: log, stderr: log });
  });
  // One by one: a wheel may need libraries of those before it.
  const names = await (await fetch("wheel.txt", { cache: "no-cache" })).text();
  for (const name of names.trim().split(/\s+/)) {
    await step(`Load ${name.split("-", 2).join(" ")}`, async () => {
      await pyodide.loadPackage(new URL(name, location.href).href, {
        checkIntegrity: false, messageCallback: log, errorCallback: log });
    });
  }
  await step("Read the scene", async () => {
    pyodide.runPython(await (await fetch("scene.py", { cache: "no-cache" })).text());
  });
  for (const [name, action] of pyodide.runPython("steps").toJs()) {
    await step(name, () => {
      const before = refused.length;
      const result = action();
      return name.startsWith("Draw") ? checkDrawing(before) : result;
    });
    if (name.startsWith("Draw the ball") && drawn === 0) {
      throw new Error("VTK drew without an error, but the picture is empty");
    }
  }

  // Give VTK the mouse events, once per frame.
  const processEvents = pyodide.runPython("process_events");
  const frame = () => { processEvents(); requestAnimationFrame(frame); };
  current = "Mouse events";
  requestAnimationFrame(frame);
  const summary = pyodide.runPython("summary()");
  finish("ok", drawn === undefined
    ? `All steps ran (${summary}). Do you see the picture and the text?`
    : `Ready: ${summary}`);
}

run().catch(report);
