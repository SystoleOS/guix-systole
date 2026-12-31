// Run the demo page of vtk-web, that is its main.js, in Node.js with stand-ins
// for the parts of a browser that it uses, and check what it tells the reader.
//
// usage: node check-page.mjs PAGE-DIRECTORY CASE
//
// PAGE-DIRECTORY is as start.sh makes it, but with a copy of main.js, not a
// link: Node.js would look for ./pyodide next to the original.
//
// CASE is one of
//   no-webgl   the browser has no WebGL 2;
//   no-context it has, but the canvas gets no context;
//   gl-error   a WebGL function throws while VTK draws, which ends Pyodide;
//   simulated  every WebGL function "works" and draws nothing: the page must
//              get through all steps and then say that the picture is empty.
//
// None of them shows that VTK draws.
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

const directory = resolve(process.argv[2]);
const kind = process.argv[3];
process.chdir(directory); // for the relative addresses of the page

const elements = {};
function element(id) {
  return {
    id, style: {}, className: "", textContent: "", children: [],
    width: 800, height: 600, clientWidth: 800, clientHeight: 600,
    append(child) { this.children.push(child); },
    addEventListener() {}, removeEventListener() {},
    getBoundingClientRect: () => ({ left: 0, top: 0, width: 800, height: 600 }),
    getContext(type) {
      if (type === "2d") {
        return {
          drawImage() {},
          getImageData: (x, y, w, h) => ({ data: new Uint8ClampedArray(4 * w * h) }),
        };
      }
      if (kind === "no-webgl" || (kind === "no-context" && id === "view")) return null;
      return simulatedGL(this);
    },
  };
}

let calls = 0;
function simulatedGL(canvas) {
  const parameters = {
    0x1f00: "simulated", 0x1f01: "simulated", 0x1f02: "WebGL 2.0 (simulated)",
    0x8b8c: "WebGL GLSL ES 3.00 (simulated)",
    0x821b: 3, 0x821c: 0, 0x0d33: 8192, 0x8872: 16, 0x8b4d: 32, 0x8824: 8,
    0x8cdf: 8, 0x8d57: 4, 0x0d52: 8, 0x0d53: 8, 0x0d54: 8, 0x0d55: 8,
    0x0ba2: new Int32Array([0, 0, 800, 600]), 0x0c10: new Int32Array([0, 0, 800, 600]),
    0x0c22: new Float32Array(4), 0x0c23: [true, true, true, true],
    0x0d3a: new Int32Array([8192, 8192]), 0x846e: new Float32Array([1, 1]),
  };
  const results = {
    getParameter: (name) => parameters[name] ?? 0,
    getError: () => 0,
    getSupportedExtensions: () => ["EXT_color_buffer_float"],
    getExtension: (name) => (name === "EXT_color_buffer_float" ? {} : null),
    getContextAttributes: () => ({ alpha: false, depth: true, stencil: true }),
    isContextLost: () => false,
    checkFramebufferStatus: () => 0x8cd5,
    getShaderParameter: () => 1,
    // Linked, and without attributes, uniforms or uniform blocks.
    getProgramParameter: (_, name) => (name === 0x8b82 || name === 0x8b83 ? true : 0),
    getShaderInfoLog: () => "", getProgramInfoLog: () => "",
    getAttribLocation: () => 0, getUniformBlockIndex: () => 0xffffffff,
    clientWaitSync: () => 0x911a,
  };
  const own = { canvas, drawingBufferWidth: 800, drawingBufferHeight: 600 };
  return new Proxy(own, {
    get(target, name) {
      if (name in target || typeof name !== "string") return target[name];
      return (...args) => {
        calls += 1;
        if (kind === "gl-error" && name === "linkProgram") {
          throw new TypeError("simulated error in linkProgram");
        }
        if (name in results) return results[name](...args);
        return name.startsWith("create") ? {} : null;
      };
    },
  });
}

globalThis.document = {
  getElementById: (id) => (elements[id] ??= element(id)),
  querySelector: (selector) => document.getElementById(selector.slice(1)),
  createElement: (name) => element(name),
  addEventListener() {}, removeEventListener() {},
};
for (const name of ["Renderbuffer", "Texture", "Framebuffer", "Buffer"]) {
  globalThis[`WebGL${name}`] = class {};
}
globalThis.location = { href: pathToFileURL(`${directory}/`).href };
globalThis.screen = { width: 1920, height: 1080 };
globalThis.requestAnimationFrame = (callback) => setTimeout(callback, 16);
const listeners = {};
globalThis.addEventListener = (type, listener) => { listeners[type] = listener; };
process.on("unhandledRejection", (reason) => listeners.unhandledrejection({ reason }));
process.on("uncaughtException", (error) => listeners.error({ error }));
globalThis.fetch = async (name) => ({
  text: async () => {
    // Pyodide takes a global `window' for a browser, so only define it now.
    if (name === "scene.py") {
      globalThis.window = {
        devicePixelRatio: 1, addEventListener() {}, removeEventListener() {} };
    }
    return readFileSync(`${directory}/${name}`, "utf8");
  },
});

await import(pathToFileURL(`${directory}/main.js`));
const { result, log, steps } = elements;
const expected = {
  "no-webgl": /^Failed in step “Check WebGL 2”: this browser gives no WebGL 2/,
  "no-context": /^Failed in step “Create the WebGL context”: .*no WebGL 2 context/,
  "gl-error": /^Failed in step “Draw the ball”: .*simulated error in linkProgram/,
  "simulated": /^All steps ran without an error, but the picture is empty$/,
}[kind];
for (let i = 0; i < 500 && result.className === ""; i += 1) {
  await new Promise((done) => setTimeout(done, 100));
}
if (process.env.VERBOSE) {
  console.log(steps.children.map((line) => line.textContent).join("\n"));
  console.log(log.textContent);
}
if (!expected.test(result.textContent)) {
  console.error(`FAILED: page, ${kind}: ${result.textContent}\n${log.textContent}`);
  process.exit(1); // an exception would go to the page
}
console.log(`ok: page, ${kind}: ${result.textContent} (${calls} WebGL calls)`);
process.exit(0);
