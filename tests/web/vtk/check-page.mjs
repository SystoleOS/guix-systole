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
//   no-link    no shader program links: the page must show the reason;
//   again      the same with draw-again.py: Python must survive it;
//   empty      WebGL works, but nothing is drawn: the page must say so;
//   hidden     the browser gives noise instead of the picture, as protection
//              against fingerprinting does: the page must not trust it;
//   simulated  WebGL works and the picture is not empty;
//   many       the same with draw-many.py.
//
// For the cases `again' and `many', scene.py is a copy of the file named.
//
// The stand-in for WebGL has the limits of Firefox with that protection, and
// checks that the values that shaders pass on fit in them.
//
// None of them shows that VTK draws.
import { readFileSync, writeFileSync } from "node:fs";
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
          drawImage() { this.picture = kind !== "empty"; },
          fillRect() {},
          getImageData(x, y, w, h) {
            const data = new Uint8ClampedArray(4 * w * h);
            for (let i = 0; i < data.length; i += 4) {
              data.set([0x80, 0x40, 0x20, 0xff], i);
              if (kind === "hidden") data.set([i * 7, i * 5, i * 3], i);
              if (this.picture && i > data.length / 2) data[i] = 0;
            }
            return { data };
          },
        };
      }
      if (kind === "no-webgl" || (kind === "no-context" && id === "view")) return null;
      this.context ??= simulatedGL(this);
      return this.context;
    },
  };
}

// As in Firefox with protection against fingerprinting: few varyings, small
// textures.
const VARYINGS = 8;
const TEXTURE = 2048;

// Whether the varyings that the fragment shader uses fit in the limit, packed
// as appendix A.7 of the GLSL ES 1.00 specification says, which browsers check.
function varyingsFit(fragment) {
  const code = fragment.replace(/\/\/.*$/gm, "");
  const varyings = [];
  const size = { float: [1, 1], int: [1, 1], uint: [1, 1], vec2: [2, 1], vec3: [3, 1],
    vec4: [4, 1], ivec4: [4, 1], mat2: [2, 2], mat3: [3, 3],
    mat3x4: [4, 3], mat4: [4, 4] };
  const declaration = /^\s*(?:(?:flat|smooth|centroid)\s+)*in\s+(?:(?:highp|mediump|lowp)\s+)?(\w+)\s+(\w+)\s*(?:\[(\d+)\])?\s*;/gm;
  for (const [, type, name, count] of code.matchAll(declaration)) {
    if (!size[type]) throw new Error(`varying of unknown type ${type}`);
    // Used: named again, but not only as a local variable that hides it.
    const uses = code.match(new RegExp(`\\b${name}\\b`, "g")).length;
    const hidden = new RegExp(`^\\s*\\w+ ${name} =`, "m").test(code);
    if (uses < 2 || hidden) continue;
    const [columns, rows] = size[type];
    varyings.push({ name, columns, rows: rows * Number(count ?? 1) });
  }
  // The rule counts these too.
  for (const [name, columns] of [["gl_FragCoord", 4], ["gl_PointCoord", 2],
    ["gl_FrontFacing", 1]]) {
    if (code.includes(name)) varyings.push({ name, columns, rows: 1 });
  }
  varyings.sort((a, b) => b.columns - a.columns || b.rows - a.rows);
  const grid = Array.from({ length: VARYINGS }, () => [0, 0, 0, 0]);
  return varyings.every(({ columns, rows }) => {
    for (let column = 0; column + columns <= 4; column += 1) {
      for (let row = 0; row + rows <= VARYINGS; row += 1) {
        const cells = grid.slice(row, row + rows);
        if (cells.every((line) => line.slice(column, column + columns).every((x) => !x))) {
          cells.forEach((line) => line.fill(1, column, column + columns));
          return true;
        }
      }
    }
    return false;
  });
}

const TOO_MANY = "Statically used varyings do not fit within packing limits.";
let calls = 0;
// With SHADERS=DIRECTORY, write the shader programs there, to check them with
// a compiler for GLSL.
let record;
if (process.env.SHADERS) {
  let count = 0;
  const parts = new Map();
  record = (name, [first, second]) => {
    if (name === "shaderSource") first.source = second;
    if (name === "attachShader") parts.set(first, [...(parts.get(first) ?? []), second]);
    if (name === "linkProgram") {
      count += 1;
      for (const shader of parts.get(first)) {
        const kind = shader.source.includes("gl_Position") ? "vert" : "frag";
        writeFileSync(`${process.env.SHADERS}/${count}.${kind}`, shader.source);
      }
    }
  };
}
function simulatedGL(canvas) {
  const parameters = {
    0x1f00: "simulated", 0x1f01: "simulated", 0x1f02: "WebGL 2.0 (simulated)",
    0x8b8c: "WebGL GLSL ES 3.00 (simulated)",
    0x821b: 3, 0x821c: 0, 0x0d33: TEXTURE, 0x8dfc: VARYINGS, 0x8872: 16, 0x8b4d: 32, 0x8824: 8,
    0x8cdf: 8, 0x8d57: 4, 0x0d52: 8, 0x0d53: 8, 0x0d54: 8, 0x0d55: 8,
    0x0ba2: new Int32Array([0, 0, 800, 600]), 0x0c10: new Int32Array([0, 0, 800, 600]),
    0x0c22: new Float32Array(4), 0x0c23: [true, true, true, true],
    0x0d3a: new Int32Array([TEXTURE, TEXTURE]), 0x846e: new Float32Array([1, 1]),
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
    shaderSource: (shader, source) => { shader.source = source; },
    createProgram: () => ({ shaders: [] }),
    attachShader: (program, shader) => { program.shaders.push(shader); },
    detachShader: (program, shader) => {
      program.shaders = program.shaders.filter((other) => other !== shader);
    },
    linkProgram: (program) => {
      const fragment = program.shaders.find((s) => !s.source.includes("gl_Position"));
      program.linked = !["no-link", "again"].includes(kind) && varyingsFit(fragment.source);
    },
    // Without attributes, uniforms or uniform blocks.
    getProgramParameter: (program, name) => (name === 0x8b82 ? program.linked : 0),
    getShaderInfoLog: () => "",
    getProgramInfoLog: (program) => (program.linked ? "" : TOO_MANY),
    getAttribLocation: () => 0, getUniformBlockIndex: () => 0xffffffff,
    clientWaitSync: () => 0x911a,
  };
  const isObject = (value) => typeof value === "object" && value !== null;
  const shaderCall = (name) => /Shader$|^(shaderSource|linkProgram|validateProgram)$/.test(name)
    && !name.startsWith("create") && !name.startsWith("is") && name !== "deleteShader";
  const own = Object.assign(Object.create(WebGL2RenderingContext.prototype), {
    canvas, drawingBufferWidth: 800, drawingBufferHeight: 600,
    MAX_VARYING_VECTORS: 0x8dfc, MAX_TEXTURE_SIZE: 0x0d33, RENDERER: 0x1f01 });
  return new Proxy(own, {
    get(target, name) {
      if (name in target || typeof name !== "string") return target[name];
      if (name === "simulate") return simulate;
      return (...args) => simulate(name, args);
    },
  });
  function simulate(name, args) {
    calls += 1;
    if (kind === "gl-error" && name === "linkProgram") {
      throw new TypeError("simulated error in linkProgram");
    }
    // As in a browser: null instead of a shader or program is a TypeError.
    if (shaderCall(name)) {
      const objects = /^(attach|detach)Shader$/.test(name) ? 2 : 1;
      for (let i = 0; i < objects; i += 1) {
        if (!isObject(args[i])) {
          throw new TypeError(`WebGL2RenderingContext.${name}: ` +
            `Argument ${i + 1} is not an object.`);
        }
      }
    }
    record?.(name, args);
    if (name in results) return results[name](...args);
    return name.startsWith("create") ? {} : null;
  }
}

// The page replaces these in the prototype.
globalThis.WebGL2RenderingContext = class {
  shaderSource(...args) { return this.simulate("shaderSource", args); }
  compileShader(...args) { return this.simulate("compileShader", args); }
  linkProgram(...args) { return this.simulate("linkProgram", args); }
};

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
  "no-link": /^Failed in step “Draw the ball”: .*do not fit within packing limits/,
  "empty": /^Failed in step “Draw the ball”: .*the picture is empty$/,
  "hidden": /^All steps ran .*Do you see the picture/,
  "again": /^All steps ran \(2 attempts\)/,
  "simulated": /^Ready: \d+ triangles/,
  "many": /^Ready: \d+ drawings/,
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
