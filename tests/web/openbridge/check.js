// Run in Node.js, where Lit loads its stand-ins for the DOM: the components
// register themselves and render, and Vue renders the wrapped button.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { createSSRApp } from "vue";
import { renderToString } from "vue/server-renderer";
import "@oicl/openbridge-webcomponents/dist/components/top-bar/top-bar.js";
import "@oicl/openbridge-webcomponents/dist/navigation-instruments/compass/compass.js";
import { App } from "./app.js";

for (const name of ["obc-button", "obc-top-bar", "obc-compass"]) {
  const Component = customElements.get(name);
  assert.ok(Component, `${name} is not registered`);
  assert.ok(Component.elementStyles.length > 0, `${name} has no styles`);
}

const button = new (customElements.get("obc-button"))();
button.variant = "raised";
assert.ok(button.render().strings.join("").includes("<slot"),
          "obc-button renders no slot");

const html = await renderToString(createSSRApp(App));
assert.match(html, /<obc-button[^>]*>.*Start.*<\/obc-button>/s);

// The bundle has the version under test, and one copy of each library: two
// copies of Lit or Vue would be two instances at run time.
const [metafile, expected] = process.argv.slice(2);
const inputs = Object.keys(JSON.parse(readFileSync(metafile)).inputs);
for (const library of ["lit-html", "@lit/reactive-element", "@vue/reactivity",
                       "@oicl/openbridge-webcomponents"]) {
  const copies = new Set(inputs.map((i) => i.split(`node_modules/${library}/`))
                               .filter((p) => p.length > 1).map((p) => p[0]));
  assert.equal(copies.size, 1, `${copies.size} copies of ${library}`);
}
const root = inputs.find((i) => i.includes("/@oicl/openbridge-webcomponents/dist/"))
                   .split("/dist/")[0];
const { version, license } = JSON.parse(readFileSync(`${root}/package.json`));
assert.equal(`${version} ${license}`, expected);
console.log(`  ok: ${version} (${license}), ${inputs.length} modules bundled`);
