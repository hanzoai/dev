import * as NodeFS from "node:fs";
import * as NodePath from "node:path";

const root = NodePath.resolve(import.meta.dirname, "..");
const dist = NodePath.resolve(root, "dist");

for (const required of [
  "core.js",
  "keymap.js",
  "index.css",
  "builder/index.js",
  "builder/index.d.ts",
]) {
  const full = NodePath.resolve(dist, required);
  if (!NodeFS.existsSync(full)) {
    console.error(`@hanzo/dev assemble: missing required build output ${required}`);
    process.exit(1);
  }
}

NodeFS.copyFileSync(NodePath.resolve(root, "core.d.ts"), NodePath.resolve(dist, "core.d.ts"));
NodeFS.copyFileSync(NodePath.resolve(root, "keymap.d.ts"), NodePath.resolve(dist, "keymap.d.ts"));

NodeFS.writeFileSync(
  NodePath.resolve(dist, "index.js"),
  'export * from "./core.js";\nexport * from "./builder/index.js";\n',
  "utf8",
);

NodeFS.writeFileSync(
  NodePath.resolve(dist, "index.d.ts"),
  'export * from "./core.js";\nexport * from "./builder/index.js";\n',
  "utf8",
);

console.log("@hanzo/dev dist assembled: index.js, index.d.ts, core.d.ts, keymap.d.ts");
