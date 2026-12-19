#!/usr/bin/env node

import { spawnSync } from "node:child_process";
import { readFile, rm, writeFile } from "node:fs/promises";
import path from "node:path";
import { fileURLToPath } from "node:url";

const scriptDir = path.dirname(fileURLToPath(import.meta.url));
const projectDir = path.resolve(scriptDir, "..");
const excalidrawDir = path.resolve(
  process.env.EXCALIDRAW_DIR ?? path.join(projectDir, "..", "excalidraw"),
);
const scenePaths = process.argv.slice(2).map((name) => path.resolve(name));

if (scenePaths.length === 0) {
  throw new Error("Pass one or more .excalidraw paths to validate.");
}

for (const scenePath of scenePaths) {
  const scene = JSON.parse(await readFile(scenePath, "utf8"));
  if (
    scene.type !== "excalidraw" ||
    scene.version !== 2 ||
    !Array.isArray(scene.elements) ||
    typeof scene.files !== "object"
  ) {
    throw new Error(`${scenePath} is not an Excalidraw v2 scene`);
  }
}

const temporaryTestName = `clexdraw-roundtrip-${process.pid}.test.ts`;
const temporaryTestPath = path.join(excalidrawDir, temporaryTestName);
const temporaryTestSource = `import fs from "node:fs";
import { reseed } from "@excalidraw/common";
import { restoreElements } from "./packages/excalidraw/data/restore";
import { exportScene, serializeSvg } from "./packages/excalidraw/scene/export";

it("restores and renders Clexdraw saves as editable Excalidraw scenes", async () => {
  const scenePaths = JSON.parse(process.env.CLEXDRAW_SCENE_PATHS!);
  for (const scenePath of scenePaths) {
    const scene = JSON.parse(fs.readFileSync(scenePath, "utf8"));
    reseed(20261217);
    const restored = restoreElements(scene.elements, null, {
      repairBindings: true,
      refreshDimensions: true,
    });
    const restoredById = new Map(restored.map((element) => [element.id, element]));

    for (const input of scene.elements) {
      if (input.isDeleted) continue;
      const element = restoredById.get(input.id);
      if (!element) throw new Error(scenePath + " lost element " + input.id);
      if (input.containerId) {
        const container = restoredById.get(input.containerId);
        if (!container?.boundElements?.some((binding) => binding.id === input.id)) {
          throw new Error(scenePath + " lost text container " + input.id);
        }
      }
      for (const key of ["startBinding", "endBinding"]) {
        const targetId = input[key]?.elementId;
        if (targetId) {
          if (element[key]?.elementId !== targetId || !restoredById.has(targetId)) {
            throw new Error(scenePath + " lost connector binding " + input.id);
          }
          const target = restoredById.get(targetId);
          if (!target?.boundElements?.some((binding) => binding.id === input.id)) {
            throw new Error(scenePath + " lost reverse binding " + input.id);
          }
        }
      }
    }

    const svg = await exportScene({
      type: "svg",
      data: { elements: restored, appState: scene.appState, files: scene.files },
      config: {
        padding: 20,
        scale: 1,
        skipInliningFonts: true,
        embedScene: false,
        frames: { name: true, outline: true, clip: true },
      },
    });
    const serialized = serializeSvg(svg);
    const parsed = new DOMParser().parseFromString(serialized, "image/svg+xml");
    if (parsed.querySelector("parsererror")) {
      throw new Error(scenePath + " produced invalid SVG XML");
    }
  }
}, 120_000);
`;

try {
  await writeFile(temporaryTestPath, temporaryTestSource, { flag: "wx" });
  const result = spawnSync(
    path.join(excalidrawDir, "node_modules", ".bin", "vitest"),
    ["run", temporaryTestName, "--watch=false"],
    {
      cwd: excalidrawDir,
      env: {
        ...process.env,
        CI: "1",
        CLEXDRAW_SCENE_PATHS: JSON.stringify(scenePaths),
      },
      stdio: "inherit",
    },
  );
  if (result.error) throw result.error;
  if (result.status !== 0) {
    throw new Error(`Excalidraw round-trip validation exited with ${result.status}`);
  }
  console.log(`Validated ${scenePaths.length} Clexdraw scene(s) with Excalidraw.`);
} finally {
  await rm(temporaryTestPath, { force: true });
}
