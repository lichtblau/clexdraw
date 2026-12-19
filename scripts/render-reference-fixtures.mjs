#!/usr/bin/env node

import { spawnSync } from "node:child_process";
import {
  copyFile,
  mkdir,
  mkdtemp,
  readFile,
  readdir,
  rm,
  unlink,
  writeFile,
} from "node:fs/promises";
import { tmpdir } from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";

const scriptDir = path.dirname(fileURLToPath(import.meta.url));
const projectDir = path.resolve(scriptDir, "..");
const fixtureDir = path.join(projectDir, "tests", "fixtures");
const outputDir = path.join(fixtureDir, "reference");
const excalidrawDir = path.resolve(
  process.env.EXCALIDRAW_DIR ?? path.join(projectDir, "..", "excalidraw"),
);

const fixtureNames = (await readdir(fixtureDir))
  .filter((name) => name.endsWith(".excalidraw"))
  .sort();

if (fixtureNames.length === 0) {
  throw new Error(`No .excalidraw scenes found in ${fixtureDir}`);
}

for (const name of fixtureNames) {
  const scene = JSON.parse(await readFile(path.join(fixtureDir, name), "utf8"));
  if (
    scene.type !== "excalidraw" ||
    scene.version !== 2 ||
    !Array.isArray(scene.elements) ||
    typeof scene.files !== "object"
  ) {
    throw new Error(`${name} is not an Excalidraw v2 scene`);
  }
  const ids = scene.elements.map((element) => element.id);
  if (ids.some((id) => typeof id !== "string" || id.length === 0)) {
    throw new Error(`${name} contains an element without a stable ID`);
  }
  if (new Set(ids).size !== ids.length) {
    throw new Error(`${name} contains duplicate element IDs`);
  }
}

const temporaryTestName = `clexdraw-reference-${process.pid}.test.ts`;
const temporaryTestPath = path.join(excalidrawDir, temporaryTestName);
const stagingDir = await mkdtemp(path.join(tmpdir(), "clexdraw-reference-"));

const temporaryTestSource = `import fs from "node:fs";
import path from "node:path";

import { reseed } from "@excalidraw/common";
import {
  exportScene,
  serializeSvg,
} from "./packages/excalidraw/scene/export";

it("renders every Clexdraw fixture through Excalidraw exportScene", async () => {
  const inputDir = process.env.CLEXDRAW_FIXTURE_DIR!;
  const outputDir = process.env.CLEXDRAW_REFERENCE_OUTPUT_DIR!;
  const names = fs.readdirSync(inputDir)
    .filter((name) => name.endsWith(".excalidraw"))
    .sort();

  for (const name of names) {
    reseed(20261217);
    const scene = JSON.parse(
      fs.readFileSync(path.join(inputDir, name), "utf8"),
    );
    const svg = await exportScene({
      type: "svg",
      data: {
        elements: scene.elements,
        appState: scene.appState,
        files: scene.files,
      },
      config: {
        padding: 20,
        scale: 1,
        skipInliningFonts: true,
        embedScene: false,
        frames: { name: true, outline: true, clip: true },
      },
    });
    const serialized = serializeSvg(svg);
    const parsed = new DOMParser().parseFromString(
      serialized,
      "image/svg+xml",
    );
    if (parsed.querySelector("parsererror")) {
      throw new Error(name + " produced invalid SVG XML");
    }
    const outputName = name.slice(0, -".excalidraw".length) + ".svg";
    fs.writeFileSync(path.join(outputDir, outputName), serialized + "\\n");
  }
}, 120_000);
`;

try {
  await writeFile(temporaryTestPath, temporaryTestSource, { flag: "wx" });
  const result = spawnSync(
    "corepack",
    [
      "pnpm",
      "exec",
      "vitest",
      "run",
      temporaryTestName,
      "--watch=false",
    ],
    {
      cwd: excalidrawDir,
      env: {
        ...process.env,
        CI: "1",
        CLEXDRAW_FIXTURE_DIR: fixtureDir,
        CLEXDRAW_REFERENCE_OUTPUT_DIR: stagingDir,
      },
      stdio: "inherit",
    },
  );
  if (result.error) {
    throw result.error;
  }
  if (result.status !== 0) {
    throw new Error(`Vitest reference export exited with ${result.status}`);
  }

  for (const name of fixtureNames) {
    const outputName = `${name.slice(0, -".excalidraw".length)}.svg`;
    const stagedPath = path.join(stagingDir, outputName);
    const svg = await readFile(stagedPath, "utf8");
    if (
      !svg.startsWith("<svg") ||
      !svg.includes("svg-source:excalidraw") ||
      !svg.endsWith("</svg>\n")
    ) {
      throw new Error(`${outputName} is missing or is not an Excalidraw SVG`);
    }
  }

  await mkdir(outputDir, { recursive: true });
  for (const name of await readdir(outputDir)) {
    if (name.endsWith(".svg")) {
      await unlink(path.join(outputDir, name));
    }
  }
  for (const name of fixtureNames) {
    const outputName = `${name.slice(0, -".excalidraw".length)}.svg`;
    await copyFile(
      path.join(stagingDir, outputName),
      path.join(outputDir, outputName),
    );
    console.log(path.relative(projectDir, path.join(outputDir, outputName)));
  }
  console.log(
    `Rendered ${fixtureNames.length} scenes with Excalidraw exportScene.`,
  );
} finally {
  await rm(stagingDir, { recursive: true, force: true });
  await rm(temporaryTestPath, { force: true });
}
