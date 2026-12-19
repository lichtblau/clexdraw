# Phase II fixtures

These scenes use the Excalidraw v2 envelope. The eight numbered fixtures use
`source: "https://excalidraw.com"`, stable element IDs, seeds, version nonces,
timestamps, and fractional indexes. `hello.excalidraw` is the pre-existing Phase
I smoke-test scene; it is included in reference generation so every top-level
`.excalidraw` file has an SVG counterpart.

The native UX walkthrough uses [the sample drawing](ux/dummy.excalidraw) in its
own directory so the file picker can open it independently of the rendering fixtures.

## Coverage

| Scene | Coverage |
| --- | --- |
| `01-basic-shapes.excalidraw` | Rectangle, ellipse, diamond, polyline, arrow and arrowheads, rounded corners, and standalone text. |
| `02-styles-transforms.excalidraw` | Stroke/fill colors; hachure, cross-hatch, and solid fills; solid/dashed/dotted strokes; roughness and opacity; rotated and overlapping elements. |
| `03-text-connectors.excalidraw` | Unicode standalone multiline text, labels bound to a rectangle and diamond, and a labeled arrow with both endpoint bindings and a label binding. |
| `04-freehand-groups.excalidraw` | Two freehand strokes with simulated and recorded pressure, variable/constant stroke options, and nested `group-strokes` / `group-card` memberships. |
| `05-frame-clipping.excalidraw` | Named frame, two `frameId` children, and a rotated child extending beyond the frame edge to exercise export clipping. |
| `06-images.excalidraw` | Embedded PNG and JPEG image elements, scaling, rotation, and labels. Both assets are inline, self-generated 2×2 color-quadrant data URLs (84-byte PNG and 707-byte JPEG), so no network or external asset files are needed. |
| `07-empty.excalidraw` | Empty element and file collections. |
| `08-unsupported-preservation.excalidraw` | An inert embeddable, an unknown `future-widget` element, and unknown scene/app-state/element/custom-data fields containing nulls, true/false values, empty objects, and empty arrays. |

The unknown widget is intentionally omitted by Excalidraw's restore/export path;
the embeddable is exported as an inert placeholder. The SVG is only a visual
reference. The original `.excalidraw` JSON is the authoritative input for
round-trip and unknown-field preservation tests.

## Regenerating reference SVGs

The checked-in references were generated with Excalidraw reference checkout
commit `0d0121807d4ba7ec50b87f70f2cfcb9dc8817a91` and its installed
dependencies. From this repository, with Node 24 enabled:

```sh
cd /home/david/src/clexdraw
source /home/david/.nvm/nvm.sh
node scripts/render-reference-fixtures.mjs
```

The generator discovers every top-level `tests/fixtures/*.excalidraw` file in
lexical order and writes `tests/fixtures/reference/<scene-name>.svg`. Set
`EXCALIDRAW_DIR` if the reference checkout is not
`/home/david/src/excalidraw`.

It invokes `corepack pnpm exec vitest run` in the reference checkout using a
temporary test, which is removed in a `finally` block. Vitest/jsdom supplies the
same environment as Excalidraw's export tests. Each scene goes through the real
`exportScene({ type: "svg", ... })` implementation in
`packages/excalidraw/scene/export` and Excalidraw's `serializeSvg`; there is no
fixture-specific or hand-written renderer. Export uses scale 1, 20-pixel
padding, the scene background, and frame names/outlines/clipping. Font inlining
and scene embedding are disabled to keep the references compact. Excalidraw's
test PRNG is reseeded before each scene so temporary frame-label IDs are stable.

Generation stages all output outside the repository, validates SVG XML and the
Excalidraw provenance marker, and only then replaces the reference SVGs. Two
consecutive generation runs at the recorded revision produced byte-identical
files, and all nine generated SVGs were parsed successfully as XML.
