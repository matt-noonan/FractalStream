// The engine's worker: runs the engine (fractalstream-ui-web, a wasm
// reactor module) off the page's thread, with a pool of kernel workers
// for the wasm backend, and passes messages between it and the page
// (see protocol.ts).
//
// It does for the browser what dev-tools/wasm/run-node.mjs does for Node.

import { WASI, OpenFile, File, ConsoleStdout } from "@bjorn3/browser_wasi_shim";
import { createPool } from "./worker-pool.mjs";
import { createGpu } from "./gpu.mjs";
import { deflateArchive, inflateArchive, isZip } from "./archive.js";
import type { Request, Message, Patch } from "./protocol.js";

const scope = self as unknown as DedicatedWorkerGlobalScope;
const here = (name: string) => new URL(name, import.meta.url);

function send(message: Message, transfer: Transferable[] = []) {
  scope.postMessage(message, transfer);
}

async function fetchBytes(name: string): Promise<ArrayBuffer> {
  const response = await fetch(here(name));
  if (!response.ok) throw new Error(`couldn't load ${name}: ${response.status}`);
  return response.arrayBuffer();
}

// The engine. It's made first, before the kernel workers, so that its
// memory is: WebKit has a few memories that can grow in place (to a
// process), and gives them out in the order they're made; any other is
// copied, all of it, each time it grows, which a garbage collection does a
// megabyte at a time (so that one took about 0.8 s, instead of 25 ms). It's
// started below, once there's what it uses.
const wasi = new WASI(["fractalstream-web"], [], [
  new OpenFile(new File([])),
  ConsoleStdout.lineBuffered((line) => console.log(line)),
  ConsoleStdout.lineBuffered((line) => console.warn(line)),
], { debug: false });
const __exports: Record<string, any> = {};
const glue = await import(here("fractalstream-web.js").href);
const { instance } = await WebAssembly.instantiate(await fetchBytes("fractalstream-web.wasm"), {
  ghc_wasm_jsffi: glue.default(__exports),
  wasi_snapshot_preview1: wasi.wasiImport,
});

// The kernel workers: one per core, keeping one core for this thread and
// one for the page.
const workerCount = Math.max(1, (navigator.hardwareConcurrency || 2) - 2);
function makeWorker() {
  const w = new Worker(here("kernel-worker.mjs"), { type: "module" });
  return {
    post: (m: unknown, transfer: Transferable[]) => w.postMessage(m, transfer),
    onMessage: (f: (m: any) => void) => w.addEventListener("message", (e) => f(e.data)),
    terminate: () => w.terminate(),
  };
}
const pool = createPool(Array.from({ length: workerCount }, makeWorker), makeWorker);

const g = globalThis as any;
g.fractalstreamWorkers = pool;
// The GPU, if there is one, for the GPU backends (see Backend.Wasm.Gpu).
g.fractalstreamGpu = await createGpu().catch((e: unknown) => ({ error: `No GPU: ${e}` }));
send({ type: "gpu", error: g.fractalstreamGpu.error ?? null });
// What kernels on this thread import (see Backend.Wasm).
g.fractalstreamMath = (await WebAssembly.instantiate(await fetchBytes("libm.wasm"))).instance.exports;
g.fractalstreamAutocolor = await WebAssembly.compile(await fetchBytes("autocolor.wasm"));

// What the engine posts.
g.fractalstreamPost = (json: string) => send(JSON.parse(json));
// (a viewer's drawings, with the numbers they refer to)
g.fractalstreamPostDrawing = (json: string, points: Float64Array) =>
  send({ ...JSON.parse(json), points }, [points.buffer as ArrayBuffer]);
// (as RGBA, ready for an ImageData: done here, off the page's thread)
// A patch of a viewer's render (see Patch): the rectangles' pixels, read
// out of the engine's image (RGB, `width` pixels a row) as RGBA, one
// rectangle after another, row by row.
g.fractalstreamPostPatch = (viewer: number, id: number, width: number, height: number,
                            cx: number, cy: number, px: number, py: number,
                            image: Uint8Array, rects: Int32Array, parameters: number, done: boolean) => {
  let size = 0;
  for (let r = 0; r < rects.length; r += 5) size += rects[r + 2] * rects[r + 3] * 4;
  const rgba = new Uint8ClampedArray(size);
  let j = 0;
  for (let r = 0; r < rects.length; r += 5) {
    const [x, y, w, h] = [rects[r], rects[r + 1], rects[r + 2], rects[r + 3]];
    for (let row = y; row < y + h; row++) {
      for (let i = 3 * (row * width + x), end = i + 3 * w; i < end; i += 3, j += 4) {
        rgba[j] = image[i]; rgba[j + 1] = image[i + 1]; rgba[j + 2] = image[i + 2]; rgba[j + 3] = 255;
      }
    }
  }
  const patch: Patch = { type: "patch", viewer, id, width, height, cx, cy, px, py,
                         rects: Array.from(rects), pixels: rgba.buffer, parameters, done };
  send(patch, [patch.pixels]);
};

// A saved project's file. (An archive's entries come stored, and are
// deflated here, with the browser's zlib: see archive.ts. In order, if
// one's saved while another's still being deflated.)
let saving: Promise<unknown> = Promise.resolve();
g.fractalstreamPostFile = (name: string, bytes: Uint8Array) => {
  saving = saving.then(async () => {
    const file = isZip(bytes) ? await deflateArchive(bytes) : bytes;
    send({ type: "file", name, bytes: file.buffer as ArrayBuffer }, [file.buffer as ArrayBuffer]);
  });
};

// A file for the page to save as it is (a picture), or, an archive (an
// exported table), with its entries deflated here, as a project's are.
g.fractalstreamPostDownload = (name: string, bytes: Uint8Array) => {
  saving = saving.then(async () => {
    const file = isZip(bytes) ? await deflateArchive(bytes) : bytes;
    send({ type: "download", name, bytes: file.buffer as ArrayBuffer }, [file.buffer as ArrayBuffer]);
  });
};

// A movie's frame (RGB, read out of the engine's memory), as RGBA for the
// page's encoder.
g.fractalstreamPostMovieFrame = (index: number, total: number, width: number, height: number, rgb: Uint8Array) => {
  const rgba = new Uint8ClampedArray(width * height * 4);
  for (let i = 0, j = 0; i < rgb.length; i += 3, j += 4) {
    rgba[j] = rgb[i]; rgba[j + 1] = rgb[i + 1]; rgba[j + 2] = rgb[i + 2]; rgba[j + 3] = 255;
  }
  send({ type: "movieFrame", index, total, width, height, pixels: rgba.buffer }, [rgba.buffer]);
};

// (the engine, made above)
Object.assign(__exports, instance.exports);
wasi.initialize(instance as unknown as { exports: { memory: WebAssembly.Memory; _initialize: () => unknown } });
const engine = instance.exports as any;

scope.addEventListener("message", async (e: MessageEvent<Request>) => {
  const r = e.data;
  try {
    switch (r.type) {
      case "library": await engine.fs_library(); break;
      case "open": await engine.fs_open(r.section, r.entry); break;
      case "openFile": {
        // (a .fsz's tables inflated by the browser, not the engine: see archive.ts)
        const bytes = new Uint8Array(r.bytes);
        await engine.fs_open_file(r.name, isZip(bytes) ? await inflateArchive(bytes) : bytes);
        break;
      }
      case "translate": await engine.fs_translate(); break;
      case "pointer": await engine.fs_pointer(r.viewer, r.x, r.y); break;
      case "save": await engine.fs_save(r.views, r.tables, r.draft !== null, r.draft ?? ""); break;
      case "close": await engine.fs_close(); break;
      case "share": await engine.fs_share(r.views, r.draft !== null, r.draft ?? ""); break;
      case "openLink": await engine.fs_open_link(r.id, r.state); break;
      case "details": await engine.fs_details(); break;
      case "setDetails": await engine.fs_set_details(r.title, r.description); break;
      case "useAsPreview": await engine.fs_use_as_preview(r.viewer); break;
      case "unsaved": await engine.fs_unsaved(r.on); break;
      case "tableSummary": await engine.fs_table_summary(); break;
      case "tableExport": await engine.fs_table_export(r.name, r.csv); break;
      case "tableImport": {
        // (an exported table's entries inflated here, as a .fsz's are)
        const bytes = new Uint8Array(r.bytes);
        await engine.fs_table_import(r.name, isZip(bytes) ? await inflateArchive(bytes) : bytes);
        break;
      }
      case "rotate": await engine.fs_rotate(r.viewer, r.fx, r.fy, r.tx, r.ty); break;
      case "globeZoom": await engine.fs_globe_zoom(r.viewer, r.sx, r.sy, r.factor); break;
      case "diskDrag": await engine.fs_disk_drag(r.viewer, r.fx, r.fy, r.tx, r.ty); break;
      case "set": await engine.fs_set(r.name, r.text); break;
      case "view": await engine.fs_view(r.viewer, r.cx, r.cy, r.pixelSize, r.width, r.height); break;
      case "resize": await engine.fs_resize(r.viewer, r.width, r.height); break;
      case "smoothing": await engine.fs_smoothing(r.on); break;
      case "density": await engine.fs_density(r.value); break;
      case "sphereShading": await engine.fs_sphere_shading(r.value); break;
      case "viewerSmoothing": await engine.fs_viewer_smoothing(r.viewer, r.on); break;
      case "viewerTiled": await engine.fs_viewer_tiled(r.viewer, r.on); break;
      case "rendering": await engine.fs_rendering(r.order.join(",")); break;
      case "viewerBackend": await engine.fs_viewer_backend(r.viewer, r.backend ?? ""); break;
      case "navigate": await engine.fs_navigate(r.viewer, r.what); break;
      case "record": await engine.fs_record(r.viewer); break;
      case "jump": await engine.fs_jump(r.viewer, r.x, r.y, r.turn, r.pixelSize); break;
      case "where": await engine.fs_where(r.viewer); break;
      case "captureImage": await engine.fs_capture_image(r.viewer, r.multiplier, r.smooth); break;
      case "movieTemplate": await engine.fs_movie_template(r.viewer); break;
      case "movieCheck": await engine.fs_movie_check(r.id, r.script); break;
      case "movieStart": await engine.fs_movie_start(r.viewer, r.script, r.frames, r.fps, r.loop, r.smooth, r.drawings); break;
      case "movieAck": await engine.fs_movie_ack(r.frame); break;
      case "moviePathStart":
        await engine.fs_movie_path_start(r.viewer, r.drawnIn, JSON.stringify(r.path), r.frames, r.fps, r.loop,
                                         r.smooth, r.drawings, r.corner);
        break;
      case "movieStop": await engine.fs_movie_stop(); break;
      case "autocolorWatch": await engine.fs_autocolor_watch(r.on); break;
      case "autocolorEdit": await engine.fs_autocolor_edit(JSON.stringify(r.edit)); break;
      case "aspect": await engine.fs_aspect(r.viewer, r.text); break;
      case "colorizer": await engine.fs_colorizer(r.viewer, r.name); break;
      case "colorizerArguments": await engine.fs_colorizer_arguments(r.viewer); break;
      case "colorizerAnswers": await engine.fs_colorizer_answers(r.viewer, r.name, JSON.stringify(r.answers)); break;
      case "selectTool": await engine.fs_select_tool(r.viewer, r.name); break;
      case "event": await engine.fs_event(r.viewer, r.kind, r.x1, r.y1, r.x2, r.y2); break;
      case "button": await engine.fs_button(r.viewer, r.label); break;
      case "overlayButton": await engine.fs_overlay_button(r.viewer, r.label); break;
      case "paused": await engine.fs_paused(r.viewer, r.on); break;
      case "setTool": await engine.fs_set_tool(r.viewer, r.name, r.text); break;
      case "stop": await engine.fs_stop(r.viewer, r.navigate); break;
      case "analyze": await engine.fs_analyze(r.id, r.text); break;
      case "symbols": await engine.fs_symbols(); break;
      case "rebuild": await engine.fs_rebuild(r.text); break;
    }
  } catch (err) {
    send({ type: "error", message: String(err) });
  }
});

send({ type: "ready" });
