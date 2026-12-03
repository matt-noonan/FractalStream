// The messages between the page (main.ts) and the engine's worker
// (engine.ts). The engine's own messages are described in
// fractalstream-ui-web/src/Main.hs.

/** From the page to the engine. */
export type Request =
  | { type: "library" }
  | { type: "open"; section: number; entry: number }
  | { type: "openFile"; name: string; bytes: ArrayBuffer }
  /** Translate the old FractalStream file the engine said it had ("ancient"). */
  | { type: "translate" }
  /** What a viewer's "Show pointer position" shows for a screen-plane
      point (as for "event"): answered by "pointer". */
  | { type: "pointer"; viewer: number; x: number; y: number }
  /** Save the open project, with its view state, and what its tables
      hold (1), or not (0), or as its file had them (2). */
  | { type: "save"; views: string; tables: 0 | 1 | 2;
      /** What's typed in the script editor (not rebuilt), to save as the
          script, if there's any. */
      draft: string | null }
  /** Close the open project (back to the library). */
  | { type: "close" }
  /** What a link to the open project shows (answered by "share"), with
      the page's view state, and what's typed in its script editor (as
      for "save"). */
  | { type: "share"; views: string; draft: string | null }
  /** Open a library project, by its id, with a link's state (JSON). */
  | { type: "openLink"; id: string; state: string }
  /** The project's title, description and preview: answered by "details". */
  | { type: "details" }
  /** Set its title and description (empty: none). */
  | { type: "setDetails"; title: string; description: string }
  /** "Use this as preview": what the viewer shows, as the project's
      preview (answered by "details"). */
  | { type: "useAsPreview"; viewer: number }
  /** Whether the project has changes to save, again (a saved file
      couldn't be written). */
  | { type: "unsaved"; on: boolean }
  /** The tables that hold anything: answered by "tableSummary". */
  | { type: "tableSummary" }
  /** A table of the project's panel, exported (a zip, or CSV): answered
      by "download" (or "error"). */
  | { type: "tableExport"; name: string; csv: boolean }
  /** Replace a table's value with a file's (an exported table's zip, or
      a CSV): answered by "tableImported". */
  | { type: "tableImport"; name: string; bytes: ArrayBuffer }
  /** Turn a sphere viewer's globe, as the pointer drags from one screen
      point to another (in units of the sphere's radius, y up). */
  | { type: "rotate"; viewer: number; fx: number; fy: number; tx: number; ty: number }
  /** Zoom a sphere viewer's globe by a factor (less than 1 zooms in),
      keeping the point under a screen point (in the sphere's radii, y up)
      where it is; the globe stays put, filling the window. */
  | { type: "globeZoom"; viewer: number; sx: number; sy: number; factor: number }
  /** Move a disk viewer's view by the hyperbolic translation that keeps
      the point under the pointer, as it drags from one point of the
      screen plane to another (the disk's drawing, in its radii, y up). */
  | { type: "diskDrag"; viewer: number; fx: number; fy: number; tx: number; ty: number }
  | { type: "set"; name: string; text: string }
  /** Move, zoom, or resize a viewer. */
  | { type: "view"; viewer: number; cx: number; cy: number; pixelSize: number; width: number; height: number }
  | { type: "resize"; viewer: number; width: number; height: number }
  /** Whether a viewer is smoothed (four samples a pixel) to begin with. */
  | { type: "smoothing"; on: boolean }
  /** Whether a viewer is smoothed ("Use subpixel smoothing"). */
  | { type: "viewerSmoothing"; viewer: number; on: boolean }
  /** Whether a viewer with a lattice or a group shows all of its tiles
      (or only its fundamental domain: "Show fundamental domain"). */
  | { type: "viewerTiled"; viewer: number; on: boolean }
  /** The order viewers try the backends in (the preference). */
  | { type: "rendering"; order: string[] }
  /** The backend a viewer tries first ("Draw with"), or none. */
  | { type: "viewerBackend"; viewer: number; backend: string | null }
  /** The last view, the next one, the original one, or the sphere (or
      the plane) instead: answered by "view". */
  | { type: "navigate"; viewer: number; what: Navigation }
  /** The view as it is now is a step in the viewer's history. */
  | { type: "record"; viewer: number }
  /** Go to a view, as "Jump to view…" sets it: the point in the middle
      (on the sphere, the one the globe faces; x Infinity for ∞), how far
      it's turned (degrees counterclockwise; NaN on the plane), and a CSS
      pixel's size there. "where" asks where the viewer is now. */
  | { type: "jump"; viewer: number; x: number; y: number; turn: number; pixelSize: number }
  | { type: "where"; viewer: number }
  /** A picture of a viewer (its size times the multiplier), as a PNG: answered by "download". */
  | { type: "captureImage"; viewer: number; multiplier: number; smooth: boolean }
  /** Movies (see Main.hs): a script to start with, checking one, recording
      one (answered by "movieFrame"s and "movieDone"), the page's encoder
      having taken a frame, and stopping. */
  | { type: "movieTemplate"; viewer: number }
  | { type: "movieCheck"; id: number; script: string }
  | { type: "movieStart"; viewer: number; script: string; frames: number; fps: number; loop: boolean;
      smooth: boolean; drawings: boolean }
  | { type: "movieAck"; frame: number }
  /** A movie along a path drawn in a viewer (`drawnIn`), as "Animate
      along path" makes it: the path's points (screen-plane), and the
      corner for an inset of `drawnIn` (0 to 3: top left, top right,
      bottom left, bottom right), or -1 for none. */
  | { type: "moviePathStart"; viewer: number; drawnIn: number; path: [number, number][]; frames: number;
      fps: number; loop: boolean; smooth: boolean; drawings: boolean; corner: number }
  | { type: "movieStop" }
  /** Whether the autocolor editor's open (the groups are posted, as they
      change, while it is), and an edit to a group (see Main.hs). */
  | { type: "autocolorWatch"; on: boolean }
  | { type: "autocolorEdit"; edit: AutocolorEdit }
  /** A real viewer's aspect ratio (a pixel's height over its width), as
      typed: answered by "aspect". */
  | { type: "aspect"; viewer: number; text: string }
  /** Use a colorizer for the viewer (one it can't fill in the parameters
      of asks for its arguments first: "colorizerArguments"), ask for the
      arguments of the one in use, or give the answers. */
  | { type: "colorizer"; viewer: number; name: string }
  | { type: "colorizerArguments"; viewer: number }
  | { type: "colorizerAnswers"; viewer: number; name: string; answers: string[] }
  /** How many canvas pixels a CSS pixel is drawn with (see main.ts's
      `density`): tools are given a CSS pixel's size, as `pixel_size`. */
  | { type: "density"; value: number }
  /** How strongly sphere viewers shade the globe, from 0 to 1 (a
      preference). */
  | { type: "sphereShading"; value: number }
  /** Select a viewer's tool ("": none, to navigate). */
  | { type: "selectTool"; viewer: number; name: string }
  /** A pointer event for a viewer's tool, at screen-plane points: a click
      (at x1, y1), a double click, a drag (from x1, y1 to x2, y2) so far,
      or one finished. */
  | { type: "event"; viewer: number; kind: EventKind; x1: number; y1: number; x2: number; y2: number }
  | { type: "button"; viewer: number; label: string }
  /** Press one of a viewer's overlay's buttons. */
  | { type: "overlayButton"; viewer: number; label: string }
  /** Whether a viewer's window can't be seen (minimized, or the page
      hidden): its overlay's timers wait meanwhile. */
  | { type: "paused"; viewer: number; on: boolean }
  /** Set a field of a viewer's tool's panel. */
  | { type: "setTool"; viewer: number; name: string; text: string }
  /** Stop the viewer's running handler (its tool's, or its overlay's);
      a tool's, also switching back to navigating, if `navigate`. */
  | { type: "stop"; viewer: number; navigate: boolean }
  /** The script editor: color and check a script (answered by "analysis"
      with the same id), the symbols' names, and rebuilding the project
      from an edited script. */
  | { type: "analyze"; id: number; text: string }
  | { type: "symbols" }
  | { type: "rebuild"; text: string };

/** An edit to an autocolor group: points by their coordinates, colors as #rrggbb. */
export type AutocolorEdit =
  | { op: "locked" | "blend"; group: number; on: boolean }
  | { op: "tolerance" | "add"; group: number; text: string }
  | { op: "miss"; group: number; color: string }
  | { op: "color"; group: number; x: number; y: number; color: string }
  | { op: "move"; group: number; x: number; y: number; text: string }
  | { op: "delete"; group: number; x: number; y: number }
  | { op: "clear"; group: number };

export interface AutocolorGroup {
  id: number;
  locked: boolean;
  /** Blend its colors for points not near any of its points (when it's locked or full). */
  blend: boolean;
  tolerance: string;
  /** The color for points not in the group. */
  miss: string;
  entries: { x: number; y: number; point: string; color: string }[];
}

/** 0 the last view, 1 the next, 2 the original one, 3 the sphere or the plane. */
export type Navigation = 0 | 1 | 2 | 3;

/** 0 a click, 1 a double click, 2 a drag so far, 3 a drag finished. */
export type EventKind = 0 | 1 | 2 | 3;

export interface LibraryEntry {
  /** For links: its section's and its file's names (see links.ts). */
  id: string;
  title: string;
  description: string;
  /** A PNG, base64-encoded. */
  preview: string | null;
}

export interface LibrarySection {
  name: string;
  /** Its projects start new ones (opened as "Untitled"). */
  startingPoints: boolean;
  entries: LibraryEntry[];
}

export type Layout =
  | null
  | { kind: "vertical" | "horizontal"; children: Layout[] }
  | { kind: "panel"; title: string; body: Layout }
  | { kind: "tabs"; tabs: { label: string; body: Layout }[] }
  | { kind: "plain"; text: string }
  /** A button: greyed out unless it's `enabled`, and what it `needs`
      (its `enabled if`), for its hover text. */
  | { kind: "button"; label: string; enabled: boolean; needs: string | null }
  /** A table: what it is and its size (updated by "tableText"), and
      whether it can be exported and imported as CSV. */
  | { kind: "table"; name: string; summary: string; csv: boolean }
  /** The colorizer of the viewer with this title: a menu of them, and
      Arguments… (from the viewer's info's `colorizer`). */
  | { kind: "colorizer"; viewer: string }
  /** The project's autocolor groups, to see and edit. */
  | { kind: "autocolor" }
  | FieldLayout;

export interface FieldLayout {
  kind: "text" | "check" | "select" | "color";
  label: string;
  name: string;
  /** Which field it is, among the project's and the tools' (see Main.hs). */
  key: string;
  text: string;
  options?: string[];
  /** A color field's value, as #rrggbb. */
  color?: string | null;
  /** A text field for a Text value: one that wraps, and scrolls past five lines. */
  long?: boolean;
}

export interface ViewerInfo {
  id: number;
  title: string;
  /** Its size, as its project gives it (in pixels). */
  width: number;
  height: number;
  /** Whether it shows the Riemann sphere (a globe), not the plane. */
  sphere: boolean;
  /** Whether it shows the hyperbolic plane (as the disk or the half-plane). */
  disk: boolean;
  /** Whether it shows the hyperbolic plane as the upper half-plane. */
  halfPlane: boolean;
  /** Whether it's shown: its script's `show_if=` holds (or it has none).
      A hidden viewer's window is hidden, and it isn't drawn. */
  visible: boolean;
  /** With a lattice or a group, whether it shows all of its tiles (or
      only its fundamental domain, the rest greyed out); null without. */
  tiled: boolean | null;
  /** Whether it can (a complex viewer). */
  complex: boolean;
  /** Whether it's smoothed. */
  smooth: boolean;
  /** Its colorizer menu, if it has one. */
  colorizer: ColorizerMenu | null;
  tools: ToolInfo[];
  /** Its overlay's buttons, pressed from its tool menu (or with their
      keys), whatever tool is selected. */
  overlayButtons: { label: string; shortcut: string; enabled: boolean; needs: string | null }[];
  /** What "Animate along path" moves (the viewer's coordinate, as the
      project names it), if it can: null if it isn't a configuration
      variable. */
  animates: string | null;
  /** The backends the engine can draw it with, and the one it tries
      first, if it's been told to ("Draw with"). */
  backends: string[];
  drawWith: string | null;
}

export interface ColorizerMenu {
  /** The one in use, as chosen (with any arguments). */
  inUse: string;
  /** Whether the one in use has parameters ("Arguments..."). */
  arguments: boolean;
  items: { name: string; label: string; description: string | null; inUse: boolean; asks: boolean }[];
}

export interface ToolInfo {
  name: string;
  /** Its key (a single character), or "" if it has none. */
  shortcut: string;
  help: string;
}

/** The pointer events a tool handles (the rest navigate). */
export type Handled = "click" | "doubleClick" | "drag" | "dragDone";

/** A drawn shape, in screen-plane coordinates (see Drawing.hs), with its
    pen (s) and fill (f) colors as #rrggbb. */
export type Shape =
  | { k: "point"; p: [number, number]; s: string }
  | { k: "line"; a: [number, number]; b: [number, number]; s: string }
  | { k: "circle"; c: [number, number]; r: number; f: string | null; s: string }
  | { k: "marker"; c: [number, number]; px: number; f: string | null; s: string }
  | { k: "rect"; a: [number, number]; b: [number, number]; f: string | null; s: string }
  | { k: "text"; p: [number, number]; t: string; s: string }
  // (these two's points are in the drawing's `points`, from `at`: each run
  // is its number of points, then their x and y)
  | { k: "runs"; at: number; n: number; s: string }
  | { k: "polygon"; at: number; f: string; s: string };

/** Where a script's error is (no place, if it hasn't one), and what it is. */
export interface ScriptError {
  from: number | null;
  to: number | null;
  message: string;
}

/** The page's view state, saved in a project file (web-properties): each
    viewer's window (in CSS pixels), and what it shows (a pixel's size is
    per CSS pixel, so it's the same at any screen density). */
/** The page's view state, as saved in a project's `web-properties:` (the
    engine adds what it knows of each view: the sphere, its rotation, and
    an aspect ratio). Each viewer's window, as fractions of the desk
    (`place`: left, top, width and height of its body), and its body's
    shape (width over height); and its view: its center, and the region it
    shows, in the model's units. (Older files have the window's place and
    size in CSS pixels, and a pixel's size per CSS pixel.) */
export interface SavedViewer {
  place?: number[];
  shape?: number;
  cx: number;
  cy: number;
  region?: number[];
  minimized?: boolean;
  x?: number; y?: number; width?: number; height?: number; "pixel-size"?: number;
}

export interface SavedViews {
  viewers?: Record<string, SavedViewer>;
}

/** Part of a viewer's render, as it goes (see "Frames" in
    fractalstream-ui-web/src/Main.hs): which render it is (each viewer's
    are numbered), its image's size and view, the rectangles drawn since
    the last patch (x, y, width, height, four numbers each) and their
    pixels (RGBA, a rectangle after another, row by row), and whether the
    render's done. */
export interface Patch {
  type: "patch";
  viewer: number;
  id: number;
  width: number;
  height: number;
  /** The center of the view, and a pixel's width and height, in model coordinates. */
  cx: number;
  cy: number;
  px: number;
  py: number;
  /** Each is five: its left, top, width and height, and 1 if it's a coarse
      pass (else 0). */
  rects: number[];
  pixels: ArrayBuffer;
  /** Which parameters it's of (a number for each time they've changed). */
  parameters: number;
  done: boolean;
}

/** From the engine to the page. */
export type Message =
  | { type: "ready" }
  /** (`version`: which FractalStream this is, as `git describe` says it:
      its tag, or its tag, the commits since and the commit) */
  | { type: "library"; sections: LibrarySection[]; version: string }
  /** A project to show: one opened, or (rebuilt) the open one, built again
      from its edited script. */
  | { type: "project"; title: string; fileName: string; library: boolean; panel: Layout;
      viewers: ViewerInfo[]; views: SavedViews | null; script: string; rebuilt: boolean;
      /** A new project, with no file of its own yet (from a starting
          point, or a translation): saving it asks where. */
      new: boolean;
      /** Open its script editor: it's new, or its script doesn't build
          (it has no viewers until it does). */
      edit: boolean;
      /** A translation's notes. */
      notes: string[];
      /** Whether its file had its tables saved in it. */
      savedTables: boolean }
  /** An old FractalStream 1.0 file, not opened: "translate" translates it. */
  | { type: "ancient"; name: string }
  | { type: "pointer"; viewer: number; text: string }
  /** The engine moved a viewer's view (a pixel's size in the canvas's pixels). */
  /** On the sphere, or in the hyperbolic plane, the view's moved, and how
      to move the pictures to it (by their renders' numbers: see warp.ts).
      A later render than the latest is of this view, or a newer. */
  | { type: "moved"; viewer: number; kind: "sphere" | "disk" | "halfPlane"; shading: number; latest: number;
      maps: { id: number; map: number[] }[] }
  | { type: "view"; viewer: number; cx: number; cy: number; px: number; py: number; sphere: boolean; disk: boolean; halfPlane: boolean }
  /** A viewer's `show_if=` came to hold (`on`), or stopped holding. */
  | { type: "visible"; viewer: number; on: boolean }
  /** A button of a viewer's tool's panel, or of its overlay, can be
      pressed now (`on`), or is greyed out (its `enabled if` doesn't hold). */
  | { type: "buttonEnabled"; viewer: number; overlay: boolean; label: string; on: boolean }
  /** Where a viewer is, as "Jump to view…" shows it: x is null for ∞, and
      turn null on the plane. */
  | { type: "where"; viewer: number; x: number | null; y: number; turn: number | null; pixelSize: number;
      kind: "plane" | "sphere" | "hyperbolic" }
  | { type: "aspect"; viewer: number; error: string | null }
  /** A file to save as it is (a picture). */
  | { type: "download"; name: string; bytes: ArrayBuffer }
  | { type: "movieTemplate"; viewer: number; script: string }
  | { type: "movieCheck"; id: number; error: ScriptError | null }
  /** A movie's frame (from 1, of `total`): RGBA pixels. */
  | { type: "movieFrame"; index: number; total: number; width: number; height: number; pixels: ArrayBuffer }
  | { type: "movieDone"; error: string | null; stopped: boolean; issues: string | null }
  | { type: "tableSummary"; built: boolean; tables: { name: string; size: number[]; bytes: number }[] }
  /** A table's line in the panel, changed (a tool filled it, say). */
  | { type: "tableText"; name: string; summary: string }
  /** A table imported, or why it couldn't be. */
  | { type: "tableImported"; name: string; error: string | null }
  | { type: "autocolor"; groups: AutocolorGroup[] }
  | { type: "autocolorError"; message: string }
  /** What to ask for a colorizer's arguments: each parameter, a note, and its text to start with. */
  | { type: "colorizerArguments"; viewer: number; name: string; fields: { param: string; note: string; text: string }[] }
  /** An edited script, colored and checked, with how to write it with
      mathematical symbols (offsets in UTF-16 units, the end not included). */
  | { type: "analysis"; id: number; spans: [number, number, string][]; error: ScriptError | null;
      normalizations: [number, number, string][] }
  | { type: "symbols"; names: [string, string][]; accents: [string, string][] }
  /** An edited script didn't build: the project's as it was. */
  | { type: "rebuildError"; error: ScriptError }
  /** The open project, saved: its file's name and contents. */
  | { type: "file"; name: string; bytes: ArrayBuffer }
  /** What a link to the open project shows: a library project's id and
      state, or else the whole project file. */
  | { type: "share"; library: string | null; state: unknown; file: string | null; fileName: string }
  /** The project's details (see "details", "useAsPreview"). */
  | { type: "details"; title: string; description: string; preview: string | null; fileName: string;
      fromViewer: boolean }
  /** Whether the open project has changes to save (as the desktop app
      counts them), whenever that changes. */
  | { type: "unsaved"; on: boolean }
  | { type: "field"; key: string; error: string | null; color?: string | null }
  /** A tool's handler changed a field. */
  | { type: "fieldText"; key: string; text: string; color?: string | null }
  | { type: "tool"; viewer: number; name: string | null; panel: Layout; handles: Handled[] }
  /** A tool's handler failed (and the viewer navigates again). */
  | { type: "toolError"; viewer: number; message: string }
  | { type: "drawing"; viewer: number; layers: Shape[][]; points: Float64Array }
  | { type: "eventDone"; viewer: number }
  /** A viewer's handler has been running for a while (and until runDone). */
  | { type: "running"; viewer: number; what: "tool" | "overlay" | "button" | "timer"; name: string | null }
  | { type: "runDone"; viewer: number }
  /** A viewer couldn't be drawn (its next frame clears this). */
  | { type: "viewerError"; viewer: number; message: string }
  /** Which backend is drawing a viewer's render (null: none will), and
      why those before it didn't ([name, reason] pairs). */
  | { type: "backend"; viewer: number; backend: string | null; preparing: string | null; declined: [string, string][] }
  /** A viewer's finished render ran into something (magenta pixels): what. */
  | { type: "viewerIssues"; viewer: number; message: string }
  /** Whether the engine has a GPU (for the GPU backends): why not, if it hasn't. */
  | { type: "gpu"; error: string | null }
  | { type: "error"; message: string }
  | Patch;
