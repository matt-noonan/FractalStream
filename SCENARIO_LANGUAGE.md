# FractalStream scenario language

A scenario is a small, human-writable script that drives
`fsrun` through a project the same way a person would
drive the interactive app: pick a viewer, pick a tool, click and drag,
change parameters, and check what got drawn. It exists to let headless
runs do more than render one static picture -- to set up a scene with
tool-driven annotations and assert on the result, for use in tests or
batch image generation.

A scenario file does not name a project; the project is always a
separate CLI argument, so the same scenario vocabulary is meaningful
across any project. Commands can come from a standalone file:

```
fsrun commands --project project.fs --commands scenario.txt
```

or from a scenario embedded directly in the project file itself (see
"Embedding scenarios in a project file" below), selected by name:

```
fsrun scenario --project project.fs --name "basic trace"
```

Either way, `--capture-to <file.png>` writes the commands' one
`capture viewer ... to` (or `... base to`) to that file instead of the
one it names, and `--record-to <file.mov>` does the same for their one
`record viewer ... to`. Each needs exactly one such command to replace;
with none, or more than one, `fsrun` stops with an error before running
anything.

(A third, unrelated mode exists for the simple case of just rendering
one viewer with no tool interaction at all:
`fsrun snapshot --project project.fs --viewer "<viewer name>"
--output file.png`.)

A fourth mode, `fsrun update-preview --project project.fs`, runs the commands in
the project's own `metadata: preview-commands:` and saves the preview
image they capture into the project file; see "Making a project's
preview" below. It is the only mode that ever changes the project file.

Every mode renders on all cores by default; `-j N` (`--jobs N`) limits
it to N threads. Use `-j 1` when a scenario asserts on, or captures to
compare, a viewer that adds points to an autocolor group that isn't
locked: a new point gets the next color in the order points are first
seen, which varies from run to run when several threads render at once.
A project whose saved `autocolor:` tables are locked, or already hold
every point its viewers find, renders the same either way.

Viewers are drawn on the CPU by default; `-b B` (`--backend B`) draws
them with another backend instead, and only with it: `cpu`, `gpu-df64`
(the GPU, in double-float) or `gpu-f32` (the GPU, in single precision).
The GPU backends are on macOS and Linux, for now. A viewer the backend can't
draw (one using autocolor, on the GPU) is an error saying why, rather
than drawn by another backend, so what's checked is what that backend
draws. Tools always run on the CPU.

## Design principles

- **Current-context commands vs. explicitly-addressed commands.** Every
  command that *changes state or injects input* (selecting, configuring,
  resizing, clicking, dragging, ...) acts on the *currently selected*
  viewer and tool, set by `select viewer`/`select tool`. Every command
  that *observes or produces output* (`capture`, `assert`, `wait`) names
  its target viewer explicitly, since it isn't really "session state" --
  it's a one-off query. This mirrors how the two groups of commands
  actually map onto the implementation (`select` sets which `Viewer`/
  `Tool` subsequent calls use; `capture`/`assert` are independent calls
  that happen to take a `Viewer` as an argument).

- **Two coordinate spaces, used consistently by command, not by syntax.**
  `click`/`drag` coordinates are *model space* -- the same `(Double,
  Double)` coordinates a tool's event handler actually receives, and the
  same space `draw` commands use. `assert`'s pixel references are *pixel
  space* -- you're indexing into a rendered raster image. There's no
  wrapper syntax (`model (x,y)` vs `pixel (x,y)`) to mark this; each
  command's coordinate space is fixed by what the command means.

- **A model-space point can be written either way.** `(<x>, <y>)` is a
  Cartesian pair of real-valued expressions; a bare complex-valued
  expression like `1 + 2i` or `e^(2 pi i / 5)` is also accepted, and is
  the more natural spelling for a complex-plane viewer. Both forms
  resolve to the same underlying `(Double, Double)`. The one thing the
  complex form can't do is be *exactly* a two-item parenthesized pair
  with nothing else around it (`(1, 2)`) -- that specific shape always
  means Cartesian coordinates, since otherwise it would be genuinely
  ambiguous which reading was meant. Parentheses are fine anywhere else,
  including wrapping the whole thing (`(1 + 2i)`) or a sub-expression
  (`e^(2 pi i / 5)`).

- **Value expressions reuse the real scripting language**, not a
  separate ad hoc syntax. The right-hand side of `set parameter ... to
  ...` is parsed with the same value grammar `1 + 2i` already works in
  (`Language.Value.Parser`), including arithmetic and type coercion, and
  is resolved against the actual configuration variable's declared type
  only once a project is loaded (the same deferred-parse-then-typecheck
  split used throughout the scripting language).

- **RGB, not RGBA**, in scenario-facing color values. The renderer's
  internal buffers are RGBA (`Actor.Viewer.Overlay` needs a packeable
  pixel type for Rasterific), but nothing a scenario draws is ever
  partially transparent, so `assert ... is (r,g,b)` stays a 3-tuple and
  the alpha channel is dropped when reading a pixel back for comparison.

## Commands

### Selection (stateful)

| Command | Effect |
|---|---|
| `select viewer "<name>"` | Set the current viewer for all commands below. |
| `select tool "<name>"` | Set the current tool, within the current viewer. Fires `Deactivated` on whatever tool was previously active and `Activated` on this one, matching the live UI's tool-switch behavior. |
| `deselect tool` | Fire `Deactivated` on the current tool (if any) and return to no tool selected. |

### Configuration (current viewer/tool)

| Command | Effect |
|---|---|
| `set parameter <var> to <value-expr>` | Set an ensemble-level `configuration:` variable (e.g. `max_iters`, `C`). There is no separate "viewer parameter" concept: a `ComplexViewer` doesn't carry its own configuration panel distinct from the ensemble's -- `z-coord:`, `iteration-limit:`, etc. just name ensemble-level variables. |
| `set tool parameter <var> to <value-expr>` | Set a variable in the *current tool's own* `configuration:` panel. |
| `set colorizer parameter <var> to <value-expr>` | Set a setting of the *current viewer's* colorizer (e.g. Rainbow's `color_speed`), by the name its `@colorizer` stanza declares it with. Each viewer has its own copy of its colorizer's settings. A choice can be given by its label in quotes, as its field shows it: `set colorizer parameter palette to "Two colors"`. |

### Viewport (current viewer)

| Command | Effect |
|---|---|
| `resize viewer to <W>x<H>` | Change the viewer's pixel dimensions (`WxH`, e.g. `800x600`; viewers start at `600x600`). |
| `set viewer center to <point>` | Change the model-space point the view is centered on. |
| `set viewer pixel size to <value-expr>` | Change the model-space size of one pixel (zoom level): its width, in a real viewer. |
| `set viewer view to disk` (or `halfplane`) | Show a viewer of the hyperbolic plane as the disk (or the half-plane), keeping the view. (A viewer shows the plane or the sphere for good, as its script's header says. On the sphere, `set viewer center to <point>` turns the globe to face the point, and `set viewer pixel size to` sets the size of a pixel in the middle of the globe, measured on the sphere (whose radius is 1): the globe always fills the window, so this sets its zoom.) |
| `set viewer tiled to false` (or `true`) | Show only the fundamental domain of a viewer `modulo` a lattice or a group, the rest of the plane greyed out (or show all of its tiles again), as its menu's "Show fundamental domain" does. Its tools' drawings are only drawn in the domain then, and a group viewer's view isn't reduced as it moves. An error for any other viewer. |
| `set viewer screen center to <point>` | The point of the drawing at the middle of the window. In a disk viewer (`on the disk`), it's on the disk's drawing, in units of its radius (what scrolling to zoom moves), while `set viewer center` moves the view of the hyperbolic plane; on the plane, it's the same as `set viewer center`. An error on the sphere, whose globe stays in the middle. |
| `drag view from <point> to <point>` | Move the view as the Navigate tool's drag would, so that the first (model) point ends up where the second is shown now: on the plane, a pan; on the sphere, a turn of the globe; in the disk (`on the disk`), the hyperbolic translation that keeps the point under the pointer. Both points must be visible. In the disk, `set viewer center to <point>` moves the view to show the point in the middle of the disk. |
| `set viewer aspect to <value-expr>` | Change a real viewer's aspect ratio: the height of a pixel over its width (positive). It's an error in a complex viewer, whose pixels are always square. |

### Synthetic input (current viewer/tool)

| Command | `Actor.Event.Event` |
|---|---|
| `click at <point>` | `Click` |
| `double-click at <point>` | `DoubleClick` |
| `drag from <point> to <point>` | one `Drag`, then `DragDone` |
| `press button "<label>"` | `ButtonPressed`: the selected tool's button, or else the button with that label in the viewer's `@overlay` (no tool need be selected). An error if neither has one, or if it's greyed out (its `enabled if` doesn't hold). |
| `trigger refresh` | `Refresh` |
| `trigger timer "<name>"` | `Timer`: the selected tool's timer, or else the viewer's `@overlay`'s (no tool need be selected). An error if neither has one. |

`drag from A to B` reaches a tool as the live app's drags do: its `on
drag:` (and `on drag-finished:`) handler gets `drag start` = A and
`drag end` = B; a tool with only `on click:` gets them in that, with
`click` where the pointer is.

On a sphere viewer (`on the sphere`), a click's or a drag's point can be any
point of `Ĉ`, ∞ included (`click at ∞`), which the tool is given exactly,
as a point of the sphere; elsewhere, it's a point of the plane.

`drag` synthesizes a single intermediate `Drag` position plus a final
`DragDone`, rather than a full path of incremental positions -- a real
drag in the live UI sends many `Drag` events as the mouse moves. That's
fine for tools that only look at start/end, but a tool accumulating
state across drag steps would see a jump. A multi-step form (`drag from
(...) to (...) via (...), (...)`) is a plausible later extension, not
built now.

No commands exist for `Motion`/`Resize`/`Pinch`/raw `MouseDown`/
`MouseUp` -- those event kinds aren't addressable from a tool script's
`on ...:` headers at all, so there's nothing for a scenario to target.

### Saved tables

| Command | Effect |
|---|---|
| `load saved table <T>` | Put back what the project file saved table `T` holding (a `.fsz` archive's table, written when the app saves a project with its tables: see PROJECT_FILES.md). `load saved tables T, U` loads several. It's an error if the file saved no table by that name, or if the saved table no longer fits the script's (a different type, say). |
| `load all saved tables` | The same, for every table the file saved; nothing, if it saved none. |

`fsrun` otherwise starts from the script alone: tables start empty, and
configuration values at the script's defaults, whatever the file saved.
These commands are how a scenario (or a project's `preview-commands`)
uses tables that took a tool a long time to fill.

### Synchronization

| Command | Effect |
|---|---|
| `wait for viewer "<name>"` | Block until rendering settles. |

Reserved syntax, currently a no-op: today's headless rendering path
(`withRenderedViewerBuffer`/`runEnsemble`) is fully synchronous, with no
background tile-rendering threads the way the live UI's `UI.Tile` has.
Parsed and accepted so scenarios don't need to change if that becomes
untrue later.

### Output

| Command | Effect |
|---|---|
| `capture viewer "<name>" to "<file.png>"` | Render the named viewer, composite every tool's drawn layers on top (`Actor.Viewer.Overlay.compositeDrawLayersToFile`), and write a PNG. |
| `capture viewer "<name>" base to "<file.png>"` | Same, but the per-pixel script only -- no tool overlays. |
| `capture viewer "<name>" as preview` | Render the named viewer (with tool overlays; add `base` before `as` for without) as the project's preview image: the viewer's current view, scaled so the longer side is 128 pixels. Only allowed in a project's `metadata: preview-commands:`; anywhere else it's an error. |
| `record viewer "<name>" to "<file>" frames <N> fps <F> [loop] [base] using "<script>"` | Record a movie of the named viewer (see "Recording movies" below): before each of the `N` frames, run the script's `animate` block with the time, going from 0 to 1. |
| `record viewer "<name>" to "<file>" frames <N> fps <F> [loop] [base] [inset "<viewer>" [at <corner>]] moving <var> along <point>, <point>, ...` | The same, but moving the complex configuration variable `var` along the path through the given points, at a steady speed (by length in model coordinates). `moving (<x>, <y>) along ...` moves a pair of real configuration variables instead, `x` along the points' first coordinates and `y` along their second. With `inset`, the named viewer (a parameter plane, say) is shown in a corner of each frame (`at top left`, `top right`, `bottom left`, or `bottom right`, the default), with a crosshair at the path's current point. |

A viewer whose `show if:` doesn't hold is hidden in the apps, so a
`capture`, `assert` or `record` of it (and `fsrun snapshot` of it) is an
error that says it's hidden, rather than a picture nobody would see.

#### Recording movies

A movie is a Motion-JPEG file, written without any outside tools
(`Data.Movie`): a QuickTime movie if the file name ends in `.mov`, an
AVI if it ends in `.avi` (anything else is an error). Each frame is
rendered at the viewer's current size and view, smoothed (as `capture`
is), and, unless `base` is given, with the tools' drawings on top, as
they were when recording started: tools don't run while it records.

The script defines the animation as a code block taking the time,
`define animate(t):` followed by its body (and may define other things
before it); `\n` separates lines:
`"define animate(t):\n    C <- 0.7885 e^(2 pi i t)"`. The parameter can
have any name, even one the project already uses. The block is
typechecked and run just like a tool's `on refresh` handler: it sees
the project's configuration variables (and may assign to them), its
`@common` definitions, and can use `iterate`, with the project's
iteration settings as its limits. The time runs from 0 at the first
frame to 1 at the last, or, with `loop`, stops one frame short of 1,
so that an animation that comes back to where it started plays
smoothly in a loop; a path, with `loop`, also comes back to its start
along a straight line. After recording, the values are left where the
last frame put them (unlike in the app, which puts them back).

An inset is rendered once, at its viewer's current view, with its
longer side 30% of the frame's shorter side; its crosshair is drawn in
inverted colors, across the whole inset, with a gap where its lines
would cross so that the point itself shows. It's only for a path
(the viewer a path is drawn in doesn't depend on the variable the path
moves, which its own coordinate shadows, so it never needs redrawing).

The app's "Capture > Movie..." (in a viewer's menu) and its "Animate
along path" tool (a path dragged out in a viewer) do the same.


### Assertions

| Command | Effect |
|---|---|
| `assert viewer "<name>" pixel (<x>, <y>) is (<r>, <g>, <b>)` | Exact pixel-color match. |
| `assert viewer "<name>" pixel (<x>, <y>) is (<r>, <g>, <b>) within <tolerance>` | Match within a per-channel absolute tolerance -- the form to actually reach for, given anti-aliasing and pure-vs-LLVM backend rendering differences will produce off-by-ones. |

### Printing

| Command | Effect |
|---|---|
| `print <expression>` | Prints the expression's value on its own line of standard output. Unlike every other command's values, it can use the project's configuration variables, and those of the selected tool's own panel, tables included (`table_size(T)`, `T @ (j, k)`); not the project's `@common` definitions. The value is shown as its text field would show it: lists without brackets, numbers to 14 places. A value that can't be worked out fails the scenario, saying why. |

```
select tool "Monodromy"
press button "Compute"
print outcome
print text("depth ", depth, ": ", length(path), " corners")
```

### Structure

- `#` line comments, matching the main scripting language's convention.
- Not in scope for v1, deliberately: control flow (loops, conditionals)
  within a single command sequence. A sequence is always just a flat
  list of commands, run in order.
- Multiple *named* sequences aren't a construct in the language itself
  (there's no way to define more than one inside a single standalone
  commands file) -- that's handled one layer up, by a project file's own
  `scenarios:` list (below), with the CLI selecting one by name.

## Example

```
select viewer "Mandelbrot set"
set parameter max_iters to 200

select tool "Trace"
click at -0.75 + 0.1i
drag from (-0.75, 0.1) to (-0.7, 0.15)
capture viewer "Mandelbrot set" to "trace.png"
assert viewer "Mandelbrot set" pixel (256, 256) is (0, 0, 0) within 4

deselect tool
resize viewer to 800x600
set viewer pixel size to 1/512
capture viewer "Mandelbrot set" base to "zoomed.png"
```

## Embedding scenarios in a project file

A project file can carry its own named scenarios directly, as a
top-level `scenarios:` list, each entry a `name:` and a `commands:`
block (the same command sequence syntax as a standalone file, as a YAML
block-literal string):

```yaml
viewer:
  title: Mandelbrot set
  ...

scenarios:
  - name: "basic trace"
    commands: |
      select viewer "Mandelbrot set"
      select tool "Trace"
      click at (-0.75, 0.1)
      capture viewer "Mandelbrot set" to "trace.png"
  - name: "zoomed view"
    commands: |
      select viewer "Mandelbrot set"
      resize viewer to 800x600
      set viewer pixel size to 1/512
      capture viewer "Mandelbrot set" base to "zoomed.png"
```

run with `fsrun scenario --project project.fs --name "basic trace"`.
This is the natural home for a project's own regression\/smoke-test
scenarios -- checked in alongside the project file itself, rather than
kept as separate files that can drift out of sync with it. A project
with no `scenarios:` field just has none (`fsrun scenario` reports which
names, if any, are available); a standalone commands file
(`fsrun commands`) remains the way to run a one-off sequence that isn't
part of the project at all.

**`commands:` must use the `|` block-literal marker**, as above --
never a bare `commands:` followed by indented lines. Without `|`, YAML
folds a multi-line plain scalar onto one line (newlines become
spaces), silently merging every command in the scenario into a single
line of tokens. Depending on what's in it, the scenario language's
value-expression grammar can sometimes still parse that merged line as
one syntactically valid (but nonsensical) command -- e.g. `set
parameter C to 0` followed by a folded-in `capture viewer ...` has
been observed to parse as one `set parameter` command whose value
expression swallows the rest, running "successfully" while silently
never executing the capture at all. This is worse than it sounds: the
scenario reports success and gives no indication anything is wrong.
Always use `|`.

The project-file-level `scenarios:` field is parsed by
`fractalstream-core` (`Actor.Ensemble.NamedScenario`) as raw text --
the scenario language's own parser lives in
`fractalstream-ui-headless` (`Scenario.parseScenario`), specific to
that frontend, not something every consumer of a project file needs to
know about.

## Making a project's preview

A project file's `metadata:` key can hold a title, a description, and a
small preview image, for a library of projects to show without opening
each one. The preview is made by commands kept right next to it:

```yaml
metadata:
  title: The Douady rabbit
  description: |
    A filled Julia set for z^2 + C, with a tool for tracing orbits.
  preview-commands: |
    set parameter C to -0.1226 + 0.7449i
    select viewer "Julia set"
    resize viewer to 600x400
    set viewer pixel size to 1/150
    capture viewer "Julia set" as preview
```

`fsrun update-preview --project project.fs` runs `preview-commands`, which must
capture exactly one preview, and writes the image (a base64 PNG) into the
file as `metadata: preview:`. The file is only replaced once everything
has succeeded. The preview's shape follows the viewer's, so use
`resize viewer` to choose it. (In the app, a viewer's "Use this as
preview" menu item does the same for whatever it's showing at the time.)
