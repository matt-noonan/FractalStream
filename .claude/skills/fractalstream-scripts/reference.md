# FractalStream script language reference

Everything here was checked against the parser, type checker and the
headless runner (October 2026). Where this disagrees with the repo's
`LANGUAGE.md`, this file is newer: `LANGUAGE.md` still describes tools in an
old YAML format, and says lists can't be used in viewers (they can).

## 1. Project files

A project is a YAML file with a `format: 1` key (the project format; a
file without one is read as format 1) and a `script:` key holding a block
literal (use `|`). The script is a sequence of *stanzas*, each starting with an
`@` header at the left margin; a stanza's body is the following lines, at
the same indentation as its header.

```yaml
format: 1
script: |
  @config "Title"          # configuration fields, shown in a panel
  ...
  @common                  # definitions shared by every viewer and tool
  ...
  @viewer "Title" attrs    # a window that colors each pixel
  ...
  @tool "Name" attrs       # mouse-driven interaction with one viewer
  ...
  @colorizer "Name"        # a project's own colorizer (rarely needed)
  ...
scenarios:                 # optional: named headless test runs
  - name: smoke
    commands: |
      capture viewer "Title" to "out.png"
```

Stanzas can come in any order, and each kind can appear more than once.
`#` starts a comment (anywhere on a line). Indentation is significant, as in
Python: a line ending in `:` opens an indented block.

### `@config "Title"`

Declares the project's user-adjustable variables. No attributes. In the
app, each `@config` title becomes one tab of the configuration window
(stanzas with the same title share a tab). Every project also gets an
automatic last tab, "Iteration settings", declaring:

| Variable | Type | Default | Meaning |
|---|---|---|---|
| `max_iters` | Z | 100 | loop iteration limit |
| `escape_radius` | R | 10 | `z escapes` means abs(z) > escape_radius |
| `vanishing_radius` | R | 0.0001 | `z vanishes` means abs(z) < this; also the tolerance of `=` on reals |

Declaring any of these names yourself is an error (duplicate variable).
Body statements:

```
name : Type := default                      # a field; the type is required
name : Type as "Label" := default           # with a display label
mode : Z as "Mode" choice { "A", "B", "C" } := 0   # dropdown; value is 0-based index
text "Some explanatory text"
button "Label"                              # @tool and @overlay declarations only (an error in @config)
button "Label" with shortcut f              # @overlay only: a key that presses it
button "Label" enabled if length(path) > 0  # greyed out unless it holds (config values, the tool's own)
row:                                        # lay out the indented fields side by side
  a : R := 1
  b : R := 2
tab "Label":                                # consecutive tab blocks form one tab group
  ...
```

Widgets by type: `Boolean` is a checkbox, `Color` a color picker, `Z` with
`choice` a dropdown, everything else a text box that accepts any expression
of the declared type (`List of C` shows as `1, 2, i` without brackets; `Text`
shows the raw text). Defaults are expressions (`2 pi / 3`, `-0.12 + 0.75i`,
`[0, 1, i]`, `dark blue`) and can't refer to other variables. A table,
`T : Table 2 of C`, is declared with *no* default (it starts empty, size
0), has no widget, and is kept when the project is rebuilt if the new
script declares it the same way (see Tables in §3). The wx app can save
tables' contents in a .fsz archive (asked on save; see PROJECT_FILES.md); fsrun
ignores saved tables (and `values:`), so headless runs start empty, unless
a scenario runs `load saved table T[, U...]` or `load all saved tables`.

### `@common`

Holds only definitions: variable declarations (`x := ...`, `x : T := ...`),
functions (`f(z) := ...`, or `function f(z):` with a block), and code blocks (`define name: ...`). No
attributes. Each viewer and tool handler gets the common definitions it
uses (and whatever those use), as if written at its top, and each is
type-checked separately in that script. So a common definition can mention a
viewer's coordinate variable or any config variable, and is only an error in
scripts that actually use it where those names don't exist.

### `@viewer "Title" phrases`

A window over the complex plane, or (`over (x, y)`) over the
real plane. Its body runs once per pixel (several times per pixel, in
fact: the app renders progressively and supersamples), with the pixel's
point bound to a complex variable (or a pair of real ones), and produces
`color`: either the body sets it, or the viewer's *colorizer* does (see
below).

Header phrases (any order, on the header line; a phrase's value is a name, a number, or parenthesized) and `setup:` settings (one `name: value` line each, in a `setup:` block right after the header; `coloring:` is a block inside it):

| Phrase or setting | Default | Meaning |
|---|---|---|
| `over z` | `z` | name of the pixel's complex coordinate. Can be a `@config` variable's name (e.g. `over C` with `C` in `@config`): inside this viewer, it then means the pixel instead of the config value. This is how parameter-plane viewers are made. |
| `over (x, y)` | none | instead of `over z`: a *real viewer*, whose pixel is the pair of real coordinates `(x, y)` with these names. Not with `over z`. Either can be a real `@config` variable's name, for a plane of real parameters (`over (a, b)`). |
| `center:` (setup) | `0` | original center ("Original view" returns here): `center: -0.75 + 0.1i`. A real viewer's is a point, `center: (1, -1/2)`, or a complex number. |
| `pixel size:` (setup) | `1/128` | model width of one pixel (zoom) in the original view; `1/200`, `0.005` |
| `on the sphere` / `on the disk` / `on the half-plane` | `on the plane` | `on the sphere`: show a complex viewer's points on the Riemann sphere, as a globe. `z` is a point of Ĉ, exact everywhere (stereographic: 0 is the north pole, ∞ the south pole; `affine(1, z)` for the complex number); `over c` needs a field `c : Ĉ`. `center:` is the point facing you; the globe always fills the window, and `pixel size:` is the size on the unit sphere of the middle pixel, which sets the zoom (default: the front hemisphere fills the globe). The view is a Möbius map: scrolling dilates the globe about the pointer, Navigate's drag turns the globe rigidly as seen (pans when zoomed); the point under a pixel is exact at any zoom, ∞ included. In code, `pixel_size` is that pixel's size on the sphere. A viewer shows the plane or the sphere for good. Not for real viewers. `disk`: the hyperbolic plane, as the Poincaré disk: `z` is a point of the unit disk (the model point), shown moved by the view (an isometry): Navigate's drag moves the view by a hyperbolic translation, a click recenters on the clicked point, scrolling zooms the drawing. `center:` is the disk point shown in the middle (must have \|center\| < 1), `pixel size:` is in units of the disk's radius. `pixel_size` is the pixel's local model width (it varies), so a pixel's hyperbolic size is `2 pixel_size / (1 - \|z\|²)`. Can't switch to the plane or sphere. `halfplane`: the same, with `z` in the upper half-plane, drawn with the real axis along the window's bottom edge and `center:` (default `i`) 1/`pixel size` pixels above it (a pixel's hyperbolic size is `pixel_size / im(z)`). With `modulo the modular group` (PSL(2, ℤ)) or `modulo the group T` (a `Table 2 of C`: `T @ (1..4, k)` = a, b, c, d of side k's pairing `s ↦ (a s + b)/(c s + d)`, taking points beyond side k back in; optional `centered at`), `z` is folded into the group's fundamental polygon, and the code also gets `side_distance` (hyperbolic, to the nearest side), `side_index`, `fold_count`; tools get folded points, and their drawings repeat in each visible tile. A table with no cells yet folds nothing; a table that can't be used (a pairing that isn't invertible, doesn't keep the plane, or fixes the center) pauses the viewer with a message saying why. See the library's "8 Language examples" (j-invariant.fs, hyperbolic-surface.fs). A hyperbolic viewer's menu switches between drawing it as the disk and as the half-plane, keeping the view; the script always sees its own model's points. |
| `modulo the lattice τ` | none | A viewer of the plane folds its points into a lattice's centered fundamental parallelogram: complex `modulo the lattice τ` (ℤ + τℤ) or `modulo the lattice (ω1, ω2)`; real `modulo the lattice ((1, 0), (0, 1))`. Periods are expressions over the configuration (reactive). `centered at c` moves the parallelogram's center. Code also gets `cell` (the `(m, n)` of the tile) and `side_distance` (to the nearest side, in the viewer's units). Tools get folded points; their drawings repeat in each visible tile. `tiled: false` (with `lattice=` or `group=`) shows only the fundamental domain, the rest greyed out (menu "Show fundamental domain"; scenario `set viewer tiled to false`; saved). |
| `aspect:` (setup) | `1` | real viewers only: a pixel's height over its width in the original view (`aspect: 2` fits twice as much of the y axis). A complex viewer's pixels are always square. The wx viewer's menu has "Aspect ratio..." to change it. |
| `iteration limit:`, `escape radius:`, `vanishing radius:` (setup) | `max_iters`, `escape_radius`, `vanishing_radius` | a different value to use (e.g. a config variable) as the loop limit / escape radius / vanishing radius in this viewer |
| `colorizer:` (setup) | automatic | the viewer's default colorizer, e.g. `colorizer: Smooth`, `colorizer: Rainbow(arg z / (2 pi))` |
| `show if:` (setup) | always | a truth value over config values (and `@common`'s values/one-line functions): the viewer is shown only while it holds |
| `tiled:` (setup) | `true` | with a lattice or group: `false` starts showing only the fundamental domain |

There are no `size=`, `position=`, or `resizable=` attributes (they're
rejected): window geometry isn't part of the script. Viewers open at 600x600;
the wx app saves each window's size, position, and current view in the project
file under a top-level `wx-properties:` key, e.g.

```yaml
wx-properties:
  viewers:
    "Julia set":          # viewer title
      width: 512          # image size in pixels
      height: 512
      x: 100              # window position
      y: 50
      resizable: false    # default true
      visible: false      # window closed; default true
      center: [-0.75, 0.1]   # current view (the script's `center:` is the original)
      pixel-size: 0.005
      aspect: 2              # a real viewer's current aspect, when it isn't 1
      view: halfplane        # a hyperbolic viewer showing the other model than its script's
      mobius: [1, 0, 0, 0, 0, 0, 1, 0]  # on the sphere, the view's Möbius map: re, im of a, b, c, d (no center/pixel-size there)
      isometry: [1, 0, 0, 0] # hyperbolic viewers: the view, in the disk (re a, im a, re b, im b of s -> (a s + b)/(conj(b) s + conj(a)))
  configuration: { x: 40, y: 80 }
```

Every field is optional, and the app moves windows back onto the primary display
if `x`/`y` would put them off it. `fsrun` ignores all of it: a scenario that needs a
particular size or view says `resize viewer to 512x512`, `set viewer center
to ...`, `set viewer pixel size to ...`, `set viewer aspect to ...`.


Inside a viewer:
- in scope: the coordinate (`z`, or the `over` name; or both of `over (x, y)`), all
  `@config` variables (read-only), `pixel_size` (model width of a pixel;
  use it for zoom-independent thickness), in a real viewer also
  `pixel_width` (the same) and `pixel_height`, the window's geometry
  (`viewer_width`, `viewer_height`: Z, the image size in pixels;
  `viewer_center`: C, the current view's center, or in a real viewer
  `viewer_center_x`, `viewer_center_y`: R; on the sphere the center is 0),
  `color` (the output, starts grey),
  `iterations` and `stuck` (see Loops).
- viewers can't change the configuration: assigning a config variable
  only changes that pixel's local copy. Only `color` is output.
- a viewer that never assigns `color` gets the `Rainbow` colorizer (see
  below), unless its `colorizer:` setting says otherwise. With `colorizer: Manual`
  it renders grey (128, 128, 128).
- a pixel whose script indexes a list out of range, or runs out of its
  1 MB of scratch memory for lists/text, is drawn magenta (255, 0, 255);
  the app shows why in a status bar, and `fsrun` prints a warning.
- The coordinate is always complex. For a real 2-D system use
  `x := re(z)` and `y := im(z)`.

Code that doesn't depend on the pixel (values derived only from the
configuration, a list built from a critical orbit, `@common` values) is
split off automatically and run once per render, compiled, before the
pixels; nothing needs marking. Only statements every pixel runs are taken
(not ones inside a pixel-dependent `if` or loop), and code reading
`pixel_size` stays per-pixel, since it changes between the renderer's
passes.

#### Colorizers

A colorizer is code that runs after the viewer's body and sets `color`.
Which one a viewer uses: the one chosen in the app's viewer menu (saved
under a top-level `colorizers:` key, by viewer title; `fsrun` honors it
too), else the `colorizer:` setting, else `Manual` if the body assigns
`color` anywhere (including in code it `run`s) and `Rainbow` if it
doesn't. Prefer letting a colorizer do the coloring when one fits; write
`color <- ...` yourself only for coloring a colorizer can't express.

| Colorizer | Parameters | Settings (in a "Coloring" config tab, one copy per viewer) |
|---|---|---|
| `Manual` | | none: the body sets `color` |
| `Rainbow` | `t = iterations / color_speed` | `color_speed` (20), `use_arenberg` (false). Stuck points are black. |
| `Escape time` | `t = iterations / period` | `palette` (choice: "Rainbow", "Arenberg", "Romao", "Bamo", "Broco", "Corko", "Viko", "Fire", "Ice", "Ocean", "Forest", "Rose", "Wheat", "Two colors"), `period` (20), `shade` (false), `color1`/`color2` (for "Two colors"), `gives_up` (black) |
| `Smooth` | `z` | `palette`, `period` (20), `degree` (2), `color1`/`color2`, `gives_up` |
| `Binary decomposition` | `z` | `period` (10), `degree` (2), `upper1`/`upper2`, `lower1`/`lower2`, `smooth` (true), `gives_up` |
| `Glow` | | `brightness` (0.5), `near`/`far` colors, `gives_up`. Uses `iterations / max_iters`. |
| `Autocolor` | `z` | `allow_new` (true), `blend_misses` (true), `shade` (true), `period` (20), `gives_up`. `autocolor(0, z)`, or with `allow_new` off `get_autocolor(0, z)` (the blend; `nearest_autocolor` with `blend_misses` off) (group 0, shared by all its viewers): Newton basins without known roots. Set `allow_new <- false` in a parameter plane, so it reads the dynamical plane's colors instead of adding a point per pixel. |

A parameter without an argument uses its default, else the viewer's
variable of the same name (so `Smooth` needs a `z` in scope at the end of
the body, or an argument: `Smooth(w)`). Arguments are expressions in the
viewer's scope: `colorizer: Rainbow(arg z / (2 pi))` colors Newton basins
by the angle of the root.

Change a colorizer's setting defaults with a `coloring:` block, first in
the body; choices are given by their quoted label:

```
@viewer "M" over C
setup:
  colorizer: Smooth
  coloring:
    palette <- "Two colors"
    color1 <- red
    period <- 100
z := 0
iterate z -> z^2 + C until z escapes
```

It applies to the viewer's default colorizer only; an unknown setting or
choice is an error on that line.

#### Autocolor

`autocolor(n, p)` (n: a literal ℤ group number, p: ℂ) returns a color for
point `p`, adding it to group `n`'s table with a new hue if no entry is
within the group's tolerance (0.001). Never adding: `nearest_autocolor(n, p)`
(a miss gives the group's miss color, grey) and `get_autocolor(n, p)` (a
miss gives a blend of all the group's colors, weighted by 1/distance²). A
locked (or full, 256-point) group's `autocolor` blends too, unless the group's
`blend-misses: false` (Color settings > Autocolor settings: "Blend when no matching point"). For Newton basins without
known roots: `color <- if stuck then black else autocolor(0, z)`.
Viewers naming the same group share colors. Usable in viewers and tools;
LLVM backend only. Colors depend on the order points are first seen, so
they aren't reproducible between runs of an unsaved project (the project
file's `autocolor:` key saves them; a locked group, or one with 256
entries, adds no more). Don't use it on points that never repeat (every
pixel's escaping `z`): the group fills up and the rest get grey.

### `@colorizer "Name" attrs`

A project's own colorizer: settings declared like `@config` fields, then
`define colorize(params):` and its block. Optional `setup:` with `description: ...`.

```
@colorizer "Escaped"
inside : Color as "Inside" := black
define colorize(z, t = iterations / 20):
  color <- if z escaped then rainbow(t) else inside
```

Its code runs at the end of the viewer's code (sees `iterations`,
`stuck`, config, `@common`). Everything it declares (settings, parameters,
locals) is renamed privately per viewer, so it never clashes with the
viewer's names. Parameter defaults can use the colorizer's settings and
earlier parameters. A `@colorizer` with a built-in's name replaces it.
Its code is only type-checked in viewers that use it.

### `@tool "Name" for "Viewer" with shortcut k`

Interactive behavior for one viewer: responds to clicks, drags, and
refreshes, can draw overlays, and can change configuration variables (the
viewers then re-render).

| Phrase or setting | Default | Meaning |
|---|---|---|
| `for "Julia set"` | the only viewer | target viewer title (quoted); an error to leave out with several viewers |
| `with shortcut t` | none | single-key shortcut |
| `refresh on activate:` (setup) | `true` | run `on refresh` right after `on activated` |
| `draw layer:` (setup) | `100` | stacking order of this tool's drawings among tools |
| `refresh can update:` (setup) | `false` | whether changes that `on refresh` makes to the tool's own fields trigger another refresh. `true` makes a refresh handler that changes its fields run repeatedly (about 20 times a second): an animation. |
| `icon:` (setup) | | accepted, currently unused |

Body: first any config-style declarations (the tool's own panel, shown while
the tool is selected; these variables persist between events and can be
changed by the handlers), then event blocks:

| Header | Fires |
|---|---|
| `on click:` | single click; also each step of a drag, if the tool has no `on drag:` |
| `on double-click:` | double click |
| `on drag:` | repeatedly while dragging |
| `on drag-finished:` | when a drag ends |
| `on refresh:` | after activation (see `refreshOnActivate`), every time the viewer re-renders (pan, zoom, resize, or a change to a config variable the viewer uses), and when the tool's own fields change, whether edited in its panel or by another handler (see `refreshCanUpdate`). |
| `on activated:` / `on deactivated:` | tool selected / deselected (use `on deactivated: erase` to clean up) |
| `on button "Label":` | a `button "Label"` in this tool's own declarations was pressed |
| `on timer "name" every N ms:` | repeatedly while the tool is selected (from `fsrun`: `trigger timer "name"`) |

At most one block per event kind, except `button` (one per label).

Points: a handler's point is a keyword, defined only in its handlers:
`click` in `on click:` and `on double-click:` (in `on click:` handling a
drag, where the pointer is now), and `drag start` / `drag end` in
`on drag:` and `on drag-finished:`. It's the viewer's kind of point: a
complex number, a pair of reals in a real viewer (`(x, y) := click`), or a
point of Ĉ in a sphere viewer. Name it with a declaration (`w := click`).
Handlers never see the viewer's own coordinate: with `over C` and an
`@config C`, `C` in a tool is the configuration's value (and `C <- click`
sets it). Such a viewer (an `over` name that's a config variable, or a real
viewer whose `over (x, y)` names both are) already gets a built-in
"Select ..." tool (shortcut `S`) that sets the parameter by clicking or
dragging, so don't write a "pick" tool.
`on refresh`, `activated`, `deactivated`, `button` and `timer` have no
point.

In scope in a handler: all config variables (ensemble and the tool's own;
assigning them updates the UI and re-renders viewers that use them), the
bound point, `pixel_size` (and a real viewer's `pixel_width`/`pixel_height`),
the viewer's `viewer_width`, `viewer_height` and `viewer_center` (or
`viewer_center_x`/`_y`), `max_iters` etc., and the function
`pixel_size_at(p)`: the model width of a screen pixel at the model point
`p` (a complex number). On the plane it's `pixel_size`; in a disk viewer
(and on the sphere) it varies. For markers, give the radius in pixels
instead (`draw filled circle at q with radius 3 pixels`): the same size at
any zoom, anywhere in the view, and in every tile of a group. Local variables are fresh on
every event; persistent tool state must be a declared tool variable.
Loops in handlers obey the same limits as viewers.

Drawing (tools only); points are complex numbers or `(x, y)` pairs in model
coordinates:

```
erase                                   # clear this tool's drawings
use red for stroke                      # (or `for line`): lines, outlines, points, text
use blue for fill                       # filled shapes
draw point at p
draw line from p to q                   # the viewer's geodesic: plane straight; sphere (`on the sphere`, points of Ĉ, ∞ ok) great-circle arc; disk/half-plane hyperbolic segment
draw circle at p with radius r          # r in the viewer's metric (plane: Euclidean; sphere: chordal; disk/half-plane: hyperbolic): a shape, which grows as you zoom in
draw filled circle at p with radius r
draw filled circle at p with radius 4 pixels   # a marker: 4 screen pixels at any zoom, in every view and tile
draw rectangle from p to q              # plane viewers only (an error on on the sphere/disk/halfplane)
draw filled rectangle from p to q
write "label" at p                      # text centered on p, in the stroke color
write text("z = ", z, ", n = ", n) at p # text(...) needs 2+ arguments
write 3.5 at p                          # numbers are converted automatically
```

A viewer can also have one **overlay**, `@overlay for "Title"`: an
`on refresh:` block, buttons (`button "Fill" with shortcut f`, each with
its `on button "Fill":`), and `on timer "name" every N ms:` blocks, nothing
else, and nothing in its header but `for "Title"`. It's never selected; its drawings
are always shown, above the viewer and below every tool's (whatever their
`draw layer:`), and its refresh runs when the project opens, when the view
changes, and when any configuration value changes. Use it to mark
parameters (e.g. the current `C` on a parameter plane) that tools or other
viewers change. In `fsrun`, it's refreshed before each capture or assert.
Its buttons are for actions that belong to the viewer, not a tool (e.g.
"Fill" a table over the window): they're in the viewer's tool menu, their
keys press them whatever tool is selected (which stays selected), and
`press button "Fill"` in `fsrun` needs no `select tool`. Don't write a tool
that's only a button. An overlay keeps no state: put what a button computes
in `@config`. Shortcut keys are one character, unique per viewer (tools and
buttons together), and not `n ? < > ^ @ =`. Its timers tick whatever tool
is selected, while the viewer's window is shown (not minimized, its
`show if:` holding), so an animation that should always run goes in the
overlay, its state (a phase, a frame count) in `@config`; in `fsrun`,
`trigger timer "name"` needs no `select tool`.

A button that can't do anything yet (a tool's "Compute" before there's a
path, "Step" while "Run" is running) should say so with `enabled if`
(`button "Compute" enabled if length(path) >= 3`, after any shortcut): it's
greyed out until the condition holds, which can use `@config` values,
`@common`, `escapes`/`vanishes`, and a tool's own values, rather than its handler explaining why
it did nothing. `press button` in `fsrun` fails while it's greyed out.

Drawings accumulate until `erase`; most handlers start with `erase`. The pen
starts white and keeps the last `use` color from earlier events, so set the
colors explicitly in each handler that draws. Points, lines, outlines and
text use the stroke color; filled shapes use the fill color.

## 2. Types

| Type | Spellings | Literals |
|---|---|---|
| integer | `Z`, `ℤ`, `Int`, `Integer` | `3`, `-7` |
| real | `R`, `ℝ`, `Real` | `0.5`, `2.0` (a digit is required before the `.`) |
| complex | `C`, `ℂ`, `Complex` | `1 + 2i`, `2 𝑖`, `e^(i theta)` |
| boolean | `Boolean`, `Bool` | `true`, `false` |
| color | `Color` | `red`, `rgb(0.2, 0.4, 1)`, ... |
| text | `Text` | `"quoted"`, with `\"`, `\\`, `\n`, `\t` escapes |
| list | `List of T` | `[1, 2, 3]`, `[]` |
| tuple | `T x U`, `T × U`, `T x U x V`, ... | `(1.0, 2.0)`, `(1, 2.0, i)` |
| table | `Table N of T` (T one of Z, R, C, Boolean, Color, or a tuple of them: `Table 2 of C x Z`) | none: declared in `@config`, filled by tools; dims 1-2 in the plane, more are layers |
| Riemann sphere | `Ĉ`, `ℂ̂`, `Cinf` | `∞`/`infinity`, any complex number |
| projective line | `ℙ¹`, `ℙ`, `P1`, `P^1` | `[a : b]` (homogeneous coordinates) |

Numbers widen automatically Z → R → C wherever needed (`k := 0` then
`k <- 0.5` makes `k` real). Nothing narrows automatically: use `round`,
`floor`, `ceiling`/`ceil` (real → Z), `re`, `im`, `abs |…|`, `arg`.
`/` always produces a real (`7 / 2` is 3.5); `//` is integer division;
`mod(a, b)` works on integers and reals. Both are Euclidean: `mod(a, b)`
is in `[0, |b|)` whatever the signs (`mod(-7, 3)` is 2, `mod(7, -3)` is
1), with `a = b (a // b) + mod(a, b)` (`-7 // 3` is -3); dividing by 0
gives 0 both ways. A cast is written `(e : T)`.

**No scientific notation**: `1e-6` (or `3.5e-2`, `2e5`, `1E-6`) is an error,
since `e` is Euler's number; the message says what to write instead. Write
`0.000001` or `10^-6`. (`2e`, `2e - 1`, and `2e^x` still mean Euler's
number.) A power of integers with a negative constant exponent is real:
`10^(-2)` is 0.01 and `2 * 10^(-8) - 0.25` is -0.24999998; using one as an
integer is a type error. With a variable exponent (`2^k`) the power is an
integer, computed as a real power where a real is wanted; a negative `k` in
an integer power rounds toward zero (0, or 1/-1 for a base of 1/-1).


**Keywords** that can't be variable or function names: `e`, `i`,
`pi`, `if`, `then`, `else`, `and`, `or`, `not`, `true`, `false`,
`times`, `text`, `escapes`, `vanishes`, `stops`, `previous`, `iterations`, `stuck`, `append`,
`prepend`, `join`, `remove`, `find`, `transform`, `range`, `length`, `diff`
(using one is reported as such). Also not declarable: `pixel_size_at`,
`viewer_width`, `viewer_height`, `viewer_center` (and `_x`/`_y`).
In particular, **loop counters can't be called `i`** (use `k`, `j`, `n`)
and **no variable can be called `e`**.

**Built-in names can be the script's own.** Any other built-in (`sin`, `re`,
`bar`, `mod`, `rgb`, `blend`, `point`, `in`, `filled`, `pixels`, the color
names, the color wheels such as `fall`, `spring`, `fire`, ...) can name a
script's variable, function, code block or field. Where the script defines
it, it is the script's, and the built-in isn't available: everywhere for a
name defined in `@config` or `@common`, and only in that stanza for a name
a viewer, tool, or colorizer defines. So avoid shadowing a built-in you
still want in the same stanza. A shadowed name followed by parentheses is a
product (`max(a, b)` with a variable `max` multiplies), with an error that
says so. After `with radius`, `pixels` is always the unit. Also avoid `C` as a type-vs-variable confusion: `C : C
:= 0` is legal and common (a complex variable named C).

## 3. Expressions

Arithmetic: `+ - * / // ^`, unary `-` (`×` is also `*`). Implicit multiplication by
juxtaposition: `2 z`, `x y`, `2 pi i theta`, `r x (1 - x)`. Functions apply
to a simple following argument without parentheses (`cos z`, `log |z|`),
but `cos x + y` is `(cos x) + y`, and `cos 2z` is rejected:
write `cos(2 z)`. A parenthesized application is an ordinary factor
anywhere: `cos(z) 2`, `a sin(x) b`, `conj(z) diff(z, c)` all multiply. A bare
one (`cos z`) can only be followed by other functions: `2 cos z sin z` is
fine, `cos z 2` is not. `sin x^2` is rejected as ambiguous: write
`sin(x)^2` or `sin(x^2)`. A leading minus is the whole product's: `-2 cos x`
is `-(2 cos x)`.

Powers: `z^2`, `z²` (superscript digits, `z⁻¹`), `2^(-m / S)`, `z^(1/3)`
(principal branch). An exponent can start with a minus: `x^-2` is `x^(-2)`,
`e^-x²` is `e^(-x²)`, and `x^-2 y` is `x^(-2) y` (the minus is the exponent's
alone). `e^(...)` and `e^{...}` for exponentials. Any of
`()`, `[]`, `{}` group, but `[...]` with commas is a list.

Comparisons: `<`, `>`, `<=`/`≤`, `>=`/`≥` (integers and reals only).
`=` (or `==`) and `!=` (`≠`, `=/=`) are **approximate** for reals and
complex numbers: `x = y` means `x - y vanishes`, i.e. within
`vanishing_radius`. They're exact on integers and booleans. Use `===`
(`≡`) for exact numeric equality. `z escapes` / `z escaped` means
abs(z) > escape radius, and `z vanishes` / `z vanished` means abs(z) <
vanishing radius. In a loop's condition (only there), `x stops` / `x
stopped` means `x` (any expression) is `=` to its value at the start of
the latest pass through the body: `iterate z -> newton(z) until z stops`.
It's false at the first check of a `while`/`until`/`iterate` loop.

Inside a loop (body or condition), `previous v` is the variable `v`'s
value at the start of the loop's latest pass: in the body, the current
pass, so a trace tool writes `z <- f(z)` then `draw line from previous z
to z` with no `lastZ` bookkeeping. At the first check of a
`while`/`until`/`iterate` loop it's just `v`. It belongs to the innermost
loop (including `for each`, and the loop around a `run`); `v` must exist
before the loop starts.

Boolean: `and`, `or`, `not`. Chains of one (`p and q and r`) are fine,
but mixing `and` with `or` without parentheses is a parse error ("`and`
and `or` can't be mixed without parentheses"): write `(p and q) or r`.
`and` and `or` short-circuit (in every backend): `p and q` evaluates `q`
only if `p` is true, `p or q` only if `p` is false, so
`length(xs) > 5 and xs @ 6 = 0` is safe on a short list.

Conditional expression: `if c then a else b` (chains: `if ... then ... else
if ... then ... else ...`).

Functions:
- real and complex: `exp log sqrt sin cos tan sinh cosh tanh`
- real only: `arcsin arccos arctan arcsinh arccosh arctanh` (also
  `asin`, `acos`, `atan`, `asinh`, `acosh`, `atanh`)
- complex → real: `re im arg` (also `Re Im Arg`); complex → complex: `conj`/`bar`
- real → integer: `round floor ceiling ceil` (`round` is to the nearest,
  a half away from zero: `round(2.5)` is 3, `round(-2.5)` is -3)
- absolute value / modulus: `|x|` (integer, real, or complex → real)
- `mod(a, b)`
- derivatives: `diff(expr, x)` (symbolic, exact), which follows the
  variables in `expr` back through the statements that computed them
  (loops, branches) to `x`: `w := z`, iterate `w`, then `diff(w, z)` is
  the orbit's derivative (no hand-carried `dw`). Differentiate with respect to
  a copy, not the loop variable itself (`diff(z, z)` after iterating `z` is an
  error). `diff(e, x, 2)` = second derivative. Derivative wherever it exists:
  `if` conditions aren't differentiated, round/floor/ceiling/`//` and integers
  worked out from x have derivative 0, `mod` per a - |b| floor(a/|b|), `|x|`' = 0
  at 0. Error only through list/table items. W.r.t. a complex z, `diff` is the
  Wirtinger ∂ = ½(∂x − i∂y) (= f' where holomorphic; `diff(|z|^2, z)` = conj z),
  and `diff_bar(e, z)` is ∂̄ (0 where holomorphic); Jacobian det = |∂w|² − |∂̄w|².
  `partial(e, x)`: other variables constant.
  Fraction forms: `ⅆw/ⅆz` = `diff(w, z)` (ⅆ is U+2146, Unicode's differential d), `∂w/∂z` =
  `partial(w, z)`; top is a name, `f(z)`, or `( ... )`; `ⅆ²w/ⅆz²` for order 2,
  mixed `∂²f/∂x∂y`, `∂³f/∂x∂y²` (bottom orders sum to the top's). Never the base
  of a power: write `(ⅆw/ⅆz)^2`; `ⅆw/ⅆz^2` is an error. For a user
  function `f`, `f'(z)` and `f''(z)`; with several parameters, the derivative
  in the first (`g'(z, c)` = d/dw g(w, c) at z; e.g. `℘'(z, ω1, ω2)`).

Constants: `pi`/`π`, `e`/`𝑒`, `i`/`𝑖`, `true`, `false`.

Points of the Riemann sphere (∞ included; use these instead of a `(z, zi)`
flag or two charts by hand):
- `Ĉ`: complex numbers widen to it; `+ - * /` and literal whole-number
  powers (`w^2`, `w^(-1)`). Each expression is put in homogeneous form as a
  whole, so a rational map written as usual is right at ∞
  (`(w^2 - 2)/(w^2 - 1)` at `w = ∞` is 1; `w - (w^3-1)/(3 w^2)` fixes ∞);
  across statements each variable is just a point (`u := w^2 - c` then
  `u / (w^2 - 1)` is ∞/∞ at ∞, undefined). ∞-∞, 0·∞, 0/0: equal to nothing.
- `ℙ¹`: `[a : b]` literals, no arithmetic. `[a : b] := p` takes a point
  (ℙ¹ or Ĉ) apart; `a`, `b` may only appear in same-degree homogeneous parts
  of a new point (`p <- [a^2 - c b^2 : a^2 - b^2]`) or same-degree ratios
  (`a / b`); `a` alone, `a + 1`, `[a^2 : b]` are errors. `(p : Ĉ)` /
  `(w : ℙ¹)` convert.
- On both: `affine(k, p)` (the k-th affine chart: `affine(1, [a : b])` =
  a/b, the usual complex number; `affine(0, [a : b])` = b/a), `chart(p)` =
  `(affine(k, p), k)` for the larger coordinate k (|w| ≤ 1, exact at ∞),
  `p = q` / `p ≠ q` (chordal
  distance < vanishing radius), `chordal(p, q)` (unit sphere: `chordal(0, ∞)`
  is 2), `p escapes` (`|a| > R|b|`), `p vanishes`, `until p stops`. Not
  defined (errors pointing to `affine`): `|p|`, `re`, `exp`, `<`, diff/partial.
- `on the sphere` viewers: the coordinate is a point of Ĉ (exact, ∞ included);
  use `affine(1, z)` for re/im/|·|. `over c` on a sphere needs `c : Ĉ` in
  @config. Their tools' click points are Ĉ; `draw ... at p` takes a Ĉ point.
  A viewer is plane or sphere for good (no switching).
- Fields: `c : Ĉ := ∞`, `p : ℙ¹ := [1 : 0]`, `cs : List of Ĉ := [∞, 1]`,
  `q : Ĉ x R := (∞, 2.0)` (not tables of them).
- `f'(w)` at a Ĉ point is fine (the rational function f' at w).
- Each assignment rescales the point (larger coordinate 1): no overflow.
  `[a : b : c]` (ℙ²+) is reserved. A list item with a type needs parentheses:
  `[(k : R), 2]`.

Colors:
- names: `red green blue black white grey gray orange yellow purple violet pink`
- `rgb(r, g, b)` with components in [0, 1] (clamped to it; NaN counts as 0)
- `hsv(h, s, v)`, `hsl(h, s, l)`: hue h mod 1 (0 red, 1/3 green, 2/3 blue),
  s/v/l clamped to [0, 1]; hsl's l = 0.5 is the full color, 1 white
- `dark c`, `light c`, `invert c` (stackable: `light light red`)
- `blend(t, c1, c2)`: (1 − t)·c1 + t·c2 (so t = 0 gives c1, t = 1 gives c2)
- `cycle(t, c1, c2)`: period 1 in t, c1 at integers, c2 at half-integers
- smooth color wheels, period 1: `rainbow(t)`, `arenberg(t)`, `romao(t)`,
  `bamo(t)`, `broco(t)`, `corko(t)`, `viko(t)`; gradient wheels: `ice fire
  wheat rose forest ocean winter spring summer fall`. Typical use:
  `rainbow(arg z / (2 pi))`, `cycle(iterations / 20, light c, dark c)`.
- `wheel8(t, c1, ..., c8)`: a period-1 wheel through eight colors (c1 at
  integers); `rgb255(r, g, b)`: components from 0 to 255
- Standard library: the wheels, `cycle`, `dark`, `light`, `wheel8`,
  `rgb255`, `pixel_size_at`, and the alternate spellings (`acos`, `Re`,
  `bar`, `ceil`, ...) are script-language definitions in
  `fractalstream-core/stdlib/standard.fs`, present in every project as if
  in `@common`. A script's own definition of one of these names wins; the
  standard library's definitions only ever use each other.
- Standard library functions that take functions (`x -> ...`, or a
  function's name): `compose(f, N, x)` (f applied N times),
  `newton_root(f, x)` / `full_newton_root(f, x0, N, stop)` /
  `capped_newton_root(f, x0, cap, N, stop)` (each `(ok, root)` but the
  first), `S(f, x)` (Schwarzian), `cycle_period(f, z, N)` (period of the
  cycle z is on, 0 if none within N), `find_cycle(f, z, warmup, max_period,
  same, χ)`, `preperiod_and_period(f, z, max_steps, same)`,
  `riemann_sum(γ, f, N)`, `residue(f, z, r, N)`, `winding_number(γ, z0, N)`,
  `external_ray(F, p, q, d, error)` / `full_external_ray(F, p, q, d, R,
  per_level, N, same, done)` (a ray's points from far out, by Newton's
  method; `F(w, k)` is the k-th iterate, e.g. `(w, k) -> compose(f, k, w)`;
  the full form gives `(done, points)` and stops when `done(w, last, k)`),
  `lift_path(path, preimages, start)` (a path's preimage by continuation:
  each point the one of `preimages(w)` nearest the last, e.g.
  `w -> [sqrt(w), -sqrt(w)]`);
  and `polygon_winding_number(points, z0)`, `reverse(xs)`, `drop(n, xs)`,
  `closest(points, w)`, `min`, `max`, `clamp`. LANGUAGE.md has the details.
  Blocks of code, for `run`: `heap_push(&heap, &size, entry, key)` and
  `heap_pop(&heap, &size, &top, key)`, a binary heap (smallest
  `key(entry)` first) in the first `size` cells of a 1-D table, e.g.
  `run heap_pop(queue, size, top, cell -> proj1(cell))`.

Text: `text(a, b, ...)` concatenates two or more values of any scalar type
into Text. It can't take pairs.

Lists (1-based):
- `length(xs)`, `xs @ k` (error/magenta if out of range), `xs @@ k`
  (cyclic, any integer, 0 is the last item)
- `range(a, b)`: the integers a..b inclusive
- `join(xs, ys, ...)`, `append(xs, x)`, `prepend(xs, x)`
- `remove(xs, x -> pred)`, `transform(xs, x -> expr)` (same element type),
  `find(xs, x -> pred, fallback)`
- `@` and `@@` bind like multiplication: `xs @ k = 3` compares the item,
  and `xs @ k + 1` is `(xs @ k) + 1`; write `xs @ (k + 1)` for the next one.
- An empty list needs a declared type: `xs : List of C := []`.
- A list value never converts (a `List of Z` isn't a `List of R`). A
  declaration without a type takes the type of any list it flows into:
  after `xs := [1, 2]`, `ys := xs`, `ys <- append(ys, 2.5)`, both are lists
  of reals. A written-down `xs : List of Z` would be an error there.

Tables (`T : Table 2 of C` in `@config`; contiguous storage, O(1) access,
for per-pixel data a tool works out ahead of time, e.g. by carrying values
from pixel to neighboring pixel, which a viewer can't):
- `T @ (j, k)`: column j, row k, 1-based, (1, 1) at the top left, rows go
  down; n integers for n dimensions (`T @ k` for 1-D). Out of range is an
  error (magenta / discarded tool event). No `@@`.
- Elements can be tuples (`T : Table 2 of C x Z`), read and written whole:
  `(z, k) := T @ point c else (0, 0)`, `T @ (j, k) <- (w, 1)`; no way to
  write one part of a cell's tuple (read it, write it back).
- The first two dimensions are in the plane; more are *layers* over it
  (`T : Table 3 of C`, `T @ (j, k, m)` is layer m).
- `T @ point z` (2-D), `T @ (point z, m)` (layers): the cell z is in
  (cells are small rectangles; a table laid over a window has one cell
  per pixel). `point z` stands for the first two indices and must come
  first. Off the table is an error; `T @ point z else v` /
  `T @ (point z, m) else v` gives `v` there instead (it's
  `if z in T then ... else v`; `v` is a single operand, like the
  right side of `*`, so `T @ point z else 0 + 1` adds 1 to the result).
- Slices: `*` for every index of a dimension. With exactly one `*` it's a
  List: `T @ (point z, *)` (z in each layer), `T @ (j, *)` (a column),
  `T @ *` (all of a 1-D table). Two or more `*`s only as a copy (below).
- A point may be complex or a real pair: `T @ point (x, y)` = `T @ point (x + y i)`,
  likewise `(x, y) in T`, `table_cell(T, (x, y))`, writes, and `reset ... from
  (x0, y0) to (x1, y1)`. Geometry: cell (1, 1) is the TOP LEFT cell, columns go
  right, rows go DOWN; `from p to q` are the outer corners (top left, bottom right).
  Saved-table yaml `origin` = center of cell (1, 1): 250×250 over [0,1]² is
  `origin: [0.002, 0.998]`, `step: [0.004, 0.004]` (see PROJECT_FILES.md).
- `z in T` (2-D or more): whether the point z is on the table.
- `table_cell(T, z)` (2-D or more): the cell z is in, as `(j, k)`, even off
  the table (indices may then be < 1 or > the size): `(j, k) := table_cell(T, z)`.
- `table_point(T, (j, k))` (2-D or more): the point at the center of cell
  (j, k), for any j and k.
- `table_size(T)`: Z for 1-D, else a tuple: `(w, h) := table_size(T)`.
  0 until a tool fills the table in.
- Tools only (a viewer that does these is an error):
  `reset T to (w, h)` lays a zero-filled table over the tool's
  viewer window (at `(viewer_width, viewer_height)`, cell (j, k) is pixel
  (j - 1, k - 1)); `reset T to (w, h) from p to q` covers the
  rectangle with top left p and bottom right q (the size must then be in
  parentheses, or a single name or number). Either form can end with
  `filled with v` to start every cell at v instead of 0. `T @ (j, k) <- v`,
  `T @ point z <- v` and `T @ (point z, m) <- v` write a cell.
  `T @ (point z, *) <- xs` writes a one-`*` slice from a list of exactly
  its length. `T @ (*, *, 1) <- U @ (*, *, 2)` copies a slice onto one of
  the same shape (same table or another; U must be a table variable).
  `resize T to (w, h, n) [filled with v]` changes the size keeping cell
  (1, 1)'s place and the cell size: kept cells keep their values, the
  rectangle grows/shrinks at the right/bottom, new cells are 0 (or v).
  Drop layer k: copy layers k+1..n down one, then `resize` to n - 1.
- A tool's table changes take effect when its handler succeeds, and
  viewers that read the table redraw. Writing a table viewers may be
  reading (or that another variable holds: `U := T`) writes a copy, so
  renders in flight and `U` are unaffected. Filling a 600x600 table cell
  by cell in a compiled tool is fast.

## 4. Statements

```
x := expr                 # declare, type inferred from all later uses
x : R := expr             # declare with a type
x <- expr                 # assign an existing variable
x, y <- e1, e2            # assign several at once (right side computed first;
                          # `x, y <- y, x` swaps); also (x, y) <- p for a pair p
u, v := 0, 1              # declare several, each type inferred (no typed form)
pass                      # do nothing
if cond:                  # also `else if cond:` and `else:`
  ...
while cond:               # also: until cond:
  ...
while cond up to N times: # explicit iteration limit
  ...
repeat:                   # body runs at least once; ends with while/until
  ...
until cond                # (or `while cond`); `repeat up to N times:` too
iterate z -> f(z) until cond          # shorthand loop on one variable
iterate z -> f(z) while cond up to N times
iterate (x, y) -> (1 - a x^2 + y, b x) until (x, y) escapes   # tuples too
for each x in xs:         # any list expression: [1, 2, 3], range(1, n), ...
  ...
with first x matching pred in xs:
  ...
else:
  ...
f(z) := expr           # function; no recursion
g(a, b) := a f(b)
function f(w, c):         # a function with a body: gives its value by `f <- ...`
  ...
(w2, ok) := f(w, c)       # called only as a whole right-hand side, for now
define shade(c):          # named code block, parameters optional
  ...
run shade(blue)           # `run name` with no arguments, or run name(a, b)
define deriv(w, &x, &out):   # `&x`: the caller's variable itself (argument
  out <- diff(w, x)          # must be a variable), not a copy: sets it, and
run deriv(t^2, t, d)         # `diff` by it is by t (a copy would give 0)
g(w, &x) := diff(w, x)       # functions too (read-only); g(t^2, t) is 2t; a
                             # function with `&` can only be called, not passed
define put(&T, j, v):        # a table parameter must be `&` (blocks and
  T @ j <- v                 # functions); `U := T` is an error too
reset T to (w, h)   # tools only: a table over the viewer's window
reset T to (w, h) from p to q   # ... or over a rectangle (corners)
reset T to (w, h) filled with v # ... starting every cell at v, not 0
T @ (j, k) <- v           # tools only: write a table's cell
T @ point z <- v          # ... the cell the point z is in
T @ (point z, m) <- v     # ... in layer m of a table with layers
T @ (point z, *) <- xs    # ... a slice with one `*`, from a list as long as it
T @ (*, *, 1) <- T @ (*, *, 2)   # ... copy a slice onto one of the same shape
resize T to (w, h, n)     # tools only: new size, cells kept in place
```

A long line can be continued with `...` (or `…`) at the end.

Scope: a variable is visible from its declaration to the end of its block.
Declaring a name that already exists (including the viewer coordinate or a
config variable) is an error ("already defined"); assign it instead.
Variables declared inside an `if` or loop body aren't visible after it.

Loops: every `while`/`until`/`repeat`/`iterate` stops after `max_iters`
iterations (or the viewer's `iteration limit:`) unless given `up to N
times`. After a loop, `iterations` is how many times its body ran, and
`stuck` is true if it stopped because of the limit rather than its
condition. `for each` is not limited and doesn't set them. Use `while
true up to N times:` for a fixed number of iterations.

Functions (`f(z) := ...`): the body is one expression; parameters are local.
Besides its parameters, a function sees the project's names (`@config`
values, `@common` definitions, the viewer's or tool's variables, built-ins
like `pixel_size`), as they are where it's *used* (so a common
`f(z) := z^2 + C` works in a viewer `over C`), but **not** variables the
viewer's or tool's own code declares before it (an error: pass them as
parameters). A function works at whatever numeric type it's called with. No
recursion.

Functions with a body: `function name(params):` and a block that gives the
value by assigning the name (`name <- ...`), on every path (each `if` needs an
`else`; an assignment only inside a loop doesn't count). A tuple works:
`critical_point <- (w, ok)`, then `(w, ok) := critical_point(w0, c)`. Pure: no
drawing, no assigning config/tool variables/`color`, no table writes, no
`run`; its own variables may reuse the caller's names; its loops don't touch
the caller's `iterations`/`stuck`. **Called only as a whole right-hand side**
for now: `x := f(a)`, `x <- f(a)`, `(x, y) := f(a)` (not `f(a) + 1`). Prefer
one over a `define` block that hands results back through the caller's
variables.

Functions as arguments: any function or code block can be given a function,
by name (`twice(sq, 3)`) or written in place (`twice(w -> w + 1, 3)`,
`(u, v) -> u - v` for two values). No declaration: a parameter is a function
wherever it's given one, and the body's `g(v)` / `g v` / `2 g(v)^2` then calls
it (given a number, `g(v)` is a product). It can be passed on to another call,
not used as a value. A lambda sees the names where it's written. One-line
functions can be given one-line functions or lambdas; a `function` block can
be given to another `function` block or a code block. Use it instead of
copying a block once per map (`define shade(g):` ... `w <- g(w)`).

`define`/`run`: the block runs as if pasted at the `run` site; parameters
become local variables (copies: assigning a parameter doesn't change the
argument); it reads and assigns the caller's other variables (e.g.
`color`, `z`), so `define step:` updating `x` and `y` directly is how to
share a multi-variable step. Variables it declares are local to each run.

Tuples: `a, b, c` has three parts, and isn't `(a, (b, c))`, which has
two (types: `R x R x R` and `R x (R x R)`). Tuples of numbers compare with `=`
by distance (within `vanishing_radius`), and `escapes`/`vanishes`/`stops`
measure them by length (L2), so `until (x, y) escapes` means
x² + y² > escape_radius². Tuples of numbers (nested too) are vectors:
`v + w`, `v - w`, `-v`, `h v`, `v h`, `v / h` part by part, `|v|` the
length; no `v w`, no `v + 1`. Take one apart with a tuple assignment
`(a, b) := v`, or one part with `proj1(t)` .. `proj4(t)`. `diff`
(and `partial`, `diff_bar`, `f'`) of a tuple is part by part, so a
directional derivative of a field is `diff(flow(s + ε v), ε)` at ε = 0. The standard
library's `rk4(f, s, h)` is one Runge-Kutta step for ds/dt = f(s), the
state a number or a tuple (spread over f's parameters: `f(x, y) := ...`).

## 5. Headless runner (`fsrun`)

Built from `fractalstream-ui-headless` (`stack build` there; locate it with
`stack exec which fsrun`).

```
fsrun snapshot -p project.fs --viewer "Viewer title" -o out.png
fsrun commands --project project.fs --commands commands.txt
fsrun scenario --project project.fs --name "name"   # from the project's scenarios:
fsrun update-preview --project project.fs           # runs metadata: preview-commands:
fsrun normalize -p project.fs                       # ASCII spellings to symbols: <- to ⟵, R to ℝ, z^2 to z²
fsrun translate -i old-script.txt -o project.fs     # a script for the original FractalStream
fsrun COMMAND --help                                # options for one subcommand
```

Each subcommand also takes `-j N` / `--jobs N` (default: every core).
Pass `-j 1` when asserting on a viewer that adds points to an unlocked
autocolor group, whose colors otherwise depend on render order. And
`-b B` / `--backend B`: draw viewers with `cpu` (the default),
`gpu-df64` or `gpu-f32` (macOS and Linux), and only it (a viewer it can't
draw is an error).

Command language (one per line, `#` comments): `select viewer "T"`,
`select tool "N"`, `deselect tool`, `set parameter x to <expr>`,
`set tool parameter x to <expr>`,
`set colorizer parameter x to <expr or "choice">` (the selected viewer's
colorizer's setting), `resize viewer to 800x600`,
`set viewer center to <point>`, `set viewer pixel size to <expr>`,
`click at <point>`, `double-click at <point>`, `drag from <p> to <q>`,
`drag view from <p> to <q>` (navigate: model point p ends up where q is shown),
`set viewer screen center to <point>` (a disk viewer's drawing: its point at the window's middle, for zooming in off-center),
`press button "L"`, `trigger refresh`, `trigger timer "name"`,
`capture viewer "T" to "f.png"` (with tool drawings),
`capture viewer "T" base to "f.png"` (without),
`assert viewer "T" pixel (px, py) is (r, g, b) [within tol]`,
`print <expr>` (prints a value worked out from the configuration, tables
included, and the selected tool's own fields, but not `@common`'s
definitions; e.g. `print text("n = ", n)`, `print T @ (3, 4)`).

A project can also carry a `metadata:` key, for FractalStream's library of
projects: a `title`, a plain-text `description`, and `preview-commands`
that make its preview image. Give a new project all three:

```yaml
metadata:
  title: Newton's method for z^3 - 1
  description: |
    Basins of attraction of Newton's method, colored by root.
  preview-commands: |
    select viewer "Newton basins"
    capture viewer "Newton basins" as preview
```

then run `fsrun update-preview --project project.fs`, which renders the preview
(128 px on the long side) and writes it into the file as `preview:`
(base64 PNG; never write that by hand). `capture viewer "T" as preview`
(or `... base as preview`) is only allowed in `preview-commands`.
Points are `x + y i` or `(x, y)`. Pixel (0, 0) is the top-left corner; with
the defaults, model point 0 is pixel (300, 300) and one unit is 128 pixels.

Errors: a parse or type error anywhere, including in tool handlers, stops
loading with a message pointing at the line (shown with a caret). Runtime
errors in a tool (e.g. a list index out of range) only show up when the
handler runs, so exercise each tool. To look at a
value, `print` it (configuration variables, including ones a tool's
handler set, and the selected tool's own fields); for a value only a
viewer computes, a failed assert prints the actual color: make the viewer
color a pixel by a condition and assert on it.

## 6. Error messages you'll see

| Message | Usual cause |
|---|---|
| `` `max` is this script's own variable here, not the built-in, so `max(...)` multiplies it ... `` | the stanza (or `@config`/`@common`) defines a name that is also a built-in, and then uses the built-in: rename the variable |
| `I got stuck and couldn't parse the input here, where I was expecting ...` | a keyword as a variable (`i := 0`), a statement where an expression should be, bad indentation, `text(x)` with one argument |
| `A function applied without parentheses, like \`sin x\`, can only be followed by other functions in a product ...` | `cos 2z` (write `cos(2 z)` or `cos(2) z`) |
| `` `sin x^2` could mean (sin x)^2 or sin(x^2) ... `` | write `sin(x)^2` or `sin(x^2)` |
| `` `and` and `or` can't be mixed without parentheses ... `` | `p and q or r`; write `(p and q) or r` or `p and (q or r)` |
| `A @config stanza can't have a button ...` | move the button into the `@tool` whose `on button` handles it |
| `The variable z is already defined, and would be re-defined here.` | `:=` on an existing name; use `<-` |
| `No variable named w is defined here.` | out of scope (declared inside an `if`/loop), typo, or a refresh handler using the viewer coordinate |
| `I expected a real number here, but z is a complex number.` | assigning a wider type to a declared variable; use `re`, `|…|`, or declare it wider |
| `I expected an integer here, but the result of an arithmetic operation is a real number.` | `/` on integers; use `//` or `round(...)` |
| `No function named f is defined here.` | recursion, or using a function before its definition |
| `A list or table index was out of range, so this tool's changes were discarded.` (from fsrun, or a dialog in the app) | a tool handler indexed a list or table out of range (or wrote off a table); the app switches back to Navigate |
| `warning: viewer "V": Magenta pixels: ...` | list or table index out of range (or `T @ point z` off the table), or list/text scratch memory exhausted, in some pixels |
