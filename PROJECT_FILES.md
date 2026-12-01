# FractalStream project files

A project is one file, in one of two forms:

- **`.fs`**: a YAML document (UTF-8) whose top-level `script:` key holds
  the project's script, with its other keys alongside: `format:`
  (below), `metadata:` (title, description, preview), `scenarios:`,
  `colorizers:`, `autocolor:`, `values:` (configuration values that
  differ from the script's defaults), and the apps' own keys (`wx-properties:`,
  `web-properties:`: windows and views).
- **`.fsz`**: a zip archive of a `.fs` file, named `project.fs`, and the
  data files its `manifest:` key lists. A project is saved as a `.fsz`
  when it's saved with data that doesn't belong in YAML: today, what its
  tables hold. Everything a project needs is in the one file, so that it
  can be opened, as it was, years from now.

## The format

A project file's first key, `format:`, says which project format it's in:
what its keys mean, and the language its script is in. This version of
FractalStream reads and writes format 1:

```yaml
format: 1
script: |
  @viewer "Mandelbrot set" over C
  ...
```

A file without a `format:` key is format 1. The format changes only when
an existing file would mean something else to the new version: a new key,
a new builtin or a new kind of viewer doesn't change it, since a file
that doesn't use them means what it did. A version of FractalStream
refuses a file in a format newer than its own, rather than guess at it,
and says so; one in an older format it reads (and saves in its own). An
archive's `project.fs` carries the key; a table's description has its own
`encoding:` instead.

## Opening and saving

The apps open either form (they tell them apart by their first bytes, not
their names), and save a project with tables as a `.fsz`, without them as
a `.fs`. `fsrun` opens either, and ignores saved tables unless a scenario
loads them (`load saved table T`, `load all saved tables`: see
SCENARIO_LANGUAGE.md).

## The archive

A standard zip file, as `zip` and `unzip` make and read: each entry
stored or deflated (method 0 or 8), names in UTF-8, no zip64 (no entry,
nor the archive, past 4 GB) and no encryption. FractalStream writes every
entry deflated, with the timestamp 1980-01-01 00:00 (zip's first day),
in a fixed order (`project.fs`, then each table's two files, by the
table's name), so that the same project always gives the same bytes.

| Entry | What it is |
|---|---|
| `project.fs` | the project's YAML, as a `.fs` file, with a `manifest:` key |
| `tables/<name>.yaml` | a table's description (see below) |
| `tables/<name>.bin` | the table's elements (see below) |

Other entries are ignored, so later versions can add files (a preview
image, say) without breaking older ones that only read what they know.

## The manifest

`project.fs`'s `manifest:` key lists the archive's data files, by kind.
Today there's one kind, `tables:`: each table, by its name in the script,
and where its description is:

```yaml
manifest:
  tables:
    grids: tables/grids.yaml
```

## Tables

A table on disk is two files side by side: its elements, and a
description of them. In a `.fsz` they're `tables/<name>.bin` and
`tables/<name>.yaml`; a table exported from a project is the same two
files in a zip of their own.

```yaml
# tables/grids.yaml
type: "Table 3 of (ℂ × ℂ)"
size: [160, 160, 318]
origin: [0.0, 0.0]
step: [1.0, 1.0]
encoding: raw
file: grids.bin
sha256: 9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08
```

| Field | Meaning |
|---|---|
| `type` | the table's type, as the script declares it (written as FractalStream prints types: `ℝ`, `ℂ`, `ℤ`, `Boolean`, `Color`, and tuples as `(ℂ × ℤ)`) |
| `size` | its size along each dimension |
| `origin` | the point at the center of cell (1, 1), the table's **top left** cell |
| `step` | a cell's width and height, both positive: columns go right, and rows go *down* the plane (cell `(j, k)` is centered at `origin + ((j - 1) step_x, -(k - 1) step_y)`) |
| `encoding` | how the file holds the elements: `raw` (below), or, only for reading, `png`, `jpeg` (a `Table 2 of Color` as a picture) or `fixed` (below); a version of FractalStream refuses one it doesn't know. FractalStream itself only writes `raw`, but a table read from another encoding is saved as it was, files and all, if it hasn't changed |
| `file` | the file holding the elements, beside the description |
| `sha256` | the SHA-256 of that file's bytes (inflated, in an archive), in hex; FractalStream checks it, and refuses a table whose data doesn't match |

For example, a 250 × 250 table covering the square from (0, 0) to (1, 1)
has cells 0.004 wide and high, and its top left cell is centered half a
cell in from the square's top left corner (0, 1):

```yaml
size: [250, 250]
origin: [0.002, 0.998]
step: [0.004, 0.004]
```

(`origin: [0, 0]` would instead put the table's top left cell at 0, so
that it covers the square from (-0.002, -0.998) to (0.998, 0.002), below
the real axis.) Rows going down is the order a picture's rows come in, so
an image's first row is the table's top one.

A table is restored only into a table the script still declares with the
same name and type; the others are skipped, with a warning.

Fields may be added later (provenance, for instance: where the data came
from, how it was made, by which version of which program), and readers
should ignore ones they don't know.

## Raw table data

`encoding: raw` is the table's cells, one after another, the first index
varying fastest (cell `(j, k, m)` of a table of size `[w, h, d]` is cell
number `(j - 1) + w ((k - 1) + h (m - 1))`). Each cell is its element,
packed, with no padding, little-endian:

| Type | Bytes |
|---|---|
| `Boolean` | 1: 0 or 1 |
| `ℤ` (integer) | 4: a two's-complement 32-bit integer |
| `ℝ` (real) | 8: an IEEE 754 double |
| `ℂ` (complex) | 16: the real part, then the imaginary part, as doubles |
| `Color` | 3: red, green, blue, a byte each |
| a tuple `(A × B)` | A's bytes, then B's |

So a `Table 3 of (ℂ × ℂ)` of size `[160, 160, 318]` is 160 × 160 × 318
cells of 32 bytes: 260,505,600 bytes. (In memory, FractalStream pads a
tuple's parts to 8 bytes; on disk they're packed.)

## Fixed-point table data

`encoding: fixed` is a load-only, lossy format for tables of real and
complex numbers (and tuples of them), much smaller once compressed than
`raw`; `dev-tools/tables/fixed_encode.py` writes it from a raw table. The
description has three more fields:

| Field | Value |
|---|---|
| `bits` | how many bits each value has, 1 to 32 |
| `components` | how many reals each cell has (a complex number is two) |
| `ranges` | `[lo, hi]` for each component in each *layer* (a value of the table's last index; a 1-dimensional table is one layer), layer by layer, component by component |

A stored integer `q` stands for `lo + q (hi - lo) / (2^bits - 1)`. In the
file, each layer's values of each component, in the table's order, are
written as their differences from the one before (the first from 0),
modulo 2^(8 b), in `b = ⌈bits / 8⌉` little-endian bytes; then the whole
file is byte-shuffled: every value's first byte, then every value's
second, and so on. Read back, it's the table's packed elements, as a raw
table's are. There's no `sha256:` (what's read back isn't what was
saved).

For a sense of the sizes: the Per_6 atlas's `Table 3 of (ℂ × ℂ)` of size
`[160, 160, 26]`, 21.3 MB raw and 11.1 MB compressed, is 1.8 MB compressed
in 16 bits, and its pictures are the same.

## Changes

- 2026-12-01: a table in a load-only encoding is saved as it was, if it
  hasn't changed (it used to be saved `raw`).

- 2026-11-26: the load-only `fixed` encoding.

- 2026-11-14: tables moved out of the YAML (where a `tables:` key held
  each one's elements, zlib-compressed, in base64) into `.fsz` archives.
  A `.fs` file with a `tables:` key opens without its tables, with a
  warning; `dev-tools/fsz/inline-tables-to-fsz.py` converts one.
- 2026-11-17: each table's description moved out of the manifest into a
  file of its own, beside its data (`tables/<name>.yaml`), so that a
  table is the same two files in a project and on its own (exported); the
  manifest just names each table's description.
  `dev-tools/fsz/split-table-descriptions.hs` converts an archive.
