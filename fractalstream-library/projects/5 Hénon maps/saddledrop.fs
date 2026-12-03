format: 1
script: |
  @config "Hénon parameters"
  c : ℂ as "c =" ≔ -1.17
  a : ℂ as "a =" ≔ 0.3

  @config "Slice"
  m : ℂ as "Slope:" ≔ 0
  b : ℂ as "Intercept:" ≔ 4

  @config "Unstable manifold"
  zoom : ℝ as "Zoom: " ≔ 0.001
  crit : ℂ as "Critical point:" ≔ 0
  crit_c : ℂ as "found at c =" ≔ 0
  crit_found : Boolean as "Found" ≔ false

  # The critical points continued over the c plane by the "Fill" tool,
  # one in each layer: `crits @ (j, k, m)` is critical point m at the c of
  # pixel (j, k), with its status (`untried`, `continued`, or `lost`, where
  # Newton's method didn't converge). The table lies over the c plane's
  # window as it was when it was filled. `queue` is the fill's worklist, a
  # heap of cells `(step, j, k)`, smallest step first (see `fill_layer`).
  # `coloring` chooses how the c plane is colored (see "c plane"): by one
  # layer's critical point (`shown`), or by all of them together; a critical
  # point that takes more than `black_beyond` iterations to escape counts as
  # not escaping.
  @config "Critical points"
  tolerance : ℝ as "Tolerance" ≔ 0.001
  require_escape : Boolean as "Follow only critical points that escape" ≔ false
  jump : ℝ as "Largest step (times the step before)" ≔ 4
  coloring : ℤ as "Coloring" choice { "Color by one saddle", "Color by slowest-escaping saddle", "Color by fastest-escaping saddle", "Tricolor" } ≔ 0
  shown : ℤ as "Color by critical point" ≔ 1
  black_beyond : ℤ as "Black beyond (iterations)" ≔ 100
  crits : Table 3 of ℂ × ℤ
  queue : Table 1 of ℝ × ℤ × ℤ

  @common
  # The Hénon map and its inverse (and the map at another parameter, cc,
  # for tools that work across the c plane)
  Hc(x, y, cc) ≔ (x² + cc - a y, x)
  H(x, y) ≔ Hc(x, y, c)
  Hinv(x, y) ≔ (y, (y² + c - x) / a)

  # H has a saddle fixpoint at (p, p)
  pc(cc) ≔ (1 + a + sqrt((1 + a)² - 4 cc)) / 2
  p ≔ pc(c)

  # Parameterization of the tangent plane of the unstable manifold near
  # the saddle fixpoint p
  λc(cc) ≔ pc(cc) + sqrt(pc(cc)² - a)
  λ ≔ λc(c)
  γc(z, cc) ≔ (pc(cc) + zoom z (2 pc(cc) λc(cc) - a), pc(cc) + zoom z)
  γ(z) ≔ γc(z, c)
  γinv(x, y) ≔ (y - p) / zoom

  # A cell's status in `crits`
  untried ≔ 0
  continued ≔ 1
  lost ≔ 2

  # F = x_n' / x_n at w, with (x_n, y_n) = H^n(γ(w)) at the parameter cc:
  # a multiple of 2 ∂g/∂z for the Green's function on the unstable
  # manifold, g(z) = lim 2^-n log |x_n(z)|. g is harmonic off K+, so its
  # critical points are the zeros of F.
  function green_gradient(w0, cc, n):
    w ≔ w0
    x, y ≔ γc(w, cc)
    repeat n times:
      x, y ⟵ Hc(x, y, cc)
    green_gradient ⟵ diff(x, w) / x

  # A critical point of g near w, at the parameter cc: (converged, the
  # point), by Newton's method on F. n stays fixed for the whole search:
  # w's escape time, plus 2 (letting n jump with the escape time would make
  # F jump at the bands' edges). Each step is at most `cap` long, so the
  # search settles near where it started; it has converged when a step is
  # shorter than `tol`.
  #
  # Where w doesn't escape (within the iteration limit), n is the limit
  # plus 2, and the search goes on: so the "Fill" tool keeps following the
  # zero of F into the parameters where it escapes slowly or not at all
  # (drawn black), as the original SaddleDrop did. With "Follow only
  # critical points that escape" (`require_escape`), it gives up there.
  function critical_point(w, cc, cap, tol):
    critical_point ⟵ false, w
    x, y ≔ γc(w, cc)
    iterate (x, y) ⟼ Hc(x, y, cc) until (x, y) escapes
    if not stuck or not require_escape:
      n ≔ iterations + 2
      critical_point ⟵ capped_newton_root(u ⟼ green_gradient(u, cc, n), w, cap, 100, (u1, u2) ⟼ |u1 - u2| < tol)

  # The critical point at the parameter cc, from `here`, the one the table
  # holds for cc's cell (found at the cell's center): refined by Newton's
  # method at cc itself, so that colors don't jump from cell to cell. Where
  # the search fails, it's `here`.
  function refined(here, cc):
    (ok, w) ≔ critical_point(here, cc, 1, tolerance / 100)
    refined ⟵ if ok then w else here

  # The fill's worklist, `queue`, is a binary heap of `size` cells, each
  # `(step, j, k)`, the one with the smallest step on top: `heap_push(entry)`
  # adds one, `heap_pop` takes the top one off, into `top`. (`size` and
  # `top` are the caller's.)
  define heap_push(entry):
    (em, _, _) ≔ entry
    size ⟵ size + 1
    slot ≔ size
    moving ≔ true
    while moving:
      if slot = 1:
        moving ⟵ false
      else:
        parent ≔ queue @ (slot // 2)
        (pm, _, _) ≔ parent
        if pm ≤ em:
          moving ⟵ false
        else:
          queue @ slot ⟵ parent
          slot ⟵ slot // 2
    queue @ slot ⟵ entry

  define heap_pop:
    top ⟵ queue @ 1
    last ≔ queue @ size
    (lm, _, _) ≔ last
    size ⟵ size - 1
    slot ≔ 1
    moving ≔ size ≥ 1
    while moving:
      child ≔ 2 slot
      if child > size:
        moving ⟵ false
      else:
        (cm, _, _) ≔ queue @ child
        if child + 1 ≤ size:
          (rm, _, _) ≔ queue @ (child + 1)
          if rm < cm:
            child ⟵ child + 1
            cm ⟵ rm
        if cm < lm:
          queue @ slot ⟵ queue @ child
          slot ⟵ child
        else:
          moving ⟵ false
    if size ≥ 1:
      queue @ slot ⟵ last

  # Continue the critical point picked on the unstable manifold (at the c
  # it was found at) across the table, into layer L: a flood fill from
  # that c's cell, finding each neighboring cell's critical point by
  # Newton's method from its neighbor's.
  #
  # A critical point can jump to another as c moves (across a branch cut),
  # and a jump, once taken, spreads: so a step is taken only if it's at
  # most `jump` times as long as the step that reached the cell it's taken
  # from (or than 10 `tolerance`, if that's longer). A cell where Newton's
  # method fails, or jumps, is marked lost, but tried again from each
  # neighbor the fill reaches later, which may get there smoothly.
  #
  # And the fill goes on from the cell reached by the shortest step first,
  # through where the critical point moves least: so it comes to a branch
  # cut last, from both sides, and the two sides meet along it.
  #
  # A cell is queued once, when its critical point is found, so the queue
  # holds at most every cell.
  define fill_layer(L):
    (cols, rows, layers) ≔ table_size(crits)
    if crit_found and crit_c in crits:
      (j0, k0) ≔ table_cell(crits, crit_c)
      (ok, first) ≔ critical_point(crit, table_point(crits, (j0, k0)), 1, tolerance)
      if ok:
        crits @ (j0, k0, L) ⟵ (first, continued)
        size ≔ 0
        top ≔ (0.0, j0, k0)
        run heap_push((0.0, j0, k0))
        while size > 0 up to cols rows times:
          run heap_pop
          (before, j, k) ≔ top
          (seed, status) ≔ crits @ (j, k, L)
          longest ≔ jump max(before, 10 tolerance)
          for each step in [(1, 0), (-1, 0), (0, 1), (0, -1)]:
            (dj, dk) ≔ step
            jj, kk ≔ j + dj, k + dk
            if jj ≥ 1 and jj ≤ cols and kk ≥ 1 and kk ≤ rows:
              (old, tried) ≔ crits @ (jj, kk, L)
              if tried ≠ continued:
                (found, w) ≔ critical_point(seed, table_point(crits, (jj, kk)), 1, tolerance)
                if found and |w - seed| ≤ longest:
                  crits @ (jj, kk, L) ⟵ (w, continued)
                  run heap_push((|w - seed|, jj, kk))
                else:
                  crits @ (jj, kk, L) ⟵ (old, lost)

  @viewer "Slice" over x
  y ≔ m x + b
  iterate (x, y) ⟼ H(x, y) until (x, y) escapes

  @viewer "Unstable manifold"
  x, y ≔ γ(z)
  iterate (x, y) ⟼ H(x, y) until (x, y) escapes
  z ⟵ γinv(x, y)

  # The critical points found at this c, one for each layer of `crits`:
  # the one the c plane is colored by in blue, the others in grey.
  @tool overlay for "Unstable manifold"
  on refresh:
    erase
    (cols, rows, layers) ≔ table_size(crits)
    for each layer in range(1, layers):
      (here, status) ≔ crits @ (point c, layer) else (0, untried)
      if status = continued:
        use (if layer = shown then blue else grey) for fill
        draw filled circle at refined(here, c) with radius 4 pixels

  @tool "Orbit" for "Unstable manifold"
  on refresh:
    erase
  on click:
    z := click
    x, y ≔ γ(z)
    erase
    repeat:
      x, y ⟵ H(x, y)
      z ⟵ γinv(x, y)
      draw point at z
      draw line from previous z to z
    until (x, y) escapes

  # Click near a critical point of the Green's function on the unstable
  # manifold to find it with Newton's method (see `critical_point`) and mark
  # it. The critical point and the c it was found at go in the
  # configuration, as the seed for the "Fill" tool on the c plane.
  @tool "Critical point" for "Unstable manifold" with shortcut k
  on refresh:
    erase
    if crit_found and crit_c = c:
      use yellow for fill
      draw filled circle at crit with radius 4 pixels
  on click:
    (found, w) ≔ critical_point(click, c, 5 pixel_size, pixel_size / 1000000)
    crit ⟵ w
    crit_c ⟵ c
    crit_found ⟵ found
    erase
    if found:
      use yellow for fill
      draw filled circle at crit with radius 4 pixels

  @common
  crosshair(z) ≔ ||z| - 1| < 2 pixel_size or |re z| < 2 pixel_size or |im z| < 2 pixel_size

  @viewer "a plane" over a
  color ⟵ if crosshair(a) then black else white

  @tool overlay for "a plane"
  on refresh:
    erase
    use red for fill
    draw filled circle at a with radius 5 pixels

  # Where the "Fill" tool has continued a critical point picked on the
  # unstable manifold to this c (refined at this c: see `refined`), colored the way the "Unstable manifold"
  # view colors that critical point: by its escape time, as that view's
  # Rainbow colorizer does at its default settings (20 iterations per
  # color cycle; this viewer doesn't follow changes to them), black if it
  # doesn't escape, or takes more than "Black beyond" iterations to (as the
  # original SaddleDrop did). Dark grey where Newton's method failed, white
  # where it wasn't tried.
  #
  # The "Coloring" setting chooses which critical point (which layer):
  # - "Color by one saddle": the "Color by critical point" layer's;
  # - "Color by slowest-escaping saddle": the one that escapes last (black
  #   if any doesn't escape);
  # - "Color by fastest-escaping saddle": the one that escapes first
  #   (black if none escapes);
  # - "Tricolor": yellow if they all escape, red if some do, black if none
  #   does.
  # The last three need every layer: dark grey where any layer's Newton's
  # method failed, white where any layer wasn't tried.
  @viewer "c plane" over c
  (cols, rows, layers) ≔ table_size(crits)
  if layers = 0:
    color ⟵ if crosshair(c) then black else white
  else if coloring = 0:
    here : ℂ ≔ 0
    status ≔ untried
    if shown ≥ 1 and shown ≤ layers:
      here, status ⟵ crits @ (point c, shown) else (0, untried)
    if status = continued:
      x, y ≔ γc(refined(here, c), c)
      iterate (x, y) ⟼ Hc(x, y, c) until (x, y) escapes
      color ⟵ if stuck or iterations > black_beyond then black else rainbow(iterations / 20)
    else if status = lost:
      color ⟵ dark grey
    else:
      color ⟵ white
  else:
    # How many layers' critical points escape and how many don't, and the
    # fewest and most iterations the escaping ones take
    n_escaped ≔ 0
    n_trapped ≔ 0
    fastest ≔ 0
    slowest ≔ 0
    any_lost ≔ false
    any_untried ≔ false
    for each layer in range(1, layers):
      (here, status) ≔ crits @ (point c, layer) else (0, untried)
      if status = continued:
        x, y ≔ γc(refined(here, c), c)
        iterate (x, y) ⟼ Hc(x, y, c) until (x, y) escapes
        if stuck or iterations > black_beyond:
          n_trapped ⟵ n_trapped + 1
        else:
          if n_escaped = 0 or iterations < fastest:
            fastest ⟵ iterations
          slowest ⟵ max(slowest, iterations)
          n_escaped ⟵ n_escaped + 1
      else if status = lost:
        any_lost ⟵ true
      else:
        any_untried ⟵ true

    if any_untried:
      color ⟵ white
    else if any_lost:
      color ⟵ dark grey
    else if coloring = 1:
      color ⟵ if n_trapped > 0 then black else rainbow(slowest / 20)
    else if coloring = 2:
      color ⟵ if n_escaped = 0 then black else rainbow(fastest / 20)
    else if n_trapped = 0:
      color ⟵ yellow
    else if n_escaped > 0:
      color ⟵ red
    else:
      color ⟵ black

  # "Fill" lays the table over this window, with one layer, and continues
  # the critical point picked on the unstable manifold into it (see
  # `fill_layer`). "Add" continues the critical point picked now into a
  # new layer, over the same cells, keeping the ones before. "Reset"
  # clears them all.
  @tool "Fill" for "c plane" with shortcut f
  button "Fill"
  button "Add"
  button "Reset"
  on button "Reset":
    reset crits to (0, 0, 0)
    reset queue to 0
  on button "Fill":
    reset crits to (viewer_width, viewer_height, 1)
    reset queue to (viewer_width viewer_height)
    run fill_layer(1)
    shown ⟵ 1
  on button "Add":
    (w0, h0, n0) ≔ table_size(crits)
    if n0 = 0:
      reset crits to (viewer_width, viewer_height, 1)
      reset queue to (viewer_width viewer_height)
    else:
      resize crits to (w0, h0, n0 + 1)
    run fill_layer(n0 + 1)
    shown ⟵ n0 + 1

  @tool overlay for "c plane"
  on refresh:
    erase
    use red for fill
    draw filled circle at c with radius 5 pixels
metadata:
  title: SaddleDrop
  description: |-
    The complex Hénon map H(x, y) = (x² + c - a y, x), after the SaddleDrop program: the unstable manifold of H's saddle fixed point, parameterized by its tangent line, and the critical points of the Green's function on it.

    On the “Unstable manifold” viewer, the “Critical point” tool (k) finds the critical point nearest a click by Newton's method. On the “c plane” viewer, the “Fill” tool (f) then follows that critical point across the parameter plane, coloring each c by its critical point's escape time; “Add” follows another into a new layer. “Coloring” colors by one layer (chosen by “Color by critical point”), by the slowest- or fastest-escaping critical point, or in three colors: yellow where they all escape, red where some do, black where none does. A critical point taking more than “Black beyond” iterations to escape is drawn black, as the original SaddleDrop drew it.
  preview-commands: |
    set parameter c to -0.49714868469816 + 0.70671940894707i
    set parameter zoom to 0.01
    select viewer "Unstable manifold"
    select tool "Critical point"
    click at -0.2853 - 0.4384i
    select viewer "c plane"
    resize viewer to 300x300
    set viewer center to 0
    set viewer pixel size to 0.009
    select tool "Fill"
    press button "Fill"
    capture viewer "c plane" as preview
  preview: |
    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
    SUVORK5CYII=
