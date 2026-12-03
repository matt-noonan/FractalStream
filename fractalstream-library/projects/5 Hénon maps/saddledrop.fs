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
