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

  # How far out x_n must be for F (below) to be accurate; small enough that
  # x_n² fits in single precision, for the GPU
  far ≔ 10^10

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
  # the iterations it takes w's x_n to pass `far`. F's zeros are g's
  # critical points only as n grows (log |x_(n+1)| is 2 log |x_n| up to
  # about a/|x_n|^(3/2)), so a small n, as at the escape radius, puts the
  # zero a little off, and differently as n changes from c to c: past `far`
  # that's below double precision. (n stays fixed so that F doesn't jump
  # where n would change.) Each step is at most `cap` long, so the search
  # settles near where it started; it has converged when a step is shorter
  # than `tol`.
  #
  # Where w doesn't get that far (within the iteration limit), n is the
  # limit, and the search goes on: so the "Fill" tool keeps following the
  # zero of F into the parameters where it escapes slowly or not at all
  # (drawn black), as the original SaddleDrop did. With "Follow only
  # critical points that escape" (`require_escape`), it gives up there.
  function critical_point(w, cc, cap, tol):
    critical_point ⟵ false, w
    x, y ≔ γc(w, cc)
    iterate (x, y) ⟼ Hc(x, y, cc) until |x| > far
    if not stuck or not require_escape:
      n ≔ iterations
      critical_point ⟵ capped_newton_root(u ⟼ green_gradient(u, cc, n), w, cap, 100, (u1, u2) ⟼ |u1 - u2| < tol)

  # Layer L's critical point at the parameter cc (in a cell that's been
  # continued), refined from the one the table holds for cc's cell, which
  # is at the cell's center: so that colors don't jump from cell to cell.
  # The critical point moves holomorphically with c, so its derivative is
  # the difference along the cell's row (from the neighbors continued),
  # over the cells' spacing: the guess is the cell's critical point moved
  # along that derivative to cc, and Newton's method, in steps no longer
  # than the guess moved, refines it. Where the search fails, it's the
  # guess.
  function refined(L, cc):
    (cols, rows, layers) ≔ table_size(crits)
    (j, k) ≔ table_cell(crits, cc)
    (here, status) ≔ crits @ (j, k, L)
    c0 ≔ table_point(crits, (j, k))
    right ≔ here
    left ≔ here
    sides ≔ 0
    if j < cols:
      (wr, sr) ≔ crits @ (j + 1, k, L)
      if sr = continued:
        right ⟵ wr
        sides ⟵ sides + 1
    if j > 1:
      (wl, sl) ≔ crits @ (j - 1, k, L)
      if sl = continued:
        left ⟵ wl
        sides ⟵ sides + 1
    guess ≔ here
    if sides > 0:
      spacing ≔ table_point(crits, (j + 1, k)) - c0
      guess ⟵ here + (cc - c0) (right - left) / (sides spacing)
    (ok, w) ≔ critical_point(guess, cc, max(|guess - here|, 10 tolerance), tolerance / 100)
    refined ⟵ if ok then w else guess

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
  # Each step predicts, then corrects: where the cell behind the one the
  # step is taken from (in the step's direction) is continued too, the
  # critical point is guessed to move on as it moved from there (it moves
  # holomorphically with c), and Newton's method starts from that guess, in
  # steps no longer than the guess moved.
  #
  # A critical point can jump to another as c moves (across a branch cut,
  # or near K+, where F has many zeros close together), and a jump, once
  # taken, spreads: so a step is taken only if it's at most `jump` times as
  # long as the step that reached the cell it's taken from (or than 10
  # `tolerance`, if that's longer), and, where there was a guess, it lands
  # within half the guess's move of the guess. A cell where Newton's method
  # fails, or jumps, is marked lost, but tried again from each neighbor the
  # fill reaches later, which may get there smoothly.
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
                guess ≔ seed
                cap ≔ 1.0
                slack ≔ longest
                bj, bk ≔ j - dj, k - dk
                if bj ≥ 1 and bj ≤ cols and bk ≥ 1 and bk ≤ rows:
                  (behind, behind_status) ≔ crits @ (bj, bk, L)
                  if behind_status = continued:
                    guess ⟵ 2 seed - behind
                    cap ⟵ max(|guess - seed|, 10 tolerance)
                    slack ⟵ cap / 2
                (found, w) ≔ critical_point(guess, table_point(crits, (jj, kk)), cap, tolerance)
                if found and |w - seed| ≤ longest and |w - guess| ≤ slack:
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
        draw filled circle at refined(layer, c) with radius 4 pixels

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
      x, y ≔ γc(refined(shown, c), c)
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
        x, y ≔ γc(refined(layer, c), c)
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
    YII=
