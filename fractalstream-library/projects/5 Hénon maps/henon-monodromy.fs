format: 1
script: |
  @config "Hénon parameters"
  c : ℂ as "c =" ≔ -3.5
  a : ℂ as "a =" ≔ 0.4

  @config "Critical points"
  zoom : ℝ as "Zoom" ≔ 0.000001
  depth : ℤ as "Depth" ≔ 8
  jump : ℝ as "Largest step (times the step before)" ≔ 4
  black_beyond : ℤ as "Black beyond (iterations)" ≔ 100

  # Set by the tools. The base point is a real horseshoe, on the a plane
  # (`base_plane` 1: a = `base_t`) or the c plane (2: c = `base_t`).
  # `base_w @ n` is the critical point labelled by heap index n (1 is "0.",
  # 2 and 3 are "0.0" and "0.1", 2n and 2n + 1 are n's label followed by 0
  # and 1), `bounds @ n` the interval of W^u's real line it splits, and
  # `spread @ n` its distance from its parent (from 0.0, for 0.): the
  # scale for its tolerances. `frame` is how many steps "0."
  # takes to land near the x-axis (see `find_root`).
  @config "Base point"
  base_t : ℂ as "Base point" ≔ 0
  base_plane : ℤ as "On the plane (1: a, 2: c)" ≔ 0
  frame : ℤ as "Steps from p to 0." ≔ 0
  labelled : ℤ as "Labelled to depth" ≔ -1
  base_w : Table 1 of ℂ
  spread : Table 1 of ℝ
  bounds : Table 1 of ℝ × ℝ

  # The last monodromy: `images @ n` is the label critical point n went to
  # around the loop, as (integer part, digits after the point), (-1, 0)
  # where it couldn't be followed or named.
  @config "Monodromy"
  outcome : Text as "Result" ≔ ""
  listing : Text as "Table" ≔ ""
  images : Table 1 of ℤ × ℤ

  # The critical points 0., 0.0 and 0.1 followed across a parameter plane
  # by the "Fill" button, one in each layer, with their status, as in
  # SaddleDrop
  @config "Parameter plane"
  plane_filled : ℤ as "Filled on the plane (1: a, 2: c)" ≔ 0
  crits : Table 3 of ℂ × ℤ
  queue : Table 1 of ℝ × ℤ × ℤ

  @common
  # The Hénon map, at the parameters aa, cc
  H(x, y, aa, cc) ≔ (x² + cc - aa y, x)

  # Its saddle fixed point (p, p) and unstable eigenvalue λ
  pf(aa, cc) ≔ (1 + aa + sqrt((1 + aa)² - 4 cc)) / 2
  λf(aa, cc) ≔ pf(aa, cc) + sqrt(pf(aa, cc)² - aa)

  # W^u near p, by its tangent line: the unstable eigenvector is (λ, 1),
  # so H(T(w)) is T(λ w), up to zoom² w²
  T(w, aa, cc) ≔ (pf(aa, cc) + zoom λf(aa, cc) w, pf(aa, cc) + zoom w)

  # The smallest step in w that still moves T(w) by a few rounding errors:
  # tolerances for w can't be smaller
  fine(aa, cc) ≔ 0.000000000000004 (|pf(aa, cc)| + 1) / zoom

  # Orbits leaving |x| ≤ box (twice the filtration radius) escape
  box(aa, cc) ≔ 1 + |aa| + sqrt((1 + |aa|)² + 4 |cc|)

  # How far out x_n must be for F (below) to be accurate
  far ≔ 10^10

  # The parameters at t on the a plane (which = 1) or the c plane (2)
  pa(t, which) ≔ if which = 1 then t else a
  pc(t, which) ≔ if which = 2 then t else c

  # A cell's status in `crits`
  untried ≔ 0
  continued ≔ 1
  lost ≔ 2

  # F = x_n' / x_n at w, with (x_n, y_n) = H^n(T(w)): a multiple of ∂G/∂w
  # for the Green's function G on W^u, whose critical points are F's zeros
  function green_gradient(w0, aa, cc, n):
    w ≔ w0
    x, y ≔ T(w, aa, cc)
    repeat n times:
      x, y ⟵ H(x, y, aa, cc)
    green_gradient ⟵ diff(x, w) / x

  # A critical point of G near w: (converged, the point), by Newton's
  # method on F, in steps at most `cap` long, converged when a step is
  # shorter than `tol`. n is fixed for the search: the iterations it takes
  # w's x_n to pass `far`. A point that doesn't get that far has no
  # critical point to find (in the horseshoe locus, every one escapes).
  function critical_point(w, aa, cc, cap, tol):
    critical_point ⟵ false, w
    x, y ≔ T(w, aa, cc)
    iterate (x, y) ⟼ H(x, y, aa, cc) until |x| > far
    if not stuck:
      n ≔ iterations
      critical_point ⟵ capped_newton_root(u ⟼ green_gradient(u, aa, cc, n), w, cap, 100, (u1, u2) ⟼ |u1 - u2| < tol)

  # G at w, up to a constant factor (0 where w doesn't escape)
  function potential(w, aa, cc):
    x, y ≔ T(w, aa, cc)
    iterate (x, y) ⟼ H(x, y, aa, cc) until |x| > far
    potential ⟵ if stuck then 0.0 else log(|x|) / 2.0^iterations

  # The itinerary of a critical point at w: (k, code), where H^k(T(w)) is
  # the iterate that lands nearest the x-axis before the orbit leaves, and
  # code's bits are s_0 ... s_(k-1), s_m 1 where H^m's y is negative.
  function itinerary(w, aa, cc):
    x, y ≔ T(w, aa, cc)
    out ≔ box(aa, cc)
    step ≔ 0
    bits ≔ 0
    k ≔ 0
    code ≔ 0
    best ≔ |y|
    going ≔ true
    while going up to 200 times:
      if |y| < best:
        best ⟵ |y|
        k ⟵ step
        code ⟵ bits
      bits ⟵ 2 bits + (if re y < 0 then 1 else 0)
      if |x| > out:
        going ⟵ false
      else:
        x, y ⟵ H(x, y, aa, cc)
        step ⟵ step + 1
    itinerary ⟵ k, code

  # The critical point "0." for a real horseshoe at (aa, cc), on W^u's real
  # line: W^u ∩ J is a Cantor set there, with p at one end, and each gap
  # holds a critical point, G's maximum on the gap. The gaps nearest p are
  # 0.0, 0.00, ... (from p, the gaps' itineraries start with as many 0s
  # as steps it takes to leave p's neighborhood), and H takes each to the
  # one before (w ↦ λ w). Sampling G over two of those scales, where
  # T is a good approximation (zoom |w| |λ| ≤ 1/100), the outermost local
  # maximum whose itinerary is all 0s is a critical point 0.0...0 (`frame`
  # 0s): it's the root of the tree of labels, as "0." (H^frame takes it
  # there). Sets `root_found`, `root_w`, `root_k` (the caller's).
  define find_root(aa, cc):
    lam ≔ |λf(aa, cc)|
    W ≔ 0.01 / (zoom lam)
    root_found ⟵ false
    for each sgn in [1.0, -1.0]:
      ga ≔ -1.0
      gb ≔ -1.0
      wb : ℂ ≔ 0
      for each s in range(0, 4000):
        ws : ℂ ≔ sgn W lam^(-s / 2000)
        g ≔ potential(ws, aa, cc)
        if not root_found and ga ≥ 0 and gb > ga and gb ≥ g:
          (k0, code0) ≔ itinerary(wb, aa, cc)
          if code0 = 0 and k0 ≥ 1:
            (ok, w) ≔ critical_point(wb, aa, cc, |wb| / 5, max(|wb| / 10000000000.0, fine(aa, cc)))
            if ok:
              (k1, code1) ≔ itinerary(w, aa, cc)
              if code1 = 0 and |im w| < |w| / 1000000:
                root_found ⟵ true
                root_w ⟵ w
                root_k ⟵ k1
        ga ⟵ gb
        gb ⟵ g
        wb ⟵ ws

  # The signs s_0 ... s_m of y along the orbit of T(w) (s_j 1 where y_j is
  # negative), as the binary number for that Gray code: along W^u's real
  # line in a real horseshoe, it never decreases going one way (the order
  # along the line is the Gray code's order)
  function gray_key(w, aa, cc, m):
    x, y ≔ T(w, aa, cc)
    key ≔ 0
    parity ≔ 0
    repeat m + 1 times:
      parity ⟵ mod(parity + (if re(y) < 0 then 1 else 0), 2)
      key ⟵ 2 key + parity
      if |x| < far:
        x, y ⟵ H(x, y, aa, cc)
      else:
        y ⟵ x
    gray_key ⟵ key

  # The binary number for the Gray code `code`, of `bits` digits
  function gray_to_binary(code, bits):
    key ≔ 0
    parity ≔ 0
    for each j in range(1, bits):
      parity ⟵ mod(parity + mod(code // 2^(bits - j), 2), 2)
      key ⟵ 2 key + parity
    gray_to_binary ⟵ key

  # The critical point between l and h (real) whose itinerary lands near
  # the x-axis after k steps with signs `code`: where y_k changes sign
  # among the points whose signs before that are `code`, found by
  # bisection on `gray_key`, then refined by Newton's method. Sets
  # `child_found` and `child_w`.
  define find_child(l0, h0, aa, cc, k, code):
    child_found ⟵ false
    target ≔ 2 gray_to_binary(code, k)
    l ≔ l0
    h ≔ h0
    below_l ≔ gray_key(l + 0 i, aa, cc, k) ≤ target
    below_h ≔ gray_key(h + 0 i, aa, cc, k) ≤ target
    if below_l ≠ below_h:
      repeat 60 times:
        mid ≔ (l + h) / 2
        if (gray_key(mid + 0 i, aa, cc, k) ≤ target) = below_l:
          l ⟵ mid
        else:
          h ⟵ mid
      key_l ≔ gray_key(l + 0 i, aa, cc, k)
      key_h ≔ gray_key(h + 0 i, aa, cc, k)
      if min(key_l, key_h) = target and max(key_l, key_h) = target + 1:
        guess : ℂ ≔ (l + h) / 2
        size ≔ |h0 - l0|
        (ok, w) ≔ critical_point(guess, aa, cc, size / 20, max(size / 10000000000.0, fine(aa, cc)))
        if ok and re(w) > min(l0, h0) and re(w) < max(l0, h0) and |im w| < size / 1000000:
          (kw, cw) ≔ itinerary(w, aa, cc)
          if kw = k and cw = code:
            child_found ⟵ true
            child_w ⟵ w

  define label_digits(whole, n, places):
    if whole = 0:
      lab ⟵ "0"
    else:
      lab ⟵ ""
      q ≔ whole
      while q > 0 up to 64 times:
        lab ⟵ text(mod(q, 2), lab)
        q ⟵ q // 2
    lab ⟵ text(lab, ".")
    if places ≥ 1:
      for each m in range(1, places):
        lab ⟵ text(lab, mod(n // 2^(places - m), 2))

  # `lab` (the caller's) ⟵ the label of heap index n's digits, after the
  # integer part `whole`; `heap` is 1 for a heap index (its leading 1 bit
  # isn't a digit), 0 for plain digits (with `places` of them, in n)
  define label_text(whole, n, heap):
    places ≔ 0
    q ≔ n
    while q > 1 up to 64 times:
      q ⟵ q // 2
      places ⟵ places + 1
    run label_digits(whole, n, places)

  # Label the critical points at the base point t on plane `which`, down to
  # `depth`: each critical point splits its interval in two, and the
  # critical point splitting each half is its child, whose itinerary must
  # be its own followed by one more digit, 0 for one child and 1 for the
  # other (the itinerary and the order along W^u agree). Sets the "Base
  # point" fields, and `problem` (the caller's) to what went wrong, if
  # anything.
  define label_base(t, which):
    aa ≔ pa(t, which)
    cc ≔ pc(t, which)
    labelled ⟵ -1
    problem ⟵ ""
    good ≔ true
    if |im aa| > 0 or |im cc| > 0:
      problem ⟵ "The base point isn't real: start at a real horseshoe."
      good ⟵ false
    else:
      root_found ≔ false
      root_w : ℂ ≔ 0
      root_k ≔ 0
      run find_root(aa, cc)
      if not root_found:
        problem ⟵ "No critical point 0. found: is this a real horseshoe? (Make c more negative.)"
        good ⟵ false
      else:
        nodes ≔ 2^(depth + 1) - 1
        reset base_w to nodes
        reset spread to nodes
        reset bounds to nodes
        base_t ⟵ t
        base_plane ⟵ which
        frame ⟵ root_k
        hi ≔ re(root_w) |λf(aa, cc)|
        lo ≔ 0.0
        if hi < 0:
          lo ⟵ hi
          hi ⟵ 0.0
        base_w @ 1 ⟵ root_w
        bounds @ 1 ⟵ (lo, hi)
        spread @ 1 ⟵ |root_w| (1 - 1 / |λf(aa, cc)|)
        # Along W^u, a node's child with last digit 1 is on the side away
        # from p, unless the node's digits hold an odd number of 1s (each 1
        # is a fold, which turns the order around)
        far_low ≔ re(root_w) < 0
        for each n in range(1, 2^depth - 1):
          if good:
            (l0, h0) ≔ bounds @ n
            wn ≔ base_w @ n
            places ≔ 0
            ones ≔ 0
            q ≔ n
            while q > 1 up to 64 times:
              ones ⟵ ones + mod(q, 2)
              q ⟵ q // 2
              places ⟵ places + 1
            for each half in [0, 1]:
              if good:
                l ≔ if half = 0 then l0 else re(wn)
                h ≔ if half = 0 then re(wn) else h0
                far ≔ (half = 0 and far_low) or (half = 1 and not far_low)
                bit ≔ if far = (mod(ones, 2) = 0) then 1 else 0
                child ≔ 2 n + bit
                child_found ≔ false
                child_w : ℂ ≔ 0
                run find_child(l, h, aa, cc, frame + places + 1, child - 2^(places + 1))
                if child_found:
                  base_w @ child ⟵ child_w
                  bounds @ child ⟵ (l, h)
                  spread @ child ⟵ |child_w - wn|
                else:
                  lab : Text ≔ ""
                  run label_text(0, child, 1)
                  problem ⟵ text("Itinerary address did not match lexical address at ", lab, ": is this a real horseshoe? (Make c more negative.)")
                  good ⟵ false
        if good:
          labelled ⟵ depth

  # The result, in words (`outcome`) and as a table (`listing`): for each
  # depth, how many critical points the loop moved, and the ones it moved
  # at the first depth where it moved any
  define report(reef, reef_at, reef_label):
    listing ⟵ ""
    outcome ⟵ ""
    first_moved ≔ -1
    lost_any ≔ 0
    summary : Text ≔ ""
    for each j in range(0, labelled):
      moved ≔ 0
      for each n in range(2^j, 2^(j + 1) - 1):
        (whole, digits) ≔ images @ n
        lab : Text ≔ ""
        run label_text(0, n, 1)
        from_lab ≔ lab
        if whole < 0:
          lost_any ⟵ lost_any + 1
          listing ⟵ text(listing, from_lab, " → ?\n")
        else:
          run label_digits(whole, digits, j)
          listing ⟵ text(listing, from_lab, " → ", lab, "\n")
          if whole ≠ 0 or 2^j + digits ≠ n:
            moved ⟵ moved + 1
      if moved > 0 and first_moved < 0:
        first_moved ⟵ j
      summary ⟵ text(summary, "depth ", j, ": ", moved, " of ", 2^j, " moved. ")
    if reef:
      lab : Text ≔ ""
      run label_text(0, reef_label, 1)
      outcome ⟵ text("Newton's method did not converge (a reef?) following ", lab, " near ", reef_at, ". ")
    if first_moved < 0:
      outcome ⟵ text(outcome, "The identity, to depth ", labelled, ". ", summary)
    else:
      shown ≔ 0
      pairs : Text ≔ ""
      for each n in range(2^first_moved, 2^(first_moved + 1) - 1):
        (whole, digits) ≔ images @ n
        if whole ≥ 0 and (whole ≠ 0 or 2^first_moved + digits ≠ n) and shown < 16:
          lab : Text ≔ ""
          run label_text(0, n, 1)
          from_lab ≔ lab
          run label_digits(whole, digits, first_moved)
          pairs ⟵ text(pairs, from_lab, " → ", lab, "; ")
          shown ⟵ shown + 1
      outcome ⟵ text(outcome, "The identity to depth ", first_moved - 1, "; at depth ", first_moved, ": ", pairs, summary)
    if lost_any > 0:
      outcome ⟵ text(outcome, lost_any, " couldn't be followed or named.")

  # Follow every labelled critical point around the loop `path` (the
  # caller's: the base point first, then the corners, back to the base
  # point) on plane `which`, and name where each ends up. Each is followed
  # on its own, by prediction and correction: the step's guess moves it on
  # as it moved over the step before, Newton's method corrects that in
  # steps no longer than the guess moved, and a result farther from the
  # guess than half that (or a failure) halves the step and tries again.
  # A step that gets too short means the loop crossed a reef (the
  # critical point stopped escaping, or met another one): that's reported
  # with where it happened.
  define monodromy(which):
    corners ≔ length(path)
    perimeter ≔ 0.0
    for each m in range(1, corners):
      nxt ≔ if m = corners then 1 else m + 1
      perimeter ⟵ perimeter + |path @ nxt - path @ m|
    longest_step ≔ perimeter / 400
    shortest_step ≔ perimeter / 1000000000
    nodes ≔ 2^(labelled + 1) - 1
    reset images to nodes
    t0 ≔ path @ 1
    reef ≔ false
    reef_at : ℂ ≔ 0
    reef_label ≔ 0
    # Each critical point's velocity (dw/dt) on the first step: to start a
    # child, its parent's, scaled by their positions (as the parameter
    # changes, the Cantor set mostly dilates about p)
    first_velocity : List of ℂ ≔ []
    for each n in range(1, nodes):
      w ≔ base_w @ n
      sigma ≔ spread @ n
      tol ≔ max(sigma / 10000000000.0, fine(pa(path @ 1, which), pc(path @ 1, which)))
      velocity : ℂ ≔ 0
      if n > 1:
        velocity ⟵ (first_velocity @ (n // 2)) w / (base_w @ (n // 2))
      first ≔ true
      g_now ≔ potential(w, pa(path @ 1, which), pc(path @ 1, which))
      alive ≔ true
      for each m in range(1, corners):
        if alive:
          nxt ≔ if m = corners then 1 else m + 1
          from ≔ path @ m
          heading ≔ path @ nxt - from
          side ≔ |heading|
          along ≔ 0.0
          stride ≔ longest_step
          while alive and along < side up to 10000000 times:
            hh ≔ min(stride, side - along)
            t_now ≔ from + heading along / side
            t_new ≔ from + heading (along + hh) / side
            guess ≔ w + velocity (t_new - t_now)
            moved ≔ |guess - w|
            # The correction must be small next to the prediction, and next
            # to the distances between critical points of this depth (the
            # whole Cantor set moves a long way, but its gaps stay put
            # relative to each other)
            slack ≔ max(min(moved / 2, sigma / 100), sigma / 100000)
            (found, w_new) ≔ critical_point(guess, pa(t_new, which), pc(t_new, which), max(moved, sigma / 100), tol)
            # (and G must barely change: a deeper critical point nearby has
            # G half as big or less)
            g_new ≔ if found then potential(w_new, pa(t_new, which), pc(t_new, which)) else 0.0
            if found and |w_new - guess| ≤ slack and |g_new - g_now| < g_now / 10:
              g_now ⟵ g_new
              velocity ⟵ (w_new - w) / (t_new - t_now)
              if first:
                first_velocity ⟵ append(first_velocity, velocity)
                first ⟵ false
              w ⟵ w_new
              along ⟵ along + hh
              stride ⟵ min(2 hh, longest_step)
            else:
              stride ⟵ hh / 2
              if stride < shortest_step:
                alive ⟵ false
                if not reef:
                  reef ⟵ true
                  reef_at ⟵ t_new
                  reef_label ⟵ n
      if first:
        first_velocity ⟵ append(first_velocity, velocity)
      # Name where it ended: the labelled critical point of its depth it
      # came back to, or (if it isn't one, which happens when the loop
      # takes it beyond 0.'s interval) by its itinerary
      images @ n ⟵ (-1, 0)
      if alive:
        places ≔ 0
        q ≔ n
        while q > 1 up to 64 times:
          q ⟵ q // 2
          places ⟵ places + 1
        nearest ≔ 2^places
        for each m in range(2^places, 2^(places + 1) - 1):
          if |w - base_w @ m| < |w - base_w @ nearest|:
            nearest ⟵ m
        if |w - base_w @ nearest| < spread @ nearest / 100:
          images @ n ⟵ (0, nearest - 2^places)
        else:
          (k, code) ≔ itinerary(w, pa(t0, which), pc(t0, which))
          if k - frame = places:
            images @ n ⟵ (code // 2^places, mod(code, 2^places))
    run report(reef, reef_at, reef_label)

  # The fill's worklist, a binary heap of `size` cells (step, j, k), the
  # smallest step on top (`size` and `top` are the caller's)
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

  # Continue the base point's critical point n across the table, into
  # layer L, on plane `which`: SaddleDrop's flood fill, shortest steps
  # first, each step predicted from the cell behind and corrected by
  # Newton's method (see SaddleDrop's `fill_layer`)
  define fill_layer(L, n, which):
    (cols, rows, layers) ≔ table_size(crits)
    sigma ≔ spread @ n
    (j0, k0) ≔ table_cell(crits, base_t)
    t00 ≔ table_point(crits, (j0, k0))
    tol ≔ max(sigma / 10000000, fine(pa(t00, which), pc(t00, which)))
    (ok, first) ≔ critical_point(base_w @ n, pa(t00, which), pc(t00, which), sigma / 10, tol)
    if ok:
      crits @ (j0, k0, L) ⟵ (first, continued)
      size ≔ 0
      # (the seed's step "before" lets its first neighbors move a good
      # way: across a whole pixel, the Cantor set dilates a lot)
      top ≔ (sigma / 10, j0, k0)
      run heap_push((sigma / 10, j0, k0))
      while size > 0 up to cols rows times:
        run heap_pop
        (before, j, k) ≔ top
        (seed, status) ≔ crits @ (j, k, L)
        longest ≔ jump max(before, 10 tol)
        for each step in [(1, 0), (-1, 0), (0, 1), (0, -1)]:
          (dj, dk) ≔ step
          jj, kk ≔ j + dj, k + dk
          if jj ≥ 1 and jj ≤ cols and kk ≥ 1 and kk ≤ rows:
            (old, tried) ≔ crits @ (jj, kk, L)
            if tried ≠ continued:
              guess ≔ seed
              cap ≔ sigma / 10
              slack ≔ longest
              bj, bk ≔ j - dj, k - dk
              if bj ≥ 1 and bj ≤ cols and bk ≥ 1 and bk ≤ rows:
                (behind, behind_status) ≔ crits @ (bj, bk, L)
                if behind_status = continued:
                  guess ⟵ 2 seed - behind
                  cap ⟵ max(|guess - seed|, 10 tol)
                  slack ⟵ cap / 2
              tp ≔ table_point(crits, (jj, kk))
              (found, w) ≔ critical_point(guess, pa(tp, which), pc(tp, which), cap, tol)
              if found and |w - seed| ≤ longest and |w - guess| ≤ slack:
                crits @ (jj, kk, L) ⟵ (w, continued)
                run heap_push((|w - seed|, jj, kk))
              else:
                crits @ (jj, kk, L) ⟵ (old, lost)

  # Layer L's critical point at t, refined from the table's (at its cell's
  # center) as in SaddleDrop: predicted along the cell's row, then
  # Newton's method; the prediction where that fails
  function refined(L, t, which):
    (cols, rows, layers) ≔ table_size(crits)
    (j, k) ≔ table_cell(crits, t)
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
      guess ⟵ here + (t - c0) (right - left) / (sides spacing)
    sigma ≔ spread @ L
    (ok, w) ≔ critical_point(guess, pa(t, which), pc(t, which), max(|guess - here|, sigma / 1000000), max(sigma / 1000000000, fine(pa(t, which), pc(t, which))))
    refined ⟵ if ok then w else guess

  # A parameter plane's color at t: where the "Fill" button has followed 0.,
  # 0.0 and 0.1 here, the escape time of the slowest to escape (black past
  # "Black beyond", or if one doesn't escape): the horseshoe locus is
  # where they all escape. Dark grey where one was lost, white where one
  # wasn't tried; axes before a fill.
  define plane_color(t, which):
    (cols, rows, layers) ≔ table_size(crits)
    if layers = 0 or plane_filled ≠ which:
      color ⟵ if |re t| < 2 pixel_size or |im t| < 2 pixel_size then black else white
    else:
      slowest ≔ 0
      trapped ≔ false
      any_lost ≔ false
      any_untried ≔ false
      for each layer in range(1, layers):
        (here, status) ≔ crits @ (point t, layer) else (0, untried)
        if status = continued:
          x, y ≔ T(refined(layer, t, which), pa(t, which), pc(t, which))
          iterate (x, y) ⟼ H(x, y, pa(t, which), pc(t, which)) until (x, y) escapes
          if stuck or iterations > black_beyond:
            trapped ⟵ true
          else:
            slowest ⟵ max(slowest, iterations)
        else if status = lost:
          any_lost ⟵ true
        else:
          any_untried ⟵ true
      if any_untried:
        color ⟵ white
      else if any_lost:
        color ⟵ dark grey
      else if trapped:
        color ⟵ black
      else:
        color ⟵ rainbow(slowest / 20)

  # x to three places, as text
  define short(x):
    m ≔ round(1000 |x|)
    frac ≔ mod(m, 1000)
    pad ≔ if frac < 10 then "00" else if frac < 100 then "0" else ""
    shown ⟵ text(if x < 0 and m > 0 then "-" else "", m // 1000, ".", pad, frac)

  # The "Fill" button: label the critical points at the real point in the
  # window nearest this plane's parameter (it must be a real horseshoe),
  # lay the table over the window, and follow 0., 0.0 and 0.1 across it
  define fill_plane(which):
    problem : Text ≔ ""
    shown : Text ≔ ""
    other ≔ if which = 1 then c else a
    half_w ≔ (viewer_width / 2 - 1) pixel_size
    half_h ≔ viewer_height pixel_size / 2
    left ≔ re(viewer_center) - half_w
    right ≔ re(viewer_center) + half_w
    t ≔ min(max(re(if which = 1 then a else c), left), right)
    ready ≔ false
    if |im other| > 0:
      outcome ⟵ if which = 1 then "c isn't real: Fill needs a real c." else "a isn't real: Fill needs a real a."
    else if |im viewer_center| > half_h:
      outcome ⟵ "The real axis isn't in view."
    else:
      run label_base(t + 0 i, which)
      run short(t)
      ready ⟵ labelled ≥ 0
      outcome ⟵ if ready then "" else text(if which = 1 then "At a = " else "At c = ", shown, ": ", problem)
    if ready:
      reset crits to (viewer_width, viewer_height, 3)
      reset queue to (viewer_width viewer_height)
      for each L in range(1, 3):
        run fill_layer(L, L, which)
      plane_filled ⟵ which

  # The "Monodromy" tool: the loop drawn so far, the base point (the first
  # corner) marked
  define draw_path:
    erase
    corners ≔ length(path)
    if corners ≥ 1:
      use white for stroke
      for each m in range(1, corners):
        if m < corners:
          draw line from path @ m to path @ (m + 1)
      if corners ≥ 3:
        draw line from path @ corners to path @ 1
      use red for fill
      draw filled circle at path @ 1 with radius 4 pixels

  # A click adds a corner; the first is put on the real axis, where the
  # base point must be
  define add_corner(t):
    if length(path) = 0:
      path ⟵ [re t + 0 i]
    else:
      path ⟵ append(path, t)

  define run_monodromy(which):
    if length(path) < 3:
      outcome ⟵ "Draw a loop first: click at least three corners, starting at a real horseshoe."
    else:
      problem : Text ≔ ""
      run label_base(path @ 1, which)
      if labelled < 0:
        outcome ⟵ problem
      else:
        run monodromy(which)

  @viewer "Unstable manifold" over w
  setup:
    center: 0
    pixel size: 5
  x, y ≔ T(w, a, c)
  iterate (x, y) ⟼ H(x, y, a, c) until (x, y) escapes

  # The labelled critical points, where the parameters are the base point's
  @overlay for "Unstable manifold"
  on refresh:
    erase
    if labelled ≥ 0 and pa(base_t, base_plane) = a and pc(base_t, base_plane) = c:
      use white for fill
      use white for stroke
      for each n in range(1, 2^(labelled + 1) - 1):
        draw filled circle at base_w @ n with radius 2 pixels
        if n < 8:
          lab : Text ≔ ""
          run label_text(0, n, 1)
          write lab at base_w @ n + 12 pixel_size i

  @viewer "a plane" over a
  run plane_color(a, 1)

  @overlay for "a plane"
  button "Fill" with shortcut f
  on refresh:
    erase
    use red for fill
    draw filled circle at a with radius 5 pixels
  on button "Fill":
    run fill_plane(1)

  @tool "Monodromy" for "a plane" with shortcut m
  path : List of ℂ ≔ []
  button "Compute" enabled if length(path) ≥ 3
  button "Clear" enabled if length(path) > 0
  on refresh:
    run draw_path
  on click:
    run add_corner(click)
    run draw_path
  on button "Clear":
    path ⟵ []
    erase
  on button "Compute":
    run run_monodromy(1)

  @viewer "c plane" over c
  run plane_color(c, 2)

  @overlay for "c plane"
  button "Fill" with shortcut f
  on refresh:
    erase
    use red for fill
    draw filled circle at c with radius 5 pixels
  on button "Fill":
    run fill_plane(2)

  @tool "Monodromy" for "c plane" with shortcut m
  path : List of ℂ ≔ []
  button "Compute" enabled if length(path) ≥ 3
  button "Clear" enabled if length(path) > 0
  on refresh:
    run draw_path
  on click:
    run add_corner(click)
    run draw_path
  on button "Clear":
    path ⟵ []
    erase
  on button "Compute":
    run run_monodromy(2)

  # The monodromy as boxes: critical point n's row is its umbrella (0. is
  # the whole height, 0.0 the top half, 0.1 the bottom half, ...), and its
  # column the umbrella of its image (past 1 for images under 1., 10., ...);
  # each box, the product of the two, is colored by depth, the deepest on
  # top. The identity is the diagonal.
  @viewer "Permutation" over (u, v)
  setup:
    center: (0.5, 0.5)
    pixel size: 1 / 512
  color ⟵ white
  if labelled ≥ 0 and table_size(images) > 0 and v > 0 and v ≤ 1 and u ≥ 0:
    r ≔ 1 - v
    palette ≔ [yellow, rgb(0.5, 0.72, 0.05), green, rgb(0, 0.5, 0.5), blue, rgb(0.7, 0.1, 0.4), rgb(1, 0.5, 0), rgb(0.5, 0.3, 0.9), rgb(0.2, 0.8, 0.8), rgb(0.6, 0.6, 0.6), rgb(0.9, 0.2, 0.2)]
    j ≔ labelled
    hit ≔ false
    while j ≥ 0 and not hit up to 64 times:
      d ≔ floor(r 2^j)
      (whole, digits) ≔ images @ (2^j + d)
      if whole ≥ 0:
        left ≔ whole + digits / 2^j
        if u ≥ left and u < left + 1 / 2^j:
          color ⟵ palette @ (mod(j, length(palette)) + 1)
          hit ⟵ true
      j ⟵ j - 1
metadata:
  title: Hénon monodromy
  description: |-
    The monodromy of the Hénon map H(x, y) = (x² + c - a y, x) around a loop in the horseshoe locus, after the SaddleDrop program: following the loop moves the points of the Julia set around, an automorphism of the 2-shift, seen through the critical points of the Green's function on the unstable manifold of H's saddle fixed point, labelled by their itineraries (0., 0.0, 0.1, 0.00, ...).

    On the a or c plane, “Fill” (f, in the Tools menu) labels the critical points at the real point in view nearest that plane's parameter (it must be a real horseshoe) and follows 0., 0.0 and 0.1 across the plane, showing the horseshoe locus where they all escape. The “Monodromy” tool (m) takes a loop, clicked corner by corner from a real horseshoe on the real axis, and “Compute” follows every critical point to “Depth” around it: “Result” says which moved, “Table” lists each one's image, and the “Permutation” viewer draws it.
  preview-commands: |
    set parameter c to -3.5
    set parameter a to 0.4
    select viewer "a plane"
    resize viewer to 480x240
    set viewer center to 0.5491666 + 0.0058827i
    set viewer pixel size to 0.000906
    press button "Fill"
    select tool "Monodromy"
    click at 0.40
    click at 0.47 + 0.035i
    click at 0.55 + 0.03i
    click at 0.565
    click at 0.55 - 0.03i
    click at 0.47 - 0.035i
    press button "Compute"
    capture viewer "a plane" as preview
  preview: |
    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
    AAAAAElFTkSuQmCC
