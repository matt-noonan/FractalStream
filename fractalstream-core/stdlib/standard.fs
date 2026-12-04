# FractalStream's standard library.
#
# These definitions are part of every project, as if they were in its
# @common stanza: each viewer and tool gets the ones it uses. A project
# can define any of these names for itself, and then its own definition is
# the one it gets, wherever it defines it. The definitions here always use
# each other, never a project's definitions of the same names.
#
# Definitions here are functions, either `f(x) := ...` on one line, or
# `function f(x):` with a body, or blocks of code, `define f(&x, y):`, for
# `run`. A block of code uses no variable of the code that runs it by its
# name: only its parameters (an `&` one is the caller's variable itself),
# its own variables, the definitions here, and built-in values. As in a
# script, a definition can only use the ones before it, and a function
# with a body can't be called from a one-line function, or from a
# configuration value.
#
# Be cautious about changing what a definition here does: projects that
# already use it would change too. Adding new definitions is safe. Never
# turn a `f(x) := ...` function into a function with a body, which would
# break every project that calls it inside an expression. (The other way
# around is safe.)
#
# (Names starting with `internal_` stand for values a script can't name,
# such as how the viewer shows its points. They're only for this file.)

# ---------------------------------------------------------------------------
# Other names for built-in functions

asin(x) := arcsin(x)
acos(x) := arccos(x)
atan(x) := arctan(x)
asinh(x) := arcsinh(x)
acosh(x) := arccosh(x)
atanh(x) := arctanh(x)

Re(z) := re(z)
Im(z) := im(z)
Arg(z) := arg(z)
Conj(z) := conj(z)
bar(z) := conj(z)
Bar(z) := conj(z)

ceil(x) := ceiling(x)

# ---------------------------------------------------------------------------
# Colors

# A color from its red, green, and blue components, each from 0 to 255.
rgb255(r, g, b) := rgb(r / 255, g / 255, b / 255)

# A darker or lighter shade of a color.
dark(c) := blend(0.333, c, black)
light(c) := blend(0.333, c, white)

# Back and forth between two colors: c1 at whole numbers, c2 halfway
# between them.
cycle_at(s, c1, c2) := blend((if s < 0.5 then 2 s else 2 - 2 s), c1, c2)
cycle(t, c1, c2) := cycle_at(mod(t, 1.0), c1, c2)

# A color wheel through eight colors: c1 at whole numbers, blending into c2
# at 1/8, c3 at 2/8, and so on, then back to c1. Its helpers take u from
# 0 to 1, and the part of the wheel from lo to lo + 1/4 or 1/8.
wheel2_at(u, lo, c1, c2, c3) := if u < lo + 0.125 then blend(8 (u - lo), c1, c2) else blend(8 (u - (lo + 0.125)), c2, c3)
wheel4_at(u, lo, c1, c2, c3, c4, c5) := if u < lo + 0.25 then wheel2_at(u, lo, c1, c2, c3) else wheel2_at(u, lo + 0.25, c3, c4, c5)
wheel8_at(u, c1, c2, c3, c4, c5, c6, c7, c8) := if u < 0.5 then wheel4_at(u, 0.0, c1, c2, c3, c4, c5) else wheel4_at(u, 0.5, c5, c6, c7, c8, c1)
wheel8(t, c1, c2, c3, c4, c5, c6, c7, c8) := wheel8_at(mod(t, 1.0), c1, c2, c3, c4, c5, c6, c7, c8)

# Color wheels, each with period 1.
rainbow(t) := wheel8(t, red, orange, yellow, green, rgb255(0, 128, 128), blue, purple, violet)

# Sampled from 8 points in the Arenberg phase wheel
# (https://eprovst.github.io/DomainColoring.jl/stable/arenberg/#The-Arenberg-Phase-Wheel)
# and converted to sRGB using D50 at 2 degrees
arenberg(t) := wheel8(t, rgb255(255, 80, 81), rgb255(255, 174, 0), rgb255(152, 190, 0), rgb255(0, 183, 74), rgb255(0, 237, 232), rgb255(0, 172, 255), rgb255(184, 161, 255), rgb255(255, 134, 226))

# Cyclic color maps from https://s-ink.org/scientific-colour-maps
romao(t) := wheel8(t, rgb255(201, 218, 169), rgb255(196, 163, 72), rgb255(164, 103, 43), rgb255(137, 64, 53), rgb255(116, 57, 88), rgb255(93, 84, 140), rgb255(81, 135, 185), rgb255(136, 197, 201))
bamo(t) := wheel8(t, rgb255(208, 200, 189), rgb255(212, 162, 196), rgb255(178, 110, 160), rgb255(118, 59, 102), rgb255(78, 45, 63), rgb255(79, 69, 59), rgb255(105, 110, 75), rgb255(177, 186, 150))
broco(t) := wheel8(t, rgb255(201, 203, 179), rgb255(139, 162, 190), rgb255(89, 115, 155), rgb255(57, 65, 100), rgb255(57, 46, 55), rgb255(69, 63, 41), rgb255(109, 105, 60), rgb255(166, 165, 118))
corko(t) := wheel8(t, rgb255(165, 196, 173), rgb255(134, 157, 185), rgb255(86, 111, 148), rgb255(64, 68, 93), rgb255(64, 62, 57), rgb255(69, 79, 43), rgb255(79, 115, 58), rgb255(117, 164, 111))
viko(t) := wheel8(t, rgb255(210, 179, 161), rgb255(119, 157, 187), rgb255(61, 104, 151), rgb255(60, 53, 103), rgb255(80, 25, 59), rgb255(105, 24, 34), rgb255(150, 62, 35), rgb255(203, 135, 99))

# Gradients there and back again, through five colors: c1 .. c5 .. c2
ice(t) := wheel8(t, rgb255(30, 203, 255), rgb255(95, 216, 251), rgb255(137, 227, 249), rgb255(173, 239, 249), rgb255(207, 249, 252), rgb255(173, 239, 249), rgb255(137, 227, 249), rgb255(95, 216, 251))
fire(t) := wheel8(t, rgb255(255, 61, 61), rgb255(255, 123, 57), rgb255(255, 171, 71), rgb255(255, 212, 103), rgb255(255, 250, 148), rgb255(255, 212, 103), rgb255(255, 171, 71), rgb255(255, 123, 57))
wheat(t) := wheel8(t, rgb255(0, 179, 255), rgb255(102, 175, 229), rgb255(138, 172, 203), rgb255(243, 215, 164), rgb255(237, 242, 0), rgb255(243, 215, 164), rgb255(138, 172, 203), rgb255(102, 175, 229))
rose(t) := wheel8(t, rgb255(255, 0, 153), rgb255(255, 88, 98), rgb255(247, 146, 65), rgb255(213, 191, 77), rgb255(179, 226, 131), rgb255(213, 191, 77), rgb255(247, 146, 65), rgb255(255, 88, 98))
forest(t) := wheel8(t, rgb255(12, 73, 0), rgb255(66, 87, 18), rgb255(103, 100, 44), rgb255(134, 114, 74), rgb255(159, 131, 107), rgb255(134, 114, 74), rgb255(103, 100, 44), rgb255(66, 87, 18))
ocean(t) := wheel8(t, rgb255(10, 0, 73), rgb255(0, 52, 106), rgb255(4, 94, 125), rgb255(84, 135, 140), rgb255(152, 173, 167), rgb255(84, 135, 140), rgb255(4, 94, 125), rgb255(0, 52, 106))
winter(t) := wheel8(t, rgb255(247, 250, 255), rgb255(195, 203, 223), rgb255(148, 157, 192), rgb255(107, 113, 160), rgb255(70, 70, 128), rgb255(107, 113, 160), rgb255(148, 157, 192), rgb255(195, 203, 223))
spring(t) := wheel8(t, rgb255(103, 223, 130), rgb255(136, 207, 87), rgb255(164, 188, 49), rgb255(189, 167, 14), rgb255(211, 142, 8), rgb255(189, 167, 14), rgb255(164, 188, 49), rgb255(136, 207, 87))
summer(t) := wheel8(t, rgb255(48, 92, 206), rgb255(0, 135, 180), rgb255(0, 161, 177), rgb255(0, 193, 149), rgb255(35, 227, 0), rgb255(0, 193, 149), rgb255(0, 161, 177), rgb255(0, 135, 180))
fall(t) := wheel8(t, rgb255(128, 55, 3), rgb255(158, 99, 26), rgb255(186, 143, 55), rgb255(212, 189, 90), rgb255(235, 236, 131), rgb255(212, 189, 90), rgb255(186, 143, 55), rgb255(158, 99, 26))

# ---------------------------------------------------------------------------
# The view

# In the hyperbolic plane, the screen-to-model map is (a s + b)/(c s + d),
# of determinant 1, and it stretches a pixel at the screen point s that
# shows p by |a - c p|².
mobius_stretch(a, c, p) := |a - c p|^2
hyperbolic_stretch_at(p) := mobius_stretch(internal_view_a_re + internal_view_a_im i, internal_view_c_re + internal_view_c_im i, p)

# How much the view stretches a screen pixel at the point p: not at all on
# the plane; on the sphere, by the stereographic projection at p (for a
# pixel facing the viewer: near the globe's rim, pixels are longer one
# way).
view_stretch_at(p) := if internal_view_kind = 2 then hyperbolic_stretch_at(p) else if internal_view_kind = 1 then (1 + |p|^2) / 2 else 1.0

# The width, in the model, of a screen pixel at the point p, so that a tool
# can size a marker at p to look the same anywhere in the view.
pixel_size_at(p) := internal_view_pixel_size view_stretch_at(p)

# ---------------------------------------------------------------------------
# Iterating a function

# f applied N times, starting from x: compose(f, 3, x) is f(f(f(x))).
function compose(f, N, x):
  repeat N times:
    x <- f(x)
  compose <- x

# ---------------------------------------------------------------------------
# Newton's method

function full_newton_root(f, x0, N, stop):
  # (a copy that's at least real, so that an integer start works too)
  x := x0 + 0.0
  repeat up to N times:
    y := f(x)
    x <- x - y / (ⅆy/ⅆx)
  until stop(x, previous x)
  full_newton_root <- not stuck, x

function newton_root(f, x):
  newton_root <- full_newton_root(f, x, max_iters, (x,y) -> x = y)

# Newton's method with each step at most `cap` long, so that it settles on
# a root near where it started rather than jumping to another.
function capped_newton_root(f, x0, cap, N, stop):
  x := x0 + 0.0
  repeat up to N times:
    y := f(x)
    step := y / (ⅆy/ⅆx)
    if |step| > cap:
      step <- step cap / |step|
    x <- x - step
  until stop(x, previous x)
  capped_newton_root <- not stuck, x

# ---------------------------------------------------------------------------
# Schwarzian derivative

function S(f, x0):
  # (at least real, so that it can be differentiated by)
  x := x0 + 0.0
  y := f(x)
  S <- diff(y, x, 3) / diff(y, x) - (3/2) (diff(y, x, 2) / diff(y, x))^2

# ---------------------------------------------------------------------------
# Differential equations

# One step of length h of the fourth-order Runge-Kutta method for
# ds/dt = f(s): the state s a number or a tuple of numbers (nested too),
# and f(s) one of the same shape. A tuple is spread over f's parameters
# when it has one for each part, so f can be `f(x, y) := ...`.
function rk4(f, s, h):
  k1 := f(s)
  k2 := f(s + h k1 / 2)
  k3 := f(s + h k2 / 2)
  k4 := f(s + h k3)
  rk4 <- s + h (k1 + 2 k2 + 2 k3 + k4) / 6

# ---------------------------------------------------------------------------
# min / max / clamp

min(x, y) := if x < y then x else y

max(x, y) := if x > y then x else y

clamp(x, lo, hi) := if x < lo then lo else if x > hi then hi else x

# ---------------------------------------------------------------------------
# Floyd's tortoise and hare algorithm

function find_cycle(f, z, warmup, max_period, same, χ):

  find_cycle <- false, 0, 0

  iterate z -> f(z) while χ(z) up to warmup times

  if χ(z):
    tortoise := f(z)
    hare := f(tortoise)

    # The tortoise and the hare meet after a multiple of the period that
    # is at least the steps before the cycle starts: so a cycle whose
    # period and lead-in (after the warmup) both fit in max_period steps
    # is found, and the two loops after this one need no more steps.
    while χ(tortoise) and χ(hare) and not same(tortoise, hare) up to max_period times:
      tortoise <- f(tortoise)
      hare <- f(f(hare))

    # (only if they met: if the loop ran out of steps first, there's no
    # cycle to find)
    if χ(tortoise) and χ(hare) and same(tortoise, hare):
      # where the cycle starts
      tortoise <- z
      while not same(tortoise, hare) up to max_period times:
        tortoise <- f(tortoise)
        hare <- f(hare)

      # its period
      λ := 1
      hare <- f(tortoise)
      while not same(tortoise, hare) up to max_period times:
        hare, λ <- f(hare), λ + 1

      if same(tortoise, hare):
        find_cycle <- true, hare, λ

# How many steps z takes to reach a cycle of f, and the cycle's period:
# (found, preperiod, period), found if both fit in max_steps.
function preperiod_and_period(f, z, max_steps, same):
  preperiod_and_period <- false, 0, 0
  (found, w, period) := find_cycle(f, z, 0, max_steps, same, x -> true)
  if found:
    x := z
    μ := 0
    while not same(x, w) up to max_steps times:
      x, μ <- f(x), μ + 1
    preperiod_and_period <- true, μ, period

# The period of the cycle z is on: the least n ≤ N with fⁿ(z) = z (up to
# the vanishing radius), or 0 if there's none.
function cycle_period(f, z, N):
  w := z
  repeat up to N times:
    w <- f(w)
  until w = z
  cycle_period <- if stuck then 0 else iterations

# ---------------------------------------------------------------------------
# External rays

# The external ray at the angle p / q, for a map of degree d whose k-th
# iterate is F(w, k) (near ∞, F(w, k) ≈ w^(d^k)): its points from radius R
# in, by Newton's method, per_level points to each level set. The point on level
# set k solves F(w, k) = R^(d^(1 - j/per_level)) e^(2πi d^k p / q), j = 1 .. per_level,
# each from the last, with full_newton_root's N and same. It stops when
# done(w, last, k) holds for a new point w (the last one before it), or
# when Newton's method fails: (done, points).
#
# For the dynamical plane of f, F(w, k) is compose(f, k, w); for the
# parameter plane of z² + c, it's the orbit of c itself, f_c^k(c).
function full_external_ray(F, p, q, d, R, per_level, N, same, done):
  z := R e^(2 π i p / q)
  points := [z]
  angle := p
  k := 0
  finished := false
  ok := true
  while ok and not finished:
    k <- k + 1
    angle <- mod(d angle, q)
    j := 0
    while ok and not finished up to per_level times:
      j <- j + 1
      target := exp(2 π i angle / q) R^(d^(1 - j / per_level))
      (found, w) := full_newton_root(u -> F(u, k) - target, z, N, same)
      if found:
        finished <- done(w, z, k)
        z <- w
        points <- append(points, z)
      else:
        ok <- false
  full_external_ray <- finished, points

# The same, from radius 100, 10 points to a level set, until a step is
# shorter than `error`: just its points.
function external_ray(F, p, q, d, error):
  (_, points) := full_external_ray(F, p, q, d, 100.0, 10, 100, (a, b) -> |a - b| < error / 100, (w, last, k) -> |w - last| < error)
  external_ray <- points

# ---------------------------------------------------------------------------
# Integrals, residue, winding number

function riemann_sum(γ, f, N):
  riemann_sum <- 0
  t, dt := 0, 1/N
  γt, next_γt := γ(0), γ(dt)
  repeat N times:
    riemann_sum <- riemann_sum + f(γt) (next_γt - γt)
    t <- t + dt
    γt, next_γt <- next_γt, γ(t)

function residue(f, z, r, N):
  residue <- riemann_sum(t -> z + r e^{2 π i t}, f, N) / (2 π i)

function winding_number(γ, z0, N):
  winding_number <- round (im riemann_sum(γ, z -> 1 / (z - z0), N) / (2 π))

# The winding number about z0 of the closed polygon through a list of
# points (the last joined back to the first), counterclockwise: the
# angles its sides turn through, as seen from z0, added up.
function polygon_winding_number(points, z0):
  angle := 0.0
  last := points @ -1
  for each p in points:
    angle <- angle + arg((p - z0) / (last - z0))
    last <- p
  polygon_winding_number <- round(angle / (2 π))

# ---------------------------------------------------------------------------
# Choosing among values

# A list in the opposite order.
function reverse(xs):
  out := []
  for each x in xs:
    out <- prepend(out, x)
  reverse <- out

# A list without its first n items (all of it if n is 0 or less, and
# none of it if n is its length or more): drop(1, xs) is all but the
# first.
function drop(n, xs):
  out := []
  k := 0
  for each x in xs:
    k <- k + 1
    if k > n:
      out <- append(out, x)
  drop <- out

# The item of a list nearest w (the first of those, if there's a tie):
# say, the branch of an inverse that continues a path.
function closest(points, w):
  closest <- points @ 1
  for each p in points:
    if |p - w| < |closest - w|:
      closest <- p

# A path's preimage, by continuation: from `start` (a preimage of the
# path's first point), each point the one of preimages(w) nearest the
# point before it.
function lift_path(path, preimages, start):
  lift_path <- [start]
  last := start
  for each w in drop(1, path):
    last <- closest(preimages(w), last)
    lift_path <- append(lift_path, last)

# ---------------------------------------------------------------------------
# A priority queue

# A binary heap, the smallest first: the first `size` cells of the table
# `heap`, each an entry, ordered by key(entry) (a real number). Push an
# entry with `run heap_push(queue, n, entry, key)`, and take the one with
# the smallest key off with `run heap_pop(queue, n, top, key)`, which sets
# `top` to it. The table has to be big enough for every entry at once: a
# push past its end is an index error. (A largest-first heap is the same,
# with the key negated.)
define heap_push(&heap, &size, entry, key):
  k := key(entry)
  size <- size + 1
  slot := size
  moving := true
  while moving:
    if slot = 1:
      moving <- false
    else:
      parent := heap @ (slot // 2)
      if key(parent) <= k:
        moving <- false
      else:
        heap @ slot <- parent
        slot <- slot // 2
  heap @ slot <- entry

define heap_pop(&heap, &size, &top, key):
  top <- heap @ 1
  last := heap @ size
  k := key(last)
  size <- size - 1
  slot := 1
  moving := size >= 1
  while moving:
    child := 2 slot
    if child > size:
      moving <- false
    else:
      ck := key(heap @ child)
      if child + 1 <= size:
        rk := key(heap @ (child + 1))
        if rk < ck:
          child <- child + 1
          ck <- rk
      if ck < k:
        heap @ slot <- heap @ child
        slot <- child
      else:
        moving <- false
  if size >= 1:
    heap @ slot <- last

# ---------------------------------------------------------------------------
# Elliptic functions

# The Jacobi theta functions θ1 .. θ4 of z, with the nome q = e^{iπτ}
# (Im τ > 0), as DLMF §20 has them: θ1(z + π) = -θ1(z), and so on. Each
# sums its series until the terms can't change the sum any more, bounding
# each term by its size with the trigonometric factor's largest possible
# value (so that a term that happens to vanish, at z = π/3 say, doesn't
# stop the sum early). They converge fastest for Im τ large and Im z
# small: `wp` and the others below reduce their lattice and their point
# first, so that they do.
function theta1(z, τ):
  theta1 <- 0
  n, sign, bound := 0, 1, 1.0
  repeat up to 60 times:
    a := e^{π i τ (n + 1/2)^2}
    theta1 <- theta1 + sign a sin((2 n + 1) z)
    bound <- |a| e^{(2 n + 1) |im z|}
    n, sign <- n + 1, -sign
  until bound < 10^(-17) (1 + |theta1|)
  theta1 <- 2 theta1

function theta2(z, τ):
  theta2 <- 0
  n, bound := 0, 1.0
  repeat up to 60 times:
    a := e^{π i τ (n + 1/2)^2}
    theta2 <- theta2 + a cos((2 n + 1) z)
    bound <- |a| e^{(2 n + 1) |im z|}
    n <- n + 1
  until bound < 10^(-17) (1 + |theta2|)
  theta2 <- 2 theta2

function theta3(z, τ):
  theta3 <- 1
  n, bound := 1, 1.0
  repeat up to 60 times:
    a := e^{π i τ n^2}
    theta3 <- theta3 + 2 a cos(2 n z)
    bound <- 2 |a| e^{2 n |im z|}
    n <- n + 1
  until bound < 10^(-17) |theta3|
  theta3 <- theta3

function theta4(z, τ):
  theta4 <- 1
  n, sign, bound := 1, -1, 1.0
  repeat up to 60 times:
    a := e^{π i τ n^2}
    theta4 <- theta4 + 2 sign a cos(2 n z)
    bound <- 2 |a| e^{2 n |im z|}
    n, sign <- n + 1, -sign
  until bound < 10^(-17) |theta4|
  theta4 <- theta4

# A reduced basis (a, b) of the lattice ω1 ℤ + ω2 ℤ: τ = b / a has
# Im τ > 0, |re τ| ≤ 1/2 and |τ| ≥ 1, so that Im τ ≥ √3/2 (Gauss's
# reduction).
function lattice_basis(ω1, ω2):
  a := ω1
  b := if im(ω2 / ω1) < 0 then -ω2 else ω2
  repeat up to 100 times:
    b <- b - round(re(b / a)) * a
    if |b| < |a|:
      a, b <- b, -a
  until |b| >= |a| and |re(b / a)| <= 0.5
  lattice_basis <- a, b

# The point of the centered parallelogram of the reduced basis (a, b) that
# z is equal to, modulo the lattice.
lattice_reduce_by(z, a, b, n) := z - n * b - round(re(z / a - n * b / a)) * a
lattice_reduce(z, a, b) := lattice_reduce_by(z, a, b, round(im(z / a) / im(b / a)))

# The Weierstrass ℘ function of the lattice ω1 ℤ + ω2 ℤ, and its
# derivative, from theta functions (DLMF §23.6) on a reduced basis.
function wp(z, ω1, ω2):
  (a, b) := lattice_basis(ω1, ω2)
  τ := b / a
  v := π lattice_reduce(z, a, b) / a
  t3, t4 := theta3(0, τ), theta4(0, τ)
  wp <- (π / a)^2 * ((t3^4 + t4^4) / 3 + (t3 * t4 * theta2(v, τ) / theta1(v, τ))^2)

function wp_prime(z, ω1, ω2):
  (a, b) := lattice_basis(ω1, ω2)
  τ := b / a
  v := π lattice_reduce(z, a, b) / a
  t2, t3, t4 := theta2(0, τ), theta3(0, τ), theta4(0, τ)
  wp_prime <- -2 * (π / a)^3 * (t2 t3 t4)^2 * theta2(v, τ) * theta3(v, τ) * theta4(v, τ) / theta1(v, τ)^3

# ℘, the same as wp (so ℘'(z, ω1, ω2), its derivative in z, is the same
# as wp_prime: see "Derivatives" in LANGUAGE.md).
function ℘(z, ω1, ω2):
  ℘ <- wp(z, ω1, ω2)

# The invariants of the lattice ω1 ℤ + ω2 ℤ: ℘'² = 4℘³ - g2 ℘ - g3.
function g2(ω1, ω2):
  (a, b) := lattice_basis(ω1, ω2)
  τ := b / a
  t2, t3, t4 := theta2(0, τ), theta3(0, τ), theta4(0, τ)
  g2 <- (2/3) * (π / a)^4 * (t2^8 + t3^8 + t4^8)

function g3(ω1, ω2):
  (a, b) := lattice_basis(ω1, ω2)
  τ := b / a
  t2, t3, t4 := theta2(0, τ), theta3(0, τ), theta4(0, τ)
  g3 <- (4/27) * (π / a)^6 * (t2^4 + t3^4) * (t3^4 + t4^4) * (t4^4 - t2^4)

# Klein's j-invariant of τ (Im τ > 0), with j(i) = 1728.
function klein_j(τ):
  G2, G3 := g2(1, τ), g3(1, τ)
  klein_j <- 1728 * G2^3 / (G2^3 - 27 * G3^2)

# ---------------------------------------------------------------------------
# Coloring the plane

domain_color(z) ≔ hsl((arg(z) / (2 π)) + 1/3, 1, |z|² / (1 + |z|²))
