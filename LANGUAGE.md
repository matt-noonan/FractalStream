# FractalStream scripting language

FractalStream accepts both *expressions* and *scripts* in different
parts of the program. *Expressions* represent values of various types,
while *scripts* represent code that FractalStream should execute
step-by-step. For example, `z² + C` is an expression, but

```
z ⭠ z² + C
```

is a very simple script that tells FractalStream to update the value of
`z` to `z² + C`.

## Expressions

### Arithmetic expressions

The usual arithmetic operators `+`, `-`, `*` (multiplication, also written `×`), `/`, and `^` (exponentiation) are available for real and complex types. With the exception of
`/`, these are also available for integer types. For integer division,
use `//` instead.

`mod(a, b)`, for integers or reals, is the remainder of dividing `a` by
`b`: the number `r` with `a = b k + r` for a whole number `k`, and
`0 ≤ r < |b|`. It's never negative, whatever the signs of `a` and `b`:
`mod(-7, 3)` is 2, `mod(7, -3)` is 1, and `mod(-0.5, 1)` is 0.5. For
integers, `a // b` is that `k`, so `a = b (a // b) + mod(a, b)`:
`-7 // 3` is -3, and `7 // -3` is -2. Dividing by 0 gives 0, both ways:
`mod(a, 0)` and `a // 0` are 0. Integers wrap: the smallest integer,
divided by -1, is itself.

`round(x)` is the whole number nearest `x`, and a half rounds away from
zero: `round(2.5)` is 3, `round(-2.5)` is -3, and `round(2.4)` is 2.
`floor(x)` rounds down and `ceiling(x)` (or `ceil(x)`) rounds up.

A power of integers is an integer (`2^10` is 1024), except that a negative
power is a fraction, so it's a real number: `10^(-2)` is 0.01, and
`3.5 * 10^(-2)` is 0.035. That's decided by the exponent as it's written:
a negative constant, like `-2` or `1 - 3`, makes the power real. With a
variable exponent, like `2^k`, the power is an integer, unless it's used
as a real number (`x : R := 2^k`, or `2^k / 3`), where it's computed as a
real power. If `k` turns out to be negative where the power has to stay
an integer, it's rounded toward zero: 0, except that `1^k` is 1 and
`(-1)^k` is 1 or -1.

Numbers aren't written in scientific notation: `e` is Euler's number, so
`2e` means 2·e. Something like `3.5e-2`, which could be read either way, is
an error that suggests how to write what you meant: `0.035` (or
`3.5 * 10^(-2)`), or `3.5 e - 2` with spaces to multiply by e.

### Arithmetic on tuples

Tuples of numbers, like a pair of reals `(x, y)` or a state
`(α, β, pα, pβ)`, add, subtract, and scale part by part, as vectors:

| Expression | Value |
| --- | --- |
| `v + w`, `v - w` | the sums or differences of the parts in the same places (`v` and `w` the same shape) |
| `-v` | each part negated |
| `h v`, `v h` | each part times the number `h` |
| `v / h` | each part divided by the number `h` |
| `\|v\|` | the length, √(\|v₁\|² + \|v₂\|² + …), as for `escapes` |

So `(1, 2) + (3, 4.5)` is `(4, 6.5)`, `2 (1, i)` is `(2, 2i)`, and
`|(3, 4)|` is 5. Each part's type is as for numbers: `(1, 2) / 2` is
`(0.5, 1.0)`. Nested tuples work the same way, part by part:
`((1, 2), 3) + ((1, 1), 1)` is `((2, 3), 4)`. A Runge-Kutta step for a
system of any size is then written as for one equation:
`s + h (k1 + 2 k2 + 2 k3 + k4) / 6`.

A tuple converts to a tuple of the same shape part by part, as numbers
do: a `Z x Z` value can be given where a `R x C` is wanted. The branches
of an `if` that are tuples join part by part, too:
`if c then (1, 0) else (0, 1.5)` is a `Z x R`.

There's no product of two tuples (`v w` is an error), no tuple plus a
number, and no division by a tuple. A tuple with anything but numbers in
it (a color, a truth value, a point of ℙ¹) has no arithmetic.


### Comparisons

Values can be compared for equality with `=` (alternate spelling: `==`),
and for inequality with `!=` (alternate spellings `=/=` or `≠`). Real
and integer values can be compared with `<`, `>`, `<=` (alternate spelling
`≤`), and `>=` (alternate spelling `≥`).

Real and complex numbers are equal by `=` when they're within
`vanishing_radius` of each other. Tuples of numbers, like a pair of reals
`(x, y)`, are equal when the distance between them is within
`vanishing_radius`: `(x, y) = (u, v)` when √((x − u)² + (y − v)²) is.
Likewise, a tuple of numbers `escapes` or `vanishes` by its length, as a
point of the plane (or of space, for a longer tuple): `(x, y) escapes`
when √(x² + y²) is more than `escape_radius`.

### Boolean operations

The boolean operators `and`, `or`, and `not` can be used. `not` applies
to what follows it directly, so `not p and q` means `(not p) and q`.
`and`s can be chained (`p and q and r`), and so can `or`s, but mixing
them needs parentheses to say which goes first: `(p and q) or r`, or
`p and (q or r)`. Without them, `p and q or r` is an error.

`and` and `or` only evaluate their right side when the left side doesn't
already decide the answer: in `p and q`, `q` is evaluated only if `p` is
true, and in `p or q`, only if `p` is false. So the right side can rely on
the left one, as in `length(xs) > 5 and xs @ 6 = 0`, which doesn't index
`xs` out of range when it's too short.

### Constants

FractalStream knows about the real constants `pi` and `e` (also spelled
`π` and `𝑒`), the imaginary unit `i` (also spelled `𝑖`), and
the boolean constants `true` and `false`. Numeric constants are
assumed to be integers if they don't include a decimal point, or
real numbers otherwise.

### Parentheses

Either `(`/`)` or `{`/`}` can be used to parenthesize subexpressions,
as in `𝑒^{π 𝑖 t}`. (Square brackets make lists, `[1, 2, 3]`, and points
of ℙ¹, `[a : b]`.)

### Functions

FractalStream knows a number of different functions.

Functions that can be used on both real and complex values are
`exp`, `log`, `sqrt`, `cos`, `sin`, `tan`, `tanh`, `cosh`, `sinh`, and `tanh`.

Functions that can be used only on real values are
`arccos`, `arcsin`, `arctan`, `arccosh`, `arcsinh`, and `arctanh`. Each of
these can also be spelled in its abbreviated form (e.g. `arccos` -> `acos`)

Functions that can be used only on complex values are
`re`, `im`, `arg`, and `conj`. These can also be spelled in capitalized form
(e.g. `re` -> `Re`), and `conj` as `bar` or `Bar`. (The other spellings are
in the standard library: see "The standard library".)

### Derivatives

`diff(expr, x)` is the derivative of `expr` with respect to the real or
complex variable `x`. For example, `diff(z^3 - 1, z)` is `3 z^2`.
Derivatives are worked out symbolically, so they are exact.

`diff` follows the variables `expr` uses back through the statements that
worked them out, loops and all, to `x`. So the derivative of an orbit
with respect to its starting point, or to the parameter, needs no
bookkeeping:

```
w := z
iterate w -> w^2 + C until w escapes
distance := |w| log |w| / |diff(w, z)|
```

Behind the scenes, each variable a `diff` needs gets a companion holding
its derivative, updated alongside it. `diff(expr, x, 2)` is the second
derivative (the same as `diff(diff(expr, x), x)`), and so on.

- The derivative is taken wherever it exists. An `if` isn't
  differentiated: the derivative is that of the branch taken. In the same
  way, `round`, `floor`, `ceiling` and `//`, which only jump, have
  derivative 0, as does an integer worked out from `x`; `mod` has the
  derivative of its definition, `a mod b = a - |b| floor(a / |b|)`; and
  `|x|` has derivative 0 at 0. Newton's method won't move on a function
  that's flat like this, so keep that in mind.
- `x` mustn't change between when a variable is worked out and the
  `diff`, or the derivative would be with respect to an older `x`; that's
  an error. In particular, to differentiate a loop's result with respect
  to where it started, work from a copy (`w := z` above), not from `z`.
- An item of a list or table can't be followed: that's an error.

A tuple of numbers is differentiated part by part: `diff((t, t^2), t)`
is `(1, 2 t)`, `f'(t)` of a function that gives a tuple is a tuple, and a
variable holding a tuple is followed like any other. With a call that
spreads a tuple over a function's parameters (and arithmetic on tuples),
the derivative of a vector field at `s` in the direction `v` is one line,
at `ε = 0`:

```
along(s, v, ε) := diff(flow(s + ε v), ε)
```

With respect to a complex variable `z = x + y i`, `diff` is the
*Wirtinger derivative* ∂ = ½(∂/∂x − i ∂/∂y). Where `expr` is holomorphic,
that's the usual complex derivative, so `diff(z^3 - 1, z)` is still
`3 z^2`; but it's defined for the rest too, like `|z|`, `re`, `im`,
`conj` and `arg`: `diff(|z|^2, z)` is `conj(z)`, and `diff(conj(z), z)`
is 0. `diff_bar(expr, z)` is the other one, ∂̄ = ½(∂/∂x + i ∂/∂y): 0
exactly where `expr` is holomorphic, and `diff_bar(|z|^2, z)` is `z`.
Together they're the whole derivative of a map of the plane: its
Jacobian determinant is `|diff(w, z)|^2 - |diff_bar(w, z)|^2`. (Newton's
method uses the complex derivative, so it only makes sense where the
function is holomorphic.) `diff_bar(expr, z, 2)` is the second, and so on.

`partial(expr, x)` is the derivative of `expr` alone, with every other
variable a constant: `partial(z^2 + c, c)` is `1`, whatever `z` was worked
out from. It takes an order too: `partial(expr, x, 2)`.

Both can be written as fractions, as on paper: `ⅆw/ⅆz` is `diff(w, z)`
(with `ⅆ`, Unicode's differential d), and `∂w/∂z` is `partial(w, z)`. The top is a name,
a function applied (`∂f(z)/∂z`), or an expression in parentheses
(`∂(z^2 + c)/∂c`); the bottom is one or more variables, each with its
own sign. With orders, `ⅆ²w/ⅆz²` is the second derivative, and with
several variables, `∂²f/∂x∂y` and `∂³f/∂x∂y²` are mixed partial
derivatives (`partial(partial(f, y, 2), x)` for the last). The orders on
the bottom must add up to the order on top. A derivative written this way
can't be raised to a power without parentheses: `(ⅆw/ⅆz)^2` is its
square, and `ⅆw/ⅆz^2` is an error that says so (a superscript on the
bottom is always an order). In the editor, `\d` and a space types `ⅆ`,
and `\partial` types `∂`.

### The Riemann sphere: Ĉ and ℙ¹

Complex numbers can't be ∞, so a script whose dynamics pass through ∞ has
to work around it, with two charts or a flag that says "this is ∞". The
types `Ĉ` and `ℙ¹` are points of the Riemann sphere, ∞ included.

A point of **`Ĉ`** (the extended complex numbers; also spelled `ℂ̂`, or
`Cinf`) is a complex number or `∞` (also spelled `infinity`). A complex
number is one wherever a `Ĉ` is needed. `Ĉ` has arithmetic (`+`, `-`,
`*`, `/`, and powers by a whole number written as a number, like `w^2` or
`w^(-1)`), so a rational map is written as usual, and is right at ∞:

```
w : Ĉ := ∞
w <- (w^2 - c) / (w^2 - 1)      # w is now 1
```

Behind the scenes, a point is a pair of complex numbers, its homogeneous
coordinates `[a : b]` (the complex number `a / b`, or ∞ when `b` is 0).
Each expression is worked out in homogeneous coordinates as a whole, the
way you'd write it out by hand: with `w = [a : b]`, Newton's method
`w - (w^3 - 1) / (3 w^2)` is `[2 a^3 + b^3 : 3 a^2 b]`, which is ∞ at ∞,
where working out each operation in turn would meet ∞ / ∞. This is within
one expression: a variable holds the point an expression worked out to,
so splitting `(w^2 - c) / (w^2 - 1)` across statements, as
`u := w^2 - c` then `u / (w^2 - 1)`, is ∞ / ∞ at ∞ again. What's undefined
(∞ - ∞, 0 · ∞, 0 / 0) gives a point equal to nothing.

A point of the sphere isn't a number, so `|w|`, `re`, `exp`, comparisons
like `<`, and derivatives aren't defined on it (a derivative depends on
the chart it's taken in). What is:

- `affine(k, w)`, the point in the `k`th affine chart: divided by its `k`th
  homogeneous coordinate (counting from 0). `affine(1, w)` is the complex
  number `a / b` (huge, or not a number, at ∞), and `affine(0, w)` is
  `b / a`, the coordinate around ∞.
- `chart(w)`, the point in the chart where it's nearest the origin, and
  which chart that is: `(affine(k, w), k)`, with `k` the index of the larger
  coordinate, so the complex number is never bigger than 1. `w, k :=
  chart(w)` is exact everywhere, ∞ included.
- `p = q` and `p ≠ q`, which compare by the chordal distance, as `=`
  compares numbers: equal when it's less than the vanishing radius.
- `chordal(p, q)`, the chordal distance: the straight-line distance
  between the points on the unit sphere (so `chordal(0, ∞)` is 2).
- `w escapes`, as for a complex number, `|a| > R |b|`, and `w vanishes`,
  `|a| < r |b|`, both right at ∞. `until w stops` works too.

A point of **`ℙ¹`** (the projective line; also spelled `ℙ`, `P1`, or
`P^1`) is written by its homogeneous coordinates, `[a : b]`, and has no
arithmetic: a map is written in homogeneous coordinates instead, which is
exact everywhere. Take a point apart with `[a : b] := p`, and make a new
one from them:

```
[a : b] := p
p <- [a^2 - c b^2 : a^2 - b^2]
```

Homogeneous coordinates are only defined up to scale (`[2 : 1]` and
`[4 : 2]` are the same point), so `a` and `b` can only be used in ways that
don't depend on it: in a point `[F : G]` with `F` and `G` of the same
degree, or in a ratio of the same degree, like `a / b`. Anything else
(`a` by itself, `a + 1`, `[a^2 : b]`) is an error. A `Ĉ` can be taken
apart the same way. `(p : Ĉ)` makes a point of ℙ¹ one of Ĉ, and
`(w : ℙ¹)` the other way around.

After each assignment, a point is scaled so that its larger coordinate is
1, so iterating a map never overflows. Points of higher-dimensional
projective spaces, `[a : b : c]`, are reserved for later.

A field can be a point of the sphere, `c : Ĉ := ∞` (or `p : ℙ¹ := [1 : 0]`),
or a list or tuple with points in it (`cs : List of Ĉ := [∞, 1]`); a point
in its text box is `∞` (or `infinity`), a complex number, or for ℙ¹
`[a : b]`. A viewer on the sphere's points are points of `Ĉ` (see
"Viewers on the Riemann sphere"). A derivative call `f'(w)` at a point `w`
of `Ĉ` is the rational function `f'` at `w` (a value, unlike a derivative
of a map at ∞, which depends on the chart).

### Syntax quirks

FractalStream supports some syntactical shortcuts common in mathematics.
If a function is applied to a simple argument, the application can be
written without parentheses. So instead of writing `cos(z)`, you could write
`cos z` instead. But `cos x + y` would mean `(cos x) + y`, not `cos (x + y)`.

FractalStream also supports implicit multiplication when arguments are
concatenated, so `x y` is the same as `x * y` and `2 cos z` is the same as
`2 * cos(z)`. A function applied in parentheses is a factor like any
other, anywhere in a product: `cos(z) 2`, `a sin(x) b` and `f(x) g(y)` all
multiply. A function applied *without* parentheses takes a single factor
as its argument, and only other functions can follow it in a product:
`2 cos z sin z` is fine, but FractalStream won't allow `cos 2z`, since it
could mean `(cos 2) * z` or `cos (2 * z)`. For the same reason, `sin x^2`
is an error (is it `(sin x)^2` or `sin(x^2)`?); `sin(x)^2` is fine.

### Colors

Values can also describe colors, not just plain scalar values.
FractalStream knows about a number of predefined colors:
`red`, `green`, `blue`, `black`, `white`, `grey` (`gray`),
`orange`, `yellow`, `purple`, and `violet`. You can lighten or darken a
color with the `light` and `dark` operators, so `dark blue` is a kind of
navy blue, and `light light red` is a shade of pink.

Colors can be inverted with the `invert` operator, so `invert green`
is a shade of purple.

Custom colors can be made with the `rgb(r,g,b)` operation, where
`r`, `g`, and `b` are values representing real numbers from `0` to `1`
(a value below `0` counts as `0`, and one above `1` as `1`).
Colors can also be made from a hue, with `hsv(h, s, v)` (hue, saturation,
and value) or `hsl(h, s, l)` (hue, saturation, and lightness). The hue goes
around the color wheel once as `h` goes from `0` to `1`: `0` is red, `1/3`
green, `2/3` blue, and `1` red again (so `hsv(arg z / (2 pi), 1, 1)` colors
by the angle of `z`). The saturation, value, and lightness run from `0` to
`1` (anything outside that is treated as `0` or `1`). With `hsv`, value `1`
is the brightest the color gets, and `0` is black. With `hsl`, lightness
`0.5` is the full color, `0` is black, and `1` is white; saturation `0`
gives a grey, in either.
Two different colors can be blended by `blend(t, c1, c2)`, where `t`
is a real number from `0` to `1` saying how far to go from `c1` to `c2`:
`blend(0, c1, c2)` is `c1`, `blend(1, c1, c2)` is `c2`, and
`blend(0.25, c1, c2)` takes `0.75` of `c1` and `0.25` of `c2`.

`cycle(t, c1, c2)` goes back and forth between two colors as `t` grows: it
is `c1` when `t` is a whole number and `c2` halfway between. The color
wheels `rainbow(t)`, `arenberg(t)`, `romao(t)`, `bamo(t)`, `broco(t)`,
`corko(t)`, and `viko(t)` go once around a wheel of colors as `t` goes from
`0` to `1`, and the wheels `ice`, `fire`, `wheat`, `rose`, `forest`,
`ocean`, `winter`, `spring`, `summer`, and `fall` go through a gradient and
back. So `rainbow(arg z / (2 pi))` colors by the angle of `z`. Make a wheel
of your own with `wheel8(t, c1, c2, c3, c4, c5, c6, c7, c8)`, which goes
through eight colors, and give colors by their components from `0` to
`255` with `rgb255(r, g, b)`. These are all part of the standard library
(see below).

#### Automatic colors

`autocolor(n, p)` gives each distinct point `p` a color of its own, the
first time it sees that point. It's for coloring by points you don't
know in advance, such as the root a Newton's method converges to:

```
iterate z ⟼ z - p(z) / p'(z) until z stops
color ⭠ if stuck then black else autocolor(0, z)
```

Points are kept in numbered *groups*; `n` is the group's number, and has
to be written as a number (`autocolor(0, z)`, not `autocolor(k, z)`).
Viewers that use the same group share its colors, so a parameter plane
and a dynamical plane can agree on what color each root is. A point gets
the color of the nearest point in its group within the group's tolerance
(0.001 to begin with), or else a new color.
Two other functions look a point up the same way, but never add one:

- `nearest_autocolor(n, p)` gives a point that isn't near any point in
  the group the group's "miss" color (grey to begin with).
- `get_autocolor(n, p)` gives it a blend of all the group's colors
  instead, each weighted by how near its point is (by one over the
  squared distance): the more useful picture in a viewer that only reads
  colors other viewers found, like a parameter plane, or with a locked
  group. (A group with no points gives the miss color.)

A group stops adding points once it's locked, or once it has 256 of them;
`autocolor` then works like `get_autocolor`, or, if the group's "Blend when
no matching point" setting (in the autocolor settings) is off, like
`nearest_autocolor`.

Which point gets which color depends on the order the points are first
seen in, and the app draws in pieces, on several threads at once: so
**the same script can give the same points different colors each time it
starts from scratch**. Saving a project saves its groups' colors, and
then they stay put.

The "Autocolor settings" page of the configuration window's "Color
settings" (where each viewer has a page too, with its colorizer) shows a
project's groups:
pick a group to see its points and their colors, and change a point or
its color, add or delete points, clear the group, lock it, change its
tolerance or the color it gives points it doesn't have, or choose whether
it blends its colors for those points.

`autocolor`, `nearest_autocolor`, and `get_autocolor` can be used in
viewers and in tools, on every backend.

## Script commands

### Variable assignment

To assign a value to a pre-existing variable, use the `<-` operator.

```
z <- z^2 + C
```

### Assigning several variables at once

A tuple of variables can be assigned all at once, from a tuple of values:

```
x, y ⭠ 1 - a x² + y, b x
```

(or with parentheses, `(x, y) ⭠ (1 - a x² + y, b x)`). Every value on
the right is worked out before any variable is set, so `x, y ⭠ y, x`
swaps `x` and `y`. Longer tuples work the same way, `a, b, c ⭠ b, c, a`,
and so do nested ones, `(a, b), c ⭠ p, 0` (where `p` is a pair); the
value on the right doesn't have to be written out as a tuple, as long as
its parts match. Any part can be an `if c then a else b` (see
"Conditionals"): `x, y ⭠ 0, if c then 1 else 2`.

A `_` in a tuple of variables stands for a part that isn't wanted: it
gets no variable, and can come more than once, as in
`(_, b, _) := t` or `for each (_, w) in pairs`.

A single part of a tuple, without taking it apart, is `proj1(t)`,
`proj2(t)`, `proj3(t)` or `proj4(t)`, counting the parts as they're
written: for `t := (a, b, c)`, `proj3(t)` is `c`. A tuple of three is
not a pair whose second part is a pair: `(a, b, c)` has three parts and
`(a, (b, c))` has two, and `proj2` of the second is the pair `(b, c)`.
Their types are written the same way, `R x R x R` and `R x (R x R)`.

You can also use the unicode versions `⟵`, `⭠`, or `←`. The script
editor writes `⟵` for `<-` once the script checks out, along with the
other symbols the language accepts (`⟼` for `->`, `≔` for `:=`, `≤`,
`≥`, `≠`, `ℝ`, `ℂ`, `ℤ`, `×`, `z²` for `z^2`, `π`, ...), unless that's
turned off in Preferences; `fsrun normalize` does the same to a
project file.

You can type symbols in the script editor by their LaTeX names:
`\theta` gives `θ`, `\le` gives `≤`, `\R` gives `ℝ`, and so on (and
for derivatives, `\d` gives `ⅆ` and `\partial` gives `∂`: see
"Derivatives"). A
preview shows what a name will become as you type it, and Tab completes
the name. Accents work as in LaTeX: `\hat x`, `\hat{x}` and
`\hat\theta` give `x̂`, `x̂` and `θ̂`. The other accents are `\tilde`,
`\bar`, `\overline`, `\dot`, `\ddot`, `\dddot`, `\vec`, `\check`,
`\breve`, `\acute`, `\grave` and `\mathring`. A variable's name can
have accents anywhere after its first character (`ẑ`, `x̄₁`). A name
with an accent is the same name however its letters were entered: a
keyboard's `â` and `\hat a` give the same variable.

### Variable initialization

To create a new variable in your script, use `:=` (or `≔`). Everything
that defines something new uses `:=`: variables, as here, and functions
(see "Defining functions"). The arrow `<-` only changes a variable that
already exists.

You can give the new variable a type:

```
k : Z ≔ 0
```

Common types you might want to use include `Z` for the integers, `R` for the
real numbers, `C` for the complex numbers, `Color` for a color, and
`Boolean` for a truth value, and `Text` for plain text. You can also use
the unicode blackboard bold variants `ℤ`, `ℝ`, and `ℂ`, or the full names `Integer`, `Real`, and `Complex`.
For points of the Riemann sphere, `∞` included, there are `Ĉ` and `ℙ¹`
(see "The Riemann sphere: Ĉ and ℙ¹").

Lists of values of type `x` have the type `List of x`. Tables have types
like `Table 2 of C` (see "Tables"), and are only declared in `@config`.

Or you can leave the type out, and let FractalStream work it out:

```
z := 0
iterate z -> z^2 + C until z escapes
```

The variable's type is the smallest one that fits both its initial value
*and* everything that is later assigned to it, so here `z` is complex
(assuming `C` is), even though its initial value `0` is an integer.
Similarly, a list starting out as `xs := [1, 2]` becomes a list of reals if
you later `append(xs, 0.5)` to it. A list starting out empty, `xs := []`,
holds what's added to it later (by `append`, `prepend`, or `join`), and so
does a function's result that starts out empty; one that never has
anything added to it needs a type annotation, like
`xs : List of R := []`.

Several new variables can be made at once, each with its own type worked
out, with a tuple: `u, v := 0, 1` (or `(u, v) := (0, 1)`).

A new variable can be used in the rest of the block it is declared in.

### Names

A script can name its variables, functions, and code blocks with almost
any word, including the names of FractalStream's built-in functions and
colors. A name the script defines is the script's own: where it's
defined, the built-in of that name isn't available. So a script can have
a configuration value called `fall`, or a function called `max`:

```
@config "Parameters"
fall : R := 0.25

@common
max(a, b) := if a > b then a else b

@viewer "V"
color <- rainbow(max(fall, re z))
```

A name defined in `@config` or `@common` is the script's everywhere. A name
defined in a viewer, a tool, or a colorizer (a variable, a tool's field, a
point a handler is given) is the script's only in that stanza: another
viewer still has the built-in. A built-in that a later version of
FractalStream adds can't change what an existing script means, since the
script's own name still wins.

A variable is a variable even when parentheses follow it: with a variable
`max`, `max(a, b)` multiplies `max` by `(a, b)`, and FractalStream says so.

Some words are keywords, and can't name anything: `if`, `then`, `else`,
`and`, `or`, `not`, `true`, `false`, `e`, `i`, `pi`, `escapes`,
`vanishes`, `stops`, `iterations`, `stuck`, `times`, `previous`, `text`,
`append`, `prepend`, `join`, `remove`, `find`, `transform`, `range`,
`length`, and `diff`. The words of statements (`draw`, `use`, `erase`,
`for`, `each`, `reset`, ...) can be names, since they mean something only
where a statement starts; and after `with radius` in `draw`, `pixels` is
always the unit, even in a script with a variable called `pixels`.

### Defining functions

To define your own function, write it as you would on paper, with `:=`
(or `≔`):

```
f(z) := z^2 + C
g(a, b) := a * f(b) - b
iterate z -> g(2, z) until z escapes
```

The body of a function is a single expression. Besides its parameters, it
can use the project's names: configuration values, `@common`'s
definitions, the viewer's or tool's variables (like the viewer's `z`, or
`C` in a viewer `over C`), and built-in ones like `pixel_size` and
`escape_radius`, as they are where the function is used. It can't use the
variables that the viewer's or tool's own code declares (give the function
a parameter for those instead), and it can call the functions defined
before it. A function's parameters are separate from any variables with
the same name, so `f`'s parameter `z` above has nothing to do with the
viewer's own variable `z`. A function can be used in the rest of the block
it is defined in, and its name can't also be used as a variable.

Functions don't need type annotations: each use of a function works with
whatever kinds of numbers it is given, so `f(2)` and `f(z)` are both fine.

A parameter is a copy of what it's given, so `diff` by one, as in
`g(w, x) := diff(w, x)`, is by the copy, which nothing depends on. To
differentiate by the variable a parameter is given, write the parameter
`&x` (see "Defining code to run").

The derivative of a function can be written with a prime: `f'(z)` means
the same as `diff(f(z), z)`, and `f''(z)` is the second derivative. (You
can also use `′`.) For a function of several variables, the prime is the
derivative in its first one: `g'(z, c)` means `diff(g(w, c), w)` at
`w = z` (the way ℘′(z) is written for the Weierstrass function of a
lattice; on paper, a prime on such a function would usually need saying
which variable it's for, so this is a convention of FractalStream's). Derivatives of your own functions also
work inside `diff`, so Newton's method can be written as

```
f(z) := z^3 - 1
iterate z -> z - f(z) / f'(z) until f(z) vanishes
```

### Functions with a body

A function that takes more than one expression to work out is written as a
block, after `function`, and gives its value by assigning to its own name:

```
function critical_point(w, c, tol):
  step := w
  repeat up to 100 times:
    step <- newton_step(w, c)
    w <- w - step
  until |step| < tol
  critical_point <- (w, |step| < tol)

(crit, found) := critical_point(0.1, C, 0.000001)
```

Every way through the body has to give the function a value: in every
branch of an `if` (with an `else`), and not only inside a loop, which
might not run. The last value given is the one the function has, and once
it has one, the body can use it (`f <- f + 1`). A tuple of values comes
back as a tuple, taken apart as usual (`(crit, found) := ...`).

A function with a body can also take no values at all, written with
`()` both where it's defined and where it's called. That's a value that
takes a few statements to work out, from configuration values, say:

```
function reduced():
  g := 1
  for each d in range(1, p):
    if mod(p, d) = 0 and mod(q, d) = 0:
      g <- d
  reduced <- (p / g, q / g)

(a, b) := reduced()
```

(A one-line function always takes values: one of none would just be a
value, `x := e`.)

A function works out a value, and does nothing else:

- its parameters, like those of a code block, are new variables holding
  the values it's given, and the variables it declares are its own, so
  they can have the same names as the caller's;
- it sees what a one-line function sees (see "Defining functions"): the
  project's names, not the caller's variables;
- it can't draw, change a configuration value, a tool's variable, `color`
  or a table, or `run` a code block, though it can call other functions,
  of either kind, defined before it;
- its loops don't change the caller's `iterations` or `stuck`.

A function with a body is called like any other, anywhere in a script's
code: `x <- x - f(x) / g(x)`, `if close(f(z), 0):`, `while f(z) > tol:`.
It's called only when its value is needed: in `if c then f(a) else b`,
`f(a)` is only worked out when `c` holds, and in `p and f(a)` (or
`p or f(a)`) only when `p` doesn't already decide the answer. In a loop's
condition, it's called before each check of the condition; in a loop's
limit, once, before the loop. `diff` sees through it, as through any
other code (`diff(f(x), x)`).

It can't be called where only a single value can be worked out, or where
its call would have to be repeated in ways a value can't say:

- in a one-line function: `g(x) := 1 + f(x)` is an error, so make `g` a
  function with a body (`function g(x):`, then `g <- 1 + f(x)`);
- in a value outside a script's code, like a configuration value's
  default;
- under `partial`, which treats everything but its variable as a
  constant (`diff` can be used instead);
- for now, in the parts of `remove`, `find` and `transform` worked out
  for each item, in the condition of `with first`, in the value after a
  table lookup's `else`.

A function with a body can be differentiated, as `f'(x)` (or with
`diff(f(x), x)`): the derivative is worked out through its statements.

### Functions given as arguments

A function, or a code block, can be given a function as an argument: by
its name (one of the script's, or a built-in function of one value, like
`sin` or `sqrt`), or written where it's given, as `w -> ...` (or
`(u, v) -> ...` for a function of two values):

```
sq(a) := a a
twice(g, v) := g(g(v))

x := twice(sq, 3)            # 81
y := twice(w -> w + 1, 3)    # 5

define shade(h):
  color <- rainbow(h(iterations))

run shade(n -> n / 20)
```

Nothing marks a parameter as a function: it's one wherever it's given a
function, and then the body's `g(v)` (or `g v`, or `2 g(v)^2`) uses it.
Given a number instead, `g(v)` is a product, as always. A function given
as an argument can be given on to another call (`ap(g, v)` inside
`twice`), but can't be used as a value. One written in place sees the
names where it's written, not the ones inside the function it's given to.

Any function can be given to any function or code block: a function
with a body (or a composition with one in it, or a function written in
place that calls one) given to a one-line function makes that call work
like a call of a function with a body, so `twice(dbl, 1)` works for a
one-line `twice` and a `dbl` with a body. (A one-line function's own
body still can't call a function with a body by name.)

A parameter given a function can also be differentiated, as `g'(v)`:

```
newton_step(f, z) := z - f(z) / f'(z)

w := newton_step(u -> u^2 - 4, 4)    # 2.5
```

### Composing functions

`f ∘ g` (typed as `\circ`) is the function that applies `g`, then `f`:
`(f ∘ g)(x)` is `f(g(x))`. Either side can be a function's name, a
parameter given a function, or, in parentheses, a function written in
place or another composition; `f ∘ g ∘ h` is `f ∘ (g ∘ h)`. A
composition can be applied, differentiated (`(f ∘ g)'(x)`), or given to
a one-line function:

```
sq(a) := a a
inc(a) := a + 1
twice(g, v) := g(g(v))

x := (sq ∘ inc)(2)              # 9
y := (sq ∘ (w -> w - 1))(4)     # 9
d := (sq ∘ inc)'(2)             # 6
t := twice(sq ∘ inc, 1)         # 25
```

When `g` gives a tuple and `f` takes as many arguments as the tuple has
parts, the parts are `f`'s arguments. This works for any call, not only
for a composition: with `sub(a, b) := a - b` and `pair(t) := (t + 5, t)`,
both `(sub ∘ pair)(2)` and `sub(pair(2))` are 5.

Functions with a body can be composed too, `(sq ∘ dbl)(x)` being
`sq(dbl(x))`, and a composition can be given to a function with a body
or a code block, or a one-line function, or differentiated, as
`(sq ∘ dbl)'(x)`.

Built-in functions of one value, such as `sin`, `exp`, `re` or `floor`,
can be composed by name: `(sin ∘ sq)(x)` is `sin(sq(x))`.

To apply a function many times over, the standard library's
`compose(f, N, x)` applies `f` to `x`, `N` times: `compose(sq, 3, x)` is
`sq(sq(sq(x)))`. Any function can be given to it, including a function
with a body, a composition, or one written in place.

### Defining code to run

A block of code can be given a name with `define`, and then run (as many
times as you like) with `run`:

```
define shade(c):
  if stuck:
    color <- black
  else:
    color <- blend(iterations / 20, dark c, light c)

iterate z -> z^2 + C until z escapes
run shade(blue)
```

The parameters, like `c` here, are optional (`define shade:` ... `run
shade`). Each one acts like a new variable holding the value it is given,
with its type worked out from that value, so changing it inside the code
doesn't change anything outside. Everything else the code mentions, like
`color` and `iterations` above, refers to whatever is in scope where it is
run: the code reads and sets the variables there. Any variables the code
declares itself are its own, made afresh for each run: they can have the
same names as variables where it's run (which they leave alone), the
code that runs it can't see them afterwards, and code it runs in turn can
use them as its own caller's. (To hand back a value, make it a function
with a body instead; see "Functions with a body".) A `define`
can be used in the rest of the block it appears in, and code can run
other code defined before it.

A parameter written with `&` isn't a copy: it's the variable it is given,
by another name, so the argument has to be a variable.

```
define deriv(w, &x, &out):
  out <- diff(w, x)

t := 3.0
d := 0.0
run deriv(t^2, t, d)      # d is now 6
```

Here `out <- ...` sets `d`, and `diff(w, x)` is with respect to `t`. A
run does exactly what its code would do written out in place, with each
`&` parameter replaced by the variable it is given. (Two `&` parameters
can be given the same variable: then they're the same variable.) Without
the `&`, `x` would be a copy of `t` made after `w` was worked out, so
nothing would depend on it, and the derivative would be 0: that's an
error, saying to make the parameter `&x`.

A function's parameters can be written with `&` too, as in
`g(w, &x) := diff(w, x)`: `g(t^2, t)` is then 2t. A function can't change
an `&` parameter (it only works out a value), and a function with one can
only be called, with a variable for it written where it's called: it
can't be given to another function or a code block, or composed with
`∘`, and a parameter of a function written in place (the `w` of
`w -> g(w^2, w)`) isn't a variable it can be given.

A table is always given as an `&` parameter, to code blocks and functions
alike: `define put(&T, j, v):` writes the caller's table itself. A table
is never copied, so giving one to a parameter without `&` is an error
saying to make it `&`, as is `U := T`.

### Sharing definitions between scripts

In a project, an `@common` stanza holds definitions that every viewer and
tool script can use, as if they were written at the top of each one:

```
@config "Configuration"
a : C as "a =" := 1

@common
f(z) := z^3 - a
newton(z) := z - f(z) / f'(z)

@viewer "Newton's method" over z
iterate z -> newton(z) until f(z) vanishes

@tool "Trace" for "Newton's method"
on click:
  z := click
  erase
  repeat up to 20 times:
    draw point at z
    z <- newton(z)
  until f(z) vanishes
```

An `@common` stanza can only contain function definitions (of either kind),
code definitions (`define`), and variable declarations. Each script gets just the common definitions it uses (and
whatever those use), checked against its own variables, so they can use
anything in scope there: here, the configuration variable `a`, and each
script's own `z`. A definition that mentions a variable some scripts don't
have is only a problem in scripts that use it. A project can have several
`@common` stanzas, anywhere in the script.

### The standard library

Some of FractalStream's functions are written in the scripting language
itself, in its *standard library*: the color wheels, `cycle`, `dark`,
`light`, `wheel8`, `rgb255`, `pixel_size_at`, `compose`, and the other spellings of
functions (`acos`, `Re`, `bar`, `ceil`, ...). Every project has them, as if
they were in an `@common` stanza, and each script gets just the ones it
uses. The standard library's source is `fractalstream-core/stdlib/standard.fs`.

A project can define any of the standard library's names for itself (see
"Names"), and then its own definition is the one it gets, wherever it
defines it. So a new definition in a later version of FractalStream's
standard library never changes what an existing project means. The standard
library's definitions always use each other, never a project's: a project
that defines its own `wheel8` still gets the standard `rainbow`.

#### Roots, cycles, paths and choices

| Function | Is |
|---|---|
| `newton_root(f, x)` | Newton's method on `f` from `x`: `(found, root)`, stopping when a step moves less than `vanishing_radius`, or after `max_iters` steps |
| `full_newton_root(f, x, N, stop)` | The same, with at most `N` steps, stopping when `stop(new, old)` holds |
| `capped_newton_root(f, x, cap, N, stop)` | The same, with each step at most `cap` long, so that it settles on a root near `x` rather than jumping to another |
| `rk4(f, s, h)` | One step of length `h` of the fourth-order Runge-Kutta method for ds/dt = `f(s)`, with the state `s` a number or a tuple of numbers (see "Arithmetic on tuples"). A tuple is spread over `f`'s parameters, so `f` can be `field(x, y) := (y, -x)` |
| `full_external_ray(F, p, q, d, R, per_level, N, same, done)` | The external ray at the angle `p / q`, for a map of degree `d` whose `k`-th iterate is `F(w, k)`: its points from radius `R` in, by Newton's method (`per_level` points to each level set, each by `full_newton_root` with `N` and `same`), until `done(w, last, k)` holds for a new point `w`, or Newton's method fails: `(done, points)`. For the dynamical plane of `f`, `F` is `(w, k) -> compose(f, k, w)`; for the parameter plane of `z² + c`, the orbit of `c` |
| `external_ray(F, p, q, d, error)` | The same, from radius 100 with 10 points to a level set, until a step is shorter than `error`: its points |
| `find_cycle(f, z, warmup, max_period, same, χ)` | A cycle the orbit of `z` under `f` settles into: `(found, w, period)`, with `w` on the cycle |
| `cycle_period(f, z, N)` | The period of the cycle `z` is on: the least `n ≤ N` with `fⁿ(z) = z` (up to `vanishing_radius`), or 0 if there's none |
| `preperiod_and_period(f, z, max_steps, same)` | How many steps `z` takes to reach a cycle of `f`, and the cycle's period: `(found, preperiod, period)`. For example, `preperiod_and_period(t -> mod(2 t, q), p, q, (a, b) -> a = b)` gives those of the angle `p / q` under doubling |
| `riemann_sum(γ, f, N)` | The integral of `f` along the path `γ(t)`, `0 ≤ t ≤ 1`, as a sum of `N` steps |
| `residue(f, z, r, N)` | The residue of `f` at `z`, from the integral around the circle of radius `r` |
| `winding_number(γ, z0, N)` | The number of times the closed path `γ` winds around `z0`, counterclockwise |
| `polygon_winding_number(points, z0)` | The same for the closed polygon through a list of points (the last joined back to the first) |
| `reverse(xs)` | The list in the opposite order |
| `drop(n, xs)` | The list without its first `n` items (all of it if `n` is 0 or less, none of it if `n` is its length or more): `drop(1, xs)` is all but the first |
| `closest(points, w)` | The item of a list nearest `w` (the first of those, on a tie): the branch of an inverse that continues a path, say, as in `closest([s, -s], previous_point)` |
| `lift_path(path, preimages, start)` | A path's preimage, by continuation: from `start` (a preimage of the path's first point), each point the one of `preimages(w)` nearest the point before it |

A function given to these can be a script's own, a built-in one taking
one value (like `sin`), or one written in place (`w -> sin(w) / w`).

#### A priority queue

The standard library has two blocks of code, for `run`, that keep a
binary heap in a table: the first `size` cells of `heap`, each an entry,
the one with the smallest `key(entry)` (a real number) first.

| Code | What it does |
|---|---|
| `heap_push(&heap, &size, entry, key)` | Adds `entry`, and adds 1 to `size` |
| `heap_pop(&heap, &size, &top, key)` | Takes off the entry with the smallest key, into `top`, and takes 1 from `size` |

The table must be big enough for every entry at once: pushing past its
end is an index error. For the largest first, negate the key. A flood
fill that goes on from the nearest cell first, say:

```
reset queue to cols rows
size := 0
top := (0.0, j0, k0)
run heap_push(queue, size, (0.0, j0, k0), cell -> proj1(cell))
while size > 0:
  run heap_pop(queue, size, top, cell -> proj1(cell))
  (dist, j, k) := top
  ...
```

#### Elliptic functions

The standard library has the Jacobi theta functions and the Weierstrass
℘ function:

| Function | Is |
|---|---|
| `theta1(z, τ)` .. `theta4(z, τ)` | The Jacobi theta functions θ1 .. θ4 of `z`, with the nome `q = e^(iπτ)` (`Im τ > 0`), as in DLMF §20 (and Mathematica's `EllipticTheta`): θ1(z + π) = -θ1(z), and θ3(0)⁴ = θ2(0)⁴ + θ4(0)⁴ |
| `wp(z, ω1, ω2)`, or `℘(z, ω1, ω2)` | The Weierstrass ℘ function of the lattice `ω1 ℤ + ω2 ℤ` (in the editor, `\wp` types ℘) |
| `wp_prime(z, ω1, ω2)` | Its derivative, ℘′ (the same as `℘'(z, ω1, ω2)`) |
| `g2(ω1, ω2)`, `g3(ω1, ω2)` | The lattice's invariants, with ℘′² = 4℘³ - g2 ℘ - g3 |
| `klein_j(τ)` | Klein's j-invariant, with `klein_j(i)` = 1728 |

`wp` and the others take any basis of the lattice: they reduce it first
(so that `τ = ω2 / ω1` has `Im τ ≥ √3/2`), and move `z` into the
parallelogram around 0, so their series converge in a few terms. The
theta functions themselves sum their series as they're given, which is
fastest for large `Im τ` and small `Im z`. `diff` follows `wp` too (its
`round` has derivative 0), so `℘'(z, ω1, ω2)` and `diff(wp(z, ω1, ω2), z)`
are ℘′, the same as `wp_prime` up to rounding.

### Line continuations

If you have a very long command, it might be convenient to split it across
several lines. You can do this with the `...` or `…` line continuation markers. For
example,

```
z <- z^2 + 0.123456789 ...
         + 0.987654321 i
```

means the same thing as

```
z <- z^2 + 0.123456789 + 0.987654321 i
```

### Loops

There are six looping constructs: `while...`, `until...`, `repeat...while`, and
`repeat...until`, `iterate...while`, and `iterate...until`. For the first four kinds of loops, the body of the loop is given by an indented block of statements:

```
while |z| < escape_radius:
  z ⭠ z^2 + C
```


The `until` forms are just like the `while` forms but with
the condition logically negated. So

```
while n < 10:
  n ⭠ n + k
```

is the same as

```
until n ≥ 10:
  n ⭠ n + k
```

The `repeat...` forms of the loop always executes the loop body at least once. After running this code:

```
x ⭠ 0
repeat:
  x ⭠ x + 1
while 1 = 2
```

the value of `x` will be `1`. But after running this code:

```
x ⭠ 0
while 1 = 2:
  x ⭠ x + 1
```

the value of `x` will still be `0`.

The `iterate` forms are a special shorthand for `while` and `until` loops.
They look like `iterate v -> e until c` or `iterate v -> e while c`,
where `v` is a variable, `e` is an expression, and `until c` or `while c`
determines the exit condition.

You can use the unicode symbols `→`, `⭢`, `⟼`, or `↦` as synonyms for `->`.

The code

```
iterate z ⟼ z² + C until |z| > 2
```

is equivalent to

```
until |z| > 2:
  z ⭠ z² + C
```

Similarly, `iterate z ⟼ z² + C while |z| < 2` is equivalent to

```
while |z| < 2:
  z ⭠ z² + C
```

A tuple of variables can be iterated too, as a tuple assignment:

```
iterate (x, y) ⟼ (1 - a x² + y, b x) until (x, y) escapes
```

### More about loops

FractalStream enforces a limit on the number of times each loop will run.
This limit is configured in the script and often is exposed to the script's
user, so they can easily change the iteration limit while exploring.

Every project automatically gets an "Iteration settings" tab with three
settings: `max_iters` (the iteration limit, an integer, 100 to start),
`escape_radius` (for `escapes`, 10), and `vanishing_radius` (for
`vanishes`, `=`, and `stops`, 0.0001). To start one of them at a different
value, or give it a different label, declare it yourself in any `@config`
stanza, with the same type; the others stay in the "Iteration settings"
tab, which your declaration joins if it is in a stanza by that name:

```
@config "Iteration settings"
vanishing_radius : R as "Vanishing radius: " := 0.01
```

The special variable `iterations` always holds the number of iterations
performed by the last loop that finished. There is also a special predicate
`stuck` which is `true` if the last loop halted because it reached the
iteration limit, or `false` if the last loop halted because its exit condition
was successfully met.

Here are two simple scripts that draw a Julia set for `z² - 1`. The first
one re-checks the loop exit condition when deciding what color to use:

```
iterate z ⟼ z² - 1 until |z| > 10

# NOTE: this recomputes the loop exit condition
color ⭠ if |z| > 10 then white else black
```

The second one is equivalent, but just checks if the loop was "stuck" (hit
the iteration limit) or not:
```
iterate z ⟼ z² - 1 until |z| > 10

# NOTE: no need to recompute the exit condition,
#       just check how the loop terminated
color ⭠ if stuck then black else white
```

### Waiting for a value to settle down

In a loop's condition, `v stops` (or `v stopped`) is true when `v` is
the same as it was at the start of the latest pass through the loop, so
the loop just made no further change to it. "The same" means equal by
`=`: for real and complex numbers, within `vanishing_radius`, and for a
tuple of numbers, like `(x, y) stops`, by the distance it moved. `v` can
be any expression, not just a variable. This is handy for iterations that
converge to something you don't know in advance, like Newton's method:

```
iterate z ⟼ z - (z³ - 1) / (3 z²) until z stops
```

In a loop that checks its condition before running its body (`while`,
`until`, and `iterate`), `v stops` is `false` the first time it's
checked, since the loop hasn't made a pass yet. `stops` can only be used
in a loop's condition; anywhere else it's an error.

### The value at the start of a pass

Inside a loop, `previous v` is the value the variable `v` had at the
start of the loop's latest pass. In the loop's body, that's the pass
running now, so a tool can draw each step of an orbit without keeping
track of the last point itself:

```
repeat up to 50 times:
  z ⭠ z² + C
  draw line from previous z to z
until z escapes
```

In the loop's condition, it's the pass that just finished:
`repeat: ... until previous z = z` stops once a pass leaves `z` as it
was. In a loop that checks its condition before running its body
(`while`, `until`, and `iterate`), there's been no pass at the first
check, and `previous v` is just `v` there. (To wait for a value to stop
changing, use `stops`, above, which is `false` at that first check.)

`previous` belongs to the innermost loop around it, including a
`for each` loop, and `iterate`'s step and condition. A `previous` in a
block of code that a loop `run`s belongs to that loop. `v` must be a
variable that exists when the loop starts, not one declared inside the
loop, except for a `for each` loop's item (or a part of it): there it's
the item before this one, or the item itself on the first pass. And
`previous` can only be used inside a loop.

### Conditionals

You can conditionally execute code with `if` and `if/else` statements.

After running this code:

```
x ⭠ 0
if 1 = 2:
  x ⭠ 1
```

`x` will still be `0`. But after this code:


```
x ⭠ 0
if 1 = 2:
  x ⭠ 1
else:
  x ⭠ 2
```

`x` will be `2`. You can chain multiple conditions together with `else if`s,
like so:

```
x ⭠ 0
if 1 = 2:
  x ⭠ 1
else if 3 = 4:
  x ⭠ 2
else:
  x ⭠ 3
```

`if c then a else b` is the value `a` when `c` holds, and `b` when it
doesn't: `color ⭠ if stuck then black else white`. It can go anywhere a
value can, as an item of a tuple or a function's argument too
(`T @ (j, if j < n then k else 1)`, `max(1, if c then 2 else 3)`), and
after an operator (`1 + if c then 2 else 3`), where its `else` goes as far
right as it can: `1 + if c then 2 else 3 + 4` is
`1 + (if c then 2 else 3 + 4)`. Its
branches are single values: `if c then a else b, d` is the tuple
`(if c then a else b), d`, so a branch that's a tuple goes in
parentheses, `x, y ⭠ if c then (1, 2) else (3, 4)`. Chained, it's
`if c then a else if d then b else e`.

### Output a value from a script

Some scripts will need to produce one or more values as a result. For
example, scripts that are used to draw pictures output a value to
determine which color to draw. This is done using normal assignment
operators:

```
color ⭠ black
```

Putting everything together so far, we can make a basic script for
drawing the Douady rabbit. This script is meant to be run in a context
where there is an input variable `z` of complex type, and an output
variable `color` of color type.

```
iterate z ⟼ z² - 0.12256 + 0.74486 𝑖 while |z| < 10
color ⭠ if stuck then black else white
```

### Inputs and outputs to scripts

Different scripts may have different expected outputs.

- Viewer scripts produce the `color` variable. Changes to other
variables are ignored. A viewer script doesn't have to set `color`
itself: if it doesn't, a *colorizer* sets it (see below).

- Event handlers in tool scripts can set any configuration value. This
is useful for building tools that directly manipulate the configuration,
such as selecting a parameter value.

A viewer's variable can have the name of a configuration variable, as a
parameter plane's does (`@viewer "Parameter plane" over C`, with `C` in an
`@config` stanza): then, in that viewer's code, `C` is each pixel's own
value of the parameter. Everywhere else, its tools included, `C` is the
configuration's value, the one the parameter plane's "Select" tool sets.
So an `@common` function like `f(z) := z^2 + C` means the pixel's `C` in
the parameter plane's code, but the selected `C` in its tools and in any
other viewer. A tool that wants to work with the point clicked uses
`click` (see "Tool scripts"), and passes it to what it calls:
`g(click, 0)`, with `g(c, z) := z^2 + c`, say.

### A viewer's header, and its `setup:`

A viewer's header line says what the viewer *is*, in a few phrases after
its title, in any order:

| Phrase | Means | Without it |
|---|---|---|
| `over z` | its pixels are complex numbers, named `z` in its code | `over z` |
| `over (x, y)` | its pixels are pairs of real numbers (see "Viewers over the real plane") | |
| `on the sphere`, `on the disk`, `on the half-plane` | what it shows (see "Viewers on the Riemann sphere", "Viewers of the hyperbolic plane") | `on the plane` |
| `modulo the lattice τ` | the plane modulo a lattice (see "Lattices") | |
| `modulo the modular group`, `modulo the group T` | the hyperbolic plane modulo a group (see "Groups") | |
| `centered at c` | the center of that lattice's or group's fundamental domain | 0 (or `i`) |

```
@viewer "Torus" modulo the lattice τ over z
@viewer "j-invariant" on the half-plane modulo the modular group
```

A value in a phrase is a name, a number, or something in parentheses
(`modulo the lattice (1, τ)`, `centered at (0.5 + 0.5 i)`): anything
longer would run on into the next phrase.

Everything else about a viewer goes in a `setup:` block right after its
header, one `name: value` line each, the value being the rest of the
line:

```
@viewer "Parameter plane" over C
setup:
  center: -0.5
  pixel size: 1/200
  iteration limit: plane_iters
  show if: show_parameters
  colorizer: Smooth
  coloring:
    period <- 30
z := 0
iterate z -> z^2 + C until z escapes
```

| Setting | Is |
|---|---|
| `center:`, `pixel size:` | where the view starts, and its zoom |
| `aspect:` | a real viewer's pixel height over its width |
| `tiled:` | `false` to start showing only the fundamental domain (see "Showing only the fundamental domain") |
| `colorizer:` | the colorizer it starts with (see "Colorizers"); `coloring:`, a block inside `setup:`, changes its settings |
| `show if:` | a truth value saying when it's shown (see "Showing a viewer only some of the time") |
| `iteration limit:`, `escape radius:`, `vanishing radius:` | the values its loops use for these, if not the configuration's `max_iters`, `escape_radius` and `vanishing_radius` (so two viewers can have different limits) |

### Viewers over the real plane

A viewer's pixels are usually points of the complex plane, named by its
`over` phrase (`z` if there isn't one). A viewer `over (x, y)` instead is a
*real viewer*: each pixel is a pair of real
numbers, the first the horizontal coordinate and the second the
vertical one, so there's no need to split a complex number into
`re(z)` and `im(z)`:

```
@viewer "Hénon map" over (x, y)
setup:
  center: (0, 0)
  pixel size: 1/200
until x² + y² > 100:
  t := x
  x ⭠ 1 - a x² + y
  y ⭠ b t
color ⭠ if stuck then black else rainbow(iterations / 20)
```

Either coordinate can be the name of a real configuration variable
(`over (a, b)`, say), for a plane of parameters; inside the viewer,
it then means the pixel's coordinate, just as `over C` does in a complex
viewer. With both coordinates configuration variables, the viewer gets a
"Select" tool that sets them both to a clicked point.

A real viewer's `center:` is a point, `center: (1, -1/2)` (or a complex
number, `center: 1 - 0.5i`). Its pixels needn't be square: `aspect:`
gives the height of a pixel over its width (`aspect: 2` stretches the
view vertically, so twice as much of the `y` axis fits), and the
viewer's menu has an "Aspect ratio..." item to change it. Besides
`pixel_size` (the width of a pixel), a real viewer's script and its
tools can read `pixel_width` (the same) and `pixel_height`. A complex
viewer's pixels are always square.

### A viewer's geometry

A viewer's script and its tools can read the viewer's current geometry:
`viewer_width` and `viewer_height` (integers: the image's size in
pixels), and the center of the current view, `viewer_center` (complex)
in a complex viewer or `viewer_center_x` and `viewer_center_y` (reals)
in a real one. With `pixel_size` (and a real viewer's `pixel_height`),
that's enough to find the pixel under a point. They follow the view as
it's resized, panned and zoomed, and a viewer whose script reads them is
drawn again when they change. On the sphere, `viewer_center` is the
globe's center on the screen, 0; in the disk, it's the screen's center on
the disk's drawing (0 until it's zoomed somewhere else). These names can't be declared in
`@config`.

### Showing a viewer only some of the time

A viewer with `show if:` in its `setup:` is only shown while its truth value holds. The
value is an expression over the configuration's values (with `@common`'s
values and one-line functions, and the standard library's), worked out
again whenever one of them changes. It's worked out apart from any code, so
it can't call a function with a body:

```
@config "Parameters"
C : C := 0
selected_C : Bool := false

@viewer "Mandelbrot set" over C
...

@viewer "Julia set"
setup:
  show if: selected_C
...

@tool "Pick C" for "Mandelbrot set"
on click:
  C <- click
  selected_C <- true
```

While a viewer is hidden,
its window is hidden, it isn't drawn (even as the configuration
changes), and its tools and overlay don't run. When it's shown again,
its window comes back where it was, with the same view, and it's drawn
with the configuration as it is then. Whether a viewer is shown isn't
saved with the project, since it follows from the configuration. A
scenario's `capture viewer` or `assert viewer` of a hidden viewer is an
error that says it's hidden.

### Lattices: viewers of a torus

A viewer of the plane can have a *lattice* acting on it. The viewer then
*folds* each pixel's point into the lattice's fundamental parallelogram
before its code sees it, so the code works on the torus (the plane modulo
the lattice), and the picture is repeated over the plane, one copy per
tile:

```
@config "Lattice"
τ : C := 0.3 + 1.1 i

@viewer "Torus" modulo the lattice τ
color <- if side_distance < 2 pixel_size then black else domain_color(wp(z, 1, τ))
```

In a complex viewer, `modulo the lattice τ` is the lattice ℤ + τℤ, and
`modulo the lattice (ω1, ω2)` is the lattice ω1ℤ + ω2ℤ. In a real viewer,
it's a pair of vectors: `modulo the lattice ((1, 0), (0, 1))` is ℤ². The periods are worked
out from the configuration's values (and the standard library's
functions), and again whenever one of them changes, so a configuration
value (or a tool) can change the lattice, and the viewer redraws.

The fundamental parallelogram is the one centered at 0: the points
`s ω1 + t ω2` with `s` and `t` between -1/2 and 1/2. `centered at c`
moves it, to be centered at another point (of the viewer's kind: a complex
number, or a pair of real numbers).

Besides its folded point, a viewer with a lattice has:

- `cell`: the pair of integers `(m, n)` of the tile the pixel's point was
  in, the one moved back by `m ω1 + n ω2`. (This one depends on where the
  view is, not just on the point of the torus.)
- `side_distance`: the distance from the folded point to the nearest side
  of the parallelogram, so `side_distance < 1.5 pixel_size` draws the tiles'
  edges 3 pixels wide.

Its tools' points are folded too, and their drawings are drawn in each tile
on the screen, except when the tiles are too small to see (more than a few
thousand of them on the screen).

With `tiled: false` in its `setup:`, or its menu's "Show fundamental domain", it shows
only the parallelogram, the rest greyed out: see "Showing only the
fundamental domain", below.

### Viewers on the Riemann sphere

A complex viewer can show the Riemann sphere instead of the plane: as a
globe, with `on the sphere`.

```
@viewer "Newton's method" over z on the sphere
iterate z ⟼ z - (z³ - 1) / (3 z²) until z stops
color ⟵ if re(affine(1, z)) < 0 then yellow else blue
```

On the sphere, `z` is the point of the globe under each pixel, a point of
`Ĉ` (see "The Riemann sphere: Ĉ and ℙ¹"), by stereographic projection: 0
is the globe's north pole, ∞ its south pole, and the unit circle its
equator. It's exact everywhere, ∞ included, so a rational map is right
all over the globe; for the complex number a point is, use `affine(1, z)`.
A viewer whose variable is a field, as a parameter space is
(`over c`), needs the field to be a point of the sphere too: `c : Ĉ := 0`.

The globe always fills the window. With no rotation, 0 faces you, with
the real axis to the right and the imaginary axis up, as on the plane;
`center:` is the point that faces you to start with. Scrolling zooms in
or out about the point under the pointer: a dilation of the globe, as you
see it, about that point, which shows the piece of the sphere there
magnified (and the rest of the sphere squeezed towards the rim). Zoomed
out, it shows more than half the sphere. Dragging with the Navigate tool
turns the globe as you see it, rigidly, whatever the zoom: zoomed in, that
pans. The point under each
pixel is exact however far you zoom in, anywhere on the sphere, ∞
included. A viewer shows the sphere, or the plane, for good, as its
phrase says.

`pixel size:` is the size of a pixel in the middle of the globe, measured
on the sphere (whose radius is 1); leave it out to start with the
front half of the sphere filling the globe. In the code, `pixel_size` is
the size of that pixel on the sphere, which is smaller towards the
middle of a zoomed-in globe than near its rim.

"Jump to view…" (`@`) shows and sets the view as each kind of viewer
describes it: on the plane, the point in the middle and a pixel's size;
on the sphere, the point the globe faces (`∞` for ∞), how far it's
turned about it, and the size of a pixel in the middle on the sphere; in
the hyperbolic plane, the point in the middle, how far the picture is
turned about it, and a pixel's size.

Tools work the same way on the sphere: the point a click or drag is at is
a point of `Ĉ`, exactly (a click on ∞ is ∞ itself, so `p = ∞` holds), and
a tool draws at points of `Ĉ`, on the globe: a line is an arc of a great
circle, and a circle's radius is chordal (see "Drawing commands"). A click
off the globe does nothing.

### Viewers of the hyperbolic plane (the Poincaré disk, the half-plane)

A complex viewer can show the hyperbolic plane, as the Poincaré disk,
with `on the disk`:

```
@viewer "Hyperbolic plane" over z on the disk
setup:
  center: 0.5
r := 2 atanh(|z|)      # the hyperbolic distance from 0
color <- if mod(floor(2 r), 2) = 0 then light grey else dark grey
```

`z` is a point of the unit disk, the *model point* under each pixel. What
the window shows is the disk moved by the view, an isometry of the
hyperbolic plane: dragging with the Navigate tool moves the view by the
hyperbolic translation that keeps the point under the pointer there, and
a click moves the clicked point to the middle of the window, so the whole
plane can be visited. Scrolling (and pinching) zooms in on the disk as it
is drawn, anywhere on it, to see small details near its edge. `center:` is
the point of the disk shown in the middle to start with (it must be in
the disk), and `pixel size:` is measured on the disk, whose radius is 1 (by
default, the disk fills most of the window). Off the disk, there's
nothing to draw.

`pixel_size` is, as always, the width of a pixel in the model: in the disk
it depends on the pixel, since the view stretches the disk. A pixel's
size in the hyperbolic metric is `2 pixel_size / (1 - |z|²)`, the same
anywhere the view puts it.

Tools work in model points, as everywhere: a click gives the model point
clicked, and what a tool draws at model points is placed where the view
puts them (a straight segment between two model points may look curved).
Since the view stretches the disk, a tool's `pixel_size` (the width of a
pixel where the disk's drawing is centered) isn't the right size for a
marker elsewhere. For a marker, give a circle's radius in pixels
(`draw filled circle at q with radius 3 pixels`: see "Drawing circles").
For a size in the model that depends on how large `p` is shown,
`pixel_size_at(p)` is the model width of a screen pixel at the model point
`p`. (`pixel_size_at` works in every tool: on the plane it's just
`pixel_size`, and on the sphere it's the size of a pixel facing you.) A
disk viewer can't be shown on the plane or the sphere.

A script can work in the upper half-plane instead, with `on the half-plane`:
`z` is then a point with a positive imaginary part. The half-plane is drawn
with its real axis along the window's bottom edge, and `center:` (by
default `i`) shown 1/`pixel size` pixels above it (by default 150), halfway
across, or in the middle of the window if that's lower. So for
`center: i`, `pixel size:` is the width of a pixel at `i`. In the
half-plane, a pixel's hyperbolic size is `pixel_size / im(z)`.

Either way, the viewer's menu can show the hyperbolic plane as the disk or
as the half-plane ("Show as the half-plane"), keeping the view: the script
still sees points of its own model, and the view's center goes from the
middle of the disk to its place above the half-plane's axis (and back).
`pixel size:` is for the drawing the script's header names; the other
starts at its own zoom (1/150 for the half-plane; the disk filling most of
the window for the disk). On the half-plane drawing, zooming (with the
scroll wheel or a pinch) is about the point of the real axis below the
pointer, and resizing the window keeps the axis at the bottom, so there's
no empty space below it; double-clicking a point, or jumping to one, puts
it in the middle of the window.

#### Groups: tilings and surfaces

A viewer of the hyperbolic plane can have a *group* acting on it: a
Fuchsian group, given by the side pairings of a fundamental polygon. The
viewer then *folds* each pixel's point into the polygon before its code
sees it, so the code works on the quotient (a surface, or an orbifold),
and the picture is repeated over the plane, one copy per tile:

```
@viewer "j-invariant" on the half-plane modulo the modular group
...
```

`modulo the modular group` is the modular group PSL(2, ℤ), whose polygon is the
familiar one: |re z| ≤ 1/2 and |z| ≥ 1, in the half-plane (moved to the
disk by the Cayley map, for a `on the disk` script). Otherwise, `modulo the group T` names
a `Table 2 of C` of the configuration: column `k` is the polygon's side
`k`, and `T @ (1, k)` .. `T @ (4, k)` are the `a`, `b`, `c`, `d` of its
*pairing*, the map `s ↦ (a s + b)/(c s + d)` of the script's model (the disk
or the half-plane) that takes a point beyond the side back across it. The
side itself is halfway between the polygon's center and the point that the
pairing takes to the center (so the polygon is the Dirichlet polygon about
its center, when the pairings generate the group and include each one's
inverse). The center is the middle of the model (0, or `i`), or
`centered at`, which no pairing may fix. Further rows of the table are the
script's own (to keep data about each side, say). A tool can write the
table, and the viewer redraws. A table with nothing in it yet folds
nothing; one that can't be used (a pairing that isn't invertible, doesn't
take the plane to itself, or fixes the center) pauses the viewer, which
says what's wrong with it.

Besides its folded point, a viewer with a group has:

- `side_distance`: the hyperbolic distance from the point to the nearest
  side of the polygon. A pixel's hyperbolic size is `2 pixel_size / (1 -
  |z|²)` in the disk and `pixel_size / im(z)` in the half-plane, so
  `side_distance < 1.5 * that` draws the tiles' edges 3 pixels wide.
- `side_index`: which side that is (its column of the table).
- `fold_count`: how many sides the pixel's point was moved across to reach
  the polygon. (This one depends on where the view is, not just on the
  point of the surface.)

Its tools' points are folded too, and their drawings are drawn in each tile
on the screen that's large enough to see, though not in tiles shown much
larger than the polygon itself. A drawing's copy is the same shape moved to
that tile, so it's larger or smaller with the tile, except a circle whose
radius is in pixels (a marker: see "Drawing circles"), which is the same
size in every tile. The view is kept *reduced*: after each move, its center
is folded back into the polygon, which shows the same picture but keeps the
view's numbers small, however far it's moved.

#### Showing only the fundamental domain

A viewer with a lattice or a group shows all of its tiles, but it can
instead show only its fundamental domain (the parallelogram, or the
polygon), with the rest of the plane greyed out: the picture outside it
is still drawn, but faded toward grey. `tiled: false` in its `setup:` starts
it that way, and its menu's "Show fundamental domain" switches between the
two (as `set viewer tiled to false` does in a scenario). Which one it
shows is saved with the project, when it isn't what its header says.

While it shows only its domain, its tools' drawings are only drawn in the
domain, not copied into the other tiles; and a viewer with a group doesn't
reduce its view, so the domain stays put as the view moves.

### Colorizers

A viewer script often only needs to say what to compute, like

```
iterate z ⟼ z² + C until z escapes
```

and leave the coloring to a *colorizer*: a small piece of script that
runs at the end of the viewer's code and sets `color`. Each viewer has
one, which can be changed from the viewer's menu (under "Colorizer"),
and which the project file remembers.

When nothing says which colorizer a viewer uses, it gets `Manual` if its
script sets `color` itself, and `Rainbow` if it doesn't. A viewer can
name its own default with the `colorizer:` setting:

```
@viewer "Julia set"
setup:
  colorizer: Smooth
iterate z ⟼ z² + C until z escapes
```

The built-in colorizers are:

| Colorizer | Parameters | What it does |
|---|---|---|
| `Manual` | | Nothing: the viewer's script sets `color`. |
| `Rainbow` | `t = iterations / color_speed` | Points that escape cycle through the rainbow (or the Arenberg wheel); the rest are black. |
| `Escape time` | `t = iterations / period` | Like `Rainbow`, with a choice of palettes (or two colors of your own), optionally shaded by iteration count. |
| `Smooth` | `z` | Continuous color by escape time, without bands, from a choice of palettes. |
| `Binary decomposition` | `z` | Smooth or banded color by escape time, in different colors where `z` ends up in the upper and lower half-planes; this outlines the external rays. |
| `Glow` | | Blends between two colors by how close the iteration count came to the iteration limit. |
| `Autocolor` | `z` | Gives each point `z` ends up at its own color, the first time it's seen (see "Automatic colors"), shaded by iteration count: the basins of a Newton's method, without knowing its roots. Every viewer using it shares the same colors. Turn off its "Allow new autocolor entries" setting (`allow_new ⭠ false` in a `coloring:` block) for a viewer that should only use the colors other viewers found, like a parameter plane, whose points are all different; such a viewer blends the colors for a point near none of them, or, with "Blend when no matching point" (`blend_misses`) off, gives it the group's miss color. |

Points where the loop gave up (`stuck`) are black by default; most
colorizers have a "Color when the loop gives up" setting.

#### Arguments

Some colorizers have parameters, written in parentheses after the name.
A parameter that isn't given an argument uses its default value, if it
has one, or else the viewer's variable of the same name. So `Smooth`
uses the viewer's `z`, and `Smooth(w)` uses `w` instead; `Rainbow`
colors by iteration count, and `Rainbow(arg z / (2π))` colors by the
angle of `z`, which is a good way to show the basins of a Newton's
method:

```
@viewer "Newton's method"
setup:
  colorizer: Rainbow(arg z / (2π))
iterate z ⟼ z - (z³ - 1) / (3 z²) until z stops
```

Arguments can be any expressions, using any of the viewer's variables
and functions.

The viewer menu's "Colorizer" submenu lists the colorizers the viewer can
use, with the one in use checked. Picking one with parameters uses the
viewer's variables of the same names, if it has them all; if not (its item
ends in "..."), it asks for the arguments first. "Arguments..." changes the
arguments of the colorizer in use.

#### Colorizer settings

A colorizer's settings (like `Rainbow`'s "Iterations per color cycle")
appear on the viewer's page of the configuration window's "Color
settings", and each viewer has its own copy of them. A viewer can change
their defaults with a `coloring:` block inside its `setup:`:

```
@viewer "Mandelbrot set" over C
setup:
  colorizer: Smooth
  coloring:
    palette ⭠ "Two colors"
    color1 ⭠ red
    period ⭠ 100
z ≔ 0
iterate z ⟼ z² + C until z escapes
```

A setting with a list of choices (like `palette`) is given its choice's
name, in quotes. The `coloring:` block is for the viewer's default
colorizer: if another one is chosen from the menu, the block is ignored.
"Reset to defaults" in the configuration window goes back to the values
in the `coloring:` block, and to the viewer's default colorizer.

#### Writing a colorizer

A project can define colorizers of its own, with `@colorizer` stanzas.
A `@colorizer` stanza has the colorizer's settings, declared like a
`@config` stanza's variables, followed by its code as a block called
`colorize`:

```
@colorizer "Smooth gradient"
setup:
  description: "Smooth color between two colors."
period : ℝ as "Color period" ≔ 20
inside : Color as "Interior color" ≔ black

define colorize(z):
  if z escaped:
    m ≔ iterations + 1 - log (log |z| / log escape_radius) / log 2
    color ⭠ blend (cos (π m / period)², light yellow, dark blue)
  else:
    color ⭠ inside
```

Its code runs at the end of the viewer's code, so it can use the
viewer's `iterations` and `stuck`, the configuration, and anything
defined in a `@common` stanza. Its parameters work like a code block's
(see "Defining code to run"), and can have default values, which can use
the colorizer's settings and its earlier parameters:

```
define colorize(t = iterations / period, u = t + offset):
```

The names a colorizer declares (its settings, parameters, and variables)
are its own: they can't clash with the viewer's, even if the viewer uses
the same names. A `@colorizer` can have the same name as a built-in one,
and is used instead of it.

### Tool scripts

A tool responds to the user's input (clicks, drags, button presses, and so
on) by running *handlers*. Its header names it and says which viewer it's
for, and, if it has one, its keyboard shortcut:

```
@tool "Trace" for "Julia set" with shortcut t
```

Without `for`, a tool is for the project's only viewer; with several
viewers, it has to say. A `setup:` block after the header can give it an
`icon:` and a `draw layer:` (a whole number: tools with higher layers draw
over those with lower ones). Then come its own settings (declared as in
`@config`, shown in a panel while it's selected), and its handlers. Each
handler starts with an `on <event>:` line and is followed by an indented
body, the same way an `if:` or `until:` block is written in ordinary
script code:

```
@tool "Trace" for "Julia set" with shortcut t
on refresh:
  erase

on deactivated:
  erase

on click:
  z := click
  use white for line
  erase
  prevZ : C := z
  until z escapes:
    prevZ <- z
    draw point at z
    z <- z^2 + C
    draw line from z to prevZ
```

The available headers are:

| Header | Fires on |
|---|---|
| `on refresh:` | the viewer redrawing (e.g. after panning or zooming) |
| `on activated:` / `on deactivated:` | the tool being selected / deselected |
| `on click:` | a single click; and a drag, if there's no `on drag:` |
| `on double-click:` | a double-click |
| `on drag:` | a drag in progress (each time the pointer moves) |
| `on drag-finished:` | a drag ending |
| `on button "<label>":` | a configuration button with the given label being pressed |
| `on timer "<name>" every <N> ms:` | a repeating timer firing |

A handler for a click or a drag is given the point under the mouse, by
a keyword that means that point only in the handlers it belongs to:

| Keyword | In | Is |
|---|---|---|
| `click` | `on click:`, `on double-click:` | the point clicked (or, in `on click:` handling a drag, where the pointer is now) |
| `drag start` | `on drag:`, `on drag-finished:` | where the drag started |
| `drag end` | `on drag:`, `on drag-finished:` | where the pointer is now, or where the drag ended |

The point is the kind of point the viewer has: a complex number in a
complex viewer, a pair of real numbers in a real viewer (`(x, y) :=
click`), and a point of `Ĉ` in a sphere viewer, ∞ included (see "The
Riemann sphere: Ĉ and ℙ¹"). To give it a name of your own, declare one:
`w := click`. A handler doesn't see its viewer's own variable, which is
the viewer's, for each pixel: not `z`, and in a parameter plane, `C` is
the configuration's value, not the point clicked. Using a
keyword outside its handlers is an error that says where it can be
used; and none of them can be a script's own name.

A tool with `on click:` and no `on drag:` runs `on click:` as the mouse
is dragged too, with `click` where the pointer is: the right thing for a
tool that follows the pointer, like Trace above. A tool with neither
leaves drags to move the view.

A tool script can have at most one block for each of `refresh`,
`activated`, `deactivated`, `click`, `double-click`, `drag`, and
`drag-finished`, but any number of distinctly-named `button` and `timer`
blocks.

### Overlays

A viewer can have one *overlay*: drawings that are always shown over the
viewer, whichever tool is selected (or none), below every tool's own
drawings. It's an `@overlay` stanza, with an `on refresh:` block:

```
@overlay for "Mandelbrot set"
on refresh:
  erase
  use yellow for fill
  draw filled circle at C with radius 5 pixel_size
```

Its `on refresh:` block runs when the project opens, whenever the viewer's
view changes, and whenever any configuration value changes, so what it
draws follows the parameters even when they're changed somewhere else
(another viewer's tool, or the configuration window). An overlay's header
only says which viewer it's for (it's never selected, so it has no shortcut);
a viewer has at most one.

An overlay can also have buttons, for actions that belong to the viewer
rather than to a tool, such as filling a table over the window. They're its
only declarations (it has no panel, and keeps no state of its own: what a
button computes goes in `@config` variables), each with its `on button`
block, and an optional shortcut key:

```
@overlay for "c plane"
button "Fill" with shortcut f
button "Reset"
on refresh:
  erase
  draw filled circle at c with radius 5 pixel_size
on button "Fill":
  run fill_plane
on button "Reset":
  reset crits to (0, 0, 0)
```

They're in the viewer's tool menu, after its tools, and a button's key
presses it. Pressing one runs it whatever tool is selected, and that tool
stays selected. A slow button can be stopped, as a tool's handler can, with
no effect. A key does one thing in a viewer: two tools, or a tool and a
button, can't share one, and `n`, `?`, `<`, `>`, `^`, `@` and `=` are the
viewer's own. Only an overlay's buttons have keys (a tool's are in its panel).

A button, a tool's or an overlay's, can say when it can be pressed, with
`enabled if` and a truth value (after its key, if it has one). It's greyed
out while that doesn't hold, and its key does nothing; on hover, a tool's
button (and, on the web, an overlay's menu item) shows what it needs. The
condition can use the configuration's values, `@common`'s values and
one-line functions, and `escapes` and `vanishes`; a tool's button can use
the tool's own values too:

```
@tool "Monodromy" for "a plane" with shortcut m
path : List of C := []
button "Compute" enabled if length(path) >= 3
button "Clear" enabled if length(path) > 0
```

`press button` in `fsrun` fails for a greyed-out button.

An overlay can have timers too, `on timer "name" every N ms:` blocks, as a
tool can. A tool's timers tick only while it's selected; an overlay's tick
whatever tool is selected, while the viewer can be seen (its window is open
and not minimized, and its `show if:` holds), and not while a movie is
being recorded. With no state of its own, an animation keeps what changes
in `@config` variables:

```
@config "Animation"
phase : R := 0

@overlay for "Dynamical plane"
on timer "spin" every 50 ms:
  phase <- phase + 0.1
on refresh:
  erase
  draw filled circle at exp(i phase) with radius 5 pixel_size
```

A tick that runs long can be stopped, which stops the overlay's timers
until the project is opened again (as does one that fails).

### Drawing commands

In some contexts, a script might have the ability to draw annotations
on a viewer. For example, custom-defined tools can run scripts in
response to user input, and mark on the view in response.

All points that appear in drawing commands are in the coordinates of the
model; you don't have to worry about converting from model coordinates
to window coordinates.

Points can be specified either with ordered pairs of real numbers, or
with complex numbers which will be interpreted as ordered pairs. A tool
of a sphere viewer (`on the sphere`) draws at points of `Ĉ` (see "The
Riemann sphere: Ĉ and ℙ¹"), ∞ included: a complex number is the point it
is on the sphere.

Shapes are drawn in the geometry of the viewer they're in: a line is the
viewer's own shortest path between two points, and a circle's radius is
measured as that viewer measures distances (see "Drawing lines" and
"Drawing circles"). A rectangle is a shape of the plane, so only a tool of
a viewer of the plane (complex or real) can draw one.

#### Setting the pen color
Drawing commands work with a virtual pen that can have a stroke color, used
to draw lines and curves, and a fill color, used to fill regions. To set the
stroke color to `red`, use the command

```
use red for stroke
```

(Alternatively, you can write `use red for line`). To set the fill color to
`blue`,

```
use blue for fill
```

#### Marking points

To draw a point in the view at point `z`, use the command

```
draw point at z
```

Points are drawn using the stroke color. The point can either be given by
a complex number or by an ordered pair of real numbers.

#### Drawing lines

To draw a line in the view from point `z` to point `w`, use the command

```
draw line from z to w
```

Lines are drawn using the stroke color. The points can either be given by
complex numbers or by ordered pairs of real numbers.

A line is the shortest path between its ends in the viewer's own geometry:

- in the plane, a straight segment;
- on the sphere (`on the sphere`), the shorter arc of the great circle through
  the two points, which can go through ∞ (between two opposite points,
  every great circle through them is as short, and it takes one);
- in the hyperbolic plane (`on the disk` or `on the half-plane`), the hyperbolic
  segment: an arc of a circle that meets the disk's edge (or the
  half-plane's real axis) at right angles, or a straight segment when it's
  in line with the middle of the disk (or vertical, in the half-plane).

#### Drawing rectangles

To draw an empty rectangle in the view with opposite corners `z` and `w`,
use the command

```
draw rectangle from z to w
```

Or to make the rectangle filled:

```
draw filled rectangle from z to w
```

The boundary of the rectangle will be drawn using the stroke color, and
the rectangle will be filled with the fill color. The points can either
be given by complex numbers or by ordered pairs of real numbers.

Only a tool of a viewer of the plane can draw a rectangle: on the sphere
or in the hyperbolic plane, it's an error (draw lines or circles there).

#### Drawing circles

To draw an empty circle in the view with center `z` and radius `r`,
use the command

```
draw circle at z with radius r
```

Or to make the circle filled:

```
draw filled circle at z with radius r
```

The boundary of the circle will be drawn using the stroke color, and
the circle will be filled with the fill color. The center can either
be given by a complex number or by an ordered pair of real numbers.

The radius is a distance as the viewer measures it: in the plane, the
usual one; on the sphere, the chordal distance (see `chordal`), so a
circle about ∞ is drawn too; in the hyperbolic plane, the hyperbolic
distance (for the metric of curvature -1), so a circle of the same radius
looks smaller nearer the edge of the disk.

A circle like that is a shape of the viewer's geometry: it grows when you
zoom in. For a marker, a dot that stays the same size on the screen, give
the radius in pixels:

```
draw filled circle at z with radius 4 pixels
```

It's 4 pixels in radius at any zoom, wherever `z` is shown: on the sphere,
in the hyperbolic plane, and in each tile of a group (see "Groups: tilings
and surfaces"). (Here `pixels` is always the unit, even in a script with a
variable called `pixels`: see "Names".)

#### Drawing text

To write a text annotation into the view at the point `z`, use the command

```
write "Hello, world" at z
```

The text will be drawn using the stroke color, with text centered at the given point.

You can build up the text from smaller parts using the `text` function, which
concatenates its arguments together:

```
write text("Here is ", z) at z
```

Inside quoted text, write `\"` for a quotation mark, `\\` for a backslash,
`\n` for a line break, and `\t` for a tab:

```
write "She said \"hi\"" at z
```


### Lists

In some contexts, scripts can make use of lists of values instead of being
limited to just scalar data. Lists are available everywhere *except for*
in viewer scripts. In the future this limitation could be lifted; please
 [open an issue](https://github.com/matt-noonan/FractalStream/issues) if you
 have a use-case for lists in viewer scripts.

 List values in FractalStream scripts are written as a `,`-separated sequence
 of elements enclosed in square brackets `[` / `]`.
 When entering or displaying a list in the user interface, the outer brackets are omitted. This lets users of your script write things like `1, 2, 3` in an input box instead of `[1, 2, 3]`.

All lists in FractalStream are *homogeneous*, meaning that the elements of a list
 must all have the same type. For example, you can have `[1, 2, 3]`
 (a `List of ℤ`), or `[1, 2, i]` (a `List of ℂ`), or even `[ [1], [2,3] ]`
 (a `List of (List of ℤ))` but not `[ 1, [2,3] ]` because it mixes elements
 of different types.

A list never converts to a list of another type: a `List of ℤ` can't be
used where a `List of ℝ` is wanted. A list declared without a type takes
the type it needs instead. After

```
xs := [1, 2]
ys := xs
ys <- append(ys, 2.5)
```

`ys` is a `List of ℝ`, and so is `xs`, since its value becomes `ys`'s. Had
`xs` been declared `xs : List of ℤ`, `ys := xs` would be an error.

An item given a type needs parentheses, `[(k : R), 2]`: `[a : b]` is a
point of ℙ¹ (see "The Riemann sphere: Ĉ and ℙ¹").

#### Length of a list

The length of a list can be obtained through the `length` operator:

```
myList : List of Z := [3, 1, 4, 1, 5, 9, 2]

x : Z := length(myList)
# x is now 7
```

#### Indexing into a list

To read a specific element out of a list, use the `@` operator. **NOTE:**
lists in FractalStream use 1-based indexing!

```
fibs : List of Z := [0, 1, 1, 2, 3, 5, 8]

x : Z := fibs @ 4
# x is now equal to 2
```

Attempting to use a non-positive index or an index larger than the length of the list will cause your script to terminate.

In addition to normal list indexing, you can also cyclically index into a
list using the `@@` operator:

```
digits : List of Z := [3, 1, 4, 1, 5, 9, 2]

x : Z := digits @@ 10
# x is now equal to 4

x <- digits @@ -1
# x is now equal to 9
```

`@@` allows for negative indices, but will still cause your script to terminate
if the list is empty.

#### Appending, prepending, and joining lists

Several lists can be concatenated together using the `join` operator, which
can receive two or more lists:

```
myList1 : List of Z := [1,2]
myList2 : List of Z := [3,4,5]
myList3 : List of Z := [6]

myList1 <- join(myList1, myList2, myList3)
# myList1 is now [1,2,3,4,5,6]
```

Two common special cases have been given their own names: `append(myList, x)`
is equivalent to `join(myList, [x])`, and `prepend(myList, x)` is equivalent
to `join([x], myList)`.

#### Removing items from a list

You can remove all items that match a certain predicate from a list using
the `remove` command. It takes two arguments: the first is a list, and the
second is a predicate used to determine which elements are removed.

```
myList : List of Z := [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]

myList <- remove(myList, item ⟼ mod(item, 2) = 0)

# now myList is [1,3,5,7,9]
```

#### Transforming a list

You can apply a function to all items in a list using the `transform`
command. It takes two arguments: the first is a list, and the second is
a transformation that will be applied to each list element.

**NOTE:** Currently the function must be of the form `T -> T` for some type `T`.
In the future this restriction could be lifted; please
 [open an issue](https://github.com/matt-noonan/FractalStream/issues) if you
 have a use-case for a type-changing transformation.

```
myList : List of Z := [1, 2, 3, 4, 5]

myList <- transform(myList, x ⟼ x^2)
# now myList is [1, 4, 9, 16, 25]
```

#### Finding an element in a list

The `find` function can be used to find the first element of a list
that matches some predicate. You must supply a fallback value to use
when no items in the list match your predicate.

```
myList : List of Z := [1, 2, 3, 4, 5]

x : Z := find(myList, item ⟼ item^2 > 10, 17)
# x is now 4

x <- find(myList, item ⟼ item^2 > 100, 17)
# x is now 17
```

For more complex situations, there is also the `with first ... matching`
command that can be used to run some commands on the first value of a list
that matches some predicate, and optionally run some other commands if no
such value exists.

```
myList : List of Z := [1, 2, 3, 4, 5]

x : Z := 0
y : Z := 0

with first item matching item^2 > 10 in myList:
  x <- item
else:
  y <- 1

# x is now 4, y is still 0

with first item matching item^2 > 100 in myList:
  x <- item
else:
  y <- 1

# x is still 4, but now y is 1
```

#### Iterating over items in a list

To run some code for each item in a list, you can use the `for each ... in`
command:

```
myList : List of Z := [1, 2, 3, 4, 5]

sum : Z := 0
for each x in myList:
  sum <- sum + x

# sum is now 15
```

A list of tuples can have each item taken apart as it comes:

```
for each (z, k) in [(0, 1), (i, 2)]:
  draw circle at z with radius k pixel_size
```

`previous item` is the item before this one (and, on the first pass,
the item itself), so a list of points can be drawn as a path:

```
for each p in points:
  draw line from previous p to p
```

and `previous z`, of a part of an item taken apart, is that part of the
item before.

**NOTE:** `for each` loops are not subject to the special iteration limits
that apply to `while`, `until`, and `iterate`. The `for each` loop will
always process each element of the list.

### Tables

A *table* is a grid of values of one type, all stored together: a
`Table 2 of C` is a 2-dimensional grid of complex numbers. Tables are for
data that tools work out ahead of time for viewers to look up, especially
data that one pixel can't work out on its own, like values carried over
from neighboring points. A tool fills a table in, and every viewer can
read it.

A table can hold integers, reals, complex numbers, truth values, or
colors, or tuples of them, in any number of dimensions (`Table 1 of R`,
`Table 3 of Z`, `Table 2 of C x Z`, ...).
It's declared in `@config`, without a default value, since it starts out
empty (with size 0). It has no field in the configuration window. It's kept
when the project is rebuilt (after editing its script, say) if the new
script declares it with the same name and type:

```
@config "Parameters"
saddle : Table 2 of C
```

Saving a project can save what its tables hold, too: when any table holds
something, the app asks whether to, and says how big they are. A table
that's saved is put back when the project is opened again, as long as the
script still declares it with the same name and type. (Running a project
with `fsrun` starts from the script alone, without the saved tables or
configuration values, unless a scenario asks for the tables with
`load saved table T` or `load all saved tables`: see
[SCENARIO_LANGUAGE.md](SCENARIO_LANGUAGE.md).)

#### Reading a table

`T @ (j, k)` is the value in column `j` and row `k` of a 2-dimensional
table `T`. Like lists, tables count from 1: `T @ (1, 1)` is the cell at the
top left, columns go to the right, and rows go down. A table with `n`
dimensions takes `n` integers, written as a tuple (`T @ k` for a
1-dimensional table). Reading outside the table is an error, as it is for
a list: the pixel is drawn magenta, or a tool's changes are discarded.

Every table also has a place in the plane (see "Filling in a table"), so
`T @ point z` is the value in the cell that the point `z` is in. A point
can be a complex number or, as in a real viewer, a pair of real numbers:
`T @ point (x, y)` is the same as `T @ point (x + y i)`, and so it is
everywhere a table takes a point (`(x, y) in T`, `table_cell(T, (x, y))`,
writing `T @ point (x, y) <- v`, and the corners of `reset ... from
(x0, y0) to (x1, y1)`). `table_point` gives a complex number either way. Each
cell covers a small rectangle, so the cells of a table laid over a
viewer's window are its pixels. A point on the line between two cells is
in the one to the right of it, or below it (as a pixel's top left corner
is in that pixel), and a point on the table's edge is in the cell along
that edge, so the table covers its whole rectangle, edges included. (A
table over the square from `0` to `1 + i` takes every point that
`mod(x, 1), mod(y, 1)` gives.) A point outside the table is an error,
like reading out of range.

It's a table's first two dimensions, its columns and rows, that are laid
out in the plane. A table with more dimensions than that has *layers*
over the plane: in a `Table 3 of C`, `T @ (j, k, m)` is column `j` and row
`k` of layer `m`. So `point z` stands for the first two indices, and the
others follow it:

```
crit @ (point C, m)        # layer m, at the parameter C
```

A 1-dimensional table has no points.

To look up a point that may be off the table, give a value to use there
instead with `else`:

```
color <- rainbow(saddle @ point C else 0)
```

`T @ point z else v` is `v` when `z` is off the table, and the cell's
value otherwise; with layers, it's `T @ (point z, m) else v`. The `else` part is a single value, like the right side of
`*`: `T @ point z else 0 + 1` adds 1 to whichever it is, so put anything
longer in parentheses. (An `if c then T @ point z else v` is still an
ordinary if/then/else.)

There's more about where a table is in the plane (with layers, these are
about the first two dimensions):

- `z in T` is whether the point `z` is on the table.
- `table_cell(T, z)` is the cell that `z` is in, as a pair of indices
  `(j, k)`, even for a point off the table (then `j` or `k` is less than 1,
  or more than the table's size).
- `table_point(T, (j, k))` is the point at the center of the cell `(j, k)`,
  for any `j` and `k`.

So a tool can find the cell a point is in, and the point a cell is at,
without working them out from the table's corners:

```
if crit_c in T:
  (j, k) := table_cell(T, crit_c)
  z := table_point(T, (j + 1, k))   # the center of the next cell to the right
  ...
```

`table_size(T)` is the table's size: an integer for a 1-dimensional table,
or a tuple with one integer per dimension. A table that hasn't been filled
in yet has size 0:

```
(w, h) := table_size(saddle)
color <- if w = 0 then grey else ...
```

#### Tables of tuples

A table of tuples, like a `Table 2 of C x Z` (or `Table 2 of (C x Z)`),
holds a tuple in each cell, which is read and written whole. Take one
apart as you would any tuple:

```
@config "Critical points"
crits : Table 2 of C x Z    # a critical point, and whether it was found

@viewer "c plane" over c
(crit, found) := crits @ point c else (0, 0)
```

and write it with a tuple, as in `crits @ (j, k) <- (w, 1)`. There's no
way yet to write just one part of a cell's tuple: read the cell, and
write it back with that part changed.

#### Slices

A `*` in place of an index stands for every index along that dimension.
With one `*`, the result is a list: `T @ (j, *)` is column `j` of a
2-dimensional table, from the top down, and `crit @ (point C, *)` is the
value at `C` in each layer, from the first. All of a 1-dimensional table
is `T @ *`.

```
values := crit @ (point C, *)
n := length(values)
```

A slice with more than one `*` isn't a value you can hold, but a tool can
copy it onto another slice (see below).

#### Filling in a table

Only a tool can change a table; a viewer can only read one. A tool lays a
table out afresh with `reset`, which gives it a size and a place in the
plane, and fills it with zeros (`false`, or black), whatever it held
before:

```
reset T to (viewer_width, viewer_height)
```

This lays the table over the tool's viewer window: with the viewer's own
size, as here, cell `(j, k)` is the pixel in column `j - 1` and row `k - 1`
(pixels count from 0), and with another size the cells are stretched to
cover the window. To cover some other rectangle of the plane, give its
top left and bottom right corners:

```
reset T to (200, 100) from -2 + i to 2 - i
```

(The size must be in parentheses here, or be a single name or number.)
The corners are the outer corners of the table's corner cells, so here
the 200 columns split the width 4 evenly, and the 100 rows the height 2.
Cell `(1, 1)` is the top left one; columns go to the right, and rows go
*down* the plane, as a picture's do. So cell `(1, 1)` is centered at
`-2 + i` plus half a cell, `-1.99 + 0.99 i`, and `table_point(T, (1, 1))`
says so.
A table with layers is reset the same way, with one more size for
each further dimension: `reset crit to (viewer_width,
viewer_height, 4)` lays 4 layers over the window.
To start every cell with some other value than zero, add `filled with`
at the end:

```
reset status to (viewer_width, viewer_height) filled with -1
```

Then the tool writes the table's cells with `<-`:

```
T @ (j, k) <- v
T @ point z <- v
```

Writing outside the table is an error, and the tool's changes are
discarded.

With layers, `T @ (j, k, m) <- v` and `T @ (point z, m) <- v` write the
cell in layer `m`. A slice with one `*` is written from a list with one
item for each of its cells, in order, and a list of another length is an
error:

```
crit @ (point c, *) <- [z1, z2, z3]
```

A slice is copied onto another slice of the same shape (the same numbers
of cells along each `*`, in order), of the same table or another one with
the same kind of elements:

```
crit @ (*, *, 1) <- crit @ (*, *, 2)    # layer 2, copied onto layer 1
crit @ (*, *, 3) <- saddle @ (*, *)     # a 2-dimensional table, onto layer 3
```

A tool can also change a table's size, with `resize`:

```
(w, h, n) := table_size(crit)
resize crit to (w, h, n + 1)     # one more layer
```

The table stays where it was in the plane: cell `(1, 1)` is in the same
place, and so is every cell it still has, with its value. New cells are
zeros, or, with `filled with v` at the end, `v`. So more columns or rows
are added at the right or the bottom, and fewer take them away there.
Resizing never moves a table's top left corner; to lay it out somewhere
else, `reset` it.

To drop a layer, copy the ones after it down, and shrink the table:

```
(w, h, n) := table_size(crit)
for each m in range(k, n - 1):
  crit @ (*, *, m) <- crit @ (*, *, m + 1)
resize crit to (w, h, n - 1)
```

A tool's changes to a table only take effect when its handler finishes
without an error, like its changes to any other configuration variable;
then every viewer that reads the table is drawn again. A viewer that's
drawing while the tool runs keeps the table it started with: writing a
table that viewers may be reading writes a copy of it. (The same goes for
a table that another variable holds: after `U := T`, writing `T` leaves
`U` as it was.)

For example, this tool works out a value for every pixel of a parameter
plane, and a dynamical plane looks up the value at its own parameter:

```
@config "Parameters"
C : C := 0
data : Table 2 of C

@viewer "Parameter plane" over C
(w, h) := table_size(data)
color <- if w = 0 then grey else rainbow(arg(data @ point C) / (2 pi))

@viewer "Dynamical plane"
...  # can read `data @ point C`

@tool "Compute" for "Parameter plane"
on click:
  reset data to (viewer_width, viewer_height)
  for each j in range(1, viewer_width):
    for each k in range(1, viewer_height):
      data @ (j, k) <- ...  # the value for pixel (j - 1, k - 1)
```
