format: 1
script: |
  @config "Parameters"
  C : ℂ ≔ 0
  λ : ℂ ≔ 0
  off_disc : Boolean ≔ false

  @common
  multiplier_color(μ) ≔ hsl((1 + arg(μ) / π) / 2, 1, 1 - 0.9 |μ|)

  function find_multiplier(c):
    found, z, period ≔ find_cycle(z ⟼ z² + c, 0, 10000, 100, (x,y) ⟼ |x-y| < 0.000001, x ⟼ not (x escapes))
    μ ≔ 0
    if found:
      μ ⟵ ⅆ(compose(z ⟼ z² + c, period, z))/ⅆz
    find_multiplier ⟵ found, μ

  @viewer "z plane"
  iterate z ⟼ z² + C until z escapes

  @viewer "C plane" over C
  z ≔ 0
  iterate z ⟼ z^2 + C until z escapes
  if z escaped:
    color ⟵ light light rainbow(iterations / 20)
  else:
    found, μ ≔ find_multiplier(C)
    color ⟵ if found then multiplier_color(μ) else grey

  @viewer "λ plane" over μ
  color ⟵ if |μ| > 1 then black else multiplier_color(μ)

  @tool overlay for "λ plane"
  on refresh:
    erase
    use black for line
    draw point at 0
    if not off_disc:
      use white for line
      draw point at λ

  @tool "Compute multiplier" for "C plane" with shortcut m
  on click:
    w ≔ click
    off_disc ⟵ true
    λ ⟵ 0
    found, μ ≔ find_multiplier(w)
    if found:
      C ⟵ w
      λ ⟵ μ
    else:
      λ ⟵ 0
    off_disc ⟵ not found
metadata:
  title: Uniformization of hyperbolic components
  description: This script demonstrates the Douady-Hubbard multipler theorem, which
    uniformizes each bulb of the Mandelbrot set via the multiplier of the attracting
    cycle for each parameter C.
  preview-commands: |
    select viewer "C plane"
    capture viewer "C plane" as preview
  preview: |
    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
    I/GV+H8WOPOQm4GtRgAAAABJRU5ErkJggg==
