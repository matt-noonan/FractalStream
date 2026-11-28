format: 1
script: |
  @common
  f(x) ≔ x² + b

  @config "Parabola settings"
  b : ℝ ≔ -9/10
  cobweb_steps : ℤ ≔ 50

  @viewer "Real quadratic dynamics" over (x, y)
  if |y - f(x)| < pixel_size or |y - x| < pixel_size:
    color ⟵ blue
  else if |x| < pixel_size or |y| < pixel_size:
    color ⟵ black
  else:
    color ⟵ white

  @tool "Cobweb" for "Real quadratic dynamics"
  on refresh:
    erase
  on click:
    (x, y) := click
    erase
    use red for line
    y ⟵ f(x)
    draw line from (x,0) to (x, y)
    repeat cobweb_steps times:
      draw line from (x, y) to (y, y)
      x ⟵ y
      y ⟵ f(x)
      draw line from (x, x) to (x, y)
metadata:
  title: Cobweb diagrams
  description: Draw interactive cobweb diagrams for the real dynamical system x ->
    x^2 + b
  preview-commands: |
    select viewer "Real quadratic dynamics"
    select tool "Cobweb"
    click at (-1.3125, 0.0)
    capture viewer "Real quadratic dynamics" as preview
  preview: |
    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
