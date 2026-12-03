format: 1
script: |
  @config "Hénon parameters"
  c : ℂ as "c =" ≔ -1.17
  a : ℂ as "a =" ≔ 0.3

  @config "Slice"
  m : ℂ as "Slope:" ≔ 0
  b : ℂ as "Intercept:" ≔ 4

  @common
  # The Hénon map
  H(x, y) ≔ (x² + c - a y, x)

  # The complex line y = m x + b in ℂ², parameterized by x: each point
  # colored by its escape time under H
  @viewer "Slice" over x
  y ≔ m x + b
  iterate (x, y) ⟼ H(x, y) until (x, y) escapes

  # The parameter planes, for choosing c and a ("Select c", "Select a"):
  # axes and the unit circle, with the parameter marked
  @common
  crosshair(z) ≔ ||z| - 1| < 2 pixel_size or |re z| < 2 pixel_size or |im z| < 2 pixel_size

  @viewer "c plane" over c
  color ⟵ if crosshair(c) then black else white

  @tool overlay for "c plane"
  on refresh:
    erase
    use red for fill
    draw filled circle at c with radius 5 pixels

  @viewer "a plane" over a
  color ⟵ if crosshair(a) then black else white

  @tool overlay for "a plane"
  on refresh:
    erase
    use red for fill
    draw filled circle at a with radius 5 pixels
metadata:
  title: Hénon slices
  description: 'The complex Hénon map H(x, y) = (x² + c - a y, x), seen on a complex
    line in ℂ²: the “Slice” viewer shows the line y = m x + b (“Slope” and “Intercept”),
    parameterized by x, colored by how fast each point escapes. Choose c and a by
    clicking on their planes.'
  preview-commands: |
    capture viewer "Slice" as preview
  preview: |
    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
