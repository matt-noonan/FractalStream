format: 1
script: |
  @common
  f(z) ≔ (|re z| + i |im z|)² + C

  @config "Configuration"
  C : ℂ as "Selected value of C:" ≔ -0.1226 + 0.7449i
  initialZ : ℂ as "Initial value for dynamics:" ≔ 0

  @viewer "Parameter plane" over C
  z ≔ initialZ(C)
  iterate z ⟼ f(z) until z escapes

  @viewer "Dynamics"
  iterate z ⟼ f(z) until z escapes

  @tool "Trace" for "Dynamics" with shortcut t
  on refresh:
    erase
  on deactivated:
    erase
  on click:
    z := click
    use white for line
    erase
    until z escapes:
      draw point at z
      z ⟵ f(z)
      draw line from z to previous z
metadata:
  title: Non-holomorphic dynamics
  description: This is an example of a non-holomorphic dynamical system on the complex
    plane, known as the “burning ship” fractal. See https://en.wikipedia.org/wiki/Burning_Ship_fractal
    for references.
  preview-commands: |
    select viewer "Parameter plane"
    capture viewer "Parameter plane" as preview
  preview: |
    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
    wIDbEIABt/8HEUPkTfE6tTIAAAAASUVORK5CYII=
