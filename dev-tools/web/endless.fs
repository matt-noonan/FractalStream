# For dev-tools/web/check-tools.mjs's `stop` section: handlers that never
# finish (a click, an `on refresh:`, an overlay's button, an overlay's
# timer once `tick_mode` is 2, and an overlay, once `hang` is set), and
# ones that do (Count, the overlay's Bump, and its timer counting `ticks`
# while `tick_mode` is 1), to see that clicks work after a stop. (A
# `while` loop stops at the iteration limit unless it says `up to N times`;
# nested, these two never finish in practice.)
format: 1
script: |
  @config "Configuration"
  count : Z := 0
  hang : Boolean as "Hang the overlay" := false
  ticks : Z := 0
  tick_mode : Z as "Ticks (0: off, 1: count, 2: hang)" := 0

  @viewer "V"
  color <- grey

  @viewer "W"
  color <- grey

  @overlay for "W"
  button "Bump" with shortcut b
  button "Spin"
  on refresh:
    erase
    x : R := 0
    while hang and x >= 0 up to 2000000000 times:
      while x >= 0 up to 2000000000 times:
        x <- x + 1
    draw point at 0
  on button "Bump":
    count <- count + 10
  on timer "tick" every 50 ms:
    if tick_mode = 1:
      ticks <- ticks + 1
    else if tick_mode = 2:
      x : R := 0
      while x >= 0 up to 2000000000 times:
        while x >= 0 up to 2000000000 times:
          x <- x + 1
  on button "Spin":
    count <- 1000
    x : R := 0
    while x >= 0 up to 2000000000 times:
      while x >= 0 up to 2000000000 times:
        x <- x + 1

  @tool "Mark" for "W" with shortcut m
  on click:
    pass

  @tool "Loop" for "V" with shortcut l
  on click:
    count <- 100
    x : R := 0
    while x >= 0 up to 2000000000 times:
      while x >= 0 up to 2000000000 times:
        x <- x + 1
    draw point at 0

  @tool "Count" for "V" with shortcut c
  on click:
    count <- count + 1

  @tool "Slow refresh" for "V" with shortcut s
  on refresh:
    x : R := 0
    while x >= 0 up to 2000000000 times:
      while x >= 0 up to 2000000000 times:
        x <- x + 1
