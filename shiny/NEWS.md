# Setworks 0.2 (December 2026)

## New

- Waterfall setwork: a "Sets" legend maps the set numbers to set names.
- Deploys to Posit Connect Cloud (`manifest.json`, R 4.6.0) instead of shinyapps.io.

## Fixes

- Downloads (.pdf/.png) save the plot currently shown, not the last plot drawn.
  Files are named after the setwork, e.g. `chord_setwork.pdf`.
- Chord setwork: long labels are no longer cropped in exported figures
  (github issue on cropped chord diagrams in PDF).
- Chord setwork: the plot area scales with the window, so the circle stays large.
- Chord setwork: element names that equal set names no longer create stray
  edges or an "NA" intersection. The intersection legend shows set names
  ("A & B") instead of numbers.
- Pairwise setwork: empty intersections are no longer drawn as edges.
- Pairwise setwork: set labels are no longer cut off at the plot edge.
- The app asks for at least two sets instead of failing.

## Internal

- The app loads only the packages it uses (no tidyverse, no rsconnect),
  so deploys install fewer packages.

# Setworks 0.1 (April 2021)

- First release on shinyapps.io: pairwise, chord and waterfall setworks.
