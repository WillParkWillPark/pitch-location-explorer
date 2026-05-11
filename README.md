# Pitch Location Explorer

DS2 Final Project — Spring 2026 · Villanova University · Will Parkinson

An interactive Shiny app that generates **plate-location effectiveness heatmaps**
for a hypothetical college-baseball pitch. Enter a pitch's physical
characteristics (type, velocity, induced vertical break, horizontal break,
release height), pick a matchup (pitcher hand, batter side, count), and the app
finds the nearest comparable pitches in a reference set of college pitches and
maps the expected run value across the strike zone.

## Research question

> For a pitch with given physical characteristics, where on the plate is it
> most effective — i.e., produces the lowest expected run value — and how does
> that location map shift with pitcher handedness, batter side, and count?

## Live app & demo video

- App: <!-- TODO: shinyapps.io URL goes here after deploy -->
- Demo video: <!-- TODO: ~5 min walkthrough link goes here -->

## Repo layout

```
PitchLocationExplorer/
├── app.R              # UI + server, organized into three tabs (About / Generate / Comps)
├── helpers.R          # pure data + plotting functions (no Shiny)
├── data-prep.R        # one-time script that produced data/*.rds from a private pitch cache
├── data/              # bundled slimmed reference datasets (.rds)
└── README.md
```

## Running locally

```r
# from the PitchLocationExplorer/ folder
install.packages(c("shiny", "shinythemes", "dplyr", "tidyr", "DT",
                   "ggplot2", "scales", "RANN"))
shiny::runApp(".")
```

The bundled `data/cBB.rds`, `data/cCH.rds`, `data/cFB.rds` are already slimmed
versions of the raw reference set; you do **not** need the source files to run
the app.

## How the data was prepared

`data-prep.R` reads the raw `.qs` pitch caches (~191 MB combined), keeps only
the 12 columns the app uses, drops rows with NA in any of those columns, and
writes the result to `.rds`. Total bundled size ≈ 53 MB. See the script header
for the column list and the local path it expects.

## Methods summary

- Filter the reference frame on pitcher hand × batter side × count bucket.
- Expanding box filter on `RelSpeed`, `RelHeight`, `HorzBreak`,
  `InducedVertBreak` until ≥ 5,000 comps remain, then take the 10,000 nearest
  Euclidean neighbors (`RANN::nn2`).
- Score each comp with college linear weights; pin out-of-zone pitches to 0.60.
- Apply a velocity-only Stuff+ adjustment (clamped 60–140) — double the worst
  X% of RVs above 100, drop the best X% below 100.
- LOESS-smooth RV over plate location (span = 0.5), clip to ±0.06, render the
  contour map.

## Scope of inference

The bundled data describes pitches thrown in tracked college games. Conclusions
generalize most cleanly to similar college-level matchups. The comp-based
nature of the lookup means exotic input combinations (e.g., a 75 mph fastball)
will return the nearest *physically comparable* pitches, not literal matches.
