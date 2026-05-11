# helpers.R
# -----------------------------------------------------------------------------
# Pure (non-reactive) functions powering the Pitch Location Explorer Shiny
# app. Kept separate from app.R so the UI/server file stays focused on Shiny
# plumbing and the data logic is straightforward to read and test.
# -----------------------------------------------------------------------------

library(dplyr)
library(tidyr)
library(ggplot2)
library(RANN)
library(scales)


# Read the bundled reference datasets once at app start. -----------------------
load_refs <- function(data_dir = "data") {
  list(
    cBB = readRDS(file.path(data_dir, "cBB.rds")),
    cCH = readRDS(file.path(data_dir, "cCH.rds")),
    cFB = readRDS(file.path(data_dir, "cFB.rds"))
  )
}


# Estimate Stuff+ from velocity. -----------------------------------------------
# Rough, transparent velocity-only estimator (not a trained model). Used to
# bump up or pull down extreme outcomes in the comp set so the heatmap reacts
# to velocity beyond what KNN comp matching captures.
estimate_stuff_plus <- function(pitch_type, velocity) {
  base <- switch(
    pitch_type,
    "Fastball/Sinker"    = 100 + (velocity - 92) * 3,
    "Breaking Ball"      = 100 + (velocity - 82) * 2,
    "Changeup/Splitter"  = 100 + (velocity - 84) * 2,
    100
  )
  round(pmax(60, pmin(140, base)))
}


# Pick the right reference frame given a pitch type. ---------------------------
pick_ref <- function(refs, pitch_type) {
  switch(
    pitch_type,
    "Fastball/Sinker"    = list(ref = refs$cFB, display = "Fastball"),
    "Changeup/Splitter"  = list(ref = refs$cCH, display = "Changeup"),
                            list(ref = refs$cBB, display = "Breaking Ball")
  )
}


# Apply hand / batter-side / count filters to a reference frame. ---------------
filter_refs <- function(ref, pitcher_hand, batter_side, count_type) {
  out <- ref |>
    filter(PitcherThrows == pitcher_hand, BatterSide == batter_side)

  out <- switch(
    count_type,
    "0-0"               = out |> filter(Balls == 0, Strikes == 0),
    "Hitter's Counts"   = out |> filter(
                            (Balls == 1 & Strikes == 0) |
                            (Balls == 2 & Strikes == 0) |
                            (Balls == 2 & Strikes == 1) |
                            (Balls == 3 & Strikes == 0) |
                            (Balls == 3 & Strikes == 1)
                          ),
    "Pitcher's Counts"  = out |> filter(
                            (Balls == 0 & Strikes == 1) |
                            (Balls == 0 & Strikes == 2) |
                            (Balls == 1 & Strikes == 2) |
                            (Balls == 2 & Strikes == 2)
                          ),
    "Two-Strike"        = out |> filter(Strikes == 2),
    out
  )

  out
}


# Find the comp set for a pitch via box-filter + KNN. --------------------------
# Returns NULL if too few comps were found.
find_comps <- function(dt_ref, velocity, vert_break, horz_break, rel_height,
                       min_n = 5000, max_n = 10000, max_iters = 1000) {
  if (nrow(dt_ref) == 0) return(NULL)

  # Box-filter with expanding thresholds until we get at least min_n pitches.
  speed_th <- 2
  hbrk_th  <- 4
  ivbrk_th <- 4
  relh_th  <- 0.33

  dt_box <- dt_ref[0, ]
  for (i in seq_len(max_iters)) {
    dt_box <- dt_ref |>
      filter(
        abs(RelSpeed - velocity)            <= speed_th,
        abs(RelHeight - rel_height)         <= relh_th,
        abs(HorzBreak - horz_break)         <= hbrk_th,
        abs(InducedVertBreak - vert_break)  <= ivbrk_th
      )
    if (nrow(dt_box) >= min_n) break
    speed_th <- speed_th * 1.5
    hbrk_th  <- hbrk_th  * 1.5
    ivbrk_th <- ivbrk_th * 1.5
    relh_th  <- relh_th  * 1.5
  }

  if (nrow(dt_box) < 100) return(NULL)

  # KNN against the box-filtered set on the four physical-characteristic axes.
  k <- min(nrow(dt_box), max_n)
  mat_ref   <- as.matrix(dt_box[, c("RelSpeed", "HorzBreak", "InducedVertBreak", "RelHeight")])
  query_mat <- matrix(c(velocity, horz_break, vert_break, rel_height), nrow = 1)
  nn <- nn2(data = mat_ref, query = query_mat, k = k)
  dt_box[nn$nn.idx[1, ], ]
}


# Attach the per-pitch run value column. ---------------------------------------
# College-baseball linear weights (internal estimates); pitches outside
# a slightly-expanded strike zone are pinned to 0.60 since they are nearly
# certain balls / strikes-thrown-away regardless of outcome.
compute_run_values <- function(comps) {
  comps |>
    mutate(
      RV = case_when(
        PitchCall %in% c("BallCalled", "BallInDirt", "Ball") ~ 0.079,
        PitchCall == "HitByPitch"                            ~ 0.40,
        PitchCall == "StrikeSwinging"                        ~ -0.164,
        PitchCall == "StrikeCalled"                          ~ -0.048,
        PitchCall %in% c("FoulTip", "FoulBall",
                         "FoulBallNotFieldable",
                         "FoulBallFieldable")                ~ -0.054,
        PitchCall == "InPlay" & PlayResult == "Single"       ~ 0.581,
        PitchCall == "InPlay" & PlayResult == "Double"       ~ 0.965,
        PitchCall == "InPlay" & PlayResult == "Triple"       ~ 1.312,
        PitchCall == "InPlay" & PlayResult == "HomeRun"      ~ 1.692,
        TRUE                                                 ~ -0.391
      ),
      RV = if_else(
        PlateLocSide  <= -1.6 | PlateLocSide  >= 1.6 |
        PlateLocHeight <  0.5 | PlateLocHeight >  3.8,
        0.6,
        RV
      )
    )
}


# Apply the Stuff+ adjustment to a comp set's RV column. -----------------------
# Above 100, double the worst-from-the-pitcher's-perspective X% of comps.
# Below 100, drop the best X% (i.e., keep only the worse outcomes).
apply_stuff_plus <- function(comps, stuff_plus) {
  if (stuff_plus > 100) {
    pct <- (stuff_plus - 100) / 7.5 / 100
    if (pct <= 0) return(comps)
    n_to_double <- ceiling(nrow(comps) * pct)
    comps |>
      mutate(.row = row_number()) |>
      arrange(RV) |>
      mutate(RV = if_else(row_number() <= n_to_double, RV * 2, RV)) |>
      arrange(.row) |>
      select(-.row)
  } else if (stuff_plus < 100) {
    pct <- (100 - stuff_plus) / 30 / 100
    if (pct <= 0) return(comps)
    n_to_keep <- floor(nrow(comps) * (1 - pct))
    comps |>
      arrange(RV) |>
      slice_tail(n = n_to_keep)
  } else {
    comps
  }
}


# Build the pitch-effectiveness heatmap from a scored comp set. ----------------
# LOESS-smooths run value over plate location, clips to ±0.06, and renders a
# diverging contour over a stylized strike zone + home-plate polygon.
build_pitch_plot <- function(scored_comps, pitcher_name, display_name,
                                velocity, vert_break, horz_break, rel_height,
                                batter_side, count_type) {

  lo_fit <- loess(
    RV ~ PlateLocSide + PlateLocHeight,
    data = scored_comps,
    span = 0.5
  )

  grid_df <- expand_grid(
    PlateLocSide   = seq(-2, 2, length.out = 25),
    PlateLocHeight = seq( 0, 4, length.out = 25)
  ) |>
    mutate(
      mean_RV = predict(lo_fit, newdata = pick(PlateLocSide, PlateLocHeight)),
      mean_RV = pmin(pmax(mean_RV, -0.06), 0.06)
    )

  # Home-plate polygon coordinates (catcher's view).
  flatten <- 0.2
  plate_df <- tibble(
    x = c(-0.71, 0.71, 0.71, 0.000, -0.71),
    y = c( 0.20, 0.20, 0.71, 1.420,  0.71) * flatten
  )

  bside_letter <- substr(batter_side, 1, 1)
  title_text   <- sprintf("%s's %s vs %sHH", pitcher_name, display_name, bside_letter)
  base_sub     <- sprintf(
    "%.0f mph  |  %.1f\" IVB  |  %.1f\" HB  |  %.1f ft release",
    velocity, vert_break, horz_break, rel_height
  )
  subtitle_text <- if (count_type != "All Counts") {
    sprintf("%s  |  %s", base_sub, count_type)
  } else {
    base_sub
  }

  breaks <- seq(-0.06, 0.06, by = 0.015)

  ggplot(grid_df, aes(x = PlateLocSide, y = PlateLocHeight, z = mean_RV)) +
    annotate("rect", xmin = -2, xmax = 2, ymin = 0, ymax = 4,
             fill = "red", color = NA) +
    geom_contour_filled(
      aes(fill = (after_stat(level_low) + after_stat(level_high)) / 2),
      breaks = breaks
    ) +
    scale_fill_gradient2(
      low = "blue", mid = "white", high = "red",
      midpoint = 0, limits = c(-0.06, 0.06), oob = squish,
      name = "Run Value", na.value = "transparent"
    ) +
    geom_polygon(
      data = plate_df, aes(x = x, y = y), inherit.aes = FALSE,
      fill = "gray80", color = "black", linewidth = 0.5
    ) +
    annotate("rect",
             xmin = -0.81, xmax = 0.81, ymin = 1.6, ymax = 3.3,
             color = "black", fill = NA, linewidth = 1.2) +
    coord_equal(xlim = c(-2, 2), ylim = c(0, 4)) +
    labs(
      title    = title_text,
      subtitle = subtitle_text,
      x = NULL,
      y = "Plate Height (ft)"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title    = element_text(hjust = 0.5, face = "bold", size = 18),
      plot.subtitle = element_text(hjust = 0.5, size = 13, color = "grey30"),
      legend.position = "right",
      panel.grid.minor = element_blank()
    )
}


# Compact summary statistics of a scored comp set. -----------------------------
# Used by Tab 2 to give the user a numeric sense of the comp pool feeding the
# heatmap on Tab 1.
summarize_comps <- function(scored_comps) {
  in_zone <- scored_comps |>
    filter(
      PlateLocSide >= -0.83, PlateLocSide <= 0.83,
      PlateLocHeight >= 1.5, PlateLocHeight <= 3.5
    )

  tibble(
    `Comps used`              = nrow(scored_comps),
    `Mean run value`          = round(mean(scored_comps$RV, na.rm = TRUE), 4),
    `Median run value`        = round(median(scored_comps$RV, na.rm = TRUE), 4),
    `% in strike zone`        = sprintf("%.1f%%", 100 * nrow(in_zone) / nrow(scored_comps)),
    `% swinging strikes`      = sprintf("%.1f%%", 100 * mean(scored_comps$PitchCall == "StrikeSwinging")),
    `% balls in play (hits)`  = sprintf("%.1f%%", 100 * mean(
      scored_comps$PitchCall == "InPlay" &
      scored_comps$PlayResult %in% c("Single", "Double", "Triple", "HomeRun")
    ))
  )
}
