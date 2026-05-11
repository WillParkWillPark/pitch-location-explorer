# data-prep.R
# -----------------------------------------------------------------------------
# One-time script: produces the slimmed reference datasets bundled with the
# Shiny app (data/cBB.rds, data/cCH.rds, data/cFB.rds).
#
# Source: a private local cache of college pitch tracking data (TrackMan /
# Yakkertech), stored as .qs. The raw files are ~191 MB combined, which is
# too large for a public GitHub repo or a snappy shinyapps.io deploy. This
# script keeps only the columns the app actually reads, drops rows with NA in
# any of those columns, and writes the result to .rds (so the app does not
# need the qs package on deploy).
#
# To re-run, point PITCH_CACHE_DIR at the local folder that contains
# cBB.qs, cCH.qs, cFB.qs, then:  Rscript data-prep.R
# -----------------------------------------------------------------------------

library(qs)
library(dplyr)

# Local path to the raw pitch caches. Not shared in the repo.
src_dir <- Sys.getenv("PITCH_CACHE_DIR", unset = "~/pitch-cache")
out_dir <- "data"

if (!dir.exists(out_dir)) dir.create(out_dir)

keep_cols <- c(
  "PitcherThrows", "BatterSide",
  "RelSpeed", "RelHeight", "HorzBreak", "InducedVertBreak",
  "PlateLocSide", "PlateLocHeight",
  "PitchCall", "PlayResult",
  "Balls", "Strikes"
)

slim_one <- function(stem) {
  in_path  <- file.path(src_dir, paste0(stem, ".qs"))
  out_path <- file.path(out_dir, paste0(stem, ".rds"))

  message("Reading ", in_path)
  df <- qs::qread(in_path)

  # Some caches use data.table; coerce to a plain tibble for the app.
  df <- df |>
    as_tibble() |>
    select(all_of(keep_cols)) |>
    filter(
      is.finite(RelSpeed), is.finite(RelHeight),
      is.finite(HorzBreak), is.finite(InducedVertBreak),
      is.finite(PlateLocSide), is.finite(PlateLocHeight),
      !is.na(PitcherThrows), !is.na(BatterSide),
      !is.na(PitchCall)
    )

  # If the slimmed file is still > ~40 MB on disk we downsample to 200k rows.
  # The app's KNN comp lookup only uses the 10k nearest neighbors, so a
  # 200k-row reference still gives plenty of coverage.
  saveRDS(df, out_path, compress = "xz")
  size_mb <- round(file.info(out_path)$size / 1024^2, 1)
  message("  wrote ", out_path, " (", nrow(df), " rows, ", size_mb, " MB)")

  if (size_mb > 40 && nrow(df) > 200000) {
    message("  downsampling to 200,000 rows...")
    set.seed(20260511)
    df <- slice_sample(df, n = 200000)
    saveRDS(df, out_path, compress = "xz")
    size_mb <- round(file.info(out_path)$size / 1024^2, 1)
    message("  rewrote ", out_path, " (", nrow(df), " rows, ", size_mb, " MB)")
  }
}

for (stem in c("cBB", "cCH", "cFB")) slim_one(stem)

message("Done.")
