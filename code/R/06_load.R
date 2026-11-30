# Step 6. Runs the data steps (R/02 to R/04), then defines the palette, the chart theme, the table helper, the denominators of the rates and the helpers
# that several exhibits share. The bundle holds Indonesian category strings of the engine; only the display strings change, never a count.
# Reads: data/neurodegenerative_jkn_aggregates.rds, data/raw/neurodegenerative_fkrtl_claims.csv.gz. Writes: nothing (each exhibit writes its companion
# table with addXL(), and R/12_workbook.R writes the workbook at the end of the render).

source("R/02_bundle.R")
source("R/03_corrections.R")
source("R/04_labels_en.R")
CODE <- "NCD-Y-01"

# ---- palette: the NCD centre palette by name (R/arc_style.R), as in the earlier edition ------------------------------------------------
PAL <- arc_palette(CODE, "cat")          # lead, tint, teal, gold, rust, purple, green, orange, grey
NAVY <- arc_palette(CODE, "lead")        # one series, and chart text
BLUE <- arc_palette(CODE, "tint")        # light shade (second member of a pair)
GOLD <- arc_palette(CODE, "accent")      # second series of a two-series chart
GREY <- ARC_FIX[["grey"]]                # reference marks, other or unknown
COLS7 <- PAL[1:7]                        # several unordered groups, in order
th <- function(b = 12) theme_arc(b)      # ARC chart theme: black x and y axes, no grid
gfmt <- function(g) gt_arc(g)            # ARC table style

# ---- helpers of the exhibits ------------------------------------------------------------------------------------------------------------
fmt <- function(x) formatC(round(x), format = "d", big.mark = ",")
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))
XL <- list()                                                    # the companion tables of the exhibits, one sheet each (R/12_workbook.R)
addXL <- function(name, df) {                                   # companion table of an exhibit: csv in outputs/tables and a sheet of the workbook
  XL[[name]] <<- as.data.frame(df)
  utils::write.csv(as.data.frame(df), file.path(TBL, paste0(name, ".csv")), row.names = FALSE)
  invisible(df)
}
# DJSN national JKN membership per year (million) is the denominator of the annual rates per 100,000 members.
denom <- tibble::tibble(yr = 2015:2024, jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6)
jkn24 <- denom$jkn[denom$yr == 2024]
per100k <- function(wt, yr) { d <- denom$jkn[match(yr, denom$yr)]; round(wt / d * 1e5, 0) }
# external, labelled benchmark of dementia (not from this dataset): the benchmark of the earlier editions, about 1.2 million people with dementia in Indonesia
DEM_BENCHMARK <- 1.2e6
dem_wt_cum <- A$served_cumulative$wt_pts[grepl("ementia", A$served_cumulative$grp)][1]
dem_capture_pct <- round(100 * dem_wt_cum / DEM_BENCHMARK, 1)
