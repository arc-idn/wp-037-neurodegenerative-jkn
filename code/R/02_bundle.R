# Step 2. Loads the frozen aggregate bundle (list A) of the engine run of 3 August 2026 and turns 64-bit integers into numbers. The cleaning and the aggregation of the
# engine ran inside the database of the sample, so the bundle cannot be rebuilt from the folder; the bundle is the starting point of the paper. Reads
# data/neurodegenerative_jkn_aggregates.rds; writes nothing.
if (!file.exists("data/neurodegenerative_jkn_aggregates.rds"))
  stop("Missing data/neurodegenerative_jkn_aggregates.rds: render this file from inside the analysis folder (see README.md).")
fix64 <- function(x) {
  if (is.data.frame(x)) { x[] <- lapply(x, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); x }
  else if (is.list(x)) lapply(x, fix64) else if (inherits(x, "integer64")) as.numeric(x) else x
}
A <- fix64(readRDS("data/neurodegenerative_jkn_aggregates.rds"))
