## ==========================================================================
## NCD-Y-01  Parkinson's disease and dementia in JKN claims: DATABASE STEP (raw rows only, no analytic decisions)
##
## Who runs it: an authorised person, once, with read access to the BPJS Kesehatan sample database (BPJS_DB_NAME).
## The report needs this file to exist: since edition 7 (8 Nov 2026) every cost figure is on the verified amount FKL48,
## and the cost tables are rebuilt by R/01_cost.R from the raw hospital claims written here. Everything else in the report
## still renders from data/neurodegenerative_jkn_aggregates.rds (the engine's aggregate tables).
##
## Run from the analysis/ folder (or from RStudio with the project open):
##     Sys.setenv(PGPASSWORD = "<ask the data steward>")    # in the console only; never in a file
##     source("R/00_extract.R")
## Connection: the BPJS Kesehatan sample database (BPJS_DB_NAME), host/port/user from BPJS_DB_HOST / BPJS_DB_PORT / BPJS_DB_USER (defaults
## the database host, $BPJS_DB_PORT, $BPJS_DB_USER). The password is read by the PostgreSQL client library from PGPASSWORD or ~/.pgpass;
## this script never reads, prints or stores it. The only statement is one SELECT in a read-only transaction: nothing is
## written to the database.
##
## Which rows: every hospital (FKRTL) claim 2015-2024 that carries a neurodegenerative ICD-10 code (Parkinson G20-G22,
## Alzheimer and dementia G30 and F00-F03, other degenerative G23, G31, G32) in FKL15A, FKL16, FKL17A, FKL18 or SDX: the
## engine's own definition (the two SQL fragments below are copied from R/engine_neurodegenerative.R), which is the
## FKRTL part of the engine's table `mh`. Cleaning decisions (which claim carries an amount, which diagnostic subgroup)
## stay in R/01_cost.R.
##
## Writes (data/raw/, patient-level: stays in this folder, never goes to a Research Hub card):
##   neurodegenerative_fkrtl_claims.csv.gz   one row per claim: pid, year, w (PSTV15), fkl10 (1 outpatient, 2 inpatient),
##                                           the five diagnosis fields, fkl19a (INA-CBG), and BOTH amounts: fkl47 (claimed
##                                           by the hospital) and fkl48 (verified by BPJS Kesehatan)
##   extract_log.csv                         what was written, row count, md5, the date
## Expected from the engine run of 3 August 2026 (A$meta, A$cost_year of the frozen bundle):
##   5,911 distinct patients (the engine's case pids), 46,941 claims with FKL47 above zero (the sum of n_claims of
##   cost_year). The step stops if either differs (set ARC_ALLOW_DRIFT=1 to continue after a confirmed data refresh and
##   report the new counts to the PI). The number of rows written is also logged (it is at most 56,472, the engine's
##   mh rows, which include the primary-care rows).
## ==========================================================================
suppressPackageStartupMessages({ library(DBI); library(RPostgres) })

## ---- work from analysis/ whatever the working directory is -----------------------------------------------
ROOT <- local({
  d <- normalizePath(getwd())
  while (!file.exists(file.path(d, "data", "neurodegenerative_jkn_aggregates.rds")) || !dir.exists(file.path(d, "R"))) {
    p <- dirname(d)
    if (p == d) stop("Run this from inside the analysis folder of NCD-Y-01 (it holds data/ and R/).")
    d <- p
  }
  d
})
setwd(ROOT)
RAW <- file.path("data", "raw"); dir.create(RAW, recursive = TRUE, showWarnings = FALSE)

## ---- connection: no password in the call; libpq takes PGPASSWORD or ~/.pgpass -------------------------------
con <- dbConnect(RPostgres::Postgres(),
  dbname = Sys.getenv("BPJS_DB_NAME"), host = Sys.getenv("BPJS_DB_HOST"),
  port = as.integer(Sys.getenv("BPJS_DB_PORT")), user = Sys.getenv("BPJS_DB_USER"))
dbExecute(con, "SET default_transaction_read_only = on")
q <- function(sql) dbGetQuery(con, sql)

## ---- the case definition fragments, copied from the engine (R/engine_neurodegenerative.R) --------------------
NEURO_RX <- "^(G2[012]|G30|F0[0-3]|G23|G31|G32)"
SDX_RX   <- "(^|[^A-Z])(G2[012]|G30|F0[0-3]|G23|G31|G32)"
NEURO_DX_BOOL <- sprintf("(upper(\"FKL15A\") ~ '%1$s' OR upper(\"FKL16\") ~ '%1$s' OR upper(\"FKL17A\") ~ '%1$s' OR upper(\"FKL18\") ~ '%1$s' OR upper(\"SDX\") ~ '%2$s')",
                         NEURO_RX, SDX_RX)

LOG <- data.frame(file = character(), rows = numeric(), md5 = character(), written = character())

## ---- all neurodegenerative hospital claims (raw columns; the FKRTL part of the engine's mh) ------------------------
message("1/1 hospital claims with a neurodegenerative diagnosis")
claims <- q(paste0("SELECT (\"PSTV01\"::bigint)::text pid, year::int AS year, \"PSTV15\"::numeric w,
    \"FKL10\"::int fkl10, \"FKL15A\" fkl15a, \"FKL16\" fkl16, \"FKL17A\" fkl17a, \"FKL18\" fkl18, \"FKL19A\" fkl19a,
    \"SDX\" sdx, \"FKL47\"::numeric fkl47, \"FKL48\"::numeric fkl48
  FROM reguler.fkrtl
  WHERE year BETWEEN 2015 AND 2024 AND ", NEURO_DX_BOOL, "
  ORDER BY pid, year"))
n_case <- length(unique(claims$pid)); n_pos47 <- sum(claims$fkl47 > 0, na.rm = TRUE)
message(sprintf("   %s patients, %s claims; FKL47 above zero on %s claims, FKL48 above zero on %s claims",
                format(n_case, big.mark = ","), format(nrow(claims), big.mark = ","), format(n_pos47, big.mark = ","),
                format(sum(claims$fkl48 > 0, na.rm = TRUE), big.mark = ",")))
message("   engine run of 3 Aug 2026: 5,911 patients, 46,941 claims with FKL47 above zero")
if ((n_case != 5911 || n_pos47 != 46941) && Sys.getenv("ARC_ALLOW_DRIFT") != "1")
  stop("Counts differ from the engine run of 3 Aug 2026 (", n_case, " patients, ", n_pos47, " claims with FKL47 above zero). ",
       "Report this to the PI; set ARC_ALLOW_DRIFT=1 only after a data refresh has been confirmed.")
if (!any(claims$fkl48 > 0, na.rm = TRUE)) stop("FKL48 is empty in every claim; do not continue.")
path <- file.path(RAW, "neurodegenerative_fkrtl_claims.csv.gz")
con_gz <- gzfile(path, "w"); write.csv(claims, con_gz, row.names = FALSE, na = ""); close(con_gz)
LOG[1, ] <- list("neurodegenerative_fkrtl_claims.csv.gz", nrow(claims), unname(tools::md5sum(path)), format(Sys.time(), "%Y-%m-%d %H:%M"))
message(sprintf("wrote %s: %s rows", basename(path), format(nrow(claims), big.mark = ",")))

write.csv(LOG, file.path(RAW, "extract_log.csv"), row.names = FALSE)
dbDisconnect(con)
message("Done. Render analysis/report_neurodegenerative.qmd: Pillar H is now priced at the verified amount (FKL48).")
