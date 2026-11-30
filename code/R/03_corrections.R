# Step 3. Corrections of the aggregate bundle, each listed old to new in Appendix A.1 and in the revision history.
#  (a) Cost: the engine summed the amount claimed by the hospital (FKL47). The raw hospital claims in data/raw/ carry both amounts; R/01_cost.R rebuilds the cost
#      tables from them, first on FKL47 (the result must equal the frozen engine tables, the parity check) and then on the verified amount (FKL48).
#  (b) Comorbidity denominator: the engine counted the conditions on the hospital claims of the patients but divided by every patient of the cohort,
#      including the patients who had no hospital claim. The shares are now over the patients with a hospital claim.
# Reads data/raw/neurodegenerative_fkrtl_claims.csv.gz and R/01_cost.R; changes the lists A and pt; keeps the earlier cost tables in OLD and the earlier comorbidity
# table in A_old for the revision history. Stops if the raw claims are missing or if the parity check fails.
source("R/01_cost.R")
RAWCL <- "data/raw/neurodegenerative_fkrtl_claims.csv.gz"
COST_FIELDS <- c("cost_year", "cost_grp", "cost_setting", "cbg_top", "pareto", "cost_total_bil")
if (!file.exists(RAWCL))
  stop("The cost tables need the raw hospital claims (", RAWCL, "): an authorised person runs R/00_extract.R once with PGPASSWORD set; see README.md.")
cl_all <- read.csv(RAWCL, na.strings = "", colClasses = c(pid = "character", fkl15a = "character", fkl16 = "character",
                   fkl17a = "character", fkl18 = "character", fkl19a = "character", sdx = "character"))
if (!all(c("fkl47", "fkl48") %in% names(cl_all))) stop(RAWCL, " lacks the fkl47 or fkl48 column: run R/00_extract.R again (README.md).")
PAR <- check_parity(cost_tables(cl_all, "fkl47", A), A)       # same code on the claimed amount must return the frozen engine tables
if (!all(PAR$ok)) stop("The cost code on FKL47 does not return the frozen tables of the engine: ", paste(PAR$object[!PAR$ok], collapse = ", "))
OLD <- A[COST_FIELDS]                                          # the claimed-amount tables of the engine run
C48 <- cost_tables(cl_all, "fkl48", A)                         # the same tables on the verified amount
A[COST_FIELDS] <- C48[COST_FIELDS]
NEW <- C48[COST_FIELDS]
A$pt$total_cost <- C48$pt_cost$total_cost[match(A$pt$pid, C48$pt_cost$pid)]
CV <- cost_claimed_verified(cl_all)                            # claimed against verified spending by year
rm(cl_all)

# ---- (b) comorbidity denominator -------------------------------------------------------------------------------------------------------
A_old <- list(comorbid = A$comorbid)
N_HOSP <- sum(A$comorbid_count$n_pts)                          # patients with a hospital claim (the claims that were scanned)
stopifnot(N_HOSP == A$cohort_flow$neuro_dx_pts)                # the same patients as the hospital patients of the cohort flow
A$comorbid$pct <- round(100 * A$comorbid$n_pts / N_HOSP, 1)
