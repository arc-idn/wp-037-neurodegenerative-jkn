# Step 10. Checks of the data, the equity measures and the arithmetic of the tables (Appendix A.1). Reads the list A, the patient table pt and the raw hospital
# claims in data/raw/; writes the list CK that the appendix and the number register read, and nothing to disk. A check that fails stops the render.

CK <- list()

# ---- admission diagnosis field (FKL15A) by year, from the raw hospital claims of the cost extract ------------------------------------------------
cl <- read.csv("data/raw/neurodegenerative_fkrtl_claims.csv.gz", na.strings = "", colClasses = c(pid = "character", fkl15a = "character"))[, c("pid", "year", "fkl15a")]
empty15 <- is.na(cl$fkl15a) | trimws(cl$fkl15a) == ""
CK$n_rows <- nrow(cl)
CK$na15_year <- do.call(rbind, lapply(split(seq_len(nrow(cl)), cl$year), function(i) data.frame(yr = cl$year[i[1]], rows = length(i), empty = sum(empty15[i]))))
CK$na15_year$share <- 100 * CK$na15_year$empty / CK$na15_year$rows
rm(cl, empty15)

# ---- concentration indexes and inverse care ratios (ARC-locked method, R/arc_equity.R) ---------------------------------------------------------------
source("R/arc_equity.R")
SEG_CANON <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")   # canonical labels from the numeric segment code
.s1 <- A$ses_gradient     |> dplyr::mutate(seg_canon = SEG_CANON[as.character(seg)], rate_prop = neuro_wt / genpop_wt)
.s2 <- A$ses_gradient_dem |> dplyr::mutate(seg_canon = SEG_CANON[as.character(seg)], rate_prop = dem_wt / genpop_wt)
ci   <- arc_ci(.s1$seg_canon, .s1$genpop_wt, .s1$rate_prop, index = "kakwani")
icl  <- arc_icl(.s1$seg_canon, .s1$genpop_wt, .s1$rate_per100k)
cid  <- arc_ci(.s2$seg_canon, .s2$genpop_wt, .s2$rate_prop, index = "kakwani")
icld <- arc_icl(.s2$seg_canon, .s2$genpop_wt, .s2$rate_per100k)
CK$ci <- ci; CK$icl <- icl; CK$ci_dem <- cid; CK$icl_dem <- icld

# ---- arithmetic checks: each must hold, or the render stops ---------------------------------------------------------------------------------------------
yr_sum <- A$prev_year_grp |> dplyr::group_by(yr) |> dplyr::summarise(w = sum(wt_pts), r = sum(raw_pts), .groups = "drop")
chk <- c(
  "The patient table holds the analytic cohort of the cohort flow" = nrow(pt) == A$cohort_flow$analytic_cohort,
  "The patients at hospital only, at primary care only and at both levels add up to the cohort" = sum(A$coverage$raw) == nrow(pt),
  "The diagnostic groups add up to the cohort" = sum(A$strata_patient$raw) == nrow(pt),
  "The weighted patients of the diagnostic groups equal the weighted patients of the patient table" = abs(sum(A$strata_patient$weighted) - sum(pt$w)) < 1,
  "The weighted patients of the diagnostic groups equal the weighted patients of the characteristics table" = abs(sum(A$strata_patient$weighted) - A$table1_n$wt[A$table1_n$kolom == "Overall"]) < 1,
  "The patients of the diagnostic groups in a year add up to the patients of the year" = all(abs(yr_sum$w - A$prev_year_total$wt_pts) < 1) && all(yr_sum$r == A$prev_year_total$raw_pts),
  "The patients by first-contact setting add up to the cohort" = sum(A$first_contact$raw_pts) == nrow(pt),
  "The patients of the inpatient-share table add up to the cohort" = sum(A$inpatient_share$n) == nrow(pt),
  "The patients with a hospital claim equal the patients of the table of the number of conditions" = sum(A$comorbid_count$n_pts) == A$cohort_flow$neuro_dx_pts,
  "The hospital patients of the cohort flow equal the patients seen at hospital only or at both levels" = A$cohort_flow$neuro_dx_pts == sum(A$coverage$raw[A$coverage$grpc != "FKTP only"]),
  "The outpatient and inpatient claims add up to the claims of the cost table by year" = sum(A$setting_split$raw) == sum(A$cost_year$n_claims),
  "The claims of the cost table by group equal the claims of the cost table by year" = sum(A$cost_grp$n_claims) == sum(A$cost_year$n_claims),
  "The claims of the cost table by setting equal the claims of the cost table by year" = sum(A$cost_setting$n_claims) == sum(A$cost_year$n_claims),
  "The weighted cost by setting equals the weighted cost by year" = abs(sum(A$cost_setting$total_bil_idr) - sum(A$cost_year$total_bil_idr)) < 0.5,
  "The weighted cost by group equals the weighted cost by setting" = abs(sum(A$cost_grp$total_bil_idr) - sum(A$cost_setting$total_bil_idr)) < 0.05,
  "The inpatient episodes of the length-of-stay table equal the inpatient claims" = sum(A$los$n_inp) == A$setting_split$raw[grepl("Inpatient", A$setting_split$setting)],
  "The episodes of the case fatality equal the episodes of the length of stay" = A$cfr_inp$n_inp == sum(A$los$n_inp) && sum(A$cfr_grp$n_inp) == A$cfr_inp$n_inp,
  "The deaths of the case-fatality groups add up to the deaths of the total" = sum(A$cfr_grp$n_death) == A$cfr_inp$n_death,
  "The elderly rate equals the weighted patients over the weighted elderly" = all(abs(A$elderly_served$rate_per100k_elderly - round(A$elderly_served$wt_pts / A$elderly_served$wt_elderly * 1e5)) < 1),
  "The cumulative dementia count equals the weighted patients of the dementia group" = abs(dem_wt_cum - A$strata_patient$weighted[grepl("ementia", A$strata_patient$grp)]) < 1,
  "The cost parity check on the claimed amount holds for every object" = all(PAR$ok))
stopifnot(all(chk))
CK$checks <- chk
