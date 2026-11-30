# Step 11. The register of numbers: every number quoted in the text of the paper is registered here once, computed from the list A, the patient table pt and
# the checks CK, or taken from a source outside the data with the source on the same line. The text reads the numbers as N$key$text; a key that is not
# registered stops the render, and a comparison stated in the text is checked here. Reads the objects of R/06 to R/10; writes nothing (R/08 writes
# outputs/_numbers.csv at the end of the render).

# ---- helpers ---------------------------------------------------------------------------------------------------------------------------------
need <- function(cond, msg) if (!isTRUE(cond)) stop("comparison stated in the text does not hold: ", msg, call. = FALSE)
one <- function(x, what) { if (length(x) != 1) stop("expected one value for ", what, " and found ", length(x), call. = FALSE); x }
t1v <- function(ch, lv, col = "Overall") one(A$table1[[col]][A$table1$char == ch & A$table1$level == lv], paste(ch, lv, col))
rv <- function(ch, lv) one(A$repr_index$repr[A$repr_index$char == ch & A$repr_index$level == lv], paste(ch, lv))
pty <- function(y) one(A$prev_year_total$wt_pts[A$prev_year_total$yr == y], paste("patients", y))
rate <- function(y) per100k(pty(y), y)
grate <- function(pat, y) { d <- A$prev_year_grp; per100k(one(d$wt_pts[d$yr == y & grepl(pat, d$grp)], paste(pat, y)), y) }
M <- 1e6

# ---- figures from outside the data, each with its source ------------------------------------------------------------------------------------
num("gbd_pd16", 6.1, f(6.1, 1))             # GBD 2016 Parkinson's Disease Collaborators 2018: million people with Parkinson's disease worldwide, 2016
num("gbd_pd90", 2.5, f(2.5, 1))             # same source: million people, 1990
num("gbd_pd_asr", 21.7, paste0(f(21.7, 1), " per cent"))   # same source: rise of the age-standardised prevalence 1990 to 2016
num("nichols19", 57.4, f(57.4, 1))          # GBD 2019 Dementia Forecasting Collaborators (Nichols 2022): million people with dementia, 2019
num("nichols50", 152.8, f(152.8, 1))        # same source: million people with dementia forecast for 2050
num("prince_lo", 5, f(5, 0))                # Prince 2013: lower end of the band of the age-standardised prevalence of dementia at 60 years and over, per cent
num("prince_hi", 7, f(7, 0))                # Prince 2013: upper end of the band, per cent
num("farina_n", 2110, f(2110, 0))           # Farina 2023: people aged 65 years and over surveyed in Indonesia in 2021
num("farina_prev", 27.9, f(27.9, 1))        # Farina 2023: adjusted weighted prevalence of dementia in Indonesia, per cent
num("farina_rate", 27900, f(27900, 0))      # Farina 2023: the same prevalence as a rate per 100,000
num("kusoro_ttd", 3.5, f(3.5, 1))           # Kusoro 2025: pooled mean time from the first symptoms to the diagnosis of dementia, years
num("phelan_n", 3019, f(3019, 0))           # Phelan 2012: adults aged 65 years and over in the cohort
num("phelan_rr", 1.41, f(1.41, 2))          # Phelan 2012: adjusted ratio of all-cause admission rates, people who developed dementia against people without dementia
num("phelan_acsc", 1.78, f(1.78, 2))        # Phelan 2012: adjusted ratio of admission rates for ambulatory care-sensitive conditions
num("engel_acsc", 48, f(48, 0))             # Engel 2022: share of admissions of people with dementia aged 50 years and over that were for ambulatory care-sensitive conditions, per cent
num("wimo_med", 16, f(16, 0))               # Wimo 2023: share of the global societal cost of dementia in 2019 that is direct medical cost, per cent
num("wimo_inf", 50, f(50, 0))               # Wimo 2023: share that is informal care, per cent
num("wilk_ppv_lo", 33, f(33, 0))            # Wilkinson 2018: lowest positive predictive value of routine dementia codes, per cent
num("wilk_ppv_hi", 100, f(100, 0))          # Wilkinson 2018: highest positive predictive value, per cent
num("wilk_sens_lo", 21, f(21, 0))           # Wilkinson 2018: lowest sensitivity, per cent
num("wilk_sens_hi", 86, f(86, 0))           # Wilkinson 2018: highest sensitivity, per cent
num("noyes_sens", 66, f(66, 0))             # Noyes 2007: highest sensitivity of Medicare claims for Parkinson's disease reported in a survey, per cent
num("n_corr", 10, "10")                     # rows of the table of corrections of Appendix A.1 (checked in the chunk of the table)
num("n_refs", length(grep("^@", readLines("references.bib"))), as.character(length(grep("^@", readLines("references.bib")))))   # sources of references.bib
num("n_exh", nrow(read.csv("data/exhibit_map.csv")), as.character(nrow(read.csv("data/exhibit_map.csv"))))   # exhibits and boxes of edition 7 (data/exhibit_map.csv)
num("n_checks", length(CK$checks), as.character(length(CK$checks)))   # arithmetic checks of R/10_checks.R

# ---- data: sample, cohort, checks ----------------------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
num("n_members", cf$member_cohort, f(cf$member_cohort, 0))
num("n_any_fkrtl", cf$any_fkrtl_claim, f(cf$any_fkrtl_claim, 0))
num("n_pat", nrow(pt), f(nrow(pt), 0))
num("wt_pat", sum(pt$w), f(sum(pt$w), 0))
num("n_fkrtl_pts", cf$neuro_dx_pts, f(cf$neuro_dx_pts, 0))
num("n_fktp_pts", cf$fktp_neuro_pts, f(cf$fktp_neuro_pts, 0))
num("n_both", cf$neuro_dx_pts + cf$fktp_neuro_pts - nrow(pt), f(cf$neuro_dx_pts + cf$fktp_neuro_pts - nrow(pt), 0))
need(N$n_both$value == A$coverage$raw[A$coverage$grpc == "FKTP + FKRTL"], "patients at both levels")
num("n_hosp_pts", N_HOSP, f(N_HOSP, 0))
num("n_r41", A$excluded_codes$r41_cognitive_symptom_pts, f(A$excluded_codes$r41_cognitive_symptom_pts, 0))
num("n_f05", A$excluded_codes$f05_delirium_pts, f(A$excluded_codes$f05_delirium_pts, 0))
num("w_members", sum(A$genpop_seg$wt) / M, f(sum(A$genpop_seg$wt) / M, 1))
num("djsn24", jkn24 / M, f(jkn24 / M, 1))
num("mem_excess", 100 * (sum(A$genpop_seg$wt) / jkn24 - 1), pct(100 * (sum(A$genpop_seg$wt) / jkn24 - 1), 1))
num("n_nomember", sum(is.na(pt$seg)), f(sum(is.na(pt$seg)), 0))
need(sum(is.na(pt$seg)) == sum(is.na(pt$prov)) && sum(is.na(pt$seg)) == sum(is.na(pt$sex_lab)), "patients without a membership record lack segment, province and sex together")
num("wt_nomember", 100 * sum(pt$w[is.na(pt$seg)]) / sum(pt$w), pct(100 * sum(pt$w[is.na(pt$seg)]) / sum(pt$w), 1))
n15 <- CK$na15_year; n15y <- function(y, col) one(n15[[col]][n15$yr == y], paste("na15", y))
num("na15_2015_rows", n15y(2015, "rows"), f(n15y(2015, "rows"), 0))
num("na15_2016_rows", n15y(2016, "rows"), f(n15y(2016, "rows"), 0))
need(n15y(2015, "empty") == n15y(2015, "rows") && n15y(2016, "empty") == n15y(2016, "rows"), "the admission diagnosis is empty in every claim of 2015 and 2016")
need(all(n15$empty[n15$yr >= 2019] == 0), "the admission diagnosis is filled in every claim from 2019")
num("na15_2017", n15y(2017, "share"), pct(n15y(2017, "share"), 1))
num("na15_2018", n15y(2018, "share"), pct(n15y(2018, "share"), 1))

# ---- RQ1: patients and rates -------------------------------------------------------------------------------------------------------------------------------
num("y15", pty(2015), f(pty(2015), 0)); num("y24", pty(2024), f(pty(2024), 0))
for (y in c(15, 16, 17, 19, 20, 21, 22, 23, 24)) num(paste0("rate", y), rate(2000 + y), f(rate(2000 + y), 0))
need(N$rate20$value < N$rate19$value && N$rate21$value == N$rate20$value, "the rate fell in 2020 and stayed in 2021")
need(N$rate15$value == N$rate16$value, "the rate of 2015 and 2016 is the same")
num("growth_pat", pty(2024) / pty(2015), f(pty(2024) / pty(2015), 1))
num("growth_rate", rate(2024) / rate(2015), f(rate(2024) / rate(2015), 1))
num("growth_mem", denom$jkn[denom$yr == 2024] / denom$jkn[denom$yr == 2015], f(denom$jkn[denom$yr == 2024] / denom$jkn[denom$yr == 2015], 1))
num("stable_n", A$stable_n, f(A$stable_n, 0))
num("stable_min", min(A$stable_prev$wt_pts), f(min(A$stable_prev$wt_pts), 0)); num("stable_max", max(A$stable_prev$wt_pts), f(max(A$stable_prev$wt_pts), 0))
need(all(per100k(A$stable_prev$wt_pts, A$stable_prev$yr) %in% c(2, 3)), "the stable cohort stays at 2 to 3 per 100,000")
sp <- A$strata_patient; spg <- function(pat, col) one(sp[[col]][grepl(pat, sp$grp)], paste(pat, col))
num("g_pd", spg("Parkinson", "pct_w"), pct(spg("Parkinson", "pct_w"), 1)); num("g_dem", spg("ementia", "pct_w"), pct(spg("ementia", "pct_w"), 1)); num("g_oth", spg("Other", "pct_w"), pct(spg("Other", "pct_w"), 1))
num("g_pd_raw", spg("Parkinson", "raw"), f(spg("Parkinson", "raw"), 0)); num("g_dem_raw", spg("ementia", "raw"), f(spg("ementia", "raw"), 0)); num("g_oth_raw", spg("Other", "raw"), f(spg("Other", "raw"), 0))
for (y in c(15, 24)) { num(paste0("r_pd", y), grate("Parkinson", 2000 + y), f(grate("Parkinson", 2000 + y), 0)); num(paste0("r_dem", y), grate("ementia", 2000 + y), f(grate("ementia", 2000 + y), 0))
                       num(paste0("r_oth", y), grate("Other", 2000 + y), f(grate("Other", 2000 + y), 0)) }
num("r_dem19", grate("ementia", 2019), f(grate("ementia", 2019), 0)); num("r_dem20", grate("ementia", 2020), f(grate("ementia", 2020), 0)); num("r_pd20", grate("Parkinson", 2020), f(grate("Parkinson", 2020), 0))
need(N$r_dem20$value < N$r_dem19$value && N$r_pd20$value == grate("Parkinson", 2019), "the dip of 2020 came from dementia while Parkinson's disease stayed")

# ---- RQ2: who the patients are -----------------------------------------------------------------------------------------------------------------------------------
num("old60", t1v("Age Group", ">=60"), pct(t1v("Age Group", ">=60"), 1)); num("old60_mem", t1v("Age Group", ">=60", "GeneralPop"), pct(t1v("Age Group", ">=60", "GeneralPop"), 1))
num("old60_fktp", t1v("Age Group", ">=60", "FKTP"), pct(t1v("Age Group", ">=60", "FKTP"), 1)); num("old60_fkrtl", t1v("Age Group", ">=60", "FKRTL"), pct(t1v("Age Group", ">=60", "FKRTL"), 1))
num("old60_ratio", t1v("Age Group", ">=60") / t1v("Age Group", ">=60", "GeneralPop"), f(t1v("Age Group", ">=60") / t1v("Age Group", ">=60", "GeneralPop"), 1))
num("u18", t1v("Age Group", "<18"), pct(t1v("Age Group", "<18"), 1)); num("u18_mem", t1v("Age Group", "<18", "GeneralPop"), pct(t1v("Age Group", "<18", "GeneralPop"), 1))
num("a1839", t1v("Age Group", "18-39"), pct(t1v("Age Group", "18-39"), 1)); num("a1839_mem", t1v("Age Group", "18-39", "GeneralPop"), pct(t1v("Age Group", "18-39", "GeneralPop"), 1))
num("male", t1v("Sex", "Male"), pct(t1v("Sex", "Male"), 1)); num("male_mem", t1v("Sex", "Male", "GeneralPop"), pct(t1v("Sex", "Male", "GeneralPop"), 1))
num("male_diff", abs(t1v("Sex", "Male") - t1v("Sex", "Male", "GeneralPop")), f(abs(t1v("Sex", "Male") - t1v("Sex", "Male", "GeneralPop")), 1))
sg <- function(k, col = "Overall") t1v("Membership Segment", k, col)
for (k in list(c("nw", "Non-worker"), c("pbpu", "PBPU (Self-paying)"), c("apbn", "PBI APBN"), c("apbd", "PBI APBD"))) {
  num(paste0("seg_", k[1]), sg(k[2]), pct(sg(k[2]), 1)); num(paste0("seg_", k[1], "_mem"), sg(k[2], "GeneralPop"), pct(sg(k[2], "GeneralPop"), 1)) }
num("cls1", t1v("Ward Class", "Class I"), pct(t1v("Ward Class", "Class I"), 1)); num("cls1_mem", t1v("Ward Class", "Class I", "GeneralPop"), pct(t1v("Ward Class", "Class I", "GeneralPop"), 1))
num("cls3", t1v("Ward Class", "Class III"), pct(t1v("Ward Class", "Class III"), 1)); num("cls3_mem", t1v("Ward Class", "Class III", "GeneralPop"), pct(t1v("Ward Class", "Class III", "GeneralPop"), 1))
dgr <- "Diagnostic Group"
num("oth_fkrtl", t1v(dgr, "Other Degenerative Disease (G23/G31/G32)", "FKRTL"), pct(t1v(dgr, "Other Degenerative Disease (G23/G31/G32)", "FKRTL"), 1))
num("oth_fktp", t1v(dgr, "Other Degenerative Disease (G23/G31/G32)", "FKTP"), pct(t1v(dgr, "Other Degenerative Disease (G23/G31/G32)", "FKTP"), 1))
tn <- A$table1_n; tnv <- function(k) one(tn$wt[tn$kolom == k], k)
num("wt_fktp", tnv("FKTP"), f(tnv("FKTP"), 0)); num("wt_fkrtl", tnv("FKRTL"), f(tnv("FKRTL"), 0)); num("wt_genpop", tnv("GeneralPop"), f(tnv("GeneralPop"), 0))
.pyr <- pt |> dplyr::filter(!is.na(age_kat), sex_lab %in% c("Male", "Female"), age_kat == ">=60") |> dplyr::group_by(sex_lab) |> dplyr::summarise(w = sum(w), .groups = "drop")
num("pyr_m60", .pyr$w[.pyr$sex_lab == "Male"], f(.pyr$w[.pyr$sex_lab == "Male"], 0)); num("pyr_f60", .pyr$w[.pyr$sex_lab == "Female"], f(.pyr$w[.pyr$sex_lab == "Female"], 0))

# ---- RQ3: geography -----------------------------------------------------------------------------------------------------------------------------------------------------
gi <- A$geo_island; giv <- function(isl, col) one(gi[[col]][gi$island == isl], paste(isl, col))
num("isl_java", giv("Java", "pct"), pct(giv("Java", "pct"), 1)); num("isl_java_raw", giv("Java", "raw_pts"), f(giv("Java", "raw_pts"), 0))
num("isl_java_mem", t1v("Island", "Java", "GeneralPop"), pct(t1v("Island", "Java", "GeneralPop"), 1))
num("isl_sum", giv("Sumatra", "pct"), pct(giv("Sumatra", "pct"), 1)); num("isl_sum_mem", t1v("Island", "Sumatra", "GeneralPop"), pct(t1v("Island", "Sumatra", "GeneralPop"), 1))
num("isl_mp", giv("Maluku-Papua", "pct"), pct(giv("Maluku-Papua", "pct"), 1)); num("isl_mp_mem", t1v("Island", "Maluku-Papua", "GeneralPop"), pct(t1v("Island", "Maluku-Papua", "GeneralPop"), 1))
gp <- A$geo_prov
need(identical(as.character(gp$prov_name[1:4]), c("Jawa Tengah", "Jawa Barat", "Jawa Timur", "DKI Jakarta")), "the four provinces with the most patients")
for (i in 1:4) num(paste0("prov", i), gp$pct[i], pct(gp$pct[i], 1))
num("jawa3", sum(gp$pct[1:3]), pct(sum(gp$pct[1:3]), 1))
mf <- A$mf_geo; mp <- A$mf_geo_prov; mpv <- function(p) one(mp$pct_same_kab[mp$prov == p], paste("province", p))
num("reg_n", mf$tot, f(mf$tot, 0)); num("reg_prov", mf$same_prov, pct(mf$same_prov, 1)); num("reg_dist", mf$same_kab, pct(mf$same_kab, 1))
num("reg_pb", mpv(91), pct(mpv(91), 1)); num("reg_banten", mpv(36), pct(mpv(36), 1)); num("reg_kepri", mpv(21), pct(mpv(21), 1)); num("reg_dki", mpv(31), pct(mpv(31), 1))
num("reg_c99", one(mp$members[mp$prov == 99], "code 99"), f(one(mp$members[mp$prov == 99], "code 99"), 0)); need(mpv(99) == 0, "records of code 99 show 0 per cent")
.low <- mp[order(mp$pct_same_kab), ]; need(identical(as.numeric(.low$prov[1:6]), c(99, 91, 36, 21, 31, 34)), "order of the provinces by the share registered in the district")

# ---- RQ4: route to care ----------------------------------------------------------------------------------------------------------------------------------------------------------
cv_ <- A$coverage; cvv <- function(g, col) one(cv_[[col]][cv_$grpc == g], paste(g, col))
num("cov_fkrtl_only", cvv("FKRTL only", "pct"), pct(cvv("FKRTL only", "pct"), 1)); num("cov_fktp_only", cvv("FKTP only", "pct"), pct(cvv("FKTP only", "pct"), 1)); num("cov_both", cvv("FKTP + FKRTL", "pct"), pct(cvv("FKTP + FKRTL", "pct"), 1))
num("cov_fkrtl_only_raw", cvv("FKRTL only", "raw"), f(cvv("FKRTL only", "raw"), 0)); num("cov_fktp_only_raw", cvv("FKTP only", "raw"), f(cvv("FKTP only", "raw"), 0)); num("cov_both_raw", cvv("FKTP + FKRTL", "raw"), f(cvv("FKTP + FKRTL", "raw"), 0))
fd <- A$fktp_dx; fdv <- function(pat) one(fd$raw[grepl(pat, fd$grp)], pat)
num("fktp_claims", sum(fd$raw), f(sum(fd$raw), 0))
num("fktp_pd", 100 * fdv("Parkinson") / sum(fd$raw), pct(100 * fdv("Parkinson") / sum(fd$raw), 1)); num("fktp_dem", 100 * fdv("ementia") / sum(fd$raw), pct(100 * fdv("ementia") / sum(fd$raw), 1))
num("fktp_oth", 100 * fdv("Other") / sum(fd$raw), pct(100 * fdv("Other") / sum(fd$raw), 1))
num("hosp_claims", sum(A$setting_split$raw), f(sum(A$setting_split$raw), 0)); num("hosp_ratio", sum(A$setting_split$raw) / sum(fd$raw), f(sum(A$setting_split$raw) / sum(fd$raw), 1))
fcn <- A$first_contact; fcv <- function(pat) one(fcn$pct[grepl(pat, fcn$first_setting)], pat)
num("inp_first", fcv("inpatient"), pct(fcv("inpatient"), 1)); num("out_first", fcv("hospital outpatient"), pct(fcv("hospital outpatient"), 1)); num("fktp_first", fcv("FKTP"), pct(fcv("FKTP"), 1))
need(abs(A$inpatient_first_pct - fcv("inpatient")) < 0.05, "the share first recorded at an admission")
ad <- A$age_at_dx; adv <- function(pat) one(ad$median_age_dx[grepl(pat, ad$grp)], pat)
num("agedx_pd", adv("Parkinson"), f(adv("Parkinson"), 0)); num("agedx_dem", adv("ementia"), f(adv("ementia"), 0)); num("agedx_oth", adv("Other"), f(adv("Other"), 0))
rr <- A$referral_rate_year; rrv <- function(y) one(rr$pct_via_fktp[rr$yr == y], paste("referral", y))
num("ref15", rrv(2015), pct(rrv(2015), 1)); num("ref17", rrv(2017), pct(rrv(2017), 1)); num("ref18", rrv(2018), pct(rrv(2018), 1))
need(rrv(2015) == 0 && rrv(2016) == 0, "the referral link is empty in 2015 and 2016")
num("ref_lo", min(rr$pct_via_fktp[rr$yr >= 2019]), pct(min(rr$pct_via_fktp[rr$yr >= 2019]), 1)); num("ref_hi", max(rr$pct_via_fktp[rr$yr >= 2019]), pct(max(rr$pct_via_fktp[rr$yr >= 2019]), 1))
rf <- A$referrer_type; rfv <- function(pat) one(rf$pct[rf$perujuk == pat], pat)
num("rt_pusk", rfv("Puskesmas"), pct(rfv("Puskesmas"), 1)); num("rt_clinic", rfv("Primary Clinic"), pct(rfv("Primary Clinic"), 1)); num("rt_hosp", rfv("Hospital"), pct(rfv("Hospital"), 1)); num("rt_gp", rfv("General Practitioner"), pct(rfv("General Practitioner"), 1))
rg <- A$referral_geo
num("rg_same", 100 * rg$same_kab / rg$tot, pct(100 * rg$same_kab / rg$tot, 1)); num("rg_cross", 100 * rg$cross_kab / rg$tot, pct(100 * rg$cross_kab / rg$tot, 1)); num("rg_prov", 100 * rg$cross_prov / rg$tot, pct(100 * rg$cross_prov / rg$tot, 1))

# ---- RQ5: the share of the expected dementia ---------------------------------------------------------------------------------------------------------------------------
num("dem_cum", dem_wt_cum, f(dem_wt_cum, 0)); num("capture", dem_capture_pct, f(dem_capture_pct, 1))
el <- A$elderly_served; elv <- function(pat, col) one(el[[col]][grepl(pat, el$group)], paste(pat, col))
num("dem_elder", elv("Dementia", "rate_per100k_elderly"), f(elv("Dementia", "rate_per100k_elderly"), 0)); num("all_elder", elv("All", "rate_per100k_elderly"), f(elv("All", "rate_per100k_elderly"), 0))
num("elder_pop", A$elderly_denom$wt_elderly, f(A$elderly_denom$wt_elderly, 0))
num("elder_pct_lo", 100 * N$dem_elder$value / 7000, f(100 * N$dem_elder$value / 7000, 1)); num("elder_pct_hi", 100 * N$dem_elder$value / 5000, f(100 * N$dem_elder$value / 5000, 1))
num("elder_x_lo", 5000 / N$dem_elder$value, f(5000 / N$dem_elder$value, 0)); num("elder_x_hi", N$farina_rate$value / N$dem_elder$value, f(N$farina_rate$value / N$dem_elder$value, 0))
num("elder_pct_farina", 100 * N$dem_elder$value / N$farina_rate$value, f(100 * N$dem_elder$value / N$farina_rate$value, 1))
num("dem_any", cf$dementia_pts, f(cf$dementia_pts, 0))
.dany <- dem_wt_cum * cf$dementia_pts / N$g_dem_raw$value
num("dem_any_wt", .dany, f(.dany, 0)); num("dem_any_capture", 100 * .dany / DEM_BENCHMARK, f(100 * .dany / DEM_BENCHMARK, 1))
num("ten_rate_sample", 1e5 * sum(pt$w) / sum(A$genpop_seg$wt), f(1e5 * sum(pt$w) / sum(A$genpop_seg$wt), 0)); num("ten_rate_djsn", 1e5 * sum(pt$w) / jkn24, f(1e5 * sum(pt$w) / jkn24, 0))

# ---- RQ6: hospital care, deaths, conditions -----------------------------------------------------------------------------------------------------------------------------
ss <- A$setting_split; ssv <- function(pat, col) one(ss[[col]][grepl(pat, ss$setting)], paste(pat, col))
num("out_raw", ssv("Outpatient", "raw"), f(ssv("Outpatient", "raw"), 0)); num("inp_raw", ssv("Inpatient", "raw"), f(ssv("Inpatient", "raw"), 0))
num("out_share", 100 * ssv("Outpatient", "raw") / sum(ss$raw), pct(100 * ssv("Outpatient", "raw") / sum(ss$raw), 1)); num("inp_share", 100 * ssv("Inpatient", "raw") / sum(ss$raw), pct(100 * ssv("Inpatient", "raw") / sum(ss$raw), 1))
ow <- A$ownership; owv <- function(k) one(ow$wt[ow$owner == k], k)
num("own_pub", 100 * owv("Public") / sum(ow$wt), pct(100 * owv("Public") / sum(ow$wt), 1)); num("own_priv", 100 * owv("Private") / sum(ow$wt), pct(100 * owv("Private") / sum(ow$wt), 1))
lo <- A$los; lov <- function(pat) one(lo$mean_los[grepl(pat, lo$grp)], pat)
num("los_pd", lov("Parkinson"), f(lov("Parkinson"), 1)); num("los_dem", lov("ementia"), f(lov("ementia"), 1)); num("los_oth", lov("Other"), f(lov("Other"), 1))
lc <- A$los_class; lcv <- function(k) one(lc$mean_los[lc$kelas_rs == k], k)
num("los_psy", lcv("Psychiatric Hospital"), f(lcv("Psychiatric Hospital"), 1)); num("los_c", lcv("Hospital Class C"), f(lcv("Hospital Class C"), 1)); num("los_a", lcv("Hospital Class A"), f(lcv("Hospital Class A"), 1))
need(lcv("Psychiatric Hospital") == max(lc$mean_los), "psychiatric hospitals have the longest mean stay")
is_ <- A$inpatient_share; isv <- function(pat) one(is_$pct_any_inp[grepl(pat, is_$grp)], pat)
num("adm_pd", isv("Parkinson"), pct(isv("Parkinson"), 1)); num("adm_dem", isv("ementia"), pct(isv("ementia"), 1)); num("adm_oth", isv("Other"), pct(isv("Other"), 1))
cfr <- A$cfr_inp; cg <- A$cfr_grp; cgv <- function(pat) one(cg$cfr_pct[grepl(pat, cg$grp)], pat)
num("cfr_all", cfr$cfr_pct, pct(cfr$cfr_pct, 1)); num("cfr_deaths", cfr$n_death, f(cfr$n_death, 0)); num("cfr_n", cfr$n_inp, f(cfr$n_inp, 0))
num("cfr_pd", cgv("Parkinson"), pct(cgv("Parkinson"), 1)); num("cfr_dem", cgv("ementia"), pct(cgv("ementia"), 1)); num("cfr_oth", cgv("Other"), pct(cgv("Other"), 1))
mo <- A$mort_overall
num("deaths_rec_n", mo$deaths_pstv18, f(mo$deaths_pstv18, 0)); num("deaths_rec", mo$crude_pct, pct(mo$crude_pct, 2)); num("deaths_wt", mo$deaths_pstv18_wt, f(mo$deaths_pstv18_wt, 0))
vg <- A$visit_gap
num("gap_med", vg$median_gap, f(vg$median_gap, 0)); num("gap_365", vg$pct_gap_gt365, pct(vg$pct_gap_gt365, 1)); num("gap_n", vg$n_gaps, f(vg$n_gaps, 0))
cm <- A$comorbid; cmo <- A_old$comorbid
cmv <- function(d, pat) one(d$pct[grepl(pat, d$komorbid)], pat)
for (k in list(c("ht", "Hypertension"), c("stroke", "Stroke"), c("dm", "Diabetes"), c("ihd", "Ischaemic"), c("hf", "Failure"), c("copd", "COPD"), c("ckd", "Kidney"), c("dep", "Depression"))) {
  num(paste0("com_", k[1]), cmv(cm, k[2]), pct(cmv(cm, k[2]), 1)); num(paste0("com_", k[1], "_old"), cmv(cmo, k[2]), pct(cmv(cmo, k[2]), 1)) }
cc <- A$comorbid_count; ccv <- function(k) one(cc$pct[cc$n_komorbid == k], k)
num("cnt0", ccv("0"), pct(ccv("0"), 1)); num("cnt1", ccv("1"), pct(ccv("1"), 1)); num("cnt2", ccv("2"), pct(ccv("2"), 1)); num("cnt3", ccv("3+"), pct(ccv("3+"), 1))
need(abs(sum(cc$pct) - 100) < 0.2, "the shares of the number of conditions add up to 100")

# ---- RQ7: cost on the verified amount ----------------------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year; cyv <- function(y, col) one(cy[[col]][cy$yr == y], paste(col, y))
for (y in c(15, 19, 20, 21, 22, 23, 24)) num(paste0("cost", y), cyv(2000 + y, "total_bil_idr"), f(cyv(2000 + y, "total_bil_idr"), 1))
need(cyv(2020, "total_bil_idr") < cyv(2019, "total_bil_idr") && cyv(2021, "total_bil_idr") < cyv(2020, "total_bil_idr"), "the verified amount fell in 2020 and 2021")
cs <- A$cost_setting; csv_ <- function(k, col) one(cs[[col]][cs$kategori == k], paste(k, col))
cost_tot <- sum(cs$total_bil_idr)
num("cost_all", cost_tot, f(cost_tot, 1))
num("ncl15", cyv(2015, "n_claims"), f(cyv(2015, "n_claims"), 0)); num("ncl24", cyv(2024, "n_claims"), f(cyv(2024, "n_claims"), 0))
num("mean15", cyv(2015, "mean_cost"), f(cyv(2015, "mean_cost"), 0)); num("mean24", cyv(2024, "mean_cost"), f(cyv(2024, "mean_cost"), 0))
cvr <- CV; num("ver_pct23", one(cvr$verified_pct_of_claimed[cvr$yr == 2023], "2023"), pct(one(cvr$verified_pct_of_claimed[cvr$yr == 2023], "2023"), 1))
need(sum(cvr$verified_pct_of_claimed == 100) == 9, "the verified amount equals the claimed amount in nine of the ten years")
cgc <- A$cost_grp; cgcv <- function(pat, col) one(cgc[[col]][grepl(pat, cgc$grp)], paste(pat, col))
for (k in list(c("pd", "Parkinson"), c("dem", "ementia"), c("oth", "Other"))) { num(paste0("cg_", k[1], "_share"), 100 * cgcv(k[2], "total_bil_idr") / sum(cgc$total_bil_idr), pct(100 * cgcv(k[2], "total_bil_idr") / sum(cgc$total_bil_idr), 1))
  num(paste0("cg_", k[1], "_mean"), cgcv(k[2], "mean_cost"), f(cgcv(k[2], "mean_cost"), 0)) }
need(cgcv("Other", "mean_cost") == max(cgc$mean_cost), "the other degenerative diseases cost the most for each claim")
num("inp_cost_share", 100 * csv_("Inpatient", "total_bil_idr") / cost_tot, pct(100 * csv_("Inpatient", "total_bil_idr") / cost_tot, 1))
num("cs_inp_mean", csv_("Inpatient", "mean_cost"), f(csv_("Inpatient", "mean_cost"), 0)); num("cs_out_mean", csv_("Outpatient", "mean_cost"), f(csv_("Outpatient", "mean_cost"), 0))
num("cs_ratio", csv_("Inpatient", "mean_cost") / csv_("Outpatient", "mean_cost"), f(csv_("Inpatient", "mean_cost") / csv_("Outpatient", "mean_cost"), 1))
pa <- A$pareto; num("top10", one(pa$spend_share[pa$top_pct == 10], "10"), pct(one(pa$spend_share[pa$top_pct == 10], "10"), 1)); num("top1", one(pa$spend_share[pa$top_pct == 1], "1"), pct(one(pa$spend_share[pa$top_pct == 1], "1"), 1))
cb <- A$cbg_top
need(grepl("KRONIS KECIL", cb$cbg[1]) && grepl("TRAKEOSTOMI", cb$cbg[3]), "the first and the third INA-CBG group of the table")
num("cbg1_share", 100 * cb$total_bil_idr[1] / cost_tot, pct(100 * cb$total_bil_idr[1] / cost_tot, 1)); num("cbg1_claims", cb$n_claims[1], f(cb$n_claims[1], 0)); num("cbg1_mean", cb$mean_cost[1], f(cb$mean_cost[1], 0))
num("cbg3_claims", cb$n_claims[3], f(cb$n_claims[3], 0)); num("cbg3_mean", cb$mean_cost[3], f(cb$mean_cost[3], 0))
need(abs(sum(cy$total_bil_idr) - cost_tot) < 0.5, "the verified amount by year equals the verified amount by setting")

# ---- RQ8: equality -------------------------------------------------------------------------------------------------------------------------------------------------------------------------
num("ri_nw", rv("Membership Segment", "Non-worker"), f(rv("Membership Segment", "Non-worker"), 2)); num("ri_pbpu", rv("Membership Segment", "PBPU (Self-paying)"), f(rv("Membership Segment", "PBPU (Self-paying)"), 2))
num("ri_ppu", rv("Membership Segment", "PPU"), f(rv("Membership Segment", "PPU"), 2)); num("ri_apbd", rv("Membership Segment", "PBI APBD"), f(rv("Membership Segment", "PBI APBD"), 2))
num("ri_apbn", rv("Membership Segment", "PBI APBN"), f(rv("Membership Segment", "PBI APBN"), 2)); num("ri_java", rv("Island", "Java"), f(rv("Island", "Java"), 2)); num("ri_mp", rv("Island", "Maluku-Papua"), f(rv("Island", "Maluku-Papua"), 2))
srp <- A$served_rate_prov |> dplyr::filter(prov_name != "Unknown") |> dplyr::arrange(dplyr::desc(rate_per100k)); nsr <- nrow(srp)
num("prov_hi", srp$rate_per100k[1], f(srp$rate_per100k[1], 0)); num("prov_hi_name", srp$prov_name[1], srp$prov_name[1])
for (i in 2:5) { num(paste0("prov", i, "_name"), srp$prov_name[i], srp$prov_name[i]); num(paste0("prov", i, "_rate"), srp$rate_per100k[i], f(srp$rate_per100k[i], 0)) }
num("prov_lo", srp$rate_per100k[nsr], f(srp$rate_per100k[nsr], 0)); num("prov_lo_name", srp$prov_name[nsr], srp$prov_name[nsr])
for (i in 2:4) { num(paste0("prov_lo", i, "_name"), srp$prov_name[nsr - i + 1], srp$prov_name[nsr - i + 1]); num(paste0("prov_lo", i), srp$rate_per100k[nsr - i + 1], f(srp$rate_per100k[nsr - i + 1], 0)) }
num("prov_ratio", srp$rate_per100k[1] / srp$rate_per100k[nsr], f(srp$rate_per100k[1] / srp$rate_per100k[nsr], 1))
sri <- A$served_rate_island; sriv <- function(k) one(sri$rate_per100k[sri$island == k], k)
num("isl_rate_java", sriv("Java"), f(sriv("Java"), 0)); num("isl_rate_mp", sriv("Maluku-Papua"), f(sriv("Maluku-Papua"), 0))
need(sriv("Maluku-Papua") == min(sri$rate_per100k) && sriv("Java") == max(sri$rate_per100k), "island rates: Maluku and Papua lowest, Java highest")
dpr <- A$dementia_prov |> dplyr::filter(prov_name != "Unknown")
num("dem_prov_lt10", sum(dpr$raw_pts < 10), as.character(sum(dpr$raw_pts < 10)))
sgr <- A$ses_gradient; sgv <- function(k) one(sgr$rate_per100k[sgr$segmen == k], k)
num("ses_nw", sgv("Non-worker"), f(sgv("Non-worker"), 0)); num("ses_apbn", sgv("PBI APBN"), f(sgv("PBI APBN"), 0)); num("ses_pbpu", sgv("PBPU (Self-paying)"), f(sgv("PBPU (Self-paying)"), 0))
num("ses_ppu", sgv("PPU"), f(sgv("PPU"), 0)); num("ses_apbd", sgv("PBI APBD"), f(sgv("PBI APBD"), 0))
need(sgv("Non-worker") == max(sgr$rate_per100k) && sgv("PBI APBN") == min(sgr$rate_per100k), "the rate is highest for the non-workers and lowest for PBI APBN")
sgd <- A$ses_gradient_dem; sgdv <- function(k) one(sgd$rate_per100k[sgd$segmen == k], k)
num("sesd_nw", sgdv("Non-worker"), f(sgdv("Non-worker"), 0)); num("sesd_apbn", sgdv("PBI APBN"), f(sgdv("PBI APBN"), 0))
num("icl_nonpbi", CK$icl$r_nonpbi, f(CK$icl$r_nonpbi, 0)); num("icl_pbi", CK$icl$r_pbi, f(CK$icl$r_pbi, 0)); num("icl_ratio", CK$icl$icl_aggregate, f(CK$icl$icl_aggregate, 2))
num("icl_pbpu_ratio", CK$icl$icl_pbpu, f(CK$icl$icl_pbpu, 2)); num("icld_ratio", CK$icl_dem$icl_aggregate, f(CK$icl_dem$icl_aggregate, 2))
num("ci", CK$ci$CI, sprintf("%+.3f", CK$ci$CI)); num("cid", CK$ci_dem$CI, sprintf("%+.3f", CK$ci_dem$CI))
need(abs(CK$icl$icl_aggregate - CK$icl_dem$icl_aggregate) < 0.1 && CK$ci$CI > 0 && CK$ci_dem$CI > 0, "the gradient of dementia is as steep as the gradient of all the diseases")
