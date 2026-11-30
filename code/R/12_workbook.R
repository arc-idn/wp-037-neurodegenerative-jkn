# Step 12. Companion workbook: the numbers behind every exhibit are written to one workbook, outputs/neurodegenerative_tables_EN.xlsx, with one sheet for each
# table (the sheet names of the earlier edition, in the order of the earlier edition). The csv file of each exhibit is written by the chunk of the exhibit itself.
# Reads the list XL filled by the exhibits (addXL); writes the workbook.
WB_SHEETS <- c("F1_cohort_flow", "Table1_characteristics", "A1_served_prev_per100k", "A2_stable_cohort", "A2_diagnostic_subgroups", "A2b_subgroup_trend", "A3_age_sex",
               "A4_geo_island", "A4_geo_prov", "A5_dementia_gap", "A6_aging_denominator", "B2_coverage", "B1_fktp_dx", "C1_setting", "C2_los", "C2_los_class",
               "C3_ownership", "D1_referral_rate", "D2_referrer", "D3_referral_geo", "E1_member_facility", "E2_out_of_district",
               "F1_first_contact", "F1b_age_at_dx", "F2_inpatient_share", "F3_mortality", "F3b_cfr_grp", "F4_continuity", "G1_comorbidity",
               "G2_comorbid_count", "H1_cost_year", "H1b_cost_grp", "H1c_claimed_verified", "H2_cost_setting", "H3_pareto", "H4_cbg_top",
               "I1_representation_index", "I2_served_rate_prov", "I2b_dementia_prov", "I3_ses_gradient", "I3b_ses_gradient_dem", "I5_formal_equity")
write_workbook <- function() {
  miss <- setdiff(WB_SHEETS, names(XL)); if (length(miss)) stop("Exhibit tables missing from the workbook: ", paste(miss, collapse = ", "))
  writexl::write_xlsx(XL[WB_SHEETS], file.path(OUT_DIR, "neurodegenerative_tables_EN.xlsx"))
  invisible(length(WB_SHEETS))
}
