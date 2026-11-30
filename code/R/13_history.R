# Step 13. Revision history of the earlier editions: the rows of editions 1 to 6 as published, and the row of edition 7, written from the tables themselves: every
# headline cost figure of the claimed amount (FKL47, editions 1 to 6) against the verified amount (FKL48, edition 7). Reads OLD and NEW (R/03_corrections.R, labels
# in R/04_labels_en.R); writes nothing. Used by the revision history of the paper (sections/p10b_history.qmd).
history_rows <- function(OLD, NEW) {
  ROWS_OLD <- c(
    r"---(| 1 | 3 August 2026 | First edition: served-versus-need analysis of Parkinson's disease and dementia in JKN claims, 2015-2024, with an Indonesian edition. |)---",
    r"---(| 2 | 8 September 2026 | Reproducible edition with the analysis code visible and the extraction quoted from the engine script. |)---",
    r"---(| 3 | 12 October 2026 | Report redrawn from the published aggregate tables, with the code of every chunk folded in the page and the engine and style scripts listed under Code; ARC house style and centre chart palette; chart axes drawn in black. The extraction and cleaning of the database could not yet be ported to R, so this edition redraws from the published aggregates. Estimates unchanged from edition 2. |)---",
    r"---(| 4 | 14 October 2026 | Larger type for reading on screen (body text, tables, captions and chart labels); estimates unchanged from edition 3. |)---",
    r"---(| 5 | 14 October 2026 | Type set to the house standard (body text 11 pt, tables 9 pt); estimates unchanged from edition 4. |)---",
    r"---(| 6 | 14 October 2026 | Tables scroll in their own box (wide tables sideways, long tables downwards with the header row kept in view); estimates unchanged from edition 5. |)---"
  )
  f0 <- function(x) formatC(round(x), format = "d", big.mark = ",")
  f1 <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
  cost_figs <- function(T) {                          # the headline cost figures, from one set of cost tables
    cy <- T$cost_year; cs <- T$cost_setting; cg <- T$cost_grp; cb <- T$cbg_top; pa <- T$pareto
    y <- function(col, yr) cy[[col]][cy$yr == yr]
    s <- function(k, col) cs[[col]][cs$kategori == k]
    g <- function(r, col) cg[[col]][cg$grank == r]
    c(`Spend in 2015, IDR bn` = y("total_bil_idr", 2015), `Spend in 2024, IDR bn` = y("total_bil_idr", 2024),
      `Spend 2015 to 2024, all claims, IDR bn` = sum(cs$total_bil_idr),
      `Mean cost per claim in 2015, IDR` = y("mean_cost", 2015), `Mean cost per claim in 2024, IDR` = y("mean_cost", 2024),
      `Parkinson spend, IDR bn` = g(1, "total_bil_idr"), `Alzheimer and dementia spend, IDR bn` = g(2, "total_bil_idr"),
      `Other degenerative spend, IDR bn` = g(3, "total_bil_idr"),
      `Inpatient spend, IDR bn` = s("Inpatient", "total_bil_idr"), `Outpatient spend, IDR bn` = s("Outpatient", "total_bil_idr"),
      `Inpatient mean claim, IDR` = s("Inpatient", "mean_cost"), `Outpatient mean claim, IDR` = s("Outpatient", "mean_cost"),
      `Share of spend of the top 1 per cent of patients, per cent` = pa$spend_share[pa$top_pct == 1],
      `Share of spend of the top 10 per cent of patients, per cent` = pa$spend_share[pa$top_pct == 10],
      `Share of spend of the top 20 per cent of patients, per cent` = pa$spend_share[pa$top_pct == 20],
      `Largest INA-CBG group spend, IDR bn` = cb$total_bil_idr[1],
      `Claims with an amount in 2015` = y("n_claims", 2015), `Claims with an amount in 2024` = y("n_claims", 2024))
  }
  old_f <- cost_figs(OLD); new_f <- cost_figs(NEW)
  rel <- abs(new_f - old_f) / pmax(abs(old_f), 1)
  rel[is.na(rel)] <- as.numeric(is.na(old_f) != is.na(new_f))[is.na(rel)]   # a figure that appears or disappears counts as changed
  show <- function(x, nm) if (grepl("(per cent|IDR bn)$", nm)) f1(x) else f0(x)
  headline <- c("Spend in 2015, IDR bn", "Spend in 2024, IDR bn", "Spend 2015 to 2024, all claims, IDR bn",
                "Mean cost per claim in 2024, IDR", "Inpatient mean claim, IDR", "Share of spend of the top 10 per cent of patients, per cent")
  fmt_pair <- function(nm) sprintf("%s %s to %s", sub(", (IDR bn|IDR|per cent)$", " (\\1)", nm), show(old_f[[nm]], nm), show(new_f[[nm]], nm))
  chg <- if (max(rel) < 0.001) {
    paste0("every rupiah figure moves by under 0.1 per cent (headline: ", paste(vapply(headline, fmt_pair, ""), collapse = "; "), ")")
  } else {
    paste0("figures that change, old (claimed) to new (verified): ", paste(vapply(names(old_f)[rel > 0], fmt_pair, ""), collapse = "; "))
  }
  row7 <- paste0("| 7 | 8 November 2026 | Every cost figure is now on the verified amount (FKL48, verified by BPJS Kesehatan), where editions 1 to 6 summed the amount claimed by the hospital (FKL47). ",
    "The cost tables (spend by year, by diagnostic group, by care setting, concentration and the largest INA-CBG groups) are rebuilt in R from the raw hospital claims in the folder; ",
    "the same code on the claimed amount first reproduced the engine tables of 3 August 2026 exactly. A new table sets claimed against verified spending by year. ",
    "Exhibits that carry no rupiah are unchanged from edition 6; in the cost exhibits: ", chg, ". |")
  list(rows = c(ROWS_OLD, row7), cost_changed = max(rel), n_cost_figs = length(old_f))
}
