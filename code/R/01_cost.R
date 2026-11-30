## ==========================================================================
## NCD-Y-01  Pillar H (cost) rebuilt from the raw hospital claims, on the VERIFIED amount (FKL48).
##
## Why this file exists: the engine (R/engine_neurodegenerative.R) summed FKL47, the amount CLAIMED by the hospital,
## inside the database. The ARC JKN standard is the amount VERIFIED by BPJS Kesehatan (FKL48). R/00_extract.R writes both
## columns for every hospital claim that carries a neurodegenerative diagnosis, and this file recomputes the six cost objects
## of the engine (cost_year, cost_grp, cost_setting, cbg_top, pareto, cost_total_bil) and the per-patient cost column of the
## patient backbone from those rows, with the same filters and the same rounding as the engine's SQL.
##
## Parity rule: cost_tables(claims, "fkl47", A) must give back the frozen tables of the engine run of 3 August 2026
## (check_parity() below); only then is the amount switched to fkl48. The report stops if the parity check fails.
##
## Input : data frame of hospital claims (columns of data/raw/neurodegenerative_fkrtl_claims.csv.gz), A = frozen aggregates
##         (for the patient backbone A$pt: pid and the patient weight, which the engine took over primary-care rows as well).
## Output: list(cost_year, cost_grp, cost_setting, cbg_top, pareto, cost_total_bil, pt_cost) and, from
##         cost_claimed_verified(), the claimed-and-verified table.
## ==========================================================================

## SQL "round(x, d)" on a positive numeric rounds half away from zero; R's round() rounds half to even
.pg_round <- function(x, d = 0) floor(x * 10^d + 0.5) / 10^d

## The engine's regular expressions (R/engine_neurodegenerative.R, SWAP POINTS), copied unchanged
NEURO_RX <- "^(G2[012]|G30|F0[0-3]|G23|G31|G32)"
SDX_RX   <- "(^|[^A-Z])(G2[012]|G30|F0[0-3]|G23|G31|G32)"
SDX_SUB  <- "G2[012]|G30|F0[0-3]|G23|G31|G32"
RANK_LAB <- c("Penyakit Parkinson (G20-G22)", "Alzheimer & Demensia (G30/F00-F03)", "Penyakit Degeneratif Lain (G23/G31/G32)")

.up   <- function(x) toupper(ifelse(is.na(x), "", x))
.trim <- function(x) sub(" +$", "", sub("^ +", "", x))          # SQL trim(): spaces only
## SQL: CASE WHEN upper(left(trim(col),3)) ~ NEURO_RX THEN upper(left(trim(col),3)) END
.nc <- function(x) { t <- toupper(substr(.trim(ifelse(is.na(x), "", x)), 1, 3)); ifelse(grepl(NEURO_RX, t), t, NA_character_) }
## SQL: substring(upper(sdx) from SDX_SUB), the leftmost match
.sdx_code <- function(x) { u <- .up(x); m <- regexpr(SDX_SUB, u); ifelse(m > 0, substring(u, m, m + attr(m, "match.length") - 1), NA_character_) }

## The engine's hospital-claim universe (table mh, FKRTL part): claims that carry a neurodegenerative diagnosis in any of
## FKL15A, FKL16, FKL17A, FKL18 or SDX. The claim's diagnostic subgroup is the first code found in the order
## FKL15A, FKL17A, FKL16, FKL18, SDX (rank 1 Parkinson, 2 Alzheimer and dementia, 3 other degenerative).
.mh_claims <- function(cl, amount) {
  dxh <- grepl(NEURO_RX, .up(cl$fkl15a)) | grepl(NEURO_RX, .up(cl$fkl16)) | grepl(NEURO_RX, .up(cl$fkl17a)) |
         grepl(NEURO_RX, .up(cl$fkl18)) | grepl(SDX_RX, .up(cl$sdx))
  cl <- cl[dxh, , drop = FALSE]
  code <- .nc(cl$fkl15a); for (v in list(.nc(cl$fkl17a), .nc(cl$fkl16), .nc(cl$fkl18), .sdx_code(cl$sdx))) code <- ifelse(is.na(code), v, code)
  grank <- ifelse(code %in% c("G20", "G21", "G22"), 1L,
           ifelse(code %in% c("G30", "F00", "F01", "F02", "F03"), 2L,
           ifelse(code %in% c("G23", "G31", "G32"), 3L, 9L)))
  amt <- as.numeric(cl[[amount]])
  data.frame(pid = cl$pid, w = cl$w, yr = cl$year, grank = grank,
             inp = !is.na(cl$fkl10) & cl$fkl10 == 2,
             cbg = toupper(.trim(ifelse(is.na(cl$fkl19a), "", cl$fkl19a))),
             cost = ifelse(!is.na(amt) & amt > 0, amt, NA_real_),    # a missing or non-positive amount is no cost
             stringsAsFactors = FALSE)
}

cost_tables <- function(cl, amount, A) {
  mh <- .mh_claims(cl, amount)
  hc <- mh[!is.na(mh$cost), ]                                       # engine: WHERE src='FKRTL' AND cost IS NOT NULL
  cost_year <- do.call(rbind, lapply(split(hc, hc$yr), function(x) data.frame(
    yr = x$yr[1], n_claims = nrow(x), total_bil_idr = .pg_round(sum(x$cost * x$w) / 1e9, 1),
    mean_cost = .pg_round(mean(x$cost)), median_cost = unname(quantile(x$cost, .5, type = 7)))))
  cost_grp <- do.call(rbind, lapply(split(hc, hc$grank), function(x) data.frame(
    grank = x$grank[1], n_claims = nrow(x), total_bil_idr = .pg_round(sum(x$cost * x$w) / 1e9, 2), mean_cost = .pg_round(mean(x$cost)))))
  cost_grp <- cost_grp[order(-cost_grp$total_bil_idr), ]
  cost_grp$grp <- factor(RANK_LAB[ifelse(cost_grp$grank >= 1 & cost_grp$grank <= 3, cost_grp$grank, 3L)], levels = RANK_LAB)
  kat <- ifelse(hc$inp, "Rawat inap", "Rawat jalan")
  cost_setting <- do.call(rbind, lapply(unique(kat), function(k) { x <- hc[kat == k, ]; data.frame(
    kategori = k, n_claims = nrow(x), total_bil_idr = .pg_round(sum(x$cost * x$w) / 1e9, 2), mean_cost = .pg_round(mean(x$cost))) }))
  cost_setting <- cost_setting[order(-cost_setting$total_bil_idr), ]
  ## engine: cbg IS NOT NULL AND cbg<>'' over ALL claims of mh (also those without an amount), sum and mean over the amounts
  hb <- mh[mh$cbg != "", ]
  cbg_top <- do.call(rbind, lapply(split(hb, hb$cbg), function(x) data.frame(
    cbg = x$cbg[1], n_claims = nrow(x), total_bil_idr = .pg_round(sum(x$cost * x$w, na.rm = TRUE) / 1e9, 2),
    mean_cost = .pg_round(mean(x$cost, na.rm = TRUE)))))
  cbg_top <- cbg_top[order(-cbg_top$total_bil_idr, cbg_top$cbg), ][1:15, ]
  ## patient totals over the engine's patient backbone (A$pt: every patient of the analytic cohort, weight as the engine took it);
  ## primary-care rows carry no amount, so a patient with no hospital amount has no total (NA), as in the engine
  tc <- tapply(mh$cost, mh$pid, function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE))
  pt <- A$pt[, c("pid", "w")]
  pt$total_cost <- as.numeric(tc[pt$pid])
  pc <- pt[!is.na(pt$total_cost) & pt$total_cost > 0, ]
  pc <- pc[order(-pc$total_cost), ]
  pc$cum <- cumsum(pc$total_cost * pc$w) / sum(pc$total_cost * pc$w); pc$cump <- cumsum(pc$w) / sum(pc$w)
  pareto <- data.frame(top_pct = c(1, 5, 10, 20),
    spend_share = sapply(c(.01, .05, .10, .20), function(p) .pg_round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
  rownames(cost_year) <- rownames(cost_grp) <- rownames(cost_setting) <- rownames(cbg_top) <- NULL
  list(cost_year = cost_year, cost_grp = cost_grp, cost_setting = cost_setting, cbg_top = cbg_top, pareto = pareto,
       cost_total_bil = .pg_round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1),
       pt_cost = pt[, c("pid", "total_cost")])
}

## Claimed and verified spending by year (the small table added in edition 7): the same claims, both amounts, the same
## weight and the same filter (an amount counts when it is above zero), so the two columns are comparable.
cost_claimed_verified <- function(cl) {
  c47 <- .mh_claims(cl, "fkl47"); c48 <- .mh_claims(cl, "fkl48")
  yrs <- sort(unique(c(c47$yr, c48$yr)))
  out <- data.frame(yr = yrs)
  out$claims_claimed  <- vapply(yrs, function(y) sum(!is.na(c47$cost[c47$yr == y])), numeric(1))
  out$claims_verified <- vapply(yrs, function(y) sum(!is.na(c48$cost[c48$yr == y])), numeric(1))
  out$claimed_bil  <- vapply(yrs, function(y) .pg_round(sum((c47$cost * c47$w)[c47$yr == y], na.rm = TRUE) / 1e9, 1), numeric(1))
  out$verified_bil <- vapply(yrs, function(y) .pg_round(sum((c48$cost * c48$w)[c48$yr == y], na.rm = TRUE) / 1e9, 1), numeric(1))
  out$verified_pct_of_claimed <- ifelse(out$claimed_bil > 0, round(100 * out$verified_bil / out$claimed_bil, 1), NA_real_)
  out
}

## Parity check: the FKL47 run of cost_tables() against the frozen engine tables. Returns a data frame (object, ok, detail).
check_parity <- function(res, A) {
  cmp <- function(nm, new, old, key = NULL) {
    old <- as.data.frame(old); new <- as.data.frame(new)
    if (!is.null(key)) { new <- new[match(old[[key]], new[[key]]), , drop = FALSE]; old <- old[, setdiff(names(old), key), drop = FALSE] }
    old <- old[, setdiff(names(old), "grp"), drop = FALSE]           # a label column is no number
    new <- new[, names(old), drop = FALSE]
    num <- function(d) { d[] <- lapply(d, as.numeric, USE.NAMES = FALSE); d }
    new <- num(new); old <- num(old)
    d <- mapply(function(a, b) { i <- !(is.na(a) & is.na(b)); if (any(is.na(a) != is.na(b))) Inf else max(0, abs(a[i] - b[i]) / pmax(1, abs(b[i]))) }, new, old)
    data.frame(object = nm, ok = nrow(new) == nrow(old) && all(is.finite(d)) && max(d) < 1e-9, detail = paste0("max relative difference ", format(max(d), digits = 3)))
  }
  r <- rbind(cmp("cost_year", res$cost_year, A$cost_year), cmp("cost_grp", res$cost_grp, A$cost_grp, key = "grank"),
             cmp("cost_setting", res$cost_setting, A$cost_setting, key = "kategori"), cmp("cbg_top", res$cbg_top, A$cbg_top, key = "cbg"),
             cmp("pareto", res$pareto, A$pareto))
  tot <- data.frame(object = "cost_total_bil", ok = isTRUE(all.equal(res$cost_total_bil, as.numeric(A$cost_total_bil))),
                    detail = paste(res$cost_total_bil, "vs", A$cost_total_bil))
  pp <- merge(res$pt_cost, A$pt[, c("pid", "total_cost")], by = "pid", suffixes = c("_new", "_old"))
  same <- function(a, b) identical(is.na(a), is.na(b)) && all(abs(a[!is.na(a)] - b[!is.na(b)]) < 1e-6)
  ok_pt <- same(pp$total_cost_new, pp$total_cost_old) && nrow(pp) == nrow(A$pt)
  rbind(r, tot, data.frame(object = paste0("patient totals (", format(nrow(A$pt), big.mark = ","), ")"), ok = ok_pt, detail = paste(nrow(pp), "patients")))
}
