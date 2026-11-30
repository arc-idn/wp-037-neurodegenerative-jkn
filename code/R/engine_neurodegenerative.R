## ==========================================================================
## Neurodegenerative Disorders (Parkinson's Disease & Dementia) in Indonesia's
## National Health Insurance (JKN)
## ENGINE: build on schema `reguler` (true 1% household sample -> unbiased trends
## + population rates). Case universe = any neurodegenerative dx (any dx field +
## SDX): Parkinson G20-G22; Alzheimer/dementia G30 + F00-F03; other degenerative
## G23/G31/G32. 2015-2024. Weighted by PSTV15. TIER-2 served-vs-need theme:
## served rate = DETECTION/ACCESS, not prevalence (higher = better detection).
## Cloned from the Cataract Eye engine (procedure layer removed; theme-specific
## F-pillar = dementia detection gap, late diagnosis, aging denominator, care
## setting, mortality-as-meaningful, LTC linkage narrative).
## Read references/bpjs_codebook.md for field gotchas (FKL15A vs FKL16 2015-2016,
##   casts, comorbidity=FKL15A+SDX, integer64+bit64, na.rm, save A$pt last).
## ==========================================================================
suppressPackageStartupMessages({
  library(DBI); library(RPostgres); library(bit64); library(dplyr); library(tidyr); library(lubridate)
})
OUT <- Sys.getenv("ARC_PROJECT_DIR", ".")
LOG <- file.path(OUT,"engine.log")
lg <- function(...) cat(sprintf("[%s] ", format(Sys.time(),"%H:%M:%S")), ..., "\n", file=LOG, append=TRUE)
cat("", file=LOG)
con <- dbConnect(RPostgres::Postgres(),
  dbname=Sys.getenv("BPJS_DB_NAME"), host=Sys.getenv("BPJS_DB_HOST"),
  port=as.integer(Sys.getenv("BPJS_DB_PORT")), user=Sys.getenv("BPJS_DB_USER"),
  password=Sys.getenv("BPJS_DB_PASSWORD"))
q  <- function(sql) dbGetQuery(con, sql); ex <- function(sql) dbExecute(con, sql)
lg("connected")

## ---- SQL fragments (SWAP POINTS) -------------------------------------------
## Neurodegenerative active set (regex, 3-char + F0[0-3]/G30 subgroups):
##   Parkinson G20,G21,G22 ; Dementia G30,F00,F01,F02,F03 ; Other G23,G31,G32.
## GOTCHA: FKL15A is ENTIRELY NULL in 2015-2016 (dx lives in FKL16); scan
## FKL15A + FKL16 + FKL17A + FKL18 + SDX so no years are lost.
NEURO_RX <- "^(G2[012]|G30|F0[0-3]|G23|G31|G32)"
SDX_RX   <- "(^|[^A-Z])(G2[012]|G30|F0[0-3]|G23|G31|G32)"
nc <- function(col) sprintf("CASE WHEN upper(left(trim(%s),3)) ~ '%s' THEN upper(left(trim(%s),3)) END", col, NEURO_RX, col)
## first non-null neuro 3-char code across dx fields (+ SDX substring)
NEURO_DX_FKRTL <- sprintf("COALESCE(%s,%s,%s,%s, substring(upper(\"SDX\") from 'G2[012]|G30|F0[0-3]|G23|G31|G32'))",
                          nc('"FKL15A"'), nc('"FKL17A"'), nc('"FKL16"'), nc('"FKL18"'))
NEURO_DX_BOOL  <- sprintf("(upper(\"FKL15A\") ~ '%1$s' OR upper(\"FKL16\") ~ '%1$s' OR upper(\"FKL17A\") ~ '%1$s' OR upper(\"FKL18\") ~ '%1$s' OR upper(\"SDX\") ~ '%2$s')",
                          NEURO_RX, SDX_RX)
## diagnostic subgroup (clinical rank): Parkinson, Alzheimer/dementia, other degenerative
grank <- function(code) sprintf("CASE WHEN %1$s IN ('G20','G21','G22') THEN 1
   WHEN %1$s IN ('G30','F00','F01','F02','F03') THEN 2
   WHEN %1$s IN ('G23','G31','G32') THEN 3 ELSE 9 END", code)
RANK_LAB <- c("Penyakit Parkinson (G20-G22)","Alzheimer & Demensia (G30/F00-F03)",
              "Penyakit Degeneratif Lain (G23/G31/G32)")
glab <- function(r) ifelse(!is.na(r) & r>=1 & r<=3, RANK_LAB[r], RANK_LAB[3])

## visit typology (no procedure axis for this theme)
VTYPE <- sprintf("CASE
   WHEN %s THEN 'Rawat penyakit neurodegeneratif (diagnosis)'
   ELSE 'Lainnya (kontak peserta)' END", NEURO_DX_BOOL)
## "strict" neuro encounter (seen FOR a neurodegenerative disease) for LOS/quality
NEURO_STRICT <- NEURO_DX_BOOL

prov_lu <- tibble::tribble(~prov,~prov_name,~island,
 11,"Aceh","Sumatera",12,"Sumatera Utara","Sumatera",13,"Sumatera Barat","Sumatera",14,"Riau","Sumatera",
 15,"Jambi","Sumatera",16,"Sumatera Selatan","Sumatera",17,"Bengkulu","Sumatera",18,"Lampung","Sumatera",
 19,"Kep. Bangka Belitung","Sumatera",21,"Kepulauan Riau","Sumatera",31,"DKI Jakarta","Jawa",
 32,"Jawa Barat","Jawa",33,"Jawa Tengah","Jawa",34,"DI Yogyakarta","Jawa",35,"Jawa Timur","Jawa",36,"Banten","Jawa",
 51,"Bali","Bali-Nusra",52,"Nusa Tenggara Barat","Bali-Nusra",53,"Nusa Tenggara Timur","Bali-Nusra",
 61,"Kalimantan Barat","Kalimantan",62,"Kalimantan Tengah","Kalimantan",63,"Kalimantan Selatan","Kalimantan",
 64,"Kalimantan Timur","Kalimantan",65,"Kalimantan Utara","Kalimantan",71,"Sulawesi Utara","Sulawesi",
 72,"Sulawesi Tengah","Sulawesi",73,"Sulawesi Selatan","Sulawesi",74,"Sulawesi Tenggara","Sulawesi",
 75,"Gorontalo","Sulawesi",76,"Sulawesi Barat","Sulawesi",81,"Maluku","Maluku-Papua",82,"Maluku Utara","Maluku-Papua",
 91,"Papua Barat","Maluku-Papua",94,"Papua","Maluku-Papua",95,"Papua Barat Daya","Maluku-Papua",
 96,"Papua Selatan","Maluku-Papua",97,"Papua Tengah","Maluku-Papua",98,"Papua Pegunungan","Maluku-Papua")

## ===========================================================================
## Define case pids: scan reguler.fkrtl once, materialize the neuro visit
## universe into a TEMP table `mh` (restricted to the case pid set).
## ===========================================================================
lg("define case pids (reguler.fkrtl scan)")
ex("DROP TABLE IF EXISTS ndpid")
ex(sprintf("CREATE TEMP TABLE ndpid AS
  SELECT DISTINCT (\"PSTV01\"::bigint)::text pid
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024 AND %s", NEURO_DX_BOOL))
ex("CREATE INDEX ON ndpid(pid)"); ex("ANALYZE ndpid")
ncase <- as.numeric(q("SELECT count(*) n FROM ndpid")$n); lg("case pids:", ncase)

## materialize all FKRTL claims of case pids (fast per-patient pillars)
lg("materialize ndrtl (all fkrtl claims of cases)")
ex("DROP TABLE IF EXISTS ndrtl")
ex("CREATE TEMP TABLE ndrtl AS SELECT f.* FROM reguler.fkrtl f JOIN ndpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
    WHERE f.year BETWEEN 2015 AND 2024")
ex("CREATE INDEX ON ndrtl((\"PSTV01\"::bigint))"); ex("ANALYZE ndrtl")

## discover FKTP partitions for reguler (7)
fktp_tabs <- q("SELECT table_name FROM information_schema.tables
  WHERE table_schema='reguler' AND table_name LIKE 'fktp%' ORDER BY table_name")$table_name
lg("fktp tables:", paste(fktp_tabs, collapse=","))
## FKTP neuro case rows (FKP15 dx in the neuro set) for case pids
fktp_union <- paste(sprintf(
 "SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, NULL::int dyear,
    EXTRACT(YEAR FROM date_kap)::int yr, 'FKTP' src, 'fktp' lvl, date_kap::date d, date_kap::date dis,
    NULL::numeric cost, NULL::int fkl14, NULL::int own, NULL::int htype, NULL::int poli, NULL::text cbg,
    upper(left(trim(\"FKP15\"),3)) code, 'FKTP: layanan primer' vtype, true neuro_strict
  FROM reguler.%s WHERE EXTRACT(YEAR FROM date_kap) BETWEEN 2015 AND 2024
    AND upper(left(trim(\"FKP15\"),3)) ~ '%s'", fktp_tabs, NEURO_RX), collapse="\n  UNION ALL\n  ")

## COST FIELD (8 Nov 2026, edition 7): `cost` below is FKL48, the amount VERIFIED by BPJS Kesehatan. Editions 1 to 6 summed FKL47,
## the amount claimed by the hospital (the PI decided on 7 Nov 2026 that every JKN cost figure uses FKL48). This engine copy was
## changed but NOT re-run: the report prices the claims in R from the raw rows (R/00_extract.R, R/01_cost.R), and the frozen
## aggregate bundle still holds the FKL47 cost tables of the 3 Aug 2026 run (kept as the parity reference).
lg("build temp mh")
ex("DROP TABLE IF EXISTS mh")
ex(sprintf("CREATE TEMP TABLE mh AS
WITH u AS (
  SELECT (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV03\"::date birth,
    \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov, \"PSTV10\"::int kab, \"PSTV18\"::int dyear,
    year::int yr, 'FKRTL' src,
    CASE WHEN \"FKL10\"=2 THEN 'fkrtl_inp' ELSE 'fkrtl_out' END lvl,
    \"FKL03\"::date d, \"FKL04\"::date dis,
    CASE WHEN \"FKL48\">0 THEN \"FKL48\"::numeric END cost, \"FKL14\"::int fkl14,
    \"FKL07\"::int own, \"FKL09\"::int htype, \"FKL11\"::int poli, upper(trim(\"FKL19A\")) cbg,
    %s code, %s vtype, %s neuro_strict
  FROM ndrtl WHERE %s
  UNION ALL
  %s
)
SELECT u.*, %s grank FROM u",
  NEURO_DX_FKRTL, VTYPE, NEURO_STRICT, NEURO_DX_BOOL, fktp_union, grank("code")))
ex("CREATE INDEX ON mh(pid)"); ex("CREATE INDEX ON mh(pid,d)"); ex("ANALYZE mh")
nmh <- q("SELECT count(*) n, count(DISTINCT pid) p FROM mh")
lg("mh rows:", nmh$n, " distinct pid:", nmh$p)
ex("DROP TABLE IF EXISTS mhpid"); ex("CREATE TEMP TABLE mhpid AS SELECT DISTINCT pid FROM mh")
ex("CREATE INDEX ON mhpid(pid)"); ex("ANALYZE mhpid")

A <- list()
A$meta <- list(built=as.character(Sys.time()),
  source="the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def="Pasien penyakit neurodegeneratif = >=1 klaim ICD-10 Parkinson (G20-G22), Alzheimer/demensia (G30/F00-F03), atau degeneratif lain (G23/G31/G32) pada FKL15A/16/17A/18/SDX, 2015-2024. FKTP: FKP15.",
  tier="TIER-2 served-versus-need: served rate = deteksi/akses, BUKAN prevalensi. Served tinggi = deteksi/akses lebih baik; served rendah = under-diagnosis.",
  years="2015-2024", weight="PSTV15 (proyeksi nasional)", rank_lab=RANK_LAB,
  mh_rows=as.numeric(nmh$n), mh_pids=as.numeric(nmh$p), case_pids=ncase, fktp_tabs=fktp_tabs)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
lg("L0 cohort flow")
A$cohort_flow <- q(sprintf("SELECT
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.member) member_cohort,
  (SELECT count(DISTINCT (\"PSTV01\"::bigint)::text) FROM reguler.fkrtl) any_fkrtl_claim,
  (SELECT count(DISTINCT pid) FROM mh WHERE %s) neuro_dx_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE grank=1) parkinson_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE grank=2) dementia_pts,
  (SELECT count(DISTINCT pid) FROM mh WHERE src='FKTP') fktp_neuro_pts,
  (SELECT count(*) FROM mhpid) analytic_cohort",
  "neuro_strict AND src='FKRTL' AND code IS NOT NULL"))
## adjacent codes EXCLUDED from the active neurodegenerative denominator, reported separately:
## R41 (cognitive symptoms/memory disturbance, no formal dx) & F05 (delirium, not dementia)
A$excluded_codes <- q("SELECT
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^R41' OR upper(\"FKL16\") ~ '^R41' OR upper(\"SDX\") ~ '(^|[^A-Z])R41') r41_cognitive_symptom_pts,
  count(DISTINCT (\"PSTV01\"::bigint)::text) FILTER (WHERE upper(\"FKL15A\") ~ '^F05' OR upper(\"FKL16\") ~ '^F05' OR upper(\"SDX\") ~ '(^|[^A-Z])F05') f05_delirium_pts
  FROM reguler.fkrtl WHERE year BETWEEN 2015 AND 2024")

## ---- PATIENT-LEVEL backbone ------------------------------------------------
lg("patient backbone")
pt <- q("SELECT pid, max(w) w, max(sex) sex, min(birth) birth, max(seg) seg, max(kelas) kelas,
  max(prov) prov, max(kab) kab, max(dyear) dyear, min(yr) first_yr, max(yr) last_yr,
  min(d) FILTER (WHERE d IS NOT NULL) first_dt,
  count(*) FILTER (WHERE lvl='fktp') n_fktp,
  count(*) FILTER (WHERE lvl='fkrtl_out') n_rjtl,
  count(*) FILTER (WHERE lvl='fkrtl_inp') n_ritl,
  bool_or(lvl='fkrtl_inp') any_inp_flag,
  sum(cost) total_cost, min(grank) primary_rank
  FROM mh GROUP BY pid")
lg("patients:", nrow(pt))
## first-contact setting (late-presentation proxy): level of the earliest-dated neuro claim
fc <- q("WITH r AS (SELECT pid, d, lvl, row_number() OVER (PARTITION BY pid ORDER BY d ASC, CASE lvl WHEN 'fktp' THEN 0 WHEN 'fkrtl_out' THEN 1 ELSE 2 END) rn
   FROM mh WHERE d IS NOT NULL)
  SELECT pid, lvl first_lvl FROM r WHERE rn=1")
pt <- pt |> left_join(fc, by="pid") |>
  mutate(any_inp_flag=coalesce(any_inp_flag, FALSE),
  grp=factor(glab(primary_rank),levels=RANK_LAB),
  age=first_yr-year(birth), age=ifelse(age<0|age>110,NA,age),
  age_dx=year(first_dt)-year(birth), age_dx=ifelse(age_dx<0|age_dx>110,NA,age_dx),
  age_kat=cut(age,c(-Inf,17,39,59,Inf),labels=c("<18","18-39","40-59",">=60")),
  sex_lab=recode(sex,`1`="Laki-laki",`2`="Perempuan",.default="Tidak diketahui"),
  seg_lab=recode(seg,`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU",.default="Missing"),
  pbi=case_when(seg %in% c(2,3)~"PBI (Disubsidi)", seg %in% c(1,4,5)~"Non-PBI", TRUE~"Missing"),
  kelas_lab=recode(kelas,`1`="Kelas I",`2`="Kelas II",`3`="Kelas III",.default="Missing"),
  first_setting=case_when(first_lvl=="fkrtl_inp"~"Kontak pertama: rawat inap (proxy presentasi lambat)",
                          first_lvl=="fkrtl_out"~"Kontak pertama: rawat jalan RS",
                          first_lvl=="fktp"~"Kontak pertama: FKTP (primer)", TRUE~"Tidak diketahui"),
  visits_total=coalesce(n_fktp,0L)+coalesce(n_rjtl,0L)+coalesce(n_ritl,0L),
  elderly=!is.na(age) & age>=60,
  any_inp=n_ritl>0, any_fktp=n_fktp>0, any_fkrtl=(n_rjtl+n_ritl)>0)
A$strata_patient <- pt |> count(grp,wt=w,name="weighted") |>
  left_join(count(pt,grp,name="raw"),by="grp") |>
  mutate(pct_w=round(100*weighted/sum(weighted),1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
lg("A prev/inc/geo")
A$prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr, min(grank) grank FROM mh GROUP BY pid, yr)
  SELECT yr, grank, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr,grank ORDER BY yr,grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
A$incidence <- pt |> filter(first_yr>=2016) |> count(first_yr,wt=w,name="wt_new") |>
  left_join(count(filter(pt,first_yr>=2016),first_yr,name="raw_new"),by="first_yr") |> rename(yr=first_yr)
## per-subgroup served-patient trend (Parkinson / dementia / other), for the subgroup facet
A$prev_year_grp <- A$prev_year |> group_by(yr, grp) |>
  summarise(raw_pts=sum(raw_pts), wt_pts=sum(wt_pts), .groups="drop")
## DEMENTIA prevalence (headline subgroup): patients with a dementia dx per year
A$dementia_prev_year <- q("WITH vr AS (SELECT pid, max(w) w, yr FROM mh WHERE grank=2 GROUP BY pid, yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM vr GROUP BY yr ORDER BY yr")
A$geo_prov <- pt |> count(prov,wt=w,name="wt_pts") |> left_join(count(pt,prov,name="raw_pts"),by="prov") |>
  left_join(prov_lu,by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"),
  island=coalesce(island,"Tidak diketahui"), pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island!="Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts=sum(wt_pts),raw_pts=sum(raw_pts),.groups="drop") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,!is.na(kab)),kab,name="raw_pts"),by="kab") |> arrange(desc(wt_pts))
## dementia-only per-province patient count (raw+weighted) for the top-province table (sparse -> suppression in RMD)
A$dementia_prov <- q("WITH v AS (SELECT DISTINCT pid, prov, w FROM (SELECT pid, prov, max(w) w FROM mh WHERE grank=2 GROUP BY pid, prov) z)
  SELECT prov, count(*) raw_pts, round(sum(w)) wt_pts FROM v WHERE prov IS NOT NULL GROUP BY prov ORDER BY raw_pts DESC") |>
  left_join(prov_lu, by="prov") |> mutate(prov_name=coalesce(prov_name,"Tidak diketahui"), island=coalesce(island,"Tidak diketahui"))
## stable cohort (debias accrual)
A$stable_prev <- q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid),
  st AS (SELECT pid FROM fl WHERE fy<=2016 AND ly>=2023),
  py AS (SELECT m.pid,m.yr,max(m.w) w FROM mh m JOIN st USING(pid) GROUP BY m.pid,m.yr)
  SELECT yr, count(*) raw_pts, round(sum(w)) wt_pts FROM py GROUP BY yr ORDER BY yr")
A$stable_n <- as.numeric(q("WITH fl AS (SELECT pid,min(yr) fy,max(yr) ly FROM mh GROUP BY pid)
  SELECT count(*) n FROM fl WHERE fy<=2016 AND ly>=2023")$n)

## ===========================================================================
## THEME-SPECIFIC (F-pillar): dementia detection gap vs external benchmark,
## late diagnosis, aging denominator, care setting, LTC-linkage narrative.
## ===========================================================================
lg("Theme: detection gap / late dx / aging denominator")
## elderly (>=60) general-population denominator (weighted) for the aging-denominator served rate
A$elderly_denom <- q("SELECT round(sum(w)) wt_elderly, count(*) raw_elderly FROM (
   SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid, \"PSTV15\"::numeric w,
     (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST) z
   WHERE age BETWEEN 60 AND 110")
## cumulative-ever served patients by subgroup (raw + weighted) = detection captured 2015-2024
A$served_cumulative <- pt |> group_by(grp) |>
  summarise(raw_pts=n(), wt_pts=round(sum(w)), .groups="drop") |>
  bind_rows(tibble(grp="TOTAL neurodegeneratif", raw_pts=nrow(pt), wt_pts=round(sum(pt$w))))
## neuro & dementia served among the elderly (aging-denominator detection rate per 100k elderly)
eld_neuro <- pt |> filter(elderly) |> summarise(raw=n(), wt=round(sum(w)))
eld_dem   <- pt |> filter(elderly, primary_rank==2) |> summarise(raw=n(), wt=round(sum(w)))
A$elderly_served <- data.frame(
  group=c("Semua neurodegeneratif","Demensia (subgrup)"),
  raw_pts=c(eld_neuro$raw, eld_dem$raw), wt_pts=c(eld_neuro$wt, eld_dem$wt),
  wt_elderly=as.numeric(A$elderly_denom$wt_elderly),
  rate_per100k_elderly=round(c(eld_neuro$wt, eld_dem$wt)/as.numeric(A$elderly_denom$wt_elderly)*1e5,0))
## first-contact setting distribution (late-presentation proxy)
A$first_contact <- pt |> filter(first_setting!="Tidak diketahui") |>
  count(first_setting, wt=w, name="wt_pts") |>
  left_join(count(filter(pt,first_setting!="Tidak diketahui"), first_setting, name="raw_pts"), by="first_setting") |>
  mutate(pct=round(100*wt_pts/sum(wt_pts),1)) |> arrange(desc(wt_pts))
A$inpatient_first_pct <- round(100*sum(pt$w[pt$first_lvl=="fkrtl_inp"], na.rm=TRUE)/sum(pt$w[!is.na(pt$first_lvl)], na.rm=TRUE),1)
## age at first diagnosis (median) by subgroup - a high median for dementia = late diagnosis
A$age_at_dx <- pt |> filter(!is.na(age_dx)) |> group_by(grp) |>
  summarise(n=n(), median_age_dx=round(median(age_dx, na.rm=TRUE),0),
            q1=round(quantile(age_dx,0.25,na.rm=TRUE),0), q3=round(quantile(age_dx,0.75,na.rm=TRUE),0),
            .groups="drop")
## any-inpatient share by subgroup (dementia often reaches care only when hospitalised)
A$inpatient_share <- pt |> group_by(grp) |>
  summarise(n=n(), n_inp=sum(any_inp), pct_any_inp=round(100*mean(any_inp),1), .groups="drop")

## ---- PILLAR B: FKTP ---------------------------------------------------------
lg("B FKTP")
A$fktp_dx <- q("SELECT grank, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY grank ORDER BY wt DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$fktp_year <- q("SELECT yr, count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKTP' GROUP BY yr ORDER BY yr")
ptc <- pt |> mutate(grpc=case_when(any_fktp & any_fkrtl~"FKTP + FKRTL", any_fktp & !any_fkrtl~"FKTP saja",
                                   !any_fktp & any_fkrtl~"FKRTL saja", TRUE~"Lainnya"))
A$coverage <- ptc |> count(grpc, wt=w, name="wt") |> left_join(count(ptc, grpc, name="raw"), by="grpc") |>
  mutate(pct=round(100*wt/sum(wt),1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting ----------------------------------
lg("C FKRTL")
A$util_year <- q("SELECT yr, lvl, count(*) raw_visits, round(sum(w)) wt_visits FROM mh GROUP BY yr,lvl ORDER BY yr,lvl") |>
  mutate(level=recode(lvl, fktp="FKTP (Primer)", fkrtl_out="FKRTL Rawat Jalan", fkrtl_inp="FKRTL Rawat Inap"))
A$los <- q("SELECT grank, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los,
  percentile_cont(0.25) WITHIN GROUP (ORDER BY los) q1, percentile_cont(0.75) WITHIN GROUP (ORDER BY los) q3
  FROM (SELECT grank,(dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND neuro_strict AND dis IS NOT NULL AND d IS NOT NULL
        AND (dis-d) BETWEEN 0 AND 365) z GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$los_class <- q("SELECT kelas_rs, count(*) n_inp, round(avg(los)::numeric,1) mean_los,
  percentile_cont(0.5) WITHIN GROUP (ORDER BY los) median_los
  FROM (SELECT CASE WHEN htype IN (1,5,9) THEN 'RS Kelas A' WHEN htype IN (2,6,10) THEN 'RS Kelas B'
      WHEN htype IN (3,7,11) THEN 'RS Kelas C' WHEN htype IN (4,8,12) THEN 'RS Kelas D'
      WHEN htype=25 THEN 'Klinik' WHEN htype=18 THEN 'RS Jiwa (RSJ)' ELSE 'RS Khusus/Lain' END kelas_rs,
      (dis-d) los FROM mh WHERE lvl='fkrtl_inp' AND neuro_strict AND dis IS NOT NULL AND d IS NOT NULL AND (dis-d) BETWEEN 0 AND 365) z
  GROUP BY kelas_rs ORDER BY n_inp DESC")
A$setting_split <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat Inap (RITL)' ELSE 'Rawat Jalan (RJTL)' END setting,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$ownership <- q("SELECT CASE WHEN own=9 THEN 'Swasta' WHEN own BETWEEN 1 AND 8 THEN 'Publik' ELSE 'Lainnya' END owner,
  count(*) raw, round(sum(w)) wt FROM mh WHERE src='FKRTL' GROUP BY 1 ORDER BY wt DESC")
A$emergency_year <- q("SELECT yr, count(*) FILTER(WHERE poli IN (7,14)) raw_igd, count(*) tot_fkrtl,
   round(sum(w) FILTER(WHERE poli IN (7,14))) wt_igd FROM mh WHERE src='FKRTL' GROUP BY yr ORDER BY yr") |>
  mutate(pct_igd=round(100*raw_igd/tot_fkrtl,1))

## ---- PILLAR D: Inter - referral & connectivity -----------------------------
lg("D referral")
A$referral_rate_year <- q("SELECT year::int yr,
   round(100.0*count(*) FILTER(WHERE \"FKP02\" IS NOT NULL AND trim(\"FKP02\")<>'')/count(*),1) pct_via_fktp
   FROM ndrtl WHERE year BETWEEN 2015 AND 2024 GROUP BY yr ORDER BY yr")
A$referrer_type <- q("SELECT \"FKL28\"::int code, count(*) raw FROM ndrtl
   WHERE year BETWEEN 2015 AND 2024 AND \"FKL28\" IS NOT NULL AND \"FKL28\"<>98 GROUP BY 1 ORDER BY raw DESC") |>
  mutate(perujuk=recode(code,`1`="Puskesmas",`2`="Rumah Sakit",`3`="Klinik Pratama",`4`="Dokter Umum",
    `5`="Klinik Utama",`6`="Apotik",`7`="Dokter Gigi",`8`="Laboratorium",`9`="Pemerintah", .default="Lainnya"),
    pct=round(100*raw/sum(raw),1))
A$referral_geo <- q("SELECT
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"=\"FKL26\") same_kab,
   count(*) FILTER(WHERE \"FKL05\"=\"FKL25\" AND \"FKL06\"<>\"FKL26\") cross_kab,
   count(*) FILTER(WHERE \"FKL05\"<>\"FKL25\") cross_prov, count(*) tot
   FROM ndrtl WHERE year BETWEEN 2015 AND 2024 AND \"FKL25\" IS NOT NULL AND \"FKL25\"<>98")

## ---- PILLAR E: member <-> facility geography -------------------------------
lg("E member-faskes geo")
A$mf_geo <- q("SELECT count(*) tot,
   round(100.0*count(*) FILTER(WHERE \"PSTV09\"=\"PSTV13\")/count(*),1) same_prov,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL")
A$mf_geo_prov <- q("SELECT \"PSTV09\"::int prov, count(*) members,
   round(100.0*count(*) FILTER(WHERE \"PSTV10\"=\"PSTV14\")/count(*),1) pct_same_kab
   FROM reguler.member m JOIN mhpid p ON (m.\"PSTV01\"::bigint)::text=p.pid
   WHERE \"PSTV09\" IS NOT NULL AND \"PSTV13\" IS NOT NULL GROUP BY 1 HAVING count(*)>=50")

## ---- PILLAR F: process / outcome / mortality -------------------------------
lg("F outcome/mortality (meaningful for progressive fatal disease)")
A$mort_inhosp <- q("SELECT yr, count(*) raw_deaths, round(sum(w)) wt_deaths FROM mh
  WHERE src='FKRTL' AND fkl14=3 GROUP BY yr ORDER BY yr")
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear,wt=w,name="wt_deaths") |>
  left_join(count(filter(pt,!is.na(dyear)),dyear,name="raw_deaths"),by="dyear")
A$mort_overall <- list(n_pts=nrow(pt), deaths_pstv18=sum(!is.na(pt$dyear)),
  deaths_pstv18_wt=round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct=round(100*sum(!is.na(pt$dyear))/nrow(pt),2))
## in-hospital CFR by subgroup (inpatient) - meaningful here (progressive, aspiration, complications)
A$cfr_inp <- q("SELECT count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/count(*),2) cfr_pct FROM mh WHERE lvl='fkrtl_inp' AND neuro_strict")
A$cfr_grp <- q("SELECT grank, count(*) n_inp, count(*) FILTER(WHERE fkl14=3) n_death,
  round(100.0*count(*) FILTER(WHERE fkl14=3)/NULLIF(count(*),0),2) cfr_pct
  FROM mh WHERE lvl='fkrtl_inp' AND neuro_strict GROUP BY grank ORDER BY grank") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
## continuity: median interval between successive neuro FKRTL visits (follow-up proxy)
A$visit_gap <- q("WITH g AS (SELECT pid, d - lag(d) OVER (PARTITION BY pid ORDER BY d) gap
     FROM mh WHERE src='FKRTL' AND d IS NOT NULL)
  SELECT count(*) n_gaps, round(percentile_cont(0.5) WITHIN GROUP (ORDER BY gap)) median_gap,
   round(100.0*count(*) FILTER(WHERE gap>365)/count(*),1) pct_gap_gt365 FROM g WHERE gap IS NOT NULL AND gap>0")

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
lg("G comorbidity")
N_ND <- nrow(pt); A$n_neuro_pts <- N_ND
cmd <- function(rx) sprintf("count(DISTINCT CASE WHEN dx ~ '^%1$s' OR sdx ~ '(^|[^A-Z])%1$s' THEN pid END)", rx)
A$comorbid <- q(sprintf("SELECT %s ht, %s dm, %s stroke, %s ihd, %s hf, %s depr, %s ckd, %s copd
  FROM (SELECT (f.\"PSTV01\"::bigint)::text pid, upper(f.\"FKL15A\") dx, upper(f.\"SDX\") sdx FROM ndrtl f
        WHERE f.year BETWEEN 2015 AND 2024) f JOIN mhpid p USING (pid)",
   cmd('I1[0-5]'),cmd('E1[0-4]'),cmd('I6'),cmd('I2[0-5]'),cmd('I50'),cmd('F3[23]'),cmd('N1[789]'),cmd('J4[0-4]'))) |>
  tidyr::pivot_longer(everything(), names_to="key", values_to="n_pts") |>
  mutate(komorbid=recode(key, ht="Hipertensi (I10-15)", dm="Diabetes (E10-14)",
    stroke="Stroke (I60-69)", ihd="Penyakit Jantung Iskemik (I20-25)", hf="Gagal Jantung (I50)",
    depr="Depresi (F32-33)", ckd="Penyakit Ginjal Kronik (N17-19)", copd="PPOK (J40-44)"),
    n_pts=as.numeric(n_pts), pct=round(100*n_pts/N_ND,1)) |> arrange(desc(n_pts)) |> select(komorbid,n_pts,pct)
A$comorbid_count <- q("WITH c AS (
  SELECT (f.\"PSTV01\"::bigint)::text pid,
   max((f.\"FKL15A\" ~ '^I1[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I1[0-5]')::int)+
   max((f.\"FKL15A\" ~ '^E1[0-4]' OR f.\"SDX\" ~ '(^|[^A-Z])E1[0-4]')::int)+
   max((f.\"FKL15A\" ~ '^I6' OR f.\"SDX\" ~ '(^|[^A-Z])I6')::int)+
   max((f.\"FKL15A\" ~ '^I2[0-5]' OR f.\"SDX\" ~ '(^|[^A-Z])I2[0-5]')::int)+
   max((f.\"FKL15A\" ~ '^F3[23]' OR f.\"SDX\" ~ '(^|[^A-Z])F3[23]')::int) ncc
  FROM ndrtl f JOIN mhpid p ON (f.\"PSTV01\"::bigint)::text=p.pid
  WHERE f.year BETWEEN 2015 AND 2024 GROUP BY 1)
  SELECT CASE WHEN ncc=0 THEN '0' WHEN ncc=1 THEN '1' WHEN ncc=2 THEN '2' ELSE '3+' END n_komorbid,
   count(*) n_pts FROM c GROUP BY 1 ORDER BY 1") |>
  mutate(n_pts=as.numeric(n_pts), pct=round(100*n_pts/sum(n_pts),1))

## ---- PILLAR H: economics ----------------------------------------------------
lg("H economics")
A$cost_year <- q("SELECT yr, count(*) n_claims, round(sum(cost*w)/1e9,1) total_bil_idr,
  round(avg(cost)) mean_cost, percentile_cont(0.5) WITHIN GROUP (ORDER BY cost) median_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY yr ORDER BY yr")
## cost by subgroup (Parkinson vs dementia vs other)
A$cost_grp <- q("SELECT grank, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY grank ORDER BY total_bil_idr DESC") |>
  mutate(grp=factor(glab(grank),levels=RANK_LAB))
A$cost_setting <- q("SELECT CASE WHEN lvl='fkrtl_inp' THEN 'Rawat inap' ELSE 'Rawat jalan' END kategori,
   count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
   FROM mh WHERE src='FKRTL' AND cost IS NOT NULL GROUP BY 1 ORDER BY total_bil_idr DESC")
A$cbg_top <- q("SELECT cbg, count(*) n_claims, round(sum(cost*w)/1e9,2) total_bil_idr, round(avg(cost)) mean_cost
  FROM mh WHERE src='FKRTL' AND cbg IS NOT NULL AND cbg<>'' GROUP BY cbg ORDER BY total_bil_idr DESC LIMIT 15")
## Pareto (weighted cost concentration)
pc <- pt |> filter(!is.na(total_cost) & total_cost>0) |> arrange(desc(total_cost)) |>
  mutate(wc=total_cost*w, cum=cumsum(wc)/sum(wc), cump=cumsum(w)/sum(w))
A$pareto <- data.frame(top_pct=c(1,5,10,20),
  spend_share=sapply(c(.01,.05,.10,.20), function(p) round(100*pc$cum[which(pc$cump>=p)[1]],1)))
A$cost_total_bil <- round(sum(pt$total_cost*pt$w,na.rm=TRUE)/1e9,1)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop) ====
## ===========================================================================
lg("Table 1 + General Pop genm")
ex("DROP TABLE IF EXISTS genm")
ex("CREATE TEMP TABLE genm AS SELECT DISTINCT ON ((\"PSTV01\"::bigint)::text) (\"PSTV01\"::bigint)::text pid,
   \"PSTV15\"::numeric w, \"PSTV05\"::int sex, \"PSTV08\"::int seg, \"PSTV07\"::int kelas, \"PSTV09\"::int prov,
   (2024 - EXTRACT(YEAR FROM \"PSTV03\"::date))::int age
   FROM reguler.member ORDER BY (\"PSTV01\"::bigint)::text, member_year DESC NULLS LAST")
ex("ANALYZE genm")
gen <- q("SELECT chr, level, round(100.0*sum(w)/sum(sum(w)) OVER (PARTITION BY chr),1) pct, count(*) n FROM (
    SELECT w,'Jenis Kelamin' chr, CASE sex WHEN 1 THEN 'Laki-laki' WHEN 2 THEN 'Perempuan' END level FROM genm WHERE sex IN (1,2)
    UNION ALL SELECT w,'Kelompok Usia', CASE WHEN age<18 THEN '<18' WHEN age<40 THEN '18-39' WHEN age<60 THEN '40-59' ELSE '>=60' END FROM genm WHERE age BETWEEN 0 AND 110
    UNION ALL SELECT w,'Segmentasi (Membership)', CASE seg WHEN 1 THEN 'Bukan Pekerja' WHEN 2 THEN 'PBI APBN' WHEN 3 THEN 'PBI APBD' WHEN 4 THEN 'PBPU (Mandiri)' WHEN 5 THEN 'PPU' END FROM genm WHERE seg IN (1,2,3,4,5)
    UNION ALL SELECT w,'Kelas Rawat', CASE kelas WHEN 1 THEN 'Kelas I' WHEN 2 THEN 'Kelas II' WHEN 3 THEN 'Kelas III' END FROM genm WHERE kelas IN (1,2,3)
    UNION ALL SELECT w,'Pulau', CASE WHEN prov BETWEEN 11 AND 21 THEN 'Sumatera' WHEN prov BETWEEN 31 AND 36 THEN 'Jawa'
       WHEN prov BETWEEN 51 AND 53 THEN 'Bali-Nusra' WHEN prov BETWEEN 61 AND 65 THEN 'Kalimantan'
       WHEN prov BETWEEN 71 AND 76 THEN 'Sulawesi' WHEN prov>=81 THEN 'Maluku-Papua' END FROM genm WHERE prov IS NOT NULL
  ) z WHERE level IS NOT NULL GROUP BY chr, level")
A$genpop_dist <- gen |> rename(char=chr)
gp_n <- q("SELECT count(*) raw, round(sum(w)) wt FROM genm")
pt$island <- coalesce(prov_lu$island[match(pt$prov,prov_lu$prov)],"Tidak diketahui")
wdist <- function(df,var,lab){
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing","Tidak diketahui")) |>
    count(level=as.character(.data[[var]]), wt=w, name="n") |>
    mutate(pct=round(100*n/sum(n),1), char=lab) |> select(char,level,pct) }
col_long <- function(df, with_grp){
  out <- bind_rows(wdist(df,"sex_lab","Jenis Kelamin"), wdist(df,"age_kat","Kelompok Usia"),
    wdist(df,"seg_lab","Segmentasi (Membership)"), wdist(df,"kelas_lab","Kelas Rawat"),
    wdist(df,"island","Pulau"))
  if(with_grp) out <- bind_rows(out, wdist(df,"grp","Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin","Kelompok Usia","Segmentasi (Membership)","Kelas Rawat","Pulau","Kelompok Diagnostik")
o  <- col_long(pt,TRUE)    |> rename(Overall=pct)
ff <- col_long(filter(pt,any_fktp),TRUE)  |> rename(FKTP=pct)
fr <- col_long(filter(pt,any_fkrtl),TRUE) |> rename(FKRTL=pct)
gp <- gen |> transmute(char=chr, level, GeneralPop=pct)
A$table1 <- ff |> full_join(fr,by=c("char","level")) |> full_join(o,by=c("char","level")) |>
  full_join(gp,by=c("char","level")) |>
  mutate(char=factor(char,levels=char_order)) |> arrange(char, desc(Overall)) |>
  select(char,level,FKTP,FKRTL,Overall,GeneralPop)
A$table1_n <- data.frame(kolom=c("FKTP","FKRTL","Overall","GeneralPop"),
  wt=c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw=c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop ==========================
## ===========================================================================
lg("I equity")
A$genpop_prov <- q("SELECT prov, count(*) raw, round(sum(w)) wt FROM genm WHERE prov IS NOT NULL GROUP BY prov")
A$genpop_seg  <- q("SELECT seg, count(*) raw, round(sum(w)) wt FROM genm WHERE seg IN (1,2,3,4,5) GROUP BY seg")
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, neuro_wt=wt_pts, raw_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt=wt), by="prov") |>
  filter(!is.na(genpop_wt) & genpop_wt>0 & !is.na(prov_name)) |>
  mutate(rate_per100k=round(neuro_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1`="Bukan Pekerja",`2`="PBI APBN",`3`="PBI APBD",`4`="PBPU (Mandiri)",`5`="PPU")
neuro_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt=w, name="neuro_wt")
A$ses_gradient <- neuro_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per100k=round(neuro_wt/genpop_wt*1e5,1)) |> arrange(desc(rate_per100k))
## dementia-specific served-rate by segment (the most detection-sensitive subgroup)
dem_seg <- pt |> filter(seg %in% 1:5, primary_rank==2) |> count(seg, wt=w, name="dem_wt")
A$ses_gradient_dem <- dem_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt=wt), by="seg") |>
  mutate(segmen=seg_lab_map[as.character(seg)],
         pbi=ifelse(seg %in% c(2,3),"PBI (disubsidi)","Non-PBI"),
         rate_per100k=round(dem_wt/genpop_wt*1e5,1)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop>0) |>
  mutate(repr=round(Overall/GeneralPop,2)) |> select(char,level,Overall,GeneralPop,repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(neuro_wt=sum(neuro_wt), genpop_wt=sum(genpop_wt), .groups="drop") |>
  mutate(rate_per100k=round(neuro_wt/genpop_wt*1e5,0)) |> arrange(desc(rate_per100k))

## ---- save A$pt LAST (after island col + all derived cols) ------------------
A$pt <- pt
saveRDS(A, file.path(OUT,"neurodegenerative_jkn_aggregates.rds"))
lg("SAVED bundle. DONE.")
dbDisconnect(con)
cat("\n== HEADLINES ==\n")
print(A$cohort_flow); print(A$strata_patient)
cat("served cumulative by subgroup:\n"); print(A$served_cumulative)
cat("elderly denom:\n"); print(A$elderly_denom); cat("elderly served:\n"); print(A$elderly_served)
cat("first-contact setting:\n"); print(A$first_contact)
cat("inpatient-first pct:", A$inpatient_first_pct, "\n")
cat("age at dx by subgroup:\n"); print(A$age_at_dx)
cat("inpatient share:\n"); print(A$inpatient_share)
cat("dementia prev by year:\n"); print(A$dementia_prev_year)
cat("mortality overall:\n"); print(A$mort_overall); print(A$cfr_inp)
cat("excluded codes:\n"); print(A$excluded_codes)
cat("cost total (miliar):", A$cost_total_bil, "\n")
cat("served_rate_prov spread:\n"); print(summary(A$served_rate_prov$rate_per100k))
cat("DONE\n")
