## ============================================================================
## NCD-G-01  STEP 2: TABLES (mh + pt + an_claims -> list A)
##
## Needs the objects made by 01_clean.R. Builds every number the report shows
## into one list, A, organised by the report's pillars (A prevalence ... I equity).
## The report reads A$<name>. "wt" columns are weighted by PSTV15 (national
## projection); "raw" columns are sample counts.
##
## Rounding: pg_round() rounds halves away from zero, as the original PostgreSQL
## engine did for numeric values; round() (R) rounds halves to even and is kept
## where the original engine rounded a double or rounded in R.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

pg_round <- function(x, digits = 0) sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
wsum <- function(w) if (length(w) == 0 || all(is.na(w))) NA_real_ else pg_round(sum(w, na.rm = TRUE))
q_type7 <- function(x, p) unname(quantile(x, p, type = 7))   # = PostgreSQL percentile_cont
rnum <- function(x) as.numeric(x)

A <- list()
A$meta <- list(built = as.character(Sys.time()),
  source = "the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def = "Pasien anemia gizi = >=1 klaim D50 (anemia defisiensi besi) atau D64 (anemia gizi/tak spesifik) pada FKL15A/16/17A/18/SDX. FKTP: FKP15 D50/D64.",
  cost_def = "Biaya = FKL48 (biaya verifikasi / verified-paid), scope klaim FKRTL berkode anemia (FKL15A/SDX). Tertimbang PSTV15. /1e9 = miliar IDR.",
  floor_note = "Anemia jarang dikode sebagai diagnosis PRIMER (umumnya sekunder ke kehamilan/penyakit kronik); angka klaim ini adalah LANTAI yang sangat di bawah prevalensi komunitas (lihat triangulasi Riskesdas).",
  years = "2015-2024", weight = "PSTV15 (proyeksi nasional)", rank_lab = RANK_LAB,
  mh_rows = nrow(mh), mh_pids = length(mhpid), case_pids = length(anpid), fktp_tabs = FKTP_TABLES)

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
A$cohort_flow <- data.frame(
  member_cohort = ref_counts$member_cohort, any_fkrtl_claim = ref_counts$any_fkrtl_claim,
  an_dx_pts = n_distinct(mh$pid[mh$src == "FKRTL" & !is.na(mh$code)]),
  # Edition 5 correction: this bar used to repeat the all-patients count (47,232, the same as the step before it).
  # It now counts patients with D50/D64 in the main diagnosis FKL15A. FKL15A is empty in all 2015-2016 claims and in
  # 16-20% of 2017-2018 claims, so the count rests on 2017-2024 (the report labels the bar accordingly).
  an_primary_pts = n_distinct(an_claims$PSTV01[an_primary(an_claims) %in% TRUE]),
  fktp_an_pts = n_distinct(mh$pid[mh$src == "FKTP"]),
  analytic_cohort = length(mhpid))

A$strata_patient <- pt |> count(grp, wt = w, name = "weighted") |>
  left_join(count(pt, grp, name = "raw"), by = "grp") |>
  mutate(pct_w = round(100 * weighted / sum(weighted), 1)) |> arrange(desc(weighted))

## ---- PILLAR A: prevalence / incidence / geo / demographics -----------------
vr <- mh |> group_by(pid, yr) |> summarise(w = mxn(w), grank = min(grank), .groups = "drop")
A$prev_year <- vr |> group_by(yr, grank) |> summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |>
  arrange(yr, grank) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |>
  summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
A$incidence <- pt |> filter(first_yr >= 2016) |> count(first_yr, wt = w, name = "wt_new") |>
  left_join(count(filter(pt, first_yr >= 2016), first_yr, name = "raw_new"), by = "first_yr") |> rename(yr = first_yr)
## primary-position served (the floor) per year
A$primary_year <- an_claims[an_primary(an_claims) %in% TRUE, ] |> mutate(pid = PSTV01, yr = as.integer(year)) |>
  group_by(pid, yr) |> summarise(w = max(PSTV15), .groups = "drop") |>
  group_by(yr) |> summarise(raw_pts = n(), wt_pts = round(sum(w)), .groups = "drop") |> arrange(yr)
A$geo_prov <- pt |> count(prov, wt = w, name = "wt_pts") |> left_join(count(pt, prov, name = "raw_pts"), by = "prov") |>
  left_join(prov_lu, by = "prov") |> mutate(prov_name = coalesce(prov_name, "Tidak diketahui"),
  island = coalesce(island, "Tidak diketahui"), pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island != "Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts = sum(wt_pts), raw_pts = sum(raw_pts), .groups = "drop") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(kab)), kab, name = "raw_pts"), by = "kab") |> arrange(desc(wt_pts))
A$age_sex <- pt |> filter(!is.na(age_kat), sex %in% c(1, 2)) |>
  count(age_kat, sex_lab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(age_kat), sex %in% c(1, 2)), age_kat, sex_lab, name = "raw_pts"),
            by = c("age_kat", "sex_lab"))
A$subtype_dist <- mh |> filter(src == "FKRTL", !is.na(subtype)) |> group_by(subtype) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt)) |>
  mutate(pct = round(100 * wt / sum(wt), 1))
## stable cohort (debias accrual): people seen in 2016 or earlier AND in 2023 or later
fl <- mh |> group_by(pid) |> summarise(fy = min(yr), ly = max(yr), .groups = "drop")
st <- fl$pid[fl$fy <= 2016 & fl$ly >= 2023]
A$stable_prev <- mh |> filter(pid %in% st) |> group_by(pid, yr) |> summarise(w = mxn(w), .groups = "drop") |>
  group_by(yr) |> summarise(raw_pts = n(), wt_pts = wsum(w), .groups = "drop") |> arrange(yr)
A$stable_n <- length(st)

## ---- WUS / maternal / child framing ----------------------------------------
A$priority_groups <- pt |> summarise(
  wt_total = round(sum(w)), raw_total = n(),
  wt_wus = round(sum(w[wus])), raw_wus = sum(wus),
  wt_child = round(sum(w[child])), raw_child = sum(child),
  wt_female = round(sum(w[sex == 2], na.rm = TRUE)), raw_female = sum(sex == 2, na.rm = TRUE))
## pregnancy co-code (O-codes co-occurring with anaemia, esp O990 anaemia complicating pregnancy)
preg_hit <- or3(rx(toupper(an_claims$FKL15A), "^O99[0-2]"), rx(toupper(an_claims$FKL16), "^O99[0-2]"),
                rx(toupper(an_claims$SDX), "(^|[^A-Z])O99[0-2]"), rx(toupper(an_claims$FKL15A), "^O"),
                rx(toupper(an_claims$SDX), "(^|[^A-Z])O9")) %in% TRUE
A$preg_linked <- data.frame(n_pts = n_distinct(an_claims$PSTV01[preg_hit]), n_claims = sum(preg_hit))
## anaemia served per year split by WUS vs others
A$wus_year <- mh |> group_by(pid, yr) |>
  summarise(w = mxn(w), fem = if (all(is.na(sex))) NA else any(sex == 2, na.rm = TRUE),
            by_ = mxn(year(birth)), .groups = "drop") |>
  mutate(is_wus = (fem %in% TRUE) & (yr - by_) >= 15 & (yr - by_) <= 49 & !is.na(yr - by_)) |>
  group_by(yr) |>
  summarise(raw_wus = sum(is_wus), wt_wus = wsum(w[is_wus]), raw_all = n(), wt_all = wsum(w), .groups = "drop") |>
  arrange(yr) |> mutate(pct_wus = round(100 * raw_wus / raw_all, 1))

## ---- PILLAR B: FKTP ---------------------------------------------------------
A$fktp_dx <- mh |> filter(src == "FKTP") |> group_by(grank) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |>
  arrange(desc(wt)) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$fktp_year <- mh |> filter(src == "FKTP") |> group_by(yr) |> summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(yr)
ptc <- pt |> mutate(grpc = case_when(any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
                                     !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"))
A$coverage <- ptc |> count(grpc, wt = w, name = "wt") |> left_join(count(ptc, grpc, name = "raw"), by = "grpc") |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity/LOS/setting/transfusion ----------------------
A$util_year <- mh |> group_by(yr, lvl) |> summarise(raw_visits = n(), wt_visits = wsum(w), .groups = "drop") |>
  arrange(yr, lvl) |>
  mutate(level = recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap"))
A$los <- mh |> filter(lvl == "fkrtl_inp", an_strict, !is.na(dis), !is.na(d)) |>
  mutate(los = as.numeric(dis - d)) |> filter(los >= 0, los <= 365) |> group_by(grank) |>
  summarise(n_inp = n(), mean_los = pg_round(mean(los), 1), median_los = q_type7(los, .5),
            q1 = q_type7(los, .25), q3 = q_type7(los, .75), .groups = "drop") |> arrange(grank) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$setting_split <- mh |> filter(src == "FKRTL") |>
  group_by(setting = ifelse(lvl == "fkrtl_inp", "Rawat Inap (RITL)", "Rawat Jalan (RJTL)")) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$ownership <- mh |> filter(src == "FKRTL") |>
  group_by(owner = ifelse(own %in% 9, "Swasta", ifelse(own %in% 1:8, "Publik", "Lainnya"))) |>
  summarise(raw = n(), wt = wsum(w), .groups = "drop") |> arrange(desc(wt))
A$emergency_year <- mh |> filter(src == "FKRTL") |> group_by(yr) |>
  summarise(raw_igd = sum(poli %in% c(7, 14)), tot_fkrtl = n(), wt_igd = wsum(w[poli %in% c(7, 14)]), .groups = "drop") |>
  arrange(yr) |> mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1))
## transfusion (severe anaemia proxy)
A$transfuse_year <- mh |> filter(src == "FKRTL") |> group_by(yr) |>
  summarise(raw_tf = sum(transfuse %in% TRUE), wt_tf = wsum(w[transfuse %in% TRUE]),
            raw_pts = n_distinct(pid[transfuse %in% TRUE]), .groups = "drop") |> arrange(yr)
A$transfuse_summary <- list(
  n_pts = sum(pt$any_transfuse), wt_pts = round(sum(pt$w[pt$any_transfuse])),
  pct_pts = round(100 * mean(pt$any_transfuse), 1))

## ---- PILLAR D: referral & connectivity -------------------------------------
A$referral_rate_year <- an_claims |> mutate(yr = as.integer(year), via = !is.na(FKP02) & btrim(FKP02) != "") |>
  group_by(yr) |> summarise(pct_via_fktp = pg_round(100 * sum(via) / n(), 1), .groups = "drop") |> arrange(yr)
inp_ref <- an_claims |> filter(FKL10 %in% 2)
A$referrer_type <- inp_ref |> filter(!is.na(FKL28), FKL28 != 98) |> group_by(code = as.integer(FKL28)) |>
  summarise(raw = n(), .groups = "drop") |> arrange(desc(raw)) |>
  mutate(perujuk = recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
    `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
    pct = round(100 * raw / sum(raw), 1))
rg <- inp_ref |> filter(!is.na(FKL25), FKL25 != 98)
A$referral_geo <- data.frame(
  same_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26, na.rm = TRUE),
  cross_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26, na.rm = TRUE),
  cross_prov = sum(rg$FKL05 != rg$FKL25, na.rm = TRUE), tot = nrow(rg))

## ---- PILLAR E: member <-> facility geography -------------------------------
mm <- members[!is.na(members$PSTV09) & !is.na(members$PSTV13), ]
A$mf_geo <- data.frame(tot = nrow(mm), same_prov = pg_round(100 * sum(mm$PSTV09 == mm$PSTV13) / nrow(mm), 1),
                       same_kab = pg_round(100 * sum(mm$PSTV10 == mm$PSTV14, na.rm = TRUE) / nrow(mm), 1))

## ---- PILLAR F: process / outcome / mortality -------------------------------
A$mort_inhosp <- mh |> filter(src == "FKRTL", fkl14 %in% 3) |> group_by(yr) |>
  summarise(raw_deaths = n(), wt_deaths = wsum(w), .groups = "drop") |> arrange(yr)
A$mort_overall <- list(n_pts = nrow(pt), deaths_pstv18 = sum(!is.na(pt$dyear)),
  deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])),
  crude_pct = round(100 * sum(!is.na(pt$dyear)) / nrow(pt), 2))
A$cfr_inp <- mh |> filter(lvl == "fkrtl_inp", an_strict) |>
  summarise(n_inp = n(), n_death = sum(fkl14 %in% 3)) |> mutate(cfr_pct = pg_round(100 * n_death / n_inp, 2))

## ---- PILLAR G: comorbidity (FKL15A + SDX) ----------------------------------
N_AN <- nrow(pt); A$n_an_pts <- N_AN
cm <- an_claims[an_claims$PSTV01 %in% mhpid, ]
dx <- toupper(cm$FKL15A); sdx <- toupper(cm$SDX)
cmd <- function(p) n_distinct(cm$PSTV01[or3(rx(dx, paste0("^", p)), rx(sdx, paste0("(^|[^A-Z])", p))) %in% TRUE])
cm_n <- c(ckd = cmd("N1[789]"), ca = cmd("C"), gi = cmd("K(2[0-9]|5[0-9]|6[0-3]|92)"), preg = cmd("O"), dm = cmd("E1[0-4]"),
          hf = cmd("I50"), tb = cmd("A1[5-9]"), gyn = cmd("N9[2-5]"), rheum = cmd("M0[5-6]"))
A$comorbid <- data.frame(key = names(cm_n), n_pts = unname(cm_n)) |>
  mutate(komorbid = recode(key, ckd = "Penyakit Ginjal Kronik (N17-19)", ca = "Kanker (C00-97)",
    gi = "Gangguan Saluran Cerna/perdarahan (K20-92)", preg = "Kehamilan/Persalinan (O)",
    dm = "Diabetes (E10-14)", hf = "Gagal Jantung (I50)", tb = "Tuberkulosis (A15-19)",
    gyn = "Gangguan Menstruasi/Ginekologi (N92-95)", rheum = "Penyakit Autoimun/Reumatik (M05-06)"),
    n_pts = as.numeric(n_pts), pct = round(100 * n_pts / N_AN, 1)) |> arrange(desc(n_pts)) |> select(komorbid, n_pts, pct)
# Count of comorbidity groups per patient. As in the original query, the tests read FKL15A and SDX
# as stored (not upper-cased); a patient whose claims are all missing in a group has a missing total,
# and a missing total falls into the "3+" row (SQL: the CASE finds no match and takes ELSE).
flag <- function(p) as.integer(or3(rx(cm$FKL15A, paste0("^", p)), rx(cm$SDX, paste0("(^|[^A-Z])", p))))
ncc_part <- function(p) tapply(flag(p), cm$PSTV01, function(v) if (all(is.na(v))) NA_integer_ else max(v, na.rm = TRUE))
ncc <- ncc_part("N1[789]") + ncc_part("C") + ncc_part("K(2[0-9]|5[0-9]|6[0-3]|92)") + ncc_part("O") + ncc_part("E1[0-4]")
A$comorbid_count <- data.frame(ncc = as.vector(ncc)) |>
  mutate(n_komorbid = ifelse(ncc %in% 0, "0", ifelse(ncc %in% 1, "1", ifelse(ncc %in% 2, "2", "3+")))) |>
  count(n_komorbid, name = "n_pts") |> arrange(n_komorbid) |>
  mutate(n_pts = as.numeric(n_pts), pct = round(100 * n_pts / sum(n_pts), 1))

## ---- PILLAR H: economics (FKL48) -------------------------------------------
cst <- mh |> filter(src == "FKRTL", !is.na(cost), an_strict)
bil2 <- function(x) pg_round(sum(x) / 1e9, 2)
A$cost_year <- cst |> group_by(yr) |>
  summarise(n_claims = n(), total_bil_idr = bil2(cost * w), mean_cost = pg_round(mean(cost)), median_cost = q_type7(cost, .5), .groups = "drop") |>
  arrange(yr)
A$cost_setting <- cst |> group_by(kategori = ifelse(transfuse %in% TRUE, "Termasuk transfusi darah",
    ifelse(lvl == "fkrtl_inp", "Rawat inap anemia", "Rawat jalan anemia"))) |>
  summarise(n_claims = n(), total_bil_idr = bil2(cost * w), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr))
A$cbg_top <- cst |> filter(!is.na(cbg), cbg != "") |> group_by(cbg) |>
  summarise(n_claims = n(), total_bil_idr = bil2(cost * w), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr)) |> slice_head(n = 15)
A$cost_group <- cst |> group_by(grank) |>
  summarise(n_claims = n(), total_bil_idr = bil2(cost * w), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr)) |> mutate(grp = factor(glab(grank), levels = RANK_LAB))
## Pareto (weighted cost concentration) - disease-coded claims, per patient
pcost <- cst |> group_by(pid) |> summarise(c = sum(cost), w = max(w), .groups = "drop")
pc <- pcost |> filter(!is.na(c) & c > 0) |> arrange(desc(c)) |>
  mutate(wc = c * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
  spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
A$cost_total_bil <- round(sum(pc$wc) / 1e9, 2)
## primary-coded cost (anaemia = MAIN reason for claim): the conservative floor. The any-coded total
## above attaches whole-claim FKL48 to claims where anaemia is often a SECONDARY code on a larger episode.
A$cost_primary_year <- an_claims[an_primary(an_claims) %in% TRUE & an_claims$FKL48 > 0 & !is.na(an_claims$FKL48), ] |>
  mutate(yr = as.integer(year)) |> group_by(yr) |>
  summarise(n_claims = n(), total_bil_idr = pg_round(sum(FKL48 * PSTV15) / 1e9, 2), mean_cost = round(mean(FKL48)), .groups = "drop") |>
  arrange(yr)
A$cost_primary_total_bil <- round(sum(A$cost_primary_year$total_bil_idr), 2)

## ===========================================================================
## Table 1 - sample characteristics (FKTP / FKRTL / Overall / General Pop)
## ===========================================================================
isl_of <- function(prov) ifelse(prov >= 11 & prov <= 21, "Sumatera", ifelse(prov >= 31 & prov <= 36, "Jawa",
  ifelse(prov >= 51 & prov <= 53, "Bali-Nusra", ifelse(prov >= 61 & prov <= 65, "Kalimantan",
  ifelse(prov >= 71 & prov <= 76, "Sulawesi", ifelse(prov >= 81, "Maluku-Papua", NA_character_))))))
gl <- function(chr, level, keep) genm |> mutate(chr = chr, level = level) |> filter(keep, !is.na(level))
g1 <- bind_rows(
  genm |> filter(sex %in% c(1, 2)) |> mutate(chr = "Jenis Kelamin", level = ifelse(sex == 1, "Laki-laki", "Perempuan")),
  genm |> filter(age >= 0 & age <= 110) |> mutate(chr = "Kelompok Usia", level = case_when(age < 5 ~ "Balita (<5)", age < 12 ~ "Anak 5-11",
    age < 19 ~ "Remaja 12-18", age < 50 ~ "WUS/Dewasa 19-49", age < 60 ~ "50-59", TRUE ~ ">=60")),
  genm |> filter(seg %in% 1:5) |> mutate(chr = "Segmentasi (Membership)", level = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN",
    `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")),
  genm |> filter(kelas %in% 1:3) |> mutate(chr = "Kelas Rawat", level = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III")),
  genm |> filter(!is.na(prov)) |> mutate(chr = "Pulau", level = isl_of(prov)))
gen <- g1 |> filter(!is.na(level)) |> group_by(chr, level) |> summarise(w = sum(w), n = sum(n), .groups = "drop") |>
  group_by(chr) |> mutate(pct = pg_round(100 * w / sum(w), 1)) |> ungroup() |> select(chr, level, pct, n) |> as.data.frame()
A$genpop_dist <- gen |> rename(char = chr)
gp_n <- data.frame(raw = sum(genm$n), wt = pg_round(sum(genm$w)))
pt$island <- coalesce(prov_lu$island[match(pt$prov, prov_lu$prov)], "Tidak diketahui")
wdist <- function(df, var, lab) {
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
    count(level = as.character(.data[[var]]), wt = w, name = "n") |>
    mutate(pct = round(100 * n / sum(n), 1), char = lab) |> select(char, level, pct)
}
col_long <- function(df, with_grp) {
  out <- bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
    wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"),
    wdist(df, "island", "Pulau"))
  if (with_grp) out <- bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
  out
}
char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
o  <- col_long(pt, TRUE) |> rename(Overall = pct)
ff <- col_long(filter(pt, any_fktp), TRUE) |> rename(FKTP = pct)
fr <- col_long(filter(pt, any_fkrtl), TRUE) |> rename(FKRTL = pct)
gp <- gen |> transmute(char = chr, level, GeneralPop = pct)
A$table1 <- ff |> full_join(fr, by = c("char", "level")) |> full_join(o, by = c("char", "level")) |>
  full_join(gp, by = c("char", "level")) |>
  mutate(char = factor(char, levels = char_order)) |> arrange(char, desc(Overall)) |>
  select(char, level, FKTP, FKRTL, Overall, GeneralPop)
A$table1_n <- data.frame(kolom = c("FKTP", "FKRTL", "Overall", "GeneralPop"),
  wt = c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw = c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ===========================================================================
## Pillar I - equity & representation vs general pop + DJSN per-100k served
## ===========================================================================
A$genpop_prov <- genm |> filter(!is.na(prov)) |> group_by(prov) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$genpop_seg <- genm |> filter(seg %in% 1:5) |> group_by(seg) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> arrange(seg) |> as.data.frame()
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, an_wt = wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(an_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
an_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt = w, name = "an_wt")
A$ses_gradient <- an_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per1000 = round(an_wt / genpop_wt * 1000, 2)) |> arrange(desc(rate_per1000))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop > 0) |>
  mutate(repr = round(Overall / GeneralPop, 2)) |> select(char, level, Overall, GeneralPop, repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(an_wt = sum(an_wt), genpop_wt = sum(genpop_wt), .groups = "drop") |>
  mutate(rate_per100k = round(an_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))

A$pt <- pt
message(sprintf("02_tables: %d objects", length(A)))
