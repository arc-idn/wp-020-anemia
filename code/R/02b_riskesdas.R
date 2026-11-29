## ============================================================================
## NCD-G-01  STEP 2b: community anaemia from MEASURED haemoglobin (list RK)
##
## Reads data/ski2023_hb.rds and data/riskesdas2018_hb.rds (made once by
## 00b_extract_riskesdas.R from the Dataverse) and builds RK, the triangulation
## of JKN-served anaemia against community prevalence. WHO Hb cut-offs (g/dL):
##   under 5 years < 11.0 | 5-11 years < 11.5 | 12-14 years < 12.0
##   non-pregnant women 15+ < 12.0 | men 15+ < 13.0 | pregnant women < 11.0
## (pregnancy is not recorded in the harmonised files, so the pregnancy override is not applied.)
## ============================================================================
suppressPackageStartupMessages({ library(dplyr) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"

wprev <- function(flag, w) { ok <- !is.na(flag) & !is.na(w) & w > 0; 100 * sum(w[ok & flag], na.rm = TRUE) / sum(w[ok], na.rm = TRUE) }
wn    <- function(flag, w) { ok <- !is.na(flag) & !is.na(w) & w > 0; sum(w[ok & flag], na.rm = TRUE) }

# WHO anaemia flag from measured Hb + age + sex + pregnancy
anaemia_flag <- function(hb, age, sex, preg) {
  thr <- rep(NA_real_, length(hb))
  thr[age < 5] <- 11.0
  thr[age >= 5 & age <= 11] <- 11.5
  thr[age >= 12 & age <= 14] <- 12.0
  thr[age >= 15 & sex == "F"] <- 12.0
  thr[age >= 15 & sex == "M"] <- 13.0
  thr[!is.na(preg) & preg] <- 11.0
  out <- hb < thr
  out[is.na(hb) | is.na(thr)] <- NA
  out
}
agegrp <- function(age) cut(age, c(-Inf, 4, 11, 14, 18, 49, Inf),
  labels = c("Balita (<5 th)", "Anak 5-11 th", "Remaja 12-14 th", "Remaja 15-18 th", "WUS 15-49 (>=19)", "Dewasa/Lansia >=50"))
sex_code <- function(g) dplyr::recode(g, Male = "M", Female = "F", .default = NA_character_)

## SKI 2023 - measured Hb
d23s <- readRDS(file.path(DATA, "ski2023_hb.rds")) |>
  transmute(w, hb, age, sex = sex_code(gender), prov, urb = district_type) |>
  filter(!is.na(hb) & !is.na(w) & w > 0)
d23s$preg <- NA
d23s <- d23s |> mutate(anaem = anaemia_flag(hb, age, sex, preg), ageg = agegrp(age))

r23 <- list(year = 2023, n_raw = sum(!is.na(d23s$anaem)),
  prev_all = wprev(d23s$anaem, d23s$w),
  n_cases = wn(d23s$anaem, d23s$w),
  mean_hb = round(weighted.mean(d23s$hb, d23s$w, na.rm = TRUE), 2))
r23$by_sex <- d23s |> filter(age >= 15, sex %in% c("M", "F"), !is.na(anaem)) |> group_by(sex) |>
  summarise(prev = wprev(anaem, w), n_raw = n(), cases = wn(anaem, w), .groups = "drop") |>
  mutate(sex = dplyr::recode(sex, M = "Laki-laki >=15", F = "Perempuan >=15"))
r23$by_age <- d23s |> filter(!is.na(anaem), !is.na(ageg)) |> group_by(ageg) |>
  summarise(prev = wprev(anaem, w), n_raw = n(), cases = wn(anaem, w), .groups = "drop")
# WUS = women of reproductive age 15-49 (program priority)
r23$wus <- d23s |> filter(sex == "F", age >= 15, age <= 49, !is.na(anaem)) |>
  summarise(prev = wprev(anaem, w), n_raw = n(), cases = wn(anaem, w))
r23$balita <- d23s |> filter(age < 5, !is.na(anaem)) |>
  summarise(prev = wprev(anaem, w), n_raw = n(), cases = wn(anaem, w))
r23$remaja <- d23s |> filter(age >= 12, age <= 18, !is.na(anaem)) |>
  summarise(prev = wprev(anaem, w), n_raw = n(), cases = wn(anaem, w))
r23$prov <- d23s |> filter(!is.na(anaem), !is.na(prov)) |> group_by(prov) |>
  summarise(prev = wprev(anaem, w), n_raw = n(), cases = wn(anaem, w), .groups = "drop") |>
  filter(n_raw >= 80) |> arrange(desc(prev))
r23$urb <- d23s |> filter(!is.na(anaem), urb %in% c("CITY", "DISTRICT")) |> group_by(urb) |>
  summarise(prev = wprev(anaem, w), n_raw = n(), .groups = "drop") |>
  mutate(urb = dplyr::recode(urb, CITY = "Perkotaan", DISTRICT = "Perdesaan"))

## Riskesdas 2018 - measured Hb when the file has it
d18 <- readRDS(file.path(DATA, "riskesdas2018_hb.rds"))
r18 <- NULL
if (!is.null(d18)) {
  d18s <- d18 |> transmute(w, hb, age, sex = sex_code(gender), prov) |> filter(!is.na(hb) & !is.na(w) & w > 0)
  d18s$preg <- NA
  d18s <- d18s |> mutate(anaem = anaemia_flag(hb, age, sex, preg), ageg = agegrp(age))
  r18 <- list(year = 2018, source = "measured Hb",
    n_raw = sum(!is.na(d18s$anaem)), prev_all = wprev(d18s$anaem, d18s$w), n_cases = wn(d18s$anaem, d18s$w))
}

RK <- list(r2018 = r18, r2023 = r23,
  meta = list(built = as.character(Sys.time()),
    source = "ARC AMALGAM harmonized SKI 2023 (Data Integrasi Stabil) - MEASURED haemoglobin (weight_hb subsample)",
    var23 = "hemoglobin (g/dL diukur) vs ambang WHO per umur/jenis kelamin; weight_hb",
    who = "WHO Hb cut-off: balita <11.0; anak 5-11 <11.5; 12-14 <12.0; perempuan dewasa <12.0; laki dewasa <13.0; hamil <11.0",
    note = "Anemia biokimia (Hb terukur), bukan self-report; ini prevalensi sejati di komunitas dan jauh melebihi anemia yang tertangkap sebagai diagnosis primer di klaim JKN (treatment/diagnosis gap besar)."))
