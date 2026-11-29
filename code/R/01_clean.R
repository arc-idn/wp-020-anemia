## ============================================================================
## NCD-G-01  STEP 1: CLEANING (analysis/data/ -> anaemia claims and patients)
##
## Reads only files in analysis/data/ (made once by 00_extract.R) and builds:
##   an_claims   every FKRTL claim 2015-2024 of every anaemia patient (hospital claims)
##   mh          one row per anaemia contact: FKRTL claims that meet the case definition
##               plus FKTP claims coded D50/D64, with the member's demographics attached
##   pt          one row per anaemia patient (all their contacts summarised)
##   genm        the general JKN membership (one record per person) used as comparison
##
## Sourced by the report (report_anemia_EN.Rmd); can also be run on its own:
##   source("R/01_clean.R")  with analysis/ as the working directory.
##
## Every decision that shapes the numbers is in section 1 and is written out in
## words next to the code. Change it there, knit again, and every table follows.
##
## SQL semantics kept on purpose (the numbers were first made in PostgreSQL):
##   NULL is not FALSE: a test on a missing value is missing (NA), and a row is kept
##   only when the whole condition is TRUE; max/min/sum/bool_or ignore missing values.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(lubridate) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"

## ---- 1. DECISIONS -------------------------------------------------------------

YEARS <- 2015:2024

# Case definition. A person is an anaemia patient when ANY hospital (FKRTL) claim of 2015-2024
# carries D50 (iron-deficiency anaemia) or D64 (other / unspecified nutritional anaemia):
#   (a) the first three characters of FKL15A, FKL16, FKL17A or FKL18 are D50 or D64; or
#   (b) the secondary diagnoses SDX contain D50 or D64 (not glued to a letter before it).
# A primary-care (FKTP) contact counts when FKP15 starts with D50 or D64.
AN_CODES <- c("D50", "D64")

# Primary position only: the anaemia code is the MAIN diagnosis (FKL15A). This is the "floor".
# Cost field: FKL48 (verified / paid amount), kept when it is above zero.
# Transfusion proxy (severe anaemia): the INA-CBG package text (FKL19A) mentions blood.
TRANSFUSE_RX <- "TRANSFUSI|DARAH|TRANFUSI"

# Diagnostic group: D50 first, D64 second, anything else last.
RANK_LAB <- c("Anemia Defisiensi Besi (D50)", "Anemia Gizi/Tak Spesifik (D64)", "Lainnya")
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 2, RANK_LAB[r], "Lainnya")
grank_of <- function(code) ifelse(code %in% "D50", 1L, ifelse(code %in% "D64", 2L, 9L))

# Province lookup (Kemendagri code -> name, island).
prov_lu <- tibble::tribble(~prov, ~prov_name, ~island,
  11, "Aceh", "Sumatera", 12, "Sumatera Utara", "Sumatera", 13, "Sumatera Barat", "Sumatera", 14, "Riau", "Sumatera",
  15, "Jambi", "Sumatera", 16, "Sumatera Selatan", "Sumatera", 17, "Bengkulu", "Sumatera", 18, "Lampung", "Sumatera",
  19, "Kep. Bangka Belitung", "Sumatera", 21, "Kepulauan Riau", "Sumatera", 31, "DKI Jakarta", "Jawa",
  32, "Jawa Barat", "Jawa", 33, "Jawa Tengah", "Jawa", 34, "DI Yogyakarta", "Jawa", 35, "Jawa Timur", "Jawa", 36, "Banten", "Jawa",
  51, "Bali", "Bali-Nusra", 52, "Nusa Tenggara Barat", "Bali-Nusra", 53, "Nusa Tenggara Timur", "Bali-Nusra",
  61, "Kalimantan Barat", "Kalimantan", 62, "Kalimantan Tengah", "Kalimantan", 63, "Kalimantan Selatan", "Kalimantan",
  64, "Kalimantan Timur", "Kalimantan", 65, "Kalimantan Utara", "Kalimantan", 71, "Sulawesi Utara", "Sulawesi",
  72, "Sulawesi Tengah", "Sulawesi", 73, "Sulawesi Selatan", "Sulawesi", 74, "Sulawesi Tenggara", "Sulawesi",
  75, "Gorontalo", "Sulawesi", 76, "Sulawesi Barat", "Sulawesi", 81, "Maluku", "Maluku-Papua", 82, "Maluku Utara", "Maluku-Papua",
  91, "Papua Barat", "Maluku-Papua", 94, "Papua", "Maluku-Papua", 95, "Papua Barat Daya", "Maluku-Papua",
  96, "Papua Selatan", "Maluku-Papua", 97, "Papua Tengah", "Maluku-Papua", 98, "Papua Pegunungan", "Maluku-Papua")

## ---- 2. helpers with SQL semantics ---------------------------------------------
btrim <- function(x) sub(" +$", "", sub("^ +", "", x))                 # SQL trim(): spaces only
rx <- function(x, p) ifelse(is.na(x), NA, grepl(p, x))                 # NA stays NA, like SQL ~
or3 <- function(...) Reduce(function(a, b) ifelse(a %in% TRUE | b %in% TRUE, TRUE, ifelse(is.na(a) | is.na(b), NA, FALSE)), list(...))
left_n <- function(x, n) substr(x, 1, n)
code3 <- function(x) toupper(left_n(btrim(x), 3))                      # upper(left(trim(x), 3))
in_codes <- function(x) ifelse(is.na(x), NA, code3(x) %in% AN_CODES)
mxn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else max(x, na.rm = TRUE)   # SQL max()
mnn <- function(x) if (all(is.na(x))) x[NA_integer_][1] else min(x, na.rm = TRUE)   # SQL min()
SDX_AN <- "(^|[^A-Z])D(50|64)"

an_dx_bool <- function(d) or3(in_codes(d$FKL15A), in_codes(d$FKL16), in_codes(d$FKL17A), in_codes(d$FKL18),
                              rx(toupper(d$SDX), SDX_AN))
an_primary <- function(d) in_codes(d$FKL15A)
nc <- function(x) ifelse(code3(x) %in% AN_CODES, code3(x), NA_character_)
sdx_code <- function(sdx) { u <- toupper(sdx); m <- regexpr("D50|D64", u); ifelse(m > 0, substr(u, m, m + 2), NA_character_) }
an_dx_code <- function(d) dplyr::coalesce(nc(d$FKL15A), nc(d$FKL16), nc(d$FKL17A), nc(d$FKL18), sdx_code(d$SDX))

# Four-character subtype of the primary diagnosis.
an_subtype <- function(fkl15a) {
  l4 <- toupper(left_n(btrim(fkl15a), 4)); l3 <- toupper(left_n(btrim(fkl15a), 3))
  dplyr::case_when(
    l4 %in% "D509" ~ "Anemia defisiensi besi, NOS (D50.9)",
    l4 %in% "D500" ~ "ADB akibat kehilangan darah kronik (D50.0)",
    l4 %in% "D501" ~ "Disfagia sideropenik (D50.1)",
    l4 %in% "D508" ~ "Anemia defisiensi besi lain (D50.8)",
    l3 %in% "D50"  ~ "Anemia defisiensi besi (D50)",
    l4 %in% "D649" ~ "Anemia, tidak dispesifikkan (D64.9)",
    l4 %in% "D640" ~ "Anemia sideroblastik herediter (D64.0)",
    l4 %in% "D643" ~ "Anemia sideroblastik lain (D64.3)",
    l4 %in% "D648" ~ "Anemia spesifik lain (D64.8)",
    l3 %in% "D64"  ~ "Anemia gizi/lain (D64)",
    TRUE ~ NA_character_)
}

## ---- 3. HOSPITAL CLAIMS: who is a patient, and which claims count ------------------
fkrtl_raw <- readRDS(file.path(DATA, "fkrtl_an_claims.rds"))
fkrtl_raw <- fkrtl_raw[fkrtl_raw$year %in% YEARS, ]
fkrtl_raw$an_hit <- an_dx_bool(fkrtl_raw) %in% TRUE
anpid <- unique(fkrtl_raw$PSTV01[fkrtl_raw$an_hit])      # people with an anaemia FKRTL claim
an_claims <- fkrtl_raw[fkrtl_raw$PSTV01 %in% anpid, ]    # all their FKRTL claims

fkrtl_mh <- an_claims[an_claims$an_hit, ] |>
  transmute(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03), seg = as.integer(PSTV08),
    kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = as.integer(PSTV18),
    yr = as.integer(year), src = "FKRTL", lvl = ifelse(FKL10 %in% 2, "fkrtl_inp", "fkrtl_out"),
    d = as.Date(FKL03), dis = as.Date(FKL04), cost = ifelse(FKL48 > 0, FKL48, NA_real_), fkl14 = as.integer(FKL14),
    own = as.integer(FKL07), poli = as.integer(FKL11), cbg = toupper(btrim(FKL19A)),
    code = an_dx_code(an_claims[an_claims$an_hit, ]), an_strict = TRUE,
    transfuse = rx(toupper(FKL19A), TRANSFUSE_RX), subtype = an_subtype(FKL15A))

## ---- 4. PRIMARY-CARE CLAIMS ----------------------------------------------------
fktp_raw <- readRDS(file.path(DATA, "fktp_an_claims.rds"))
fktp_raw$yr <- as.integer(format(fktp_raw$date_kap, "%Y"))
fktp_raw <- fktp_raw[fktp_raw$yr %in% YEARS & in_codes(fktp_raw$FKP15) %in% TRUE, ]
fktp_mh <- fktp_raw |>
  transmute(pid = PSTV01, w = PSTV15, sex = as.integer(PSTV05), birth = as.Date(PSTV03), seg = as.integer(PSTV08),
    kelas = as.integer(PSTV07), prov = as.integer(PSTV09), kab = as.integer(PSTV10), dyear = NA_integer_, yr = yr,
    src = "FKTP", lvl = "fktp", d = as.Date(date_kap), dis = as.Date(date_kap), cost = NA_real_, fkl14 = NA_integer_,
    own = NA_integer_, poli = NA_integer_, cbg = NA_character_, code = code3(FKP15), an_strict = TRUE,
    transfuse = FALSE, subtype = NA_character_)
FKTP_TABLES <- sort(unique(readRDS(file.path(DATA, "fktp_an_claims.rds"))$source_table))

mh <- bind_rows(fkrtl_mh, fktp_mh)
mh$grank <- grank_of(mh$code)
mhpid <- unique(mh$pid)

## ---- 5. PATIENTS: one row per person ---------------------------------------------
pt <- mh |> group_by(pid) |>
  summarise(w = mxn(w), sex = mxn(sex), birth = mnn(birth), seg = mxn(seg), kelas = mxn(kelas), prov = mxn(prov),
    kab = mxn(kab), dyear = mxn(dyear), first_yr = min(yr), last_yr = max(yr),
    n_fktp = sum(lvl == "fktp"), n_rjtl = sum(lvl == "fkrtl_out"), n_ritl = sum(lvl == "fkrtl_inp"),
    any_transfuse = if (all(is.na(transfuse))) NA else any(transfuse, na.rm = TRUE),
    any_primary = any(src == "FKRTL" & !is.na(code)),
    total_cost = if (all(is.na(cost))) NA_real_ else sum(cost, na.rm = TRUE),
    primary_rank = min(grank), .groups = "drop")
# Was anaemia ever the MAIN diagnosis? (over ALL hospital claims of the person)
prim <- an_claims |> mutate(pid = PSTV01, prim = an_primary(an_claims)) |> group_by(pid) |>
  summarise(any_primary2 = if (all(is.na(prim))) NA else any(prim, na.rm = TRUE), .groups = "drop")
pt <- pt |> left_join(prim, by = "pid") |>
  mutate(across(c(any_transfuse, any_primary, any_primary2), ~ coalesce(.x, FALSE)))
pt <- pt |> mutate(grp = factor(glab(primary_rank), levels = RANK_LAB),
  age = first_yr - year(birth), age = ifelse(age < 0 | age > 110, NA, age),
  age_kat = cut(age, c(-Inf, 4, 11, 18, 49, 59, Inf), labels = c("Balita (<5)", "Anak 5-11", "Remaja 12-18", "WUS/Dewasa 19-49", "50-59", ">=60")),
  sex_lab = recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
  seg_lab = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
  pbi = case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
  kelas_lab = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
  visits_total = coalesce(n_fktp, 0L) + coalesce(n_rjtl, 0L) + coalesce(n_ritl, 0L),
  any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = (n_rjtl + n_ritl) > 0,
  # WUS = women of reproductive age 15-49 (program priority)
  wus = (sex == 2 & !is.na(age) & age >= 15 & age <= 49),
  child = (!is.na(age) & age < 5))
pt <- as.data.frame(pt)

## ---- 6. COMPARISON: the general JKN membership ------------------------------------
# One record per person (latest membership year), counted and weighted by segment x province x sex x class x age.
genm <- readRDS(file.path(DATA, "member_latest.rds"))
members <- readRDS(file.path(DATA, "member_an.rds"))
members <- members[members$PSTV01 %in% mhpid, ]
ref_counts <- readRDS(file.path(DATA, "ref_counts.rds"))
message(sprintf("01_clean: %d anaemia patients, %d contacts", nrow(pt), nrow(mh)))
