# Step 11. Every number quoted in the text of the paper. Each number is computed once here from the lists A and RK (R/05_load.R), the equity measures
# (R/08_equity.R) and the checks (R/10_checks.R), or is an external figure with its source on the same line, and is registered with num(); the text
# reads each number as N$key$text, so no number is typed by hand. Reads the objects named above and R/07_text_helpers.R; writes nothing (outputs/_numbers.csv
# is written at the end of the render).
n0 <- function(key, v) num(key, v, f(v, 0))                  # a count
p1 <- function(key, v, d = 1) num(key, v, pct(v, d))         # a share already in per cent
d1 <- function(key, v, d = 1) num(key, v, f(v, d))           # a number with decimals
tr <- function(key, v, d = 2) num(key, v, trn(v, d))         # rupiah in trillions (v in trillions)
mil <- function(key, v) num(key, v, paste0("IDR ", f(v / 1e6, 2), " million"))   # rupiah per claim
JKN_M <- denom$jkn / 1e6                                      # JKN members in millions by year (council totals as used by the earlier editions)

## ---- External figures (source on the line) ------------------------------------------------------------------------------------------------
num("gbd_all", 24.3, "24.3%"); num("gbd_cases", 1.92, "1.92")           # GBD 2021 Anaemia Collaborators 2023, abstract: all-age prevalence 2021 and billions of cases
num("stev_child", 40, "40%"); num("stev_women", 30, "30%")             # Stevens et al. 2022, abstract: children 6-59 months and non-pregnant women 15-49 years, 2019
num("gaskell_hosp", 40, "40%")                                          # Gaskell et al. 2008, abstract: weighted mean prevalence in hospital admissions of people aged 65 or more, developed countries
num("ski_preg18", 48.9, "48.9%"); num("ski_preg23", 27.7, "27.7%")      # Ministry of Health, main results of SKI 2023: anaemia in pregnant women 2018 and 2023
d1("djsn15", JKN_M[1], 1); d1("djsn24", JKN_M[10], 1)                   # members of the national scheme at year end, millions (council totals)

## ---- Cohort ------------------------------------------------------------------------------------------------------------------------------
cf <- A$cohort_flow
n0("n_members", cf$member_cohort); n0("n_anyfkrtl", cf$any_fkrtl_claim); n0("n_pat", cf$analytic_cohort); n0("n_hosp_pts", cf$an_dx_pts); n0("n_fktp_pts", cf$fktp_an_pts)
n0("n_both_pts", cf$an_dx_pts + cf$fktp_an_pts - cf$analytic_cohort); n0("n_fktp_only", cf$analytic_cohort - cf$an_dx_pts); n0("n_primary_pts", cf$an_primary_pts); p1("prim_hosp_share", 100 * cf$an_primary_pts / cf$an_dx_pts, 1)
n0("wt_pat", sum(pt$w)); d1("w_members", A$table1_n$wt[A$table1_n$kolom == "GeneralPop"] / 1e6, 1)
num("w_excess", A$table1_n$wt[A$table1_n$kolom == "GeneralPop"] / 1e6 - JKN_M[10], paste0(f(A$table1_n$wt[A$table1_n$kolom == "GeneralPop"] / 1e6 - JKN_M[10], 1), " million"))
cv <- function(k) A$coverage$pct[A$coverage$grpc == k]
p1("cov_hosp", cv("FKRTL saja")); p1("cov_fktp", cv("FKTP saja")); p1("cov_both", cv("FKTP + FKRTL"))
sp <- A$strata_patient; p1("d64_share", sp$pct_w[grepl("D64", sp$grp)]); p1("d50_share", sp$pct_w[grepl("D50", sp$grp)])
sb <- A$subtype_dist; p1("sub_d64", sb$pct[grepl("D64", sb$subtype)]); p1("sub_d50", sb$pct[grepl("D50", sb$subtype)])

## ---- Fields and checks of the data -------------------------------------------------------------------------------------------------------
em <- CK$empty
n0("claims1516", sum(em$Claims[em$Year %in% 2015:2016]))
p1("empty17", em$`Main diagnosis empty (%)`[em$Year == 2017]); p1("empty18", em$`Main diagnosis empty (%)`[em$Year == 2018])
p1("ref_empty16", em$`Referral number empty (%)`[em$Year == 2016]); p1("ref_empty17", em$`Referral number empty (%)`[em$Year == 2017]); p1("ref_empty24", em$`Referral number empty (%)`[em$Year == 2024])
n0("prov_na", CK$prov_na); n0("prov98", CK$prov$patients[1]); n0("prov99", CK$prov$patients[2])
n0("fktp_n", CK$fktp_n); n0("fktp_d649", CK$fktp_d649); num("fktp_d649", CK$fktp_d649 / CK$fktp_n, pct(100 * CK$fktp_d649 / CK$fktp_n, 1))
n0("ski_n", RK$r2023$n_raw); n0("rk18_n", RK$r2018$n_raw); n0("n_qa", nrow(qa_tbl))

## ---- RQ1: number served ----------------------------------------------------------------------------------------------------------------------
yt <- A$prev_year_total; ry <- yt$wt_pts / denom$jkn * 1e5
n0("y15", yt$wt_pts[yt$yr == 2015]); n0("y24", yt$wt_pts[yt$yr == 2024]); d1("y_fold", yt$wt_pts[10] / yt$wt_pts[1], 2)
for (y in c(15, 19, 20, 21, 22, 23, 24)) n0(paste0("rate", y), ry[yt$yr == 2000 + y])
d1("rate_fold", ry[10] / ry[1], 2)
d50y <- function(y) A$prev_year$wt_pts[A$prev_year$yr == y & A$prev_year$grank == 1]
n0("d50_y19", d50y(2019)); n0("d50_y24", d50y(2024))
pr <- A$primary_year; n0("prim17", pr$wt_pts[pr$yr == 2017]); n0("prim24", pr$wt_pts[pr$yr == 2024]); d1("prim_fold", pr$wt_pts[pr$yr == 2024] / pr$wt_pts[pr$yr == 2017], 1)
p1("prim_share24", 100 * pr$wt_pts[pr$yr == 2024] / yt$wt_pts[10], 1)
inc <- A$incidence; n0("new16", inc$wt_new[inc$yr == 2016]); n0("new24", inc$wt_new[inc$yr == 2024]); p1("new_share24", 100 * inc$wt_new[inc$yr == 2024] / yt$wt_pts[10], 1)
st <- A$stable_prev; n0("stable_n", A$stable_n)
n0("stable_mid_min", min(st$raw_pts[st$yr %in% 2017:2022])); n0("stable_mid_max", max(st$raw_pts[st$yr %in% 2017:2022]))
p1("stable_mid_share", 100 * mean(st$raw_pts[st$yr %in% 2017:2022]) / A$stable_n, 0); n0("stable_16", st$raw_pts[st$yr == 2016]); n0("stable_23", st$raw_pts[st$yr == 2023])

## ---- RQ2: profile ------------------------------------------------------------------------------------------------------------------------
t1v <- function(ch, lv, col) A$table1[[col]][A$table1$char == ch & A$table1$level == lv]
rv <- function(ch, lv) A$repr_index$repr[A$repr_index$char == ch & A$repr_index$level == lv]
SX <- "Jenis Kelamin"; AG <- "Kelompok Usia"; SG <- "Segmentasi (Membership)"; IS <- "Pulau"
p1("fem_pat", t1v(SX, "Perempuan", "Overall")); p1("fem_gen", t1v(SX, "Perempuan", "GeneralPop")); d1("ri_fem", rv(SX, "Perempuan"), 2)
p1("a60_pat", t1v(AG, ">=60", "Overall")); p1("a60_gen", t1v(AG, ">=60", "GeneralPop")); d1("ri_60", rv(AG, ">=60"), 2)
p1("u5_pat", t1v(AG, "Balita (<5)", "Overall")); p1("u5_gen", t1v(AG, "Balita (<5)", "GeneralPop")); d1("ri_u5", rv(AG, "Balita (<5)"), 2)
p1("pbpu_pat", t1v(SG, "PBPU (Mandiri)", "Overall")); p1("pbpu_gen", t1v(SG, "PBPU (Mandiri)", "GeneralPop")); d1("ri_pbpu", rv(SG, "PBPU (Mandiri)"), 2)
p1("bp_pat", t1v(SG, "Bukan Pekerja", "Overall")); p1("bp_gen", t1v(SG, "Bukan Pekerja", "GeneralPop")); d1("ri_bp", rv(SG, "Bukan Pekerja"), 2)
d1("ri_511", rv(AG, "Anak 5-11"), 2); d1("ri_1218", rv(AG, "Remaja 12-18"), 2); d1("ri_mp", rv(IS, "Maluku-Papua"), 2)
p1("fktp_fem", t1v(SX, "Perempuan", "FKTP")); p1("fkrtl_fem", t1v(SX, "Perempuan", "FKRTL")); p1("fktp_a1949", t1v(AG, "WUS/Dewasa 19-49", "FKTP")); p1("fkrtl_a1949", t1v(AG, "WUS/Dewasa 19-49", "FKRTL"))
ax <- A$age_sex; wx <- function(a, s) ax$wt_pts[ax$age_kat == a & ax$sex_lab == s]
n0("w1949", wx("WUS/Dewasa 19-49", "Perempuan")); d1("w_ratio", wx("WUS/Dewasa 19-49", "Perempuan") / wx("WUS/Dewasa 19-49", "Laki-laki"), 1)
n0("w60f", wx(">=60", "Perempuan")); n0("w60m", wx(">=60", "Laki-laki")); d1("w1218_ratio", wx("Remaja 12-18", "Perempuan") / wx("Remaja 12-18", "Laki-laki"), 1)
n0("age_na", nrow(pt) - sum(ax$raw_pts))
pg <- A$priority_groups
p1("wra_share", 100 * pg$wt_wus / pg$wt_total); p1("u5_share", 100 * pg$wt_child / pg$wt_total); p1("prio_share", 100 * (pg$wt_wus + pg$wt_child) / pg$wt_total)
n0("wra_wt", pg$wt_wus); n0("u5_wt", pg$wt_child)
wy <- A$wus_year; for (y in c(15, 17, 22, 24)) p1(paste0("wus", y), wy$pct_wus[wy$yr == 2000 + y])
n0("wusn17", wy$wt_wus[wy$yr == 2017]); n0("wusn24", wy$wt_wus[wy$yr == 2024])
n0("preg_pts", A$preg_linked$n_pts); n0("preg_claims", A$preg_linked$n_claims); p1("preg_share", 100 * A$preg_linked$n_pts / nrow(pt), 1)

## ---- RQ3: community prevalence and the gap -----------------------------------------------------------------------------------------------
r23 <- RK$r2023
p1("ski_all", r23$prev_all); p1("ski_u5", r23$balita$prev); p1("ski_wra", r23$wus$prev); p1("ski_adol", r23$remaja$prev)
p1("ski_f", r23$by_sex$prev[r23$by_sex$sex == "Perempuan >=15"]); p1("ski_m", r23$by_sex$prev[r23$by_sex$sex == "Laki-laki >=15"])
p1("rk18_all", RK$r2018$prev_all); d1("rk_fall", RK$r2018$prev_all - r23$prev_all, 1)
p1("urb_u", r23$urb$prev[r23$urb$urb == "Perkotaan"]); p1("urb_r", r23$urb$prev[r23$urb$urb == "Perdesaan"])
for (i in 1:6) { num(paste0("prov", i, "_n"), r23$prov$prov[i], r23$prov$prov[i]); p1(paste0("prov", i, "_p"), r23$prov$prev[i]) }
n0("prov1_nraw", r23$prov$n_raw[1])
wus_comm <- r23$wus$cases; wus_srv <- wy$wt_wus[wy$yr == 2024]
d1("gap_wra_comm", wus_comm / 1e6, 1); n0("gap_wra_served", wus_srv); d1("gap_wra_ratio", wus_comm / wus_srv, 0)
d1("gap_all_comm", r23$n_cases / 1e6, 1); d1("gap_all_ratio", r23$n_cases / yt$wt_pts[10], 0)

## ---- RQ4: where the anaemia is recorded --------------------------------------------------------------------------------------------------
fy <- A$fktp_year; for (y in c(15, 17, 21, 24)) n0(paste0("fktp", y), fy$wt[fy$yr == 2000 + y])
uy <- A$util_year; u24 <- uy[uy$yr == 2024, ]; u15 <- uy[uy$yr == 2015, ]
d1("fktp_oneIn", sum(u24$wt_visits) / u24$wt_visits[u24$lvl == "fktp"], 0)
n0("util15", sum(u15$wt_visits[u15$lvl != "fktp"])); n0("util24", sum(u24$wt_visits[u24$lvl != "fktp"]))
d1("inp_fold", u24$wt_visits[u24$lvl == "fkrtl_inp"] / u15$wt_visits[u15$lvl == "fkrtl_inp"], 1); d1("out_fold", u24$wt_visits[u24$lvl == "fkrtl_out"] / u15$wt_visits[u15$lvl == "fkrtl_out"], 1)
p1("out_share24", 100 * u24$wt_visits[u24$lvl == "fkrtl_out"] / sum(u24$wt_visits[u24$lvl != "fktp"]), 1); p1("out_share15", 100 * u15$wt_visits[u15$lvl == "fkrtl_out"] / sum(u15$wt_visits[u15$lvl != "fktp"]), 1)
rr <- A$referral_rate_year; for (y in c(18, 20, 24)) p1(paste0("ref", y), rr$pct_via_fktp[rr$yr == 2000 + y])
p1("ref24_an", CK$ref_scope$`Claims with the code only (%)`[CK$ref_scope$Year == 2024])
rt <- A$referrer_type; rtp <- function(k) rt$pct[rt$perujuk == k][1]
p1("refr_hosp", rtp("Rumah Sakit")); p1("refr_pusk", rtp("Puskesmas")); p1("refr_clin", rtp("Klinik Pratama")); p1("refr_gp", rtp("Dokter Umum"))
p1("refr_hit_hosp", CK$refr_hit[["2"]])
rg <- A$referral_geo; p1("geo_same", 100 * rg$same_kab / rg$tot); p1("geo_cross", 100 * rg$cross_kab / rg$tot); p1("geo_prov", 100 * rg$cross_prov / rg$tot)
p1("geo_hit_same", 100 * CK$geo_hit[["same"]] / CK$geo_hit[["tot"]]); n0("ref_claims_all", CK$ref_claims_all); n0("ref_claims_hit", CK$ref_claims_hit)
p1("mf_prov", A$mf_geo$same_prov); p1("mf_kab", A$mf_geo$same_kab)

## ---- RQ5: hospital care, severity, deaths -------------------------------------------------------------------------------------------------
ss <- A$setting_split; p1("set_inp", 100 * ss$wt[grepl("Inap", ss$setting)] / sum(ss$wt)); p1("set_out", 100 * ss$wt[grepl("Jalan", ss$setting)] / sum(ss$wt))
ow <- A$ownership; p1("own_pub", 100 * ow$wt[ow$owner == "Publik"] / sum(ow$wt)); p1("own_priv", 100 * ow$wt[ow$owner == "Swasta"] / sum(ow$wt))
n0("n_fkrtl_claims", sum(ss$raw)); n0("n_inp_claims", ss$raw[grepl("Inap", ss$setting)])
lo <- A$los; stopifnot(length(unique(lo$median_los)) == 1, length(unique(lo$q1)) == 1, length(unique(lo$q3)) == 1)
n0("los_med", lo$median_los[1]); n0("los_q1", lo$q1[1]); n0("los_q3", lo$q3[1]); d1("los_mean_d64", lo$mean_los[lo$grank == 2], 1); d1("los_mean_d50", lo$mean_los[lo$grank == 1], 1); n0("los_n", sum(lo$n_inp))
em2 <- A$emergency_year; for (y in c(15, 19, 24)) p1(paste0("igd", y), em2$pct_igd[em2$yr == 2000 + y])
tfk <- CK$tf
n0("tf_flag", tfk$flagged); p1("tf_share", 100 * tfk$flagged / tfk$n_claims, 1); n0("tf_pts", tfk$flag_pts); p1("tf_pts_share", 100 * tfk$flag_pts / tfk$hosp_pts, 1)
p1("tf_pts_share_all", A$transfuse_summary$pct_pts, 1); n0("tf_rbc", tfk$rbc); n0("tf_other", tfk$other); n0("tf_strict", tfk$strict); n0("tf_strict_pts", tfk$strict_pts)
p1("tf_strict_pts_share", 100 * tfk$strict_pts / tfk$hosp_pts, 1)
n0("tfy17", CK$tf_year$`Claims with a transfusion package (weighted)`[CK$tf_year$Year == 2017]); n0("tfy24", CK$tf_year$`Claims with a transfusion package (weighted)`[CK$tf_year$Year == 2024])
n0("acsc_inp_n", sum(pt$any_inp)); p1("acsc_inp_pct", 100 * mean(pt$any_inp), 1); n0("acsc_inp_wt", sum(pt$w[pt$any_inp]))
n0("acsc_npr_n", sum(pt$any_inp & !pt$any_fktp)); p1("acsc_npr_of_inp", 100 * sum(pt$any_inp & !pt$any_fktp) / sum(pt$any_inp), 1)
ci0 <- A$cfr_inp; p1("cfr", ci0$cfr_pct, 2); n0("cfr_deaths", ci0$n_death); n0("cfr_n", ci0$n_inp)
p1("cfr_main", 100 * CK$cfr$main_d / CK$cfr$main_n, 1); p1("cfr_sec", 100 * CK$cfr$sec_d / CK$cfr$sec_n, 1); n0("cfr_main_n", CK$cfr$main_n); n0("cfr_sec_n", CK$cfr$sec_n)
mi <- A$mort_inhosp; n0("deaths15", mi$wt_deaths[mi$yr == 2015]); n0("deaths24", mi$wt_deaths[mi$yr == 2024])
n0("death_pts", A$mort_overall$deaths_pstv18); p1("death_pct", A$mort_overall$crude_pct, 1)

## ---- RQ6: other conditions ------------------------------------------------------------------------------------------------------------------
cmb <- A$comorbid; cmk <- function(k) cmb$pct[grepl(k, cmb$komorbid, fixed = TRUE)]; cmn <- function(k) cmb$n_pts[grepl(k, cmb$komorbid, fixed = TRUE)]
for (k in list(c("gi", "K20-92"), c("dm", "E10-14"), c("preg", "(O)"), c("ckd", "N17-19"), c("hf", "I50"), c("ca", "C00-97"), c("tb", "A15-19"))) {
  p1(paste0("cm_", k[1]), cmk(k[2])); if (k[1] %in% c("gi", "dm", "preg", "ckd")) p1(paste0("cmh_", k[1]), 100 * cmn(k[2]) / cf$an_dx_pts) }
n0("h2_na", CK$h2_na); n0("h2_n", CK$h2_n); n0("h2_3_old", CK$h2_3_old); n0("h2_3_new", CK$h2_3_new); p1("h2_3_new_pct", 100 * CK$h2_3_new / CK$h2_n, 1)
p1("h2_any", 100 * (1 - CK$h2$`Missing counted as none (patients, sample)`[1] / CK$h2_n), 1)

## ---- RQ7: cost ------------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year; cpy <- A$cost_primary_year
any1724 <- sum(cy$total_bil_idr[cy$yr >= 2017]) / 1e3; prim1724 <- A$cost_primary_total_bil / 1e3
tr("cost_any_tril", A$cost_total_bil / 1e3); tr("cost_prim_tril", prim1724); p1("cost_prim_share", 100 * prim1724 / any1724, 1); d1("cost_ratio", any1724 / prim1724, 1)
tr("cost15", cy$total_bil_idr[cy$yr == 2015] / 1e3); tr("cost24", cy$total_bil_idr[cy$yr == 2024] / 1e3); tr("cp17", cpy$total_bil_idr[cpy$yr == 2017] / 1e3); tr("cp24", cpy$total_bil_idr[cpy$yr == 2024] / 1e3)
mil("mean15", cy$mean_cost[cy$yr == 2015]); mil("mean24", cy$mean_cost[cy$yr == 2024]); mil("med15", cy$median_cost[cy$yr == 2015]); mil("med24", cy$median_cost[cy$yr == 2024])
n0("ncl15", cy$n_claims[cy$yr == 2015]); n0("ncl24", cy$n_claims[cy$yr == 2024]); d1("ncl_fold", cy$n_claims[cy$yr == 2024] / cy$n_claims[cy$yr == 2015], 1)
d1("cost_fold", cy$total_bil_idr[cy$yr == 2024] / cy$total_bil_idr[cy$yr == 2015], 1)
cs <- A$cost_setting; ctot <- sum(cs$total_bil_idr); csr <- function(k) cs[cs$kategori == k, ]
p1("cs_inp_share", 100 * csr("Rawat inap anemia")$total_bil_idr / ctot); mil("cs_inp_mean", csr("Rawat inap anemia")$mean_cost); mil("cs_out_mean", csr("Rawat jalan anemia")$mean_cost)
d1("cs_mult", csr("Rawat inap anemia")$mean_cost / csr("Rawat jalan anemia")$mean_cost, 1); mil("cs_bl_mean", csr("Termasuk transfusi darah")$mean_cost); p1("cs_bl_share", 100 * csr("Termasuk transfusi darah")$total_bil_idr / ctot)
cgp <- A$cost_group; cgt <- sum(cgp$total_bil_idr)
p1("cg_d64_share", 100 * cgp$total_bil_idr[cgp$grank == 2] / cgt); p1("cg_d50_share", 100 * cgp$total_bil_idr[cgp$grank == 1] / cgt)
mil("cg_d64_mean", cgp$mean_cost[cgp$grank == 2]); mil("cg_d50_mean", cgp$mean_cost[cgp$grank == 1])
cb <- A$cbg_top; isr <- grepl("SEL DARAH MERAH", cb$cbg); stopifnot(sum(isr) == 3, nrow(cb) == 15); p1("cbg_rbc_share", 100 * sum(cb$total_bil_idr[isr]) / sum(cb$total_bil_idr))
pa <- A$pareto; for (k in c(1, 5, 10, 20)) p1(paste0("par", k), pa$spend_share[pa$top_pct == k])

## ---- RQ8: geography and equity ----------------------------------------------------------------------------------------------------------------
gi <- A$geo_island; p1("isl_java", gi$pct[gi$island == "Jawa"]); p1("isl_mp", gi$pct[gi$island == "Maluku-Papua"]); p1("isl_java_gen", t1v(IS, "Jawa", "GeneralPop")); p1("isl_mp_gen", t1v(IS, "Maluku-Papua", "GeneralPop"))
n0("rate_nat", sum(pt$w) / A$table1_n$wt[A$table1_n$kolom == "GeneralPop"] * 1e5)
si <- A$served_rate_island; n0("rate_sul", si$rate_per100k[si$island == "Sulawesi"]); n0("rate_java", si$rate_per100k[si$island == "Jawa"]); n0("rate_mp", si$rate_per100k[si$island == "Maluku-Papua"])
sp2 <- A$served_rate_prov |> dplyr::filter(!grepl("diketahui", prov_name)) |> dplyr::arrange(dplyr::desc(rate_per100k))
n0("prov_max", sp2$rate_per100k[1]); num("prov_max_n", sp2$prov_name[1], sp2$prov_name[1]); n0("prov_min", sp2$rate_per100k[nrow(sp2)]); num("prov_min_n", sp2$prov_name[nrow(sp2)], sp2$prov_name[nrow(sp2)])
d1("prov_ratio", sp2$rate_per100k[1] / sp2$rate_per100k[nrow(sp2)], 1)
n0("prov_2", sp2$rate_per100k[2]); num("prov_2n", sp2$prov_name[2], sp2$prov_name[2]); n0("prov_3", sp2$rate_per100k[3]); num("prov_3n", sp2$prov_name[3], sp2$prov_name[3])
nm <- function(x) { x[x == "DI Yogyakarta"] <- "Daerah Istimewa Yogyakarta"; x[x == "Kep. Bangka Belitung"] <- "Kepulauan Bangka Belitung"; x }
mp <- merge(transform(sp2, nm_ = nm(prov_name)), r23$prov, by.x = "nm_", by.y = "prov")
d1("prov_cor", suppressWarnings(cor(mp$rate_per100k, mp$prev, method = "spearman")), 2); n0("prov_cor_n", nrow(mp))
sgp <- A$ses_gradient; sgr <- function(s) sgp$rate_per1000[sgp$segmen == s]
d1("ses_pbpu", sgr("PBPU (Mandiri)"), 1); d1("ses_bp", sgr("Bukan Pekerja"), 1); d1("ses_ppu", sgr("PPU"), 1); d1("ses_apbn", sgr("PBI APBN"), 1); d1("ses_apbd", sgr("PBI APBD"), 1)
d1("icl", il$icl_pbpu, 2); d1("icl_pbi", il$r_pbpu / il$icl_pbpu, 1); d1("icl_nonpbi", il$r_nonpbi, 1); d1("pbi_w", il$r_pbi, 1); d1("icl_agg", il$icl_aggregate, 2)
p1("adm_min", min(seg_inp$pct_inp)); p1("adm_max", max(seg_inp$pct_inp)); sip <- function(s) seg_inp$pct_inp[seg_inp$seg_lab == s]
p1("adm_pbpu", sip("PBPU (Mandiri)")); p1("adm_apbn", sip("PBI APBN")); p1("adm_apbd", sip("PBI APBD"))
d1("chi2", as.numeric(chi$statistic), 0); d1("cramer", cramv, 3); num("cramer_word", cramv, if (cramv < 0.1) "negligible" else if (cramv < 0.3) "weak" else "moderate")
d1("ci", ci_served$CI, 3)

## ---- Bookkeeping of the appendix --------------------------------------------------------------------------------------------------------------
n0("n_corr", 10)
n0("n_refs", length(grep("^@", readLines("references.bib"))))
emap <- read.csv("data/exhibit_map.csv"); n0("n_exh", sum(grepl("^(Figure|Table):", emap$title)))
n0("prim_pts_old", CK$prim_pts15); n0("prim_pts_new", CK$prim_pts); tr("prim_cost_old", CK$prim_cost15 / 1e3); tr("prim_cost_new", CK$prim_cost / 1e3)
