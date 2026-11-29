# Step 12. Companion workbook: one workbook of the numbers behind the exhibits (outputs/anemia_jkn_tables.xlsx, one sheet for each exhibit, in the
# order of the paper) and one csv for each sheet in outputs/tables/. Reads the list XL filled by addXL() in the chunks of the paper; writes the
# workbook and the csv files. The slide deck of the analysis folder reads the workbook.
# the sheets in the order of the workbook of the earlier editions, which the slide deck reads
SHEET_ORDER <- c("K_table1",
  "A_cohort_flow",
  "A_strata_group",
  "A_subtype",
  "B_prev_year",
  "B_primary_year",
  "B_incidence",
  "B_stable",
  "C_age_sex",
  "C_priority",
  "C_wus_year",
  "C_preg_linked",
  "D_community_prev",
  "D_gap_funnel",
  "D_comm_trend",
  "D_urban",
  "D_prov_prev",
  "E_fktp_year",
  "E_coverage",
  "F_util_year",
  "F_setting",
  "F_ownership",
  "F_transfuse_year",
  "F_los",
  "F_emergency",
  "F_acsc",
  "G_referral_rate",
  "G_referrer",
  "G_referral_geo",
  "H_comorbid",
  "H_comorbid_count",
  "I_cost_primary_year",
  "I_cost_any_year",
  "I_cost_setting",
  "I_cost_group",
  "I_cbg_top",
  "I_pareto",
  "J_mort_inhosp",
  "J_mortality",
  "K_island",
  "K_served_rate_prov",
  "K_ses_gradient",
  "K_deserts",
  "K_icl",
  "K_ses_gradient_admit",
  "K_repr_index",
  "M_qa")
write_workbook <- function() {
  XL2 <- XL[!vapply(XL, is.null, logical(1))]
  XL2 <- XL2[c(intersect(SHEET_ORDER, names(XL2)), setdiff(names(XL2), SHEET_ORDER))]
  XL2 <- lapply(XL2, function(d) { d <- as.data.frame(d)
    d[] <- lapply(d, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); d })
  names(XL2) <- substr(make.unique(names(XL2)), 1, 31)
  writexl::write_xlsx(XL2, file.path(OUT_DIR, "anemia_jkn_tables.xlsx"))
  for (n in names(XL2)) utils::write.csv(XL2[[n]], file.path(OUT_DIR, "tables", paste0(n, ".csv")), row.names = FALSE)
  invisible(length(XL2))
}
