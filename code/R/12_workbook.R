# Step 12. Companion workbook: one workbook of the numbers behind the exhibits (outputs/dyspepsia_upper_gi_tables_EN.xlsx, one sheet for each exhibit, in
# the order of the workbook of the earlier editions) and one csv for each sheet in outputs/tables/. Reads the list XL filled by addXL() in the chunks of the
# paper; writes the workbook and the csv files. The slide deck of the analysis folder and the checks of R/13_check_edition3.R read the workbook.
SHEET_ORDER <- c("F0_cohort_flow", "Table1_characteristics", "A1_served_prev_per100k", "A2_stable_cohort", "A3_diagnostic_subgroups", "A4_age_sex", "A4_age_dist",
  "A5_geo_island", "A5_geo_prov", "B1_coverage", "B2_fktp_dx", "C1_setting", "C2_los_group", "C2_los_class", "C3_ownership", "C4_emergency", "D1_referral_rate",
  "D2_referrer", "D3_referral_geo", "E1_member_facility", "E2_out_of_district", "F1_acsc_year", "F1_acsc_summary", "F2_egd_year", "F2_egd_appropriateness",
  "F3_years_active", "F4_complications", "F5_ugib_year", "F5_ugib_cfr_age", "F6_nsaid_link", "F7_mortality", "G1_comorbidity", "G2_comorbid_count", "H1_cost_year",
  "H2_cost_setting", "H3_pareto", "H4_cbg_top", "I1_representation_index", "I2_served_rate_prov", "I3_ses_gradient_ugi", "I3_ses_gradient_egd", "I5_formal_equity")
write_workbook <- function() {
  XL2 <- XL[!vapply(XL, is.null, logical(1))]
  XL2 <- XL2[c(intersect(SHEET_ORDER, names(XL2)), setdiff(names(XL2), SHEET_ORDER))]
  XL2 <- lapply(XL2, function(d) { d <- as.data.frame(d)
    d[] <- lapply(d, function(c) if (inherits(c, "integer64")) as.numeric(c) else c); d })
  names(XL2) <- substr(make.unique(names(XL2)), 1, 31)
  writexl::write_xlsx(XL2, file.path(OUT_DIR, "dyspepsia_upper_gi_tables_EN.xlsx"))
  for (n in names(XL2)) utils::write.csv(XL2[[n]], file.path(OUT_DIR, "tables", paste0(n, ".csv")), row.names = FALSE)
  invisible(length(XL2))
}
