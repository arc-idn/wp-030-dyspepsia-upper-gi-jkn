# Step 11. Registers every number quoted in the text of the paper once, with its value and the text that the paper prints. Every number of the text comes from
# an object of the analysis (A, pt, CK, ALT and the objects of R/08_equity.R) or from a cited source, and no number is typed in the prose. The figures quoted from
# other studies are registered with the source and the sentence of the abstract that carries them. Reads A, pt, CK, ALT, ci, icl, ci_s, icl_s and icl_round; writes
# nothing by itself (write_numbers() in R/12_workbook.R's closing chunk writes outputs/_numbers.csv).
M <- function(x) f(x / 1e6, 2)                       # millions with two decimals
yv <- function(df, yr, col) df[[col]][df$yr == yr]   # the value of a table by year
cf <- A$cohort_flow; t1 <- A$table1; t1n <- A$table1_n; ri <- A$repr_index; cp <- A$coverage
T1v <- function(char, level, col = "Overall") t1[[col]][as.character(t1$char) == char & as.character(t1$level) == level]
RIv <- function(char, level, col) ri[[col]][as.character(ri$char) == char & as.character(ri$level) == level]
SEG <- "Membership Segment"; ISL <- "Island"

# ---- figures quoted from other studies (value as printed in the abstract of the source) ------------------------------------------------
num("ford_studies", 103, "103"); num("ford_prev", 20.8, "20.8%"); num("ford_or_f", 1.24, "1.24"); num("ford_or_n", 1.59, "1.59")   # Ford 2015 (Gut), abstract
num("ford_fd_share", 80, "80%"); num("ford_fd_gen", 16, "16%")                                                                      # Ford 2020 (Lancet), abstract
num("stanley_mort", 10, "2% to 10%")                                                                                                  # Stanley 2019 (BMJ), abstract
num("abou_1989", 4.5, "4.5%"); num("abou_2009", 2.1, "2.1%"); num("abou_endo89", 70, "70%"); num("abou_endo09", 85, "85%")            # Abougergi 2015, abstract
num("syam_n", 267, "267"); num("syam_hp", 22.1, "22.1%")                                                                              # Syam 2015 (PLoS One), abstract
num("alag_prev", 13.11, "13.11%"); num("alag_nonpoor", 14.2, "14.2%"); num("alag_poor", 12.1, "12.1%"); num("alag_aor", 1.02, "1.02")  # Al-Aghbari 2026, abstract

# ---- the cohort and the sources ---------------------------------------------------------------------------------------------------------------
num("n_members", cf$member_cohort, fmt(cf$member_cohort)); num("n_anyfkrtl", cf$any_fkrtl_claim, fmt(cf$any_fkrtl_claim))
num("n_hosp_pts", cf$ugi_dx_pts, fmt(cf$ugi_dx_pts)); num("n_fktp_pts", cf$fktp_ugi_pts, fmt(cf$fktp_ugi_pts)); num("n_pat", cf$analytic_cohort, fmt(cf$analytic_cohort))
num("n_both_pts", cp$raw[cp$grpc == "FKTP + FKRTL"], fmt(cp$raw[cp$grpc == "FKTP + FKRTL"]))
num("n_fktp_only", cp$raw[cp$grpc == "FKTP only"], fmt(cp$raw[cp$grpc == "FKTP only"]))
num("n_ugib", cf$ugib_pts, fmt(cf$ugib_pts)); num("n_pud", cf$pud_pts, fmt(cf$pud_pts)); num("n_egd", cf$egd_pts, fmt(cf$egd_pts))
num("wt_pat", t1n$wt[t1n$kolom == "Overall"], paste(M(t1n$wt[t1n$kolom == "Overall"]), "million"))
num("w_members", t1n$wt[t1n$kolom == "GeneralPop"], f(t1n$wt[t1n$kolom == "GeneralPop"] / 1e6, 1))
num("djsn15", denom$jkn[1] / 1e6, f(denom$jkn[1] / 1e6, 2)); num("djsn24", jkn24 / 1e6, f(jkn24 / 1e6, 2))
num("w_excess", 100 * (t1n$wt[t1n$kolom == "GeneralPop"] / jkn24 - 1), pct(100 * (t1n$wt[t1n$kolom == "GeneralPop"] / jkn24 - 1), 1))
num("n_hosp_claims", sum(A$setting_split$raw), fmt(sum(A$setting_split$raw)))
num("n_case_pids", A$meta$case_pids, fmt(A$meta$case_pids)); num("n_fktp_claims", sum(A$fktp_year$raw), fmt(sum(A$fktp_year$raw)))
num("empty15", CK$empty[1, 3], pct(CK$empty[1, 3], 1)); num("empty16", CK$empty[2, 3], pct(CK$empty[2, 3], 1)); num("empty17", CK$empty[3, 3], pct(CK$empty[3, 3], 1)); num("empty18", CK$empty[4, 3], pct(CK$empty[4, 3], 1))
num("num15", CK$empty[1, 5], pct(CK$empty[1, 5], 1)); num("num17", CK$empty[3, 5], pct(CK$empty[3, 5], 1)); num("ref_empty17", CK$empty[3, 6], pct(CK$empty[3, 6], 1))
num("nocost", CK$n_nocost, fmt(CK$n_nocost))
pna <- A$geo_prov[grepl("diketahui|Unknown", A$geo_prov$prov_name), ]
num("prov_na", 100 * sum(pna$wt_pts) / sum(A$geo_prov$wt_pts), pct(100 * sum(pna$wt_pts) / sum(A$geo_prov$wt_pts), 1)); num("prov_na_raw", sum(pna$raw_pts), fmt(sum(pna$raw_pts)))

# ---- RQ1: patients served each year -------------------------------------------------------------------------------------------------------------
py <- A$prev_year_total
for (y in c(15, 16, 19, 20, 21, 22, 24)) num(paste0("y", y), yv(py, 2000 + y, "wt_pts"), paste(M(yv(py, 2000 + y, "wt_pts")), "million"))
num("rate15", per100k(yv(py, 2015, "wt_pts"), 2015), fmt(per100k(yv(py, 2015, "wt_pts"), 2015))); num("rate24", per100k(yv(py, 2024, "wt_pts"), 2024), fmt(per100k(yv(py, 2024, "wt_pts"), 2024)))
num("rate24_pct", per100k(yv(py, 2024, "wt_pts"), 2024) / 1000, pct(per100k(yv(py, 2024, "wt_pts"), 2024) / 1000, 2))
num("raw15", yv(py, 2015, "raw_pts"), fmt(yv(py, 2015, "raw_pts"))); num("raw24", yv(py, 2024, "raw_pts"), fmt(yv(py, 2024, "raw_pts")))
num("mem_rise", 100 * (jkn24 / denom$jkn[1] - 1), pct(100 * (jkn24 / denom$jkn[1] - 1), 0)); num("pat_rise", 100 * (yv(py, 2024, "wt_pts") / yv(py, 2015, "wt_pts") - 1), pct(100 * (yv(py, 2024, "wt_pts") / yv(py, 2015, "wt_pts") - 1), 0))
num("new16", yv(A$incidence, 2016, "wt_new"), paste(M(yv(A$incidence, 2016, "wt_new")), "million")); num("new24", yv(A$incidence, 2024, "wt_new"), paste(M(yv(A$incidence, 2024, "wt_new")), "million"))
num("stable_n", A$stable_n, fmt(A$stable_n))
for (y in c(19, 21, 22)) num(paste0("stab", y), yv(A$stable_prev, 2000 + y, "wt_pts"), fmt(yv(A$stable_prev, 2000 + y, "wt_pts")))
num("cum_pct", 100 * t1n$wt[t1n$kolom == "Overall"] / t1n$wt[t1n$kolom == "GeneralPop"], pct(100 * t1n$wt[t1n$kolom == "Overall"] / t1n$wt[t1n$kolom == "GeneralPop"], 1))

# ---- RQ2: who, where --------------------------------------------------------------------------------------------------------------------------------
sp <- A$strata_patient; gp1 <- function(lab) sp$pct_w[as.character(sp$grp) == lab]; gr1 <- function(lab) sp$raw[as.character(sp$grp) == lab]
num("g_k30", gp1("Functional Dyspepsia (K30)"), pct(gp1("Functional Dyspepsia (K30)"))); num("g_k29", gp1("Gastritis & Duodenitis (K29)"), pct(gp1("Gastritis & Duodenitis (K29)")))
num("g_k3029", gp1("Functional Dyspepsia (K30)") + gp1("Gastritis & Duodenitis (K29)"), pct(gp1("Functional Dyspepsia (K30)") + gp1("Gastritis & Duodenitis (K29)")))
num("g_k21", gp1("GERD (K21)"), pct(gp1("GERD (K21)"))); num("g_pud", gp1("Peptic Ulcer Disease (K25-28)"), pct(gp1("Peptic Ulcer Disease (K25-28)")))
num("g_ugib", gp1("Upper GI Bleed (K92)"), pct(gp1("Upper GI Bleed (K92)"))); num("g_oth", gp1("Other Upper-GI (K31)"), pct(gp1("Other Upper-GI (K31)")))
num("g_ugib_raw", gr1("Upper GI Bleed (K92)"), fmt(gr1("Upper GI Bleed (K92)"))); num("g_pud_raw", gr1("Peptic Ulcer Disease (K25-28)"), fmt(gr1("Peptic Ulcer Disease (K25-28)")))
num("t1_fem", T1v("Sex", "Female"), pct(T1v("Sex", "Female"))); num("t1_fem_gp", T1v("Sex", "Female", "GeneralPop"), pct(T1v("Sex", "Female", "GeneralPop")))
ad <- sum(vapply(c("15-29", "30-44", "45-59"), function(l) T1v("Age Group", l), 0)); num("t1_adult", ad, pct(ad))
num("t1_u15", T1v("Age Group", "0-14"), pct(T1v("Age Group", "0-14"))); num("t1_u15_gp", T1v("Age Group", "0-14", "GeneralPop"), pct(T1v("Age Group", "0-14", "GeneralPop")))
num("t1_o60", T1v("Age Group", ">=60"), pct(T1v("Age Group", ">=60"))); num("t1_o60_gp", T1v("Age Group", ">=60", "GeneralPop"), pct(T1v("Age Group", ">=60", "GeneralPop")))
num("t1_o60_fkrtl", T1v("Age Group", ">=60", "FKRTL"), pct(T1v("Age Group", ">=60", "FKRTL"))); num("t1_o60_fktp", T1v("Age Group", ">=60", "FKTP"), pct(T1v("Age Group", ">=60", "FKTP")))
num("t1_k30_fkrtl", T1v("Diagnostic Group", "Functional Dyspepsia (K30)", "FKRTL"), pct(T1v("Diagnostic Group", "Functional Dyspepsia (K30)", "FKRTL")))
num("t1_k30_fktp", T1v("Diagnostic Group", "Functional Dyspepsia (K30)", "FKTP"), pct(T1v("Diagnostic Group", "Functional Dyspepsia (K30)", "FKTP")))
for (k in c("FKTP", "FKRTL", "Overall", "GeneralPop")) num(paste0("t1n_", c(FKTP = "fktp", FKRTL = "fkrtl", Overall = "all", GeneralPop = "gp")[[k]]), t1n$wt[t1n$kolom == k], fmt(t1n$wt[t1n$kolom == k]))
gi <- A$geo_island; ip <- function(l) gi$pct[as.character(gi$island) == l]
num("isl_java", ip("Java"), pct(ip("Java"))); num("isl_sum", ip("Sumatra"), pct(ip("Sumatra"))); num("isl_sul", ip("Sulawesi"), pct(ip("Sulawesi")))
num("isl_kal", ip("Kalimantan"), pct(ip("Kalimantan"))); num("isl_bali", ip("Bali-Nusra"), pct(ip("Bali-Nusra"))); num("isl_mal", ip("Maluku-Papua"), pct(ip("Maluku-Papua")))
num("isl_java_gp", RIv(ISL, "Java", "GeneralPop"), pct(RIv(ISL, "Java", "GeneralPop")))
gpv <- A$geo_prov[!grepl("diketahui|Unknown", A$geo_prov$prov_name), ]; j3 <- sum(head(gpv$pct, 3)); num("prov_java3", j3, pct(j3))
num("mf_prov", A$mf_geo$same_prov, pct(A$mf_geo$same_prov)); num("mf_kab", A$mf_geo$same_kab, pct(A$mf_geo$same_kab))
num("mf_jkt", A$mf_geo_prov$pct_same_kab[A$mf_geo_prov$prov == 31], pct(A$mf_geo_prov$pct_same_kab[A$mf_geo_prov$prov == 31]))

# ---- RQ3: where the care is delivered -----------------------------------------------------------------------------------------------------------
cpv <- function(l) cp$pct[as.character(cp$grpc) == l]
num("cov_fktp", cpv("FKTP only"), pct(cpv("FKTP only"))); num("cov_fkrtl", cpv("FKRTL only"), pct(cpv("FKRTL only"))); num("cov_both", cpv("FKTP + FKRTL"), pct(cpv("FKTP + FKRTL")))
fk <- A$fktp_dx; fkp <- function(l) 100 * fk$wt[as.character(fk$grp) == l] / sum(fk$wt)
num("fktp_k30", fkp("Functional Dyspepsia (K30)"), pct(fkp("Functional Dyspepsia (K30)"))); num("fktp_k29", fkp("Gastritis & Duodenitis (K29)"), pct(fkp("Gastritis & Duodenitis (K29)")))
num("fktp15", yv(A$fktp_year, 2015, "wt"), paste(M(yv(A$fktp_year, 2015, "wt")), "million")); num("fktp24", yv(A$fktp_year, 2024, "wt"), paste(M(yv(A$fktp_year, 2024, "wt")), "million"))
ssp <- A$setting_split; so <- 100 * ssp$wt[as.character(ssp$setting) == "Outpatient (RJTL)"] / sum(ssp$wt)
num("set_out", so, pct(so)); num("set_inp", 100 - so, pct(100 - so))
lo <- A$los; lg <- function(l, col) lo[[col]][as.character(lo$grp) == l]
num("los_med_k30", lg("Functional Dyspepsia (K30)", "median_los"), f(lg("Functional Dyspepsia (K30)", "median_los"), 0)); num("los_med_pud", lg("Peptic Ulcer Disease (K25-28)", "median_los"), f(lg("Peptic Ulcer Disease (K25-28)", "median_los"), 0))
num("los_med_ugib", lg("Upper GI Bleed (K92)", "median_los"), f(lg("Upper GI Bleed (K92)", "median_los"), 0))
num("los_mean_ugib", lg("Upper GI Bleed (K92)", "mean_los"), f(lg("Upper GI Bleed (K92)", "mean_los"), 1)); num("los_mean_k30", lg("Functional Dyspepsia (K30)", "mean_los"), f(lg("Functional Dyspepsia (K30)", "mean_los"), 1))
lc <- A$los_class; lcm <- function(l) lc$median_los[as.character(lc$kelas_rs) == l]
num("los_med_a", lcm("Hospital Class A"), f(lcm("Hospital Class A"), 0)); num("los_med_c", lcm("Hospital Class C"), f(lcm("Hospital Class C"), 0))
ow <- A$ownership; owp <- function(l) 100 * ow$wt[as.character(ow$owner) == l] / sum(ow$wt)
num("own_priv", owp("Private"), pct(owp("Private"))); num("own_pub", owp("Public"), pct(owp("Public")))
num("igd19", yv(A$emergency_year, 2019, "pct_igd"), pct(yv(A$emergency_year, 2019, "pct_igd"))); num("igd24", yv(A$emergency_year, 2024, "pct_igd"), pct(yv(A$emergency_year, 2024, "pct_igd")))
rr <- A$referral_rate_year; for (y in c(18, 20, 24)) num(paste0("ref", y), yv(rr, 2000 + y, "pct_via_fktp"), pct(yv(rr, 2000 + y, "pct_via_fktp")))
rt <- A$referrer_type; rtp <- function(l) sum(rt$pct[as.character(rt$perujuk) == l])
num("refr_pusk", rtp("Community Health Centre (Puskesmas)"), pct(rtp("Community Health Centre (Puskesmas)"))); num("refr_klin", rtp("Primary Clinic"), pct(rtp("Primary Clinic")))
num("refr_hosp", rtp("Hospital"), pct(rtp("Hospital"))); num("refr_gp", rtp("General Practitioner"), pct(rtp("General Practitioner")))
rg <- A$referral_geo; num("refgeo_same", 100 * rg$same_kab / rg$tot, pct(100 * rg$same_kab / rg$tot)); num("refgeo_cross", 100 * rg$cross_kab / rg$tot, pct(100 * rg$cross_kab / rg$tot)); num("refgeo_prov", 100 * rg$cross_prov / rg$tot, pct(100 * rg$cross_prov / rg$tot))

# ---- RQ4: admissions that primary care could prevent, recurrent pattern ----------------------------------------------------------------------
as <- A$acsc_summary; ay <- A$acsc_year[A$acsc_year$yr >= 2017, ]; ac <- A$acsc_unknown_check
num("acsc_pct", as$pct_acsc, pct(as$pct_acsc, 0)); num("acsc_min", min(ay$pct_acsc_of_inp), pct(min(ay$pct_acsc_of_inp))); num("acsc_max", max(ay$pct_acsc_of_inp), pct(max(ay$pct_acsc_of_inp)))
num("acsc_adm", as$raw_acsc_adm, fmt(as$raw_acsc_adm)); num("inp_all", as$n_all_inp_adm, fmt(as$n_all_inp_adm)); num("acsc_pts", as$n_acsc_pts, fmt(as$n_acsc_pts))
num("acsc_wt", as$wt_acsc_adm, paste(M(as$wt_acsc_adm), "million"))
a1516 <- 100 * sum(ac$acsc_if_unknown_is_no[ac$yr <= 2016]) / sum(ac$inpatient[ac$yr <= 2016]); num("acsc_alt_1516", a1516, pct(a1516))
num("acsc_alt_all", ALT$acsc_summary$pct_acsc, pct(ALT$acsc_summary$pct_acsc, 0))
num("chronic_pct", A$chronic_summary$pct, pct(A$chronic_summary$pct)); num("gap_med", A$visit_gap$median_gap, f(A$visit_gap$median_gap, 0)); num("gap_90", A$visit_gap$pct_gap_le90, pct(A$visit_gap$pct_gap_le90))
ya <- A$years_active_dist; num("ya1", ya$pct[ya$ya == 1], pct(ya$pct[ya$ya == 1])); num("ya2", ya$pct[ya$ya == 2], pct(ya$pct[ya$ya == 2])); num("ya5", ya$pct[ya$ya == 5], pct(ya$pct[ya$ya == 5]))

# ---- RQ5: endoscopy -------------------------------------------------------------------------------------------------------------------------------
ap <- A$egd_appropriate; un <- A$egd_underuse
num("egd_pct", A$egd_coverage$pct, pct(A$egd_coverage$pct, 2)); num("egd17", yv(A$egd_year, 2017, "raw_egd"), fmt(yv(A$egd_year, 2017, "raw_egd"))); num("egd24", yv(A$egd_year, 2024, "raw_egd"), fmt(yv(A$egd_year, 2024, "raw_egd")))
num("alarm_pct", 100 * un$n_alarm / nrow(pt), pct(100 * un$n_alarm / nrow(pt)))
num("egd_alarm_pct", 100 * un$n_alarm_egd / un$n_alarm, pct(100 * un$n_alarm_egd / un$n_alarm, 2))
non_alarm_egd <- ap$n_egd_pts - un$n_alarm_egd; non_alarm_n <- nrow(pt) - un$n_alarm
num("egd_noalarm_pct", 100 * non_alarm_egd / non_alarm_n, pct(100 * non_alarm_egd / non_alarm_n, 2))
num("egd_alarm_share", ap$pct_alarm, pct(ap$pct_alarm)); num("egd_young", ap$pct_young_noalarm, pct(ap$pct_young_noalarm))
o60 <- !is.na(pt$age) & pt$age >= 60; num("egd_o60", 100 * mean(pt$any_egd[o60]), pct(100 * mean(pt$any_egd[o60]), 2))

# ---- RQ6: severe disease, deaths, other diseases --------------------------------------------------------------------------------------------------
cx <- A$complications; num("perf_pct", cx$pct_perf_of_pud, pct(cx$pct_perf_of_pud)); num("haem_pct", cx$pct_haem_of_pud, pct(cx$pct_haem_of_pud))
num("ugib_cfr", A$ugib_cfr$cfr_pct, pct(A$ugib_cfr$cfr_pct)); num("cfr_all", A$cfr_inp$cfr_pct, pct(A$cfr_inp$cfr_pct, 2))
for (y in c(15, 17, 20, 24)) num(paste0("ugib_cfr", y), yv(A$ugib_year, 2000 + y, "cfr"), pct(yv(A$ugib_year, 2000 + y, "cfr")))
ua <- A$ugib_cfr_age; num("ugib_u45", ua$cfr_pct[ua$age_band == "<45"], pct(ua$cfr_pct[ua$age_band == "<45"])); num("ugib_o75", ua$cfr_pct[ua$age_band == ">=75"], pct(ua$cfr_pct[ua$age_band == ">=75"]))
num("ugib_n", A$ugib_cfr$n_adm, fmt(A$ugib_cfr$n_adm)); num("ugib_d", A$ugib_cfr$n_death, fmt(A$ugib_cfr$n_death))
num("ugib_adm_share", 100 * A$ugib_cfr$n_adm / A$cfr_inp$n_inp, pct(100 * A$ugib_cfr$n_adm / A$cfr_inp$n_inp)); num("ugib_death_share", 100 * A$ugib_cfr$n_death / A$cfr_inp$n_death, pct(100 * A$ugib_cfr$n_death / A$cfr_inp$n_death))
num("nsaid_pct", A$nsaid_link$pct_msk, pct(A$nsaid_link$pct_msk)); num("msk_hosp_pct", 100 * A$nsaid_link_all$n_ugi_msk / sum(pt$any_fkrtl), pct(100 * A$nsaid_link_all$n_ugi_msk / sum(pt$any_fkrtl)))
num("mort_pct", A$mort_overall$crude_pct, pct(A$mort_overall$crude_pct, 2)); num("mort_n", A$mort_overall$deaths_pstv18, fmt(A$mort_overall$deaths_pstv18))
num("cfr_adm", A$cfr_inp$n_inp, fmt(A$cfr_inp$n_inp)); num("cfr_deaths", A$cfr_inp$n_death, fmt(A$cfr_inp$n_death))
num("dy_min", min(A$mort_pstv18$dyear), as.character(min(A$mort_pstv18$dyear))); num("dy_max", max(A$mort_pstv18$dyear), as.character(max(A$mort_pstv18$dyear)))
cm <- A$comorbid; cmv <- function(l, col = "pct") cm[[col]][as.character(cm$komorbid) == l]; nh <- sum(pt$any_fkrtl)
cmn <- c(ht = "Hypertension (I10-15)", msk = "Musculoskeletal/Arthritis (NSAID driver) (M)", dm = "Diabetes (E10-14)", copd = "Asthma/COPD (J40-46)", ihd = "Ischaemic Heart Disease (I20-25)")
for (k in names(cmn)) num(paste0("cm_", k), cmv(cmn[[k]]), pct(cmv(cmn[[k]])))
for (k in c("ht", "msk", "dm")) num(paste0("cm_", k, "_h"), 100 * cmv(cmn[[k]], "n_pts") / nh, pct(100 * cmv(cmn[[k]], "n_pts") / nh))
cc <- A$comorbid_count; num("cc_n", sum(cc$n_pts), fmt(sum(cc$n_pts))); for (k in c("0", "1", "2", "3+")) num(paste0("cc_", sub("\\+", "", k)), cc$pct[cc$n_komorbid == k], pct(cc$pct[cc$n_komorbid == k]))
num("cc_undec", CK$cc_undec, fmt(CK$cc_undec))
num("cc_3_dec", 100 * (cc$n_pts[cc$n_komorbid == "3+"] - CK$cc_undec) / sum(cc$n_pts), pct(100 * (cc$n_pts[cc$n_komorbid == "3+"] - CK$cc_undec) / sum(cc$n_pts)))

# ---- RQ7: cost -------------------------------------------------------------------------------------------------------------------------------------
cy <- A$cost_year; for (y in c(15, 18, 21, 24)) num(paste0("cost", y), yv(cy, 2000 + y, "total_bil_idr"), f(yv(cy, 2000 + y, "total_bil_idr"), 0))
num("cost_total_tn", A$cost_total_bil / 1e3, f(A$cost_total_bil / 1e3, 1))
for (y in c(15, 21, 24)) num(paste0("mean", y), yv(cy, 2000 + y, "mean_cost") / 1e6, f(yv(cy, 2000 + y, "mean_cost") / 1e6, 2))
num("med24", yv(cy, 2024, "median_cost") / 1e6, f(yv(cy, 2024, "median_cost") / 1e6, 2)); num("med15", yv(cy, 2015, "median_cost") / 1e6, f(yv(cy, 2015, "median_cost") / 1e6, 2))
cs <- A$cost_setting; csp <- function(l) 100 * cs$total_bil_idr[as.character(cs$kategori) == l] / sum(cs$total_bil_idr); csm <- function(l) cs$mean_cost[as.character(cs$kategori) == l] / 1e6
num("cat_inp_dg", csp("Inpatient dyspepsia/gastritis"), pct(csp("Inpatient dyspepsia/gastritis"))); num("cat_out", csp("Upper-GI outpatient"), pct(csp("Upper-GI outpatient")))
num("cat_bleed", csp("Inpatient upper-GI bleed (K92)"), pct(csp("Inpatient upper-GI bleed (K92)"))); num("cat_ulcer", csp("Inpatient peptic ulcer"), pct(csp("Inpatient peptic ulcer")))
num("cm_bleed", csm("Inpatient upper-GI bleed (K92)"), f(csm("Inpatient upper-GI bleed (K92)"), 2)); num("cm_ulcer", csm("Inpatient peptic ulcer"), f(csm("Inpatient peptic ulcer"), 2))
num("cm_dg", csm("Inpatient dyspepsia/gastritis"), f(csm("Inpatient dyspepsia/gastritis"), 2)); num("cm_out", csm("Upper-GI outpatient"), f(csm("Upper-GI outpatient"), 2))
num("n_adm_dg", cs$n_claims[as.character(cs$kategori) == "Inpatient dyspepsia/gastritis"], fmt(cs$n_claims[as.character(cs$kategori) == "Inpatient dyspepsia/gastritis"]))
num("inp_share", 100 * A$inp_cost_total_bil / A$cost_total_bil, pct(100 * A$inp_cost_total_bil / A$cost_total_bil)); num("par10", A$pareto$spend_share[A$pareto$top_pct == 10], pct(A$pareto$spend_share[A$pareto$top_pct == 10]))
num("cost_first2", CK$cost[[4]][1], pct(CK$cost[[4]][1])); num("cost_other", CK$cost[[4]][2], pct(CK$cost[[4]][2])); num("cost_first2_tn", CK$cost[[3]][1] / 1e3, f(CK$cost[[3]][1] / 1e3, 1))

# ---- RQ8: equity ------------------------------------------------------------------------------------------------------------------------------------
num("ri_ppu_pat", RIv(SEG, "PPU", "Overall"), pct(RIv(SEG, "PPU", "Overall"))); num("ri_ppu_gp", RIv(SEG, "PPU", "GeneralPop"), pct(RIv(SEG, "PPU", "GeneralPop")))
num("ri_apbd_pat", RIv(SEG, "PBI APBD", "Overall"), pct(RIv(SEG, "PBI APBD", "Overall"))); num("ri_apbd_gp", RIv(SEG, "PBI APBD", "GeneralPop"), pct(RIv(SEG, "PBI APBD", "GeneralPop")))
for (nm in c("ppu", "pbpu", "apbn", "apbd")) { lab <- c(ppu = "PPU", pbpu = "PBPU (Self-paying)", apbn = "PBI APBN", apbd = "PBI APBD")[[nm]]; num(paste0("ri_", nm), RIv(SEG, lab, "repr"), f(RIv(SEG, lab, "repr"), 2)) }
num("ri_c2", RIv("Ward Class", "Class II", "repr"), f(RIv("Ward Class", "Class II", "repr"), 2)); num("ri_c3", RIv("Ward Class", "Class III", "repr"), f(RIv("Ward Class", "Class III", "repr"), 2))
num("ri_mal", RIv(ISL, "Maluku-Papua", "repr"), f(RIv(ISL, "Maluku-Papua", "repr"), 2)); num("ri_bali", RIv(ISL, "Bali-Nusra", "repr"), f(RIv(ISL, "Bali-Nusra", "repr"), 2))
sr <- A$served_rate_prov[!grepl("diketahui|Unknown", A$served_rate_prov$prov_name), ]
num("sr_max", max(sr$rate_per100k), fmt(max(sr$rate_per100k))); num("sr_max_name", 0, sr$prov_name[which.max(sr$rate_per100k)])
num("sr_min", min(sr$rate_per100k), fmt(min(sr$rate_per100k))); num("sr_min_name", 0, sr$prov_name[which.min(sr$rate_per100k)])
sri <- A$served_rate_island; srj <- function(l) sri$rate_per100k[as.character(sri$island) == l]
num("sri_sum", srj("Sumatra"), fmt(srj("Sumatra"))); num("sri_java", srj("Java"), fmt(srj("Java"))); num("sri_mal", srj("Maluku-Papua"), fmt(srj("Maluku-Papua")))
sg <- A$ses_gradient; sgv <- function(l) sg$rate_per1000[as.character(sg$segmen) == l]
num("ses_ppu", sgv("PPU"), f(sgv("PPU"), 1)); num("ses_apbd", sgv("PBI APBD"), f(sgv("PBI APBD"), 1)); num("ses_gap", max(sg$rate_per1000) / min(sg$rate_per1000), f(max(sg$rate_per1000) / min(sg$rate_per1000), 1))
sge <- A$ses_gradient_egd; sev <- function(l) sge$rate_per100k[as.character(sge$segmen) == l]
num("egd_pbpu", sev("PBPU (Self-paying)"), f(sev("PBPU (Self-paying)"), 1)); num("egd_apbn", sev("PBI APBN"), f(sev("PBI APBN"), 1)); num("egd_gap", max(sge$rate_per100k) / min(sge$rate_per100k), f(max(sge$rate_per100k) / min(sge$rate_per100k), 1))
num("icl_agg", icl$icl_aggregate, f(icl$icl_aggregate, 2)); num("icl_pbpu", icl$icl_pbpu, f(icl$icl_pbpu, 2)); num("egd_nonpbi", icl$r_nonpbi, f(icl$r_nonpbi, 1)); num("egd_pbi", icl$r_pbi, f(icl$r_pbi, 1))
num("icl_agg_u", icl_round$icl_aggregate, f(icl_round$icl_aggregate, 2)); num("icl_pbpu_u", icl_round$icl_pbpu, f(icl_round$icl_pbpu, 2))
num("icl_s_agg", icl_s$icl_aggregate, f(icl_s$icl_aggregate, 2))
num("ci_egd", ci$CI, f(ci$CI, 3)); num("ci_s", ci_s$CI, f(ci_s$CI, 3))

# ---- the appendix ------------------------------------------------------------------------------------------------------------------------------------
num("order_moved", CK$order_moved, fmt(CK$order_moved)); num("order_maxshift", CK$order_maxshift, f(CK$order_maxshift, 1)); num("order_claims", ALT$n_code_diff, fmt(ALT$n_code_diff))
num("n_corr", 12, "12")
num("n_exh", nrow(utils::read.csv("data/exhibit_map.csv", stringsAsFactors = FALSE)), as.character(nrow(utils::read.csv("data/exhibit_map.csv", stringsAsFactors = FALSE))))
.bib <- sub("^@[a-z]+\\{(.*),$", "\\1", grep("^@[a-z]+\\{", readLines("references.bib", warn = FALSE), value = TRUE))     # sources cited in the text
.txt <- paste(unlist(lapply(c("report_dyspepsia_upper_gi.qmd", list.files("sections", full.names = TRUE)), readLines, warn = FALSE)), collapse = " ")
num("n_refs", sum(vapply(.bib, function(k) grepl(paste0("@", k, "\\b"), .txt), logical(1))), as.character(sum(vapply(.bib, function(k) grepl(paste0("@", k, "\\b"), .txt), logical(1)))))
