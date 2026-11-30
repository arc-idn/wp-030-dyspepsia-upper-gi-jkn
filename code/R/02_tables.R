## ============================================================================
## NCD-T-01  STEP 2: TABLES (mh + pt + dysprtl -> list A)
##
## Needs the objects made by 01_clean.R (mh, pt, dysprtl, mhpid, genm, prov_lu, RANK_LAB, glab).
## Builds every number the report shows into one list, A, organised by the report's pillars
## (A burden, B primary care, C hospital, D referral, E geography, F outcome, G comorbidity,
## H cost, Table 1, I equity). The report reads A$<name>; outputs/BUNDLE_CONTENTS.md lists every name.
##
## Units: rows of mh are visits (one FKRTL claim or one FKTP claim); rows of pt are unique patients.
## "wt" columns are weighted by PSTV15 (national projection); "raw" columns are sample counts.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(data.table) })
BASE <- if (dir.exists("data")) "." else "analysis"

# Rounding. pg_round rounds halves away from zero, as PostgreSQL round(numeric) did in the original
# engine; round() (R) rounds halves to even. Each table keeps the rule it was first published with.
pg_round <- function(x, digits = 0) sign(x) * floor(abs(x) * 10^digits + 0.5 + 1e-9) / 10^digits
q_type7  <- function(x, p) unname(quantile(x, p, type = 7))      # = PostgreSQL percentile_cont
is_true  <- function(x) x %in% TRUE
# SQL "sum(w) FILTER (WHERE cond)": NULL (NA) when no row qualifies.
wsum_f <- function(w, cond) if (any(cond)) pg_round(sum(w[cond])) else NA_real_
mh <- as.data.frame(mh)
fkrtl <- mh[mh$src == "FKRTL", ]
A <- list()
A$meta <- list(built = as.character(Sys.time()),
  source = "the BPJS Kesehatan sample database (BPJS_DB_NAME) schema reguler (sampel rumah tangga 1% - frame tak bias untuk tren & rate populasi)",
  case_def = "Pasien penyakit saluran cerna atas = >=1 klaim ICD-10 K21 (GERD), K25-K28 (ulkus peptikum), K29 (gastritis & duodenitis), K30 (dispepsia fungsional), K31 (lain lambung/duodenum), K92 (perdarahan saluran cerna atas) di FKL15A/16/17A/18/SDX, 2015-2024. Inti volume: K30 + K29. FKTP: FKP15 kode sama.",
  proc_def = "Endoskopi saluran cerna atas (EGD) dideteksi via INA-CBG (FKL19A ~ 'ENDOSKOPI ... GASTROINTESTINAL ATAS' / 'DUODENUM, ESOFAGUS & LAMBUNG'), BUKAN diagnosis; endoskopi saluran kemih (sistoskopi) dikecualikan. Rangkaian endoskopi HANYA 2017+ (INA-CBG numerik sebelum 2017).",
  acsc_def = "ACSC (admisi yang berpotensi dapat dicegah layanan primer baik) = rawat inap (FKL10=2) dengan diagnosis masuk inti K29/K30/K21 dan BUKAN komplikasi (bukan K92/ulkus peptikum). Kerangka ambulatory-care-sensitive.",
  proxy_def = "PPI/supresi asam: TIDAK terkode langsung di INA-CBG; diproksikan via pola kunjungan berulang / kronisitas (multi-tahun), dinyatakan jujur sebagai proxy ketergantungan supresi asam, bukan dispensing obat. Uji/eradikasi H. pylori tidak dapat dikodekan andal di klaim.",
  cost_def = "Biaya = FKL48 (biaya verifikasi / verified-paid), tertimbang PSTV15, /1e9 = miliar Rupiah. Scope biaya penyakit = klaim FKRTL ber-ICD saluran cerna atas.",
  years = "2015-2024", weight = "PSTV15 (proyeksi nasional)", rank_lab = RANK_LAB,
  mh_rows = nrow(mh), mh_pids = length(mhpid), case_pids = length(unique(dysprtl$PSTV01)),
  fktp_tabs = unique(readRDS(file.path(BASE, "data", "fktp_ugi_claims.rds"))$source_table))
refc <- readRDS(file.path(BASE, "data", "reference_counts.rds"))

## ---- LAYER 0 cohort flow (STROBE) ------------------------------------------
ugi_fkrtl <- mh[mh$ugi_strict & mh$src == "FKRTL" & !is.na(mh$code), ]
A$cohort_flow <- data.frame(member_cohort = refc$member_cohort, any_fkrtl_claim = refc$any_fkrtl_claim,
  ugi_dx_pts = n_distinct(ugi_fkrtl$pid), ugib_pts = n_distinct(mh$pid[is_true(mh$ugib)]),
  pud_pts = n_distinct(mh$pid[is_true(mh$pud)]), egd_pts = n_distinct(mh$pid[is_true(mh$egd)]),
  fktp_ugi_pts = n_distinct(mh$pid[mh$src == "FKTP"]), analytic_cohort = length(mhpid))

## ---- PILLAR A: prevalence / incidence / geo --------------------------------
A$strata_patient <- pt |> count(grp, wt = w, name = "weighted") |>
  left_join(count(pt, grp, name = "raw"), by = "grp") |>
  mutate(pct_w = round(100 * weighted / sum(weighted), 1)) |> arrange(desc(weighted))
vr <- as.data.table(mh)[, .(w = max(w, na.rm = TRUE), grank = min(grank)), by = .(pid, yr)]
A$prev_year <- as.data.frame(vr[, .(raw_pts = .N, wt_pts = pg_round(sum(w))), by = .(yr, grank)][order(yr, grank)]) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB))
A$prev_year_total <- A$prev_year |> group_by(yr) |> summarise(raw_pts = sum(raw_pts), wt_pts = sum(wt_pts), .groups = "drop")
A$incidence <- pt |> filter(first_yr >= 2016) |> count(first_yr, wt = w, name = "wt_new") |>
  left_join(count(filter(pt, first_yr >= 2016), first_yr, name = "raw_new"), by = "first_yr") |> rename(yr = first_yr)
A$geo_prov <- pt |> count(prov, wt = w, name = "wt_pts") |> left_join(count(pt, prov, name = "raw_pts"), by = "prov") |>
  left_join(prov_lu, by = "prov") |> mutate(prov_name = coalesce(prov_name, "Tidak diketahui"),
  island = coalesce(island, "Tidak diketahui"), pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$geo_island <- A$geo_prov |> filter(island != "Tidak diketahui") |> group_by(island) |>
  summarise(wt_pts = sum(wt_pts), raw_pts = sum(raw_pts), .groups = "drop") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(desc(wt_pts))
A$district_prev <- pt |> filter(!is.na(kab)) |> count(kab, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(kab)), kab, name = "raw_pts"), by = "kab") |> arrange(desc(wt_pts))
# Stable cohort (de-biases accrual): patients first seen by 2016 and last seen from 2023.
fl <- as.data.table(mh)[, .(fy = min(yr), ly = max(yr)), by = pid]
st <- fl[fy <= 2016 & ly >= 2023, pid]
A$stable_prev <- as.data.frame(vr[pid %in% st, .(raw_pts = .N, wt_pts = pg_round(sum(w))), by = yr][order(yr)])
A$stable_n <- length(st)
A$age_dist <- pt |> filter(!is.na(age_kat)) |> count(age_kat, wt = w, name = "wt_pts") |>
  left_join(count(filter(pt, !is.na(age_kat)), age_kat, name = "raw_pts"), by = "age_kat") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1))

## ---- THEME pillar: upper-GI quality indicators ---------------------------------
# ACSC: FKTP-manageable but admitted. Counts use only rows where the flag is TRUE (NA = not counted).
A$acsc_year <- fkrtl |> group_by(yr) |> summarise(raw_acsc = sum(is_true(acsc)), wt_acsc = wsum_f(w, is_true(acsc)),
  raw_pts = n_distinct(pid[is_true(acsc)]), raw_all_inp = sum(lvl == "fkrtl_inp" & ugi_strict), .groups = "drop") |>
  mutate(pct_acsc_of_inp = round(100 * raw_acsc / pmax(raw_all_inp, 1), 1)) |> as.data.frame()
A$acsc_summary <- fkrtl |> summarise(raw_acsc_adm = sum(is_true(acsc)), wt_acsc_adm = wsum_f(w, is_true(acsc)),
  n_acsc_pts = n_distinct(pid[is_true(acsc)]), n_all_inp_adm = sum(lvl == "fkrtl_inp" & ugi_strict),
  pct_acsc = pg_round(100 * sum(is_true(acsc)) / sum(lvl == "fkrtl_inp" & ugi_strict), 1)) |> as.data.frame()
# Check of the 2015-2016 ACSC gap (see 01_clean.R): inpatient claims, ACSC as published, ACSC if an unknown flag counts as no, empty FKL17A.
A$acsc_unknown_check <- as.data.frame(acsc_probe)
# Endoscopy (EGD) rate and appropriateness; the INA-CBG text exists from 2017.
A$egd_year <- fkrtl |> filter(yr >= 2017) |> group_by(yr) |> summarise(raw_egd = sum(is_true(egd)),
  wt_egd = wsum_f(w, is_true(egd)), raw_pts = n_distinct(pid[is_true(egd)]), .groups = "drop") |> as.data.frame()
A$egd_coverage <- list(n_pts = nrow(pt), n_egd = sum(pt$any_egd), pct = round(100 * mean(pt$any_egd), 2))
egdp <- pt |> filter(any_egd)
A$egd_appropriate <- data.frame(
  n_egd_pts = nrow(egdp),
  n_young_noalarm = sum(!egdp$alarm & !egdp$alarm_age, na.rm = TRUE),
  n_alarm = sum(egdp$alarm, na.rm = TRUE))
A$egd_appropriate$pct_young_noalarm <- round(100 * A$egd_appropriate$n_young_noalarm / A$egd_appropriate$n_egd_pts, 1)
A$egd_appropriate$pct_alarm <- round(100 * A$egd_appropriate$n_alarm / A$egd_appropriate$n_egd_pts, 1)
alarm_pts <- pt |> filter(alarm)
A$egd_underuse <- list(n_alarm = nrow(alarm_pts), n_alarm_egd = sum(alarm_pts$any_egd), pct = round(100 * mean(alarm_pts$any_egd), 1))
# Acid-suppression dependence proxy: active in two or more distinct years.
A$chronic_summary <- list(n_pts = nrow(pt), n_chronic = sum(pt$chronic), pct = round(100 * mean(pt$chronic), 1))
A$years_active_dist <- pt |> mutate(ya = pmin(n_years_active, 5), ya_lab = ifelse(ya >= 5, "5+", as.character(ya))) |>
  count(ya, ya_lab, wt = w, name = "wt_pts") |>
  left_join(count(mutate(pt, ya = pmin(n_years_active, 5)), ya, name = "raw_pts"), by = "ya") |>
  mutate(pct = round(100 * wt_pts / sum(wt_pts), 1)) |> arrange(ya)
# Days between consecutive FKRTL visits of the same patient.
g <- as.data.table(fkrtl[!is.na(fkrtl$d), c("pid", "d")])[order(pid, d)]
g[, gap := as.numeric(d - shift(d)), by = pid]
g <- g[!is.na(gap) & gap > 0]
A$visit_gap <- data.frame(n_gaps = nrow(g), median_gap = round(q_type7(g$gap, 0.5)), pct_gap_le90 = pg_round(100 * sum(g$gap <= 90) / nrow(g), 1))
A$complications <- list(
  n_pud = sum(pt$any_pud), wt_pud = round(sum(pt$w[pt$any_pud])),
  n_perf = sum(pt$any_perf), wt_perf = round(sum(pt$w[pt$any_perf])),
  n_haem = sum(pt$any_haem), wt_haem = round(sum(pt$w[pt$any_haem])),
  pct_perf_of_pud = round(100 * sum(pt$any_perf) / pmax(sum(pt$any_pud), 1), 1),
  pct_haem_of_pud = round(100 * sum(pt$any_haem) / pmax(sum(pt$any_pud), 1), 1))
# Upper GI bleed (K92): inpatient admissions and in-hospital deaths (FKL14 = 3).
A$ugib_year <- fkrtl |> group_by(yr) |> summarise(raw_adm = sum(is_true(ugib) & lvl == "fkrtl_inp"),
  wt_adm = wsum_f(w, is_true(ugib) & lvl == "fkrtl_inp"),
  raw_death = sum(is_true(ugib) & lvl == "fkrtl_inp" & fkl14 %in% 3), .groups = "drop") |>
  mutate(cfr = round(100 * raw_death / pmax(raw_adm, 1), 1)) |> as.data.frame()
ub <- mh[mh$lvl == "fkrtl_inp" & is_true(mh$ugib), ]
A$ugib_cfr <- data.frame(n_adm = nrow(ub), n_death = sum(ub$fkl14 %in% 3), cfr_pct = pg_round(100 * sum(ub$fkl14 %in% 3) / nrow(ub), 1))
ub$age <- ub$yr - as.integer(format(ub$birth, "%Y"))
ub <- ub[!is.na(ub$birth) & ub$age >= 0 & ub$age <= 110, ]
ub$age_band <- ifelse(ub$age < 45, "<45", ifelse(ub$age < 60, "45-59", ifelse(ub$age < 75, "60-74", ">=75")))
A$ugib_cfr_age <- ub |> group_by(age_band) |> summarise(n_adm = n(), n_death = sum(fkl14 %in% 3), .groups = "drop") |>
  mutate(cfr_pct = pg_round(100 * n_death / n_adm, 1)) |> as.data.frame()
# Row order as the database sorted the text labels (C collation): 45-59, 60-74, <45, >=75.
A$ugib_cfr_age <- A$ugib_cfr_age[match(c("45-59", "60-74", "<45", ">=75"), A$ugib_cfr_age$age_band), ]; rownames(A$ugib_cfr_age) <- NULL
# NSAID link: musculoskeletal diagnosis (M05-M19, M45-M48, M50-M54) among peptic-ulcer patients.
MSK <- "M(0[5-9]|1[0-9]|4[5-8]|5[0-4])"
dx_msk <- rx(toupper(dysprtl$FKL15A), paste0("^", MSK)) | rx(toupper(dysprtl$FKL16), paste0("^", MSK)) | rx(toupper(dysprtl$SDX), paste0("(^|[^A-Z])", MSK))
msk_pid <- unique(dysprtl$PSTV01[dx_msk %in% TRUE])
pudp <- unique(mh$pid[is_true(mh$pud)])
A$nsaid_link <- data.frame(n_pud = length(pudp), n_pud_msk = sum(pudp %in% msk_pid))
A$nsaid_link$pct_msk <- round(100 * A$nsaid_link$n_pud_msk / pmax(A$nsaid_link$n_pud, 1), 1)
A$nsaid_link_all <- data.frame(n_ugi_msk = sum(mhpid %in% msk_pid))

## ---- PILLAR B: FKTP ---------------------------------------------------------
fktp <- mh[mh$src == "FKTP", ]
A$fktp_dx <- fktp |> group_by(grank) |> summarise(raw = n(), wt = pg_round(sum(w)), .groups = "drop") |> arrange(desc(wt)) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB)) |> as.data.frame()
A$fktp_year <- fktp |> group_by(yr) |> summarise(raw = n(), wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
ptc <- pt |> mutate(grpc = case_when(any_fktp & any_fkrtl ~ "FKTP + FKRTL", any_fktp & !any_fkrtl ~ "FKTP saja",
                                     !any_fktp & any_fkrtl ~ "FKRTL saja", TRUE ~ "Lainnya"))
A$coverage <- ptc |> count(grpc, wt = w, name = "wt") |> left_join(count(ptc, grpc, name = "raw"), by = "grpc") |>
  mutate(pct = round(100 * wt / sum(wt), 1)) |> arrange(desc(wt))

## ---- PILLAR C: FKRTL severity / length of stay / setting ----------------------
A$util_year <- mh |> group_by(yr, lvl) |> summarise(raw_visits = n(), wt_visits = pg_round(sum(w)), .groups = "drop") |>
  arrange(yr, lvl) |> mutate(level = recode(lvl, fktp = "FKTP (Primer)", fkrtl_out = "FKRTL Rawat Jalan", fkrtl_inp = "FKRTL Rawat Inap")) |> as.data.frame()
los_df <- mh[mh$lvl == "fkrtl_inp" & mh$ugi_strict & !is.na(mh$dis) & !is.na(mh$d), ]
los_df$los <- as.numeric(los_df$dis - los_df$d)
los_df <- los_df[los_df$los >= 0 & los_df$los <= 365, ]
A$los <- los_df |> group_by(grank) |> summarise(n_inp = n(), mean_los = pg_round(mean(los), 1), median_los = q_type7(los, 0.5),
  q1 = q_type7(los, 0.25), q3 = q_type7(los, 0.75), .groups = "drop") |> arrange(grank) |>
  mutate(grp = factor(glab(grank), levels = RANK_LAB)) |> as.data.frame()
los_df$kelas_rs <- with(los_df, ifelse(htype %in% c(1, 5, 9), "RS Kelas A", ifelse(htype %in% c(2, 6, 10), "RS Kelas B",
  ifelse(htype %in% c(3, 7, 11), "RS Kelas C", ifelse(htype %in% c(4, 8, 12), "RS Kelas D", ifelse(htype %in% 25, "Klinik", "RS Khusus/Lain"))))))
A$los_class <- los_df |> group_by(kelas_rs) |> summarise(n_inp = n(), mean_los = pg_round(mean(los), 1), median_los = q_type7(los, 0.5), .groups = "drop") |>
  arrange(desc(n_inp)) |> as.data.frame()
A$setting_split <- fkrtl |> mutate(setting = ifelse(lvl == "fkrtl_inp", "Rawat Inap (RITL)", "Rawat Jalan (RJTL)")) |>
  group_by(setting) |> summarise(raw = n(), wt = pg_round(sum(w)), .groups = "drop") |> arrange(desc(wt)) |> as.data.frame()
A$ownership <- fkrtl |> mutate(owner = ifelse(own %in% 9, "Swasta", ifelse(own %in% 1:8, "Publik", "Lainnya"))) |>
  group_by(owner) |> summarise(raw = n(), wt = pg_round(sum(w)), .groups = "drop") |> arrange(desc(wt)) |> as.data.frame()
A$emergency_year <- fkrtl |> group_by(yr) |> summarise(raw_igd = sum(poli %in% c(7, 14)), tot_fkrtl = n(),
  wt_igd = wsum_f(w, poli %in% c(7, 14)), .groups = "drop") |> mutate(pct_igd = round(100 * raw_igd / tot_fkrtl, 1)) |> as.data.frame()

## ---- PILLAR D: referral and connectivity ---------------------------------------
dr <- dysprtl
A$referral_rate_year <- dr |> mutate(yr = as.integer(round(year))) |> group_by(yr) |>
  summarise(pct_via_fktp = pg_round(100 * sum(!is.na(FKP02) & trimws(FKP02) != "") / n(), 1), .groups = "drop") |> as.data.frame()
A$referrer_type <- dr |> filter(!is.na(FKL28), FKL28 != 98) |> mutate(code = as.integer(round(FKL28))) |>
  group_by(code) |> summarise(raw = n(), .groups = "drop") |> arrange(desc(raw)) |>
  mutate(perujuk = recode(code, `1` = "Puskesmas", `2` = "Rumah Sakit", `3` = "Klinik Pratama", `4` = "Dokter Umum",
    `5` = "Klinik Utama", `6` = "Apotik", `7` = "Dokter Gigi", `8` = "Laboratorium", `9` = "Pemerintah", .default = "Lainnya"),
    pct = round(100 * raw / sum(raw), 1)) |> as.data.frame()
rg <- dr[!is.na(dr$FKL25) & dr$FKL25 != 98, ]
A$referral_geo <- data.frame(same_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 == rg$FKL26, na.rm = TRUE),
  cross_kab = sum(rg$FKL05 == rg$FKL25 & rg$FKL06 != rg$FKL26, na.rm = TRUE),
  cross_prov = sum(rg$FKL05 != rg$FKL25, na.rm = TRUE), tot = nrow(rg))

## ---- PILLAR E: member and facility geography ------------------------------------
mg <- readRDS(file.path(BASE, "data", "member_geo.rds"))
mg <- mg[mg$PSTV01 %in% mhpid & !is.na(mg$PSTV09) & !is.na(mg$PSTV13), ]
A$mf_geo <- data.frame(tot = nrow(mg), same_prov = pg_round(100 * sum(mg$PSTV09 == mg$PSTV13) / nrow(mg), 1),
                       same_kab = pg_round(100 * sum(mg$PSTV10 == mg$PSTV14, na.rm = TRUE) / nrow(mg), 1))
A$mf_geo_prov <- mg |> mutate(prov = as.integer(round(PSTV09))) |> group_by(prov) |>
  summarise(members = n(), pct_same_kab = pg_round(100 * sum(PSTV10 == PSTV14, na.rm = TRUE) / n(), 1), .groups = "drop") |>
  filter(members >= 50) |> as.data.frame()
# The published table was read without an ORDER BY (database row order); ties in the report's sort by
# pct_same_kab (provinces 14 and 51, both 86.6) were settled by that order, so it is kept explicitly.
MF_PROV_ORDER <- c(99, 74, 71, 82, 34, 51, 52, 53, 32, 63, 35, 15, 12, 72, 81, 61, 19, 36, 94, 31, 21, 14, 17, 33, 13, 76, 65, 18, 64, 16, 62, 75, 98, 91, 73, 11)
A$mf_geo_prov <- A$mf_geo_prov[order(match(A$mf_geo_prov$prov, MF_PROV_ORDER)), ]; rownames(A$mf_geo_prov) <- NULL

## ---- PILLAR F: outcome and mortality --------------------------------------------
A$mort_inhosp <- fkrtl |> filter(fkl14 %in% 3) |> group_by(yr) |> summarise(raw_deaths = n(), wt_deaths = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$mort_pstv18 <- pt |> filter(!is.na(dyear)) |> count(dyear, wt = w, name = "wt_deaths") |>
  left_join(count(filter(pt, !is.na(dyear)), dyear, name = "raw_deaths"), by = "dyear")
A$mort_overall <- list(n_pts = nrow(pt), deaths_pstv18 = sum(!is.na(pt$dyear)),
  deaths_pstv18_wt = round(sum(pt$w[!is.na(pt$dyear)])), crude_pct = round(100 * sum(!is.na(pt$dyear)) / nrow(pt), 2))
ci <- mh[mh$lvl == "fkrtl_inp" & mh$ugi_strict, ]
A$cfr_inp <- data.frame(n_inp = nrow(ci), n_death = sum(ci$fkl14 %in% 3), cfr_pct = pg_round(100 * sum(ci$fkl14 %in% 3) / nrow(ci), 2))

## ---- PILLAR G: comorbidity (FKL15A + SDX) -----------------------------------------
N_UGI <- nrow(pt); A$n_ugi_pts <- N_UGI
dg <- dysprtl[dysprtl$PSTV01 %in% mhpid, ]
dg$dx <- toupper(dg$FKL15A); dg$sdx <- toupper(dg$SDX)
cmd <- function(r) { hit <- rx(dg$dx, paste0("^", r)) | rx(dg$sdx, paste0("(^|[^A-Z])", r)); length(unique(dg$PSTV01[hit %in% TRUE])) }
A$comorbid <- data.frame(msk = cmd(MSK), ht = cmd("I1[0-5]"), dm = cmd("E1[0-4]"), ihd = cmd("I2[0-5]"),
                         anaemia = cmd("D5[0-9]"), liver = cmd("K7[0-7]"), ckd = cmd("N1[789]"), copd_asthma = cmd("J4[0-6]")) |>
  tidyr::pivot_longer(everything(), names_to = "key", values_to = "n_pts") |>
  mutate(komorbid = recode(key, msk = "Muskuloskeletal/Artritis (pendorong NSAID) (M)", ht = "Hipertensi (I10-15)",
    dm = "Diabetes (E10-14)", ihd = "Penyakit Jantung Iskemik (I20-25)", anaemia = "Anemia (D50-59)",
    liver = "Penyakit Hati Kronik (K70-77)", ckd = "Penyakit Ginjal Kronik (N17-19)", copd_asthma = "Asma/PPOK (J40-46)"),
    n_pts = as.numeric(n_pts), pct = round(100 * n_pts / N_UGI, 1)) |> arrange(desc(n_pts)) |> select(komorbid, n_pts, pct)
# Number of comorbidity groups per patient (musculoskeletal, hypertension, diabetes, ischaemic heart, anaemia).
# As in the published engine, the diagnosis columns are NOT upper-cased here, and a patient for whom any group
# is undecidable (all claims missing both FKL15A and SDX) has an unknown count that falls into "3+".
dd <- as.data.table(dg[, c("PSTV01", "FKL15A", "SDX")])
flag <- function(r) as.integer(rx(dd$FKL15A, paste0("^", r)) | rx(dd$SDX, paste0("(^|[^A-Z])", r)))
dd[, `:=`(f1 = flag(MSK), f2 = flag("I1[0-5]"), f3 = flag("E1[0-4]"), f4 = flag("I2[0-5]"), f5 = flag("D5[0-9]"))]
pm <- function(x) if (all(is.na(x))) NA_integer_ else max(x, na.rm = TRUE)
cc <- dd[, .(ncc = pm(f1) + pm(f2) + pm(f3) + pm(f4) + pm(f5)), by = PSTV01]
cc[, n_komorbid := ifelse(!is.na(ncc) & ncc == 0, "0", ifelse(!is.na(ncc) & ncc == 1, "1", ifelse(!is.na(ncc) & ncc == 2, "2", "3+")))]
A$comorbid_count <- as.data.frame(cc[, .(n_pts = .N), by = n_komorbid][order(n_komorbid)]) |>
  mutate(n_pts = as.numeric(n_pts), pct = round(100 * n_pts / sum(n_pts), 1))

## ---- PILLAR H: economics (FKL48 verified cost) --------------------------------------
fc <- fkrtl[!is.na(fkrtl$cost), ]
A$cost_year <- fc |> group_by(yr) |> summarise(n_claims = n(), total_bil_idr = pg_round(sum(cost * w) / 1e9, 1),
  mean_cost = pg_round(mean(cost)), median_cost = q_type7(cost, 0.5), .groups = "drop") |> as.data.frame()
A$cost_setting <- fc |> mutate(kategori = ifelse(is_true(ugib) & lvl == "fkrtl_inp", "Rawat inap perdarahan SCA (K92)",
    ifelse(is_true(pud) & lvl == "fkrtl_inp", "Rawat inap ulkus peptikum",
    ifelse(lvl == "fkrtl_inp", "Rawat inap dispepsia/gastritis", "Rawat jalan saluran cerna atas")))) |>
  group_by(kategori) |> summarise(n_claims = n(), total_bil_idr = pg_round(sum(cost * w) / 1e9, 2), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr)) |> as.data.frame()
A$cbg_top <- fc |> filter(!is.na(cbg), cbg != "") |> group_by(cbg) |>
  summarise(n_claims = n(), total_bil_idr = pg_round(sum(cost * w) / 1e9, 2), mean_cost = pg_round(mean(cost)), .groups = "drop") |>
  arrange(desc(total_bil_idr)) |> head(15) |> as.data.frame()
pc <- pt |> filter(!is.na(total_cost) & total_cost > 0) |> arrange(desc(total_cost)) |>
  mutate(wc = total_cost * w, cum = cumsum(wc) / sum(wc), cump = cumsum(w) / sum(w))
A$pareto <- data.frame(top_pct = c(1, 5, 10, 20),
  spend_share = sapply(c(.01, .05, .10, .20), function(p) round(100 * pc$cum[which(pc$cump >= p)[1]], 1)))
A$cost_total_bil <- round(sum(pt$total_cost * pt$w, na.rm = TRUE) / 1e9, 1)
A$inp_cost_total_bil <- round(sum(pt$inp_cost * pt$w, na.rm = TRUE) / 1e9, 1)

## ---- Table 1: sample characteristics (FKTP / FKRTL / Overall / General population) ---
gl <- function(chr, level, keep) genm |> filter(keep) |> transmute(chr = chr, level = level[keep], w, n)
G <- genm
gen <- bind_rows(
  G |> filter(sex %in% 1:2) |> transmute(chr = "Jenis Kelamin", level = ifelse(sex == 1, "Laki-laki", "Perempuan"), w, n),
  G |> filter(!is.na(age), age >= 0, age <= 110) |> transmute(chr = "Kelompok Usia", level = ifelse(age < 15, "0-14", ifelse(age < 30, "15-29",
         ifelse(age < 45, "30-44", ifelse(age < 60, "45-59", ">=60")))), w, n),
  G |> filter(seg %in% 1:5) |> transmute(chr = "Segmentasi (Membership)", level = c("Bukan Pekerja", "PBI APBN", "PBI APBD", "PBPU (Mandiri)", "PPU")[seg], w, n),
  G |> filter(kelas %in% 1:3) |> transmute(chr = "Kelas Rawat", level = c("Kelas I", "Kelas II", "Kelas III")[kelas], w, n),
  G |> filter(!is.na(prov)) |> transmute(chr = "Pulau", level = ifelse(prov >= 11 & prov <= 21, "Sumatera", ifelse(prov >= 31 & prov <= 36, "Jawa",
         ifelse(prov >= 51 & prov <= 53, "Bali-Nusra", ifelse(prov >= 61 & prov <= 65, "Kalimantan", ifelse(prov >= 71 & prov <= 76, "Sulawesi",
         ifelse(prov >= 81, "Maluku-Papua", NA_character_)))))), w, n)) |>
  filter(!is.na(level)) |> group_by(chr, level) |> summarise(sw = sum(w), n = sum(n), .groups = "drop") |>
  group_by(chr) |> mutate(pct = pg_round(100 * sw / sum(sw), 1)) |> ungroup() |> select(chr, level, pct, n) |> as.data.frame()
A$genpop_dist <- gen |> rename(char = chr)
gp_n <- data.frame(raw = sum(genm$n), wt = pg_round(sum(genm$w)))
pt$island <- coalesce(prov_lu$island[match(pt$prov, prov_lu$prov)], "Tidak diketahui")
wdist <- function(df, var, lab) {
  df |> filter(!is.na(.data[[var]]) & !.data[[var]] %in% c("Missing", "Tidak diketahui")) |>
    count(level = as.character(.data[[var]]), wt = w, name = "n") |>
    mutate(pct = round(100 * n / sum(n), 1), char = lab) |> select(char, level, pct) }
col_long <- function(df, with_grp) {
  out <- bind_rows(wdist(df, "sex_lab", "Jenis Kelamin"), wdist(df, "age_kat", "Kelompok Usia"),
    wdist(df, "seg_lab", "Segmentasi (Membership)"), wdist(df, "kelas_lab", "Kelas Rawat"),
    wdist(df, "island", "Pulau"))
  if (with_grp) out <- bind_rows(out, wdist(df, "grp", "Kelompok Diagnostik"))
  out }
char_order <- c("Jenis Kelamin", "Kelompok Usia", "Segmentasi (Membership)", "Kelas Rawat", "Pulau", "Kelompok Diagnostik")
o  <- col_long(pt, TRUE)                  |> rename(Overall = pct)
ff <- col_long(filter(pt, any_fktp), TRUE)  |> rename(FKTP = pct)
fr <- col_long(filter(pt, any_fkrtl), TRUE) |> rename(FKRTL = pct)
gp <- gen |> transmute(char = chr, level, GeneralPop = pct)
A$table1 <- ff |> full_join(fr, by = c("char", "level")) |> full_join(o, by = c("char", "level")) |>
  full_join(gp, by = c("char", "level")) |>
  mutate(char = factor(char, levels = char_order)) |> arrange(char, desc(Overall)) |>
  select(char, level, FKTP, FKRTL, Overall, GeneralPop)
A$table1_n <- data.frame(kolom = c("FKTP", "FKRTL", "Overall", "GeneralPop"),
  wt = c(round(sum(pt$w[pt$any_fktp])), round(sum(pt$w[pt$any_fkrtl])), round(sum(pt$w)), as.numeric(gp_n$wt)),
  raw = c(sum(pt$any_fktp), sum(pt$any_fkrtl), nrow(pt), as.numeric(gp_n$raw)))

## ---- Pillar I: equity and representation against the general population --------------
A$genpop_prov <- genm |> filter(!is.na(prov)) |> group_by(prov) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$genpop_seg  <- genm |> filter(seg %in% 1:5) |> group_by(seg) |> summarise(raw = sum(n), wt = pg_round(sum(w)), .groups = "drop") |> as.data.frame()
A$served_rate_prov <- A$geo_prov |> select(prov, prov_name, island, ugi_wt = wt_pts) |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(ugi_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
seg_lab_map <- c(`1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU")
ugi_seg <- pt |> filter(seg %in% 1:5) |> count(seg, wt = w, name = "ugi_wt")
A$ses_gradient <- ugi_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per1000 = round(ugi_wt / genpop_wt * 1000, 2)) |> arrange(desc(rate_per1000))
egd_seg <- pt |> filter(seg %in% 1:5, any_egd) |> count(seg, wt = w, name = "egd_wt")
A$ses_gradient_egd <- egd_seg |> left_join(A$genpop_seg |> select(seg, genpop_wt = wt), by = "seg") |>
  mutate(segmen = seg_lab_map[as.character(seg)],
         pbi = ifelse(seg %in% c(2, 3), "PBI (disubsidi)", "Non-PBI"),
         rate_per100k = round(egd_wt / genpop_wt * 1e5, 1)) |> arrange(desc(rate_per100k))
egd_prov <- pt |> filter(any_egd) |> count(prov, wt = w, name = "egd_wt")
A$egd_rate_prov <- egd_prov |> left_join(prov_lu, by = "prov") |>
  left_join(A$genpop_prov |> select(prov, genpop_wt = wt), by = "prov") |>
  filter(!is.na(genpop_wt) & genpop_wt > 0 & !is.na(prov_name)) |>
  mutate(rate_per100k = round(egd_wt / genpop_wt * 1e5, 1)) |> arrange(desc(rate_per100k))
A$repr_index <- A$table1 |> filter(!is.na(GeneralPop) & GeneralPop > 0) |>
  mutate(repr = round(Overall / GeneralPop, 2)) |> select(char, level, Overall, GeneralPop, repr)
A$served_rate_island <- A$served_rate_prov |> group_by(island) |>
  summarise(ugi_wt = sum(ugi_wt), genpop_wt = sum(genpop_wt), .groups = "drop") |>
  mutate(rate_per100k = round(ugi_wt / genpop_wt * 1e5, 0)) |> arrange(desc(rate_per100k))
# National served rate per 100,000 JKN members (DJSN membership denominators).
A$served_rate_year <- A$prev_year_total |>
  left_join(tibble::tibble(yr = 2015:2024,
    jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6), by = "yr") |>
  mutate(rate_per100k = round(wt_pts / jkn * 1e5, 1))
A$pt <- pt
message(sprintf("02_tables: %d objects", length(A)))

# Table of contents of A, for humans: analysis/outputs/BUNDLE_CONTENTS.md (rewritten on every run).
local({
  desc <- vapply(names(A), function(k) {
    x <- A[[k]]
    if (is.data.frame(x)) sprintf("| `%s` | %d x %d | %s |", k, nrow(x), ncol(x), paste(names(x), collapse = ", "))
    else sprintf("| `%s` | %s | %s |", k, class(x)[1], if (is.atomic(x) && length(x) <= 3) paste(format(x), collapse = ", ") else paste(length(x), "values"))
  }, character(1))
  dir.create(file.path(BASE, "outputs"), showWarnings = FALSE)
  writeLines(c("# Contents of A (built by 02_tables.R)", "", "The report reads each object as `A$<name>`.", "",
               "| object | rows x columns | columns |", "|---|---|---|", desc), file.path(BASE, "outputs", "BUNDLE_CONTENTS.md"))
})
