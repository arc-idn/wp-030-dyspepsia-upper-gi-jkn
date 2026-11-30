## ============================================================================
## NCD-T-01  STEP 1: CLEANING (analysis/data/ -> visits `mh` and patients `pt`)
##
## Reads only files in analysis/data/ (made once by 00_extract.R) and builds:
##   mh         one row per upper-GI visit: every FKRTL claim that meets the case
##              definition plus every FKTP claim with an upper-GI diagnosis
##   pt         one row per patient (all their visits summarised)
##   dysprtl    diagnosis / referral columns of ALL FKRTL claims of the case patients
##   mhpid      the patients in `mh`
##   alarm      alarm-feature flags per case patient (anaemia, dysphagia, weight loss)
##
## Sourced by the report (report_dyspepsia_upper_gi.qmd) inside local(); can also be run on its own:
## source("R/01_clean.R") with analysis/ as the working directory.
##
## Every decision that shapes the numbers is in section 1 and is written out in
## words next to the code. Change it there, render again, and every table follows.
## Database NULL semantics are kept on purpose (NA stays NA in the flags), because the
## published numbers were made that way: see "Notes for the PI" in README.md.
## ============================================================================
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(data.table) })
DATA <- if (dir.exists("data")) "data" else "analysis/data"

## ---- 1. DECISIONS -------------------------------------------------------------
YEARS <- 2015:2024

# Case definition. A person is an upper-GI patient when ANY FKRTL claim (2015-2024) carries
# K21 (GERD), K25-K29 (peptic ulcer disease, gastritis), K30 (functional dyspepsia), K31 (other
# stomach/duodenum) or K92 (upper GI bleed) in the admission diagnosis FKL15A, FKL16, FKL17A or
# FKL18 (first three characters), or anywhere in the secondary diagnoses SDX.
# FKL15A is empty in 2015-2016: the admission diagnosis of those years is in FKL16, which is read here.
# FKTP visits count when the primary-care diagnosis FKP15 starts with the same codes.
UGI_RX    <- "^K(2[15-9]|3[01]|92)"
UGI_SDXRX <- "K(2[15-9]|3[01]|92)"

# Diagnostic groups (rank 1 = highest priority when a patient has several). Code from the claim:
# K30 = 1, K29 = 2, K21 = 3, K25-K28 = 4, K92 = 5, K31 = 6, anything else = 9 (shown as "Lain").
RANK_LAB <- c("Dispepsia Fungsional (K30)", "Gastritis & Duodenitis (K29)", "GERD (K21)",
              "Ulkus Peptikum (K25-28)", "Perdarahan Saluran Cerna Atas (K92)", "Lain Saluran Cerna Atas (K31)")
glab <- function(r) ifelse(!is.na(r) & r >= 1 & r <= 6, RANK_LAB[r], "Lain Saluran Cerna Atas (K31)")

# Upper-GI endoscopy (EGD) is read from the INA-CBG package text FKL19A (not from a diagnosis);
# urinary-tract endoscopy (cystoscopy) is not matched. The text exists from 2017 only.
EGD_RX1 <- "ENDOSKOPI.*(GASTROINTESTINAL ATAS|CERNA ATAS|ESOFAG|LAMBUNG|DUODEN)"
EGD_RX2 <- "DUODENUM, ESOFAGUS & LAMBUNG"
EGD_RX3 <- "GASTROSKOP|ESOFAGOSKOP"
# Severe / complicated subcodes: bleed K92, peptic ulcer K25-K28, perforation (.1 .2 .5 .6), haemorrhage (.0 .2 .4 .6).
# ACSC (admission that good primary care may prevent): inpatient (FKL10 = 2), admission diagnosis K29, K30 or K21, and not a bleed or ulcer.
# Chronic (acid-suppression proxy): active in two or more distinct years.

prov_lu <- tibble::tribble(~prov, ~prov_name, ~island,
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

## ---- 2. HELPERS: database (SQL) semantics in R -----------------------------------
# A missing diagnosis is NA, not FALSE: rx() returns NA for NA input, and R's | & ! follow the same
# three-valued logic as SQL (NA | TRUE = TRUE, NA | FALSE = NA, !NA = NA). Consumers use `%in% TRUE`.
rx   <- function(x, pat) ifelse(is.na(x), NA, grepl(pat, x, perl = TRUE, useBytes = TRUE))
si   <- function(x) as.integer(round(x))                 # SQL cast double -> int rounds to nearest
pgtrim <- function(x) gsub("^ +| +$", "", x)             # SQL trim() removes spaces only
nc <- function(x) { s <- toupper(substr(pgtrim(x), 1, 3)); ifelse(!is.na(s) & grepl(UGI_RX, s, perl = TRUE, useBytes = TRUE), s, NA_character_) }
# The code of a claim that has an upper-GI code only in the secondary diagnoses SDX: the first matching code WITH its
# letter K (e.g. "K30"), so the claim ranks as K30, K29, K21, ulcer, bleed or K31 like any other.
# Edition 3 correction (PI, 10 Oct "koreksi faktual masuk"): the published engine's SQL substring(x from 'K(..)')
# returned only the digits ("30"), which never matched K30 or K29, so those patients fell into "Other" (rank 9).
sdx_sub <- function(s) ifelse(!is.na(s) & grepl(UGI_SDXRX, s, perl = TRUE, useBytes = TRUE),
                              sub(paste0("(?s)^.*?(K(2[15-9]|3[01]|92)).*$"), "\\1", s, perl = TRUE, useBytes = TRUE), NA_character_)
pgmax <- function(x) { r <- suppressWarnings(max(x, na.rm = TRUE)); if (is.infinite(r)) NA else r }
fix_inf <- function(x) { x[is.infinite(x)] <- NA; x }
grank <- function(code) ifelse(is.na(code), 9L, ifelse(code == "K30", 1L, ifelse(code == "K29", 2L, ifelse(code == "K21", 3L,
         ifelse(grepl("^K2[5-8]", code), 4L, ifelse(code == "K92", 5L, ifelse(code == "K31", 6L, 9L)))))))

## ---- 3. FKRTL: claims that meet the case definition ------------------------------
cl <- as.data.table(readRDS(file.path(DATA, "fkrtl_ugi_claims.rds")))
cl[, `:=`(dx15 = toupper(FKL15A), dx16 = toupper(FKL16), dx17 = toupper(FKL17A), dx18 = toupper(FKL18), sdx = toupper(SDX))]
SDX_ANCH <- paste0("(^|[^A-Z])", UGI_SDXRX)
cl[, ugi_dx := rx(dx15, UGI_RX) | rx(dx16, UGI_RX) | rx(dx17, UGI_RX) | rx(dx18, UGI_RX) | rx(sdx, SDX_ANCH)]
cl <- cl[ugi_dx %in% TRUE & year %in% YEARS]
case_pids <- unique(cl$PSTV01)

# Visit flags. Each is a three-valued logical (NA = could not be decided from the diagnosis columns).
# The code of a claim is the first upper-GI code in the order FKL15A, FKL17A, FKL16, FKL18, secondary diagnoses (the order of the published engine). The
# option arc.code_order = "canonical" (default "published", used by every number of the paper) reads FKL15A, FKL16, FKL17A, FKL18 instead; R/05_load.R runs
# it once so that Appendix A.1 can size the choice.
if (identical(getOption("arc.code_order", "published"), "canonical")) {
  cl[, code := fcoalesce(nc(FKL15A), nc(FKL16), nc(FKL17A), nc(FKL18), sdx_sub(sdx))]
} else {
  cl[, code := fcoalesce(nc(FKL15A), nc(FKL17A), nc(FKL16), nc(FKL18), sdx_sub(sdx))]
}
cl[, cbg := toupper(pgtrim(FKL19A))]
cl[, egd := rx(toupper(FKL19A), EGD_RX1) | rx(toupper(FKL19A), EGD_RX2) | rx(toupper(FKL19A), EGD_RX3)]
cl[, ugib := rx(dx15, "^K92") | rx(dx16, "^K92") | rx(dx17, "^K92") | rx(dx18, "^K92") | rx(sdx, "(^|[^A-Z])K92")]
cl[, pud  := rx(dx15, "^K2[5-8]") | rx(dx16, "^K2[5-8]") | rx(dx17, "^K2[5-8]") | rx(dx18, "^K2[5-8]") | rx(sdx, "(^|[^A-Z])K2[5-8]")]
cl[, perf := rx(dx16, "^K2[5-8][1256]") | rx(dx18, "^K2[5-8][1256]") | rx(sdx, "K2[5-8][1256]")]
cl[, haem := rx(dx16, "^K2[5-8][0246]") | rx(dx18, "^K2[5-8][0246]") | rx(sdx, "K2[5-8][0246]")]
core <- rx(cl$dx15, "^K(2[19]|30)") | rx(cl$dx16, "^K(2[19]|30)")
cl[, acsc := (FKL10 == 2) & core & !(ugib | pud)]
# Check for the ACSC series of 2015-2016 (edition 3): FKL17A is empty in those years, so ugib and pud stay NA (unknown) unless a bleed or ulcer
# code is found, and acsc stays NA. acsc_alt treats an unknown flag as "no"; acsc_probe is reported in the report, no published number uses it.
cl[, acsc_alt := (FKL10 == 2) & (core %in% TRUE) & !((ugib %in% TRUE) | (pud %in% TRUE))]
acsc_probe <- cl[FKL10 == 2, .(inpatient = .N, acsc_published = sum(acsc %in% TRUE), acsc_if_unknown_is_no = sum(acsc_alt),
                               fkl17a_null = sum(is.na(FKL17A))), by = .(yr = as.integer(year))][order(yr)]
# The option arc.acsc_unknown_as_no = TRUE (default FALSE, used by every number of the paper) makes the ACSC flag follow acsc_alt; R/05_load.R runs it once so
# that Appendix A.1 can size the choice.
if (isTRUE(getOption("arc.acsc_unknown_as_no", FALSE))) cl[, acsc := acsc_alt]
mh_rkrtl <- cl[, .(pid = PSTV01, w = PSTV15, sex = si(PSTV05), birth = PSTV03, seg = si(PSTV08), kelas = si(PSTV07),
                   prov = si(PSTV09), kab = si(PSTV10), dyear = si(PSTV18), yr = si(year), src = "FKRTL",
                   lvl = ifelse(FKL10 %in% 2, "fkrtl_inp", "fkrtl_out"), d = FKL03, dis = FKL04,
                   cost = ifelse(FKL48 > 0, FKL48, NA_real_), fkl14 = si(FKL14), own = si(FKL07), htype = si(FKL09),
                   poli = si(FKL11), cbg, code, ugi_strict = TRUE, egd, ugib, pud, perf, haem, acsc)]

## ---- 4. FKTP: primary-care visits with an upper-GI diagnosis -----------------------
fk <- as.data.table(readRDS(file.path(DATA, "fktp_ugi_claims.rds")))
fk[, code := toupper(substr(pgtrim(FKP15), 1, 3))]
fk <- fk[grepl(UGI_RX, code, perl = TRUE) & as.integer(format(date_kap, "%Y")) %in% YEARS]
mh_fktp <- fk[, .(pid = PSTV01, w = PSTV15, sex = si(PSTV05), birth = PSTV03, seg = si(PSTV08), kelas = si(PSTV07),
                  prov = si(PSTV09), kab = si(PSTV10), dyear = NA_integer_, yr = as.integer(format(date_kap, "%Y")),
                  src = "FKTP", lvl = "fktp", d = date_kap, dis = date_kap, cost = NA_real_, fkl14 = NA_integer_,
                  own = NA_integer_, htype = NA_integer_, poli = NA_integer_, cbg = NA_character_, code,
                  ugi_strict = TRUE, egd = FALSE, ugib = FALSE, pud = FALSE, perf = FALSE, haem = FALSE, acsc = FALSE)]
mh <- rbind(mh_rkrtl, mh_fktp)
mh[, grank := grank(code)]
rm(cl, fk, mh_rkrtl, mh_fktp); invisible(gc())
mhpid <- unique(mh$pid)

## ---- 5. FKRTL claims of the case patients (comorbidity, alarm features, referral) -----
dysprtl <- as.data.table(readRDS(file.path(DATA, "fkrtl_cohort_dx.rds")))
dysprtl <- dysprtl[PSTV01 %in% case_pids & year %in% YEARS]

# Alarm features per patient: anaemia D50/D52, dysphagia R13, weight loss R63.4 on any claim.
dysprtl[, `:=`(a_an = rx(toupper(FKL15A), "^D5[02]") | rx(toupper(FKL16), "^D5[02]") | rx(toupper(SDX), "(^|[^A-Z])D5[02]"),
               a_dy = rx(toupper(FKL15A), "^R13")    | rx(toupper(FKL16), "^R13")    | rx(toupper(SDX), "(^|[^A-Z])R13"),
               a_wt = rx(toupper(FKL15A), "^R634")   | rx(toupper(FKL16), "^R634")   | rx(toupper(SDX), "(^|[^A-Z])R634"))]
alarm <- dysprtl[, .(anaemia = any(a_an %in% TRUE), dysphagia = any(a_dy %in% TRUE), wtloss = any(a_wt %in% TRUE)), by = .(pid = PSTV01)]
dysprtl[, c("a_an", "a_dy", "a_wt") := NULL]

## ---- 6. PATIENT BACKBONE: one row per patient --------------------------------------
mh[, `:=`(birth_n = as.numeric(birth), is_fktp = as.integer(lvl == "fktp"), is_rj = as.integer(lvl == "fkrtl_out"),
          is_ri = as.integer(lvl == "fkrtl_inp"), f_egd = as.integer(egd %in% TRUE), f_ugib = as.integer(ugib %in% TRUE),
          f_pud = as.integer(pud %in% TRUE), f_perf = as.integer(perf %in% TRUE), f_haem = as.integer(haem %in% TRUE),
          f_acsc = as.integer(acsc %in% TRUE), cost_n = as.integer(!is.na(cost)),
          cost0 = fifelse(is.na(cost), 0, cost), cost_inp0 = fifelse(is.na(cost) | lvl != "fkrtl_inp", 0, cost),
          cost_inp_n = as.integer(!is.na(cost) & lvl == "fkrtl_inp"))]
ptd <- mh[, .(w = max(w, na.rm = TRUE), sex = max(sex, na.rm = TRUE), birth_n = min(birth_n, na.rm = TRUE), seg = max(seg, na.rm = TRUE),
              kelas = max(kelas, na.rm = TRUE), prov = max(prov, na.rm = TRUE), kab = max(kab, na.rm = TRUE), dyear = max(dyear, na.rm = TRUE),
              first_yr = min(yr), last_yr = max(yr), n_fktp = sum(is_fktp), n_rjtl = sum(is_rj), n_ritl = sum(is_ri),
              any_egd = max(f_egd), any_ugib = max(f_ugib), any_pud = max(f_pud), any_perf = max(f_perf), any_haem = max(f_haem),
              any_acsc = max(f_acsc), any_inp_flag = max(is_ri), cost_sum = sum(cost0), cost_k = sum(cost_n),
              inp_sum = sum(cost_inp0), inp_k = sum(cost_inp_n), primary_rank = min(grank)), by = pid]
nyr <- unique(mh[, .(pid, yr)])[, .(n_years_active = .N), by = pid]
ptd <- merge(ptd, nyr, by = "pid", sort = FALSE)
for (v in c("w", "sex", "birth_n", "seg", "kelas", "prov", "kab", "dyear")) ptd[[v]] <- fix_inf(as.numeric(ptd[[v]]))
pt <- as_tibble(ptd) |> transmute(pid, w, sex = as.integer(sex), birth = as.Date(birth_n, origin = "1970-01-01"), seg = as.integer(seg),
  kelas = as.integer(kelas), prov = as.integer(prov), kab = as.integer(kab), dyear = as.integer(dyear), first_yr, last_yr,
  n_fktp, n_rjtl, n_ritl, n_years_active,
  any_egd = any_egd > 0, any_ugib = any_ugib > 0, any_pud = any_pud > 0, any_perf = any_perf > 0, any_haem = any_haem > 0,
  any_acsc = any_acsc > 0, any_inp_flag = any_inp_flag > 0,
  total_cost = ifelse(cost_k > 0, cost_sum, NA_real_), inp_cost = ifelse(inp_k > 0, inp_sum, NA_real_), primary_rank)
mh[, c("birth_n", "is_fktp", "is_rj", "is_ri", "f_egd", "f_ugib", "f_pud", "f_perf", "f_haem", "f_acsc", "cost_n", "cost0", "cost_inp0", "cost_inp_n") := NULL]

pt <- pt |> mutate(grp = factor(glab(primary_rank), levels = RANK_LAB),
  age = first_yr - as.integer(format(birth, "%Y")), age = ifelse(age < 0 | age > 110, NA, age),
  age_kat = cut(age, c(-Inf, 14, 29, 44, 59, Inf), labels = c("0-14", "15-29", "30-44", "45-59", ">=60")),
  alarm_age = ifelse(!is.na(age) & age >= 55, TRUE, FALSE),
  sex_lab = recode(sex, `1` = "Laki-laki", `2` = "Perempuan", .default = "Tidak diketahui"),
  seg_lab = recode(seg, `1` = "Bukan Pekerja", `2` = "PBI APBN", `3` = "PBI APBD", `4` = "PBPU (Mandiri)", `5` = "PPU", .default = "Missing"),
  pbi = case_when(seg %in% c(2, 3) ~ "PBI (Disubsidi)", seg %in% c(1, 4, 5) ~ "Non-PBI", TRUE ~ "Missing"),
  kelas_lab = recode(kelas, `1` = "Kelas I", `2` = "Kelas II", `3` = "Kelas III", .default = "Missing"),
  chronic = n_years_active >= 2,
  visits_total = coalesce(n_fktp, 0L) + coalesce(n_rjtl, 0L) + coalesce(n_ritl, 0L),
  any_inp = n_ritl > 0, any_fktp = n_fktp > 0, any_fkrtl = (n_rjtl + n_ritl) > 0)
pt <- pt |> left_join(as_tibble(alarm), by = "pid") |>
  mutate(across(c(anaemia, dysphagia, wtloss), ~ coalesce(.x, FALSE)),
         alarm = any_ugib | any_pud | anaemia | dysphagia | wtloss | alarm_age)
mh <- as_tibble(mh)
dysprtl <- as_tibble(dysprtl)

## ---- 7. GENERAL POPULATION (one record per member, latest year) -----------------------
genm <- readRDS(file.path(DATA, "pop_latest.rds"))      # seg x prov x sex x kelas x birth_year, n people, summed weight w
genm$age <- 2024L - genm$birth_year                      # age in 2024 (NA when no birth date)
