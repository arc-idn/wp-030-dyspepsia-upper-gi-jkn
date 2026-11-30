# Step 6. House look of the exhibits: the chart colours of the paper (the colours of the earlier editions, kept), the English labels of the data
# categories (EN_LAB: the labels of the earlier editions and of the companion workbook, applied to the tables A and pt), the display labels of the page
# (DISP: the same categories in the wording of the paper, used by dl() in the chunks that draw an exhibit), the chart theme with black x and y axes and no
# title (title, unit, limit and source of each exhibit are written in its caption), number formats, the table helper gtab() and the helper that keeps the
# numbers behind every exhibit for the companion workbook. Reads R/arc_style.R (through R/04_setup.R) and the list A of R/05_load.R; writes nothing by itself.

# ---- colours: the colours of the earlier editions; text that names a colour matches these values ---------------------------------
NAVY <- arc_palette("NCD-T-01", "lead"); BLUE <- arc_palette("NCD-T-01", "tint")   # centre colours from R/arc_style.R (non-communicable diseases: navy)
RED <- ARC_FIX[["rust"]]; AMBER <- ARC_FIX[["gold"]]
TEAL <- ARC_FIX[["teal"]]; GREY <- ARC_FIX[["grey"]]; GREEN <- ARC_FIX[["green"]]; PURPLE <- ARC_FIX[["purple"]]; ORANGE <- ARC_FIX[["orange"]]
COLS7 <- c(NAVY, BLUE, TEAL, AMBER, RED, PURPLE, GREY)

# ---- labels of the earlier editions and of the companion workbook (the data keep these category names) -------------------------------
EN_LAB <- c(
  "Dispepsia Fungsional (K30)"="Functional Dyspepsia (K30)",
  "Gastritis & Duodenitis (K29)"="Gastritis & Duodenitis (K29)",
  "GERD (K21)"="GERD (K21)",
  "Ulkus Peptikum (K25-28)"="Peptic Ulcer Disease (K25-28)",
  "Perdarahan Saluran Cerna Atas (K92)"="Upper GI Bleed (K92)",
  "Lain Saluran Cerna Atas (K31)"="Other Upper-GI (K31)",
  "Muskuloskeletal/Artritis (pendorong NSAID) (M)"="Musculoskeletal/Arthritis (NSAID driver) (M)",
  "Hipertensi (I10-15)"="Hypertension (I10-15)","Diabetes (E10-14)"="Diabetes (E10-14)",
  "Penyakit Jantung Iskemik (I20-25)"="Ischaemic Heart Disease (I20-25)",
  "Anemia (D50-59)"="Anaemia (D50-59)","Penyakit Hati Kronik (K70-77)"="Chronic Liver Disease (K70-77)",
  "Penyakit Ginjal Kronik (N17-19)"="Chronic Kidney Disease (N17-19)","Asma/PPOK (J40-46)"="Asthma/COPD (J40-46)",
  "Rawat inap perdarahan SCA (K92)"="Inpatient upper-GI bleed (K92)",
  "Rawat inap ulkus peptikum"="Inpatient peptic ulcer",
  "Rawat inap dispepsia/gastritis"="Inpatient dyspepsia/gastritis",
  "Rawat jalan saluran cerna atas"="Upper-GI outpatient",
  "FKTP saja"="FKTP only","FKRTL saja"="FKRTL only","FKTP + FKRTL"="FKTP + FKRTL","Lainnya"="Other",
  "FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient",
  "Rawat Jalan (RJTL)"="Outpatient (RJTL)","Rawat Inap (RITL)"="Inpatient (RITL)",
  "Publik"="Public","Swasta"="Private",
  "Rumah Sakit"="Hospital","Puskesmas"="Community Health Centre (Puskesmas)","Klinik Pratama"="Primary Clinic",
  "Dokter Umum"="General Practitioner","Klinik Utama"="Main Clinic","Apotik"="Pharmacy","Pemerintah"="Government",
  "Laboratorium"="Laboratory","Dokter Gigi"="Dentist",
  "PBI (disubsidi)"="PBI (subsidised)","PBPU (Mandiri)"="PBPU (Self-paying)","Bukan Pekerja"="Non-worker",
  "PBI APBN"="PBI APBN","PBI APBD"="PBI APBD","PPU"="PPU",
  "Laki-laki"="Male","Perempuan"="Female",
  "Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III",
  "RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C",
  "RS Kelas D"="Hospital Class D","Klinik"="Clinic","RS Khusus/Lain"="Special/Other Hospital",
  "Jawa"="Java","Sumatera"="Sumatra","Bali-Nusra"="Bali-Nusra","Kalimantan"="Kalimantan",
  "Sulawesi"="Sulawesi","Maluku-Papua"="Maluku-Papua","Tidak diketahui"="Unknown",
  "Jenis Kelamin"="Sex","Kelompok Usia"="Age Group","Segmentasi (Membership)"="Membership Segment",
  "Kelas Rawat"="Ward Class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic Group"
)
EN_LAB_COLS <- c("grp","level","grpc","setting","owner","kategori","pbi","segmen","seg_lab",
                 "komorbid","perujuk","island","sex_lab","kelas_lab","char","kelas_rs")
.relab <- function(x){
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(EN_LAB)
    if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }; x
  } else if (is.character(x)) { hit <- !is.na(x) & x %in% names(EN_LAB)
    if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]]); x
  } else x }
.relab_df <- function(d){ if (is.data.frame(d)) for (cn in intersect(names(d), EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]]); d }

A <- lapply(A, .relab_df)
pt <- A$pt

# ---- display labels of the page (the wording of the paper; the workbook keeps the labels above) --------------------------------------
DISP <- c(
  "Functional Dyspepsia (K30)" = "Functional dyspepsia (K30)", "Gastritis & Duodenitis (K29)" = "Gastritis and duodenitis (K29)",
  "GERD (K21)" = "Reflux disease (K21)", "Peptic Ulcer Disease (K25-28)" = "Peptic ulcer disease (K25-K28)",
  "Upper GI Bleed (K92)" = "Upper gastrointestinal bleeding (K92)", "Other Upper-GI (K31)" = "Other stomach and duodenum disorders (K31)",
  "Musculoskeletal/Arthritis (NSAID driver) (M)" = "Musculoskeletal disease or arthritis (M)", "Hypertension (I10-15)" = "Hypertension (I10-I15)",
  "Diabetes (E10-14)" = "Diabetes (E10-E14)", "Ischaemic Heart Disease (I20-25)" = "Ischaemic heart disease (I20-I25)", "Anaemia (D50-59)" = "Anaemia (D50-D59)",
  "Chronic Liver Disease (K70-77)" = "Chronic liver disease (K70-K77)", "Chronic Kidney Disease (N17-19)" = "Chronic kidney disease (N17-N19)", "Asthma/COPD (J40-46)" = "Asthma or chronic obstructive pulmonary disease (J40-J46)",
  "Inpatient upper-GI bleed (K92)" = "Inpatient upper gastrointestinal bleeding (K92)", "Inpatient peptic ulcer" = "Inpatient peptic ulcer disease",
  "Inpatient dyspepsia/gastritis" = "Inpatient dyspepsia or gastritis", "Upper-GI outpatient" = "Hospital outpatient care for upper gastrointestinal disease",
  "FKTP only" = "Primary care only", "FKRTL only" = "Hospital only", "FKTP + FKRTL" = "Primary care and hospital",
  "FKTP (Primary)" = "Primary care", "FKRTL Outpatient" = "Hospital outpatient", "FKRTL Inpatient" = "Hospital inpatient",
  "Outpatient (RJTL)" = "Hospital outpatient", "Inpatient (RITL)" = "Hospital inpatient",
  "Community Health Centre (Puskesmas)" = "Health centre (Puskesmas)", "Primary Clinic" = "Primary clinic", "General Practitioner" = "General practitioner",
  "Main Clinic" = "Main clinic", "Pharmacy" = "Pharmacy", "Government" = "Government facility", "Laboratory" = "Laboratory", "Dentist" = "Dentist",
  "Hospital" = "Hospital",
  "PBI (subsidised)" = "Subsidised (PBI)", "PBI (Subsidised)" = "Subsidised (PBI)", "PBPU (Self-paying)" = "Informal self-paying (PBPU)", "Non-worker" = "Non-worker (BP)",
  "PPU" = "Formal-sector employee (PPU)", "PBI APBN" = "PBI central-subsidised", "PBI APBD" = "PBI regional-subsidised",
  "Class I" = "Ward class I", "Class II" = "Ward class II", "Class III" = "Ward class III",
  "Hospital Class A" = "Hospital class A", "Hospital Class B" = "Hospital class B", "Hospital Class C" = "Hospital class C", "Hospital Class D" = "Hospital class D",
  "Special/Other Hospital" = "Special or other hospital",
  "Bali-Nusra" = "Bali and Nusa Tenggara", "Maluku-Papua" = "Maluku and Papua",
  "Sex" = "Sex", "Age Group" = "Age group", "Membership Segment" = "Membership segment", "Ward Class" = "Ward class", "Island" = "Island", "Diagnostic Group" = "Diagnostic group")
# dl(): display label; keeps a label that has no entry in DISP and replaces any en or em dash by a hyphen
dl <- function(x, map = DISP) {
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(map); lv[hit] <- unname(map[lv[hit]]); lv <- gsub("[\u2013\u2014]", "-", lv); levels(x) <- lv; return(x) }
  x <- as.character(x); hit <- !is.na(x) & x %in% names(map); x[hit] <- unname(map[x[hit]]); gsub("[\u2013\u2014]", "-", x)
}

# ---- a chart has no title, subtitle or source line of its own and a table has no header or source note of its own: the caption in the text carries all ----
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)

th <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
fmt <- function(x) formatC(round(x), format = "d", big.mark = ",")
yrx <- function() scale_x_continuous(breaks = 2015:2024, labels = function(x) paste0("'", substr(x, 3, 4)))

# ---- companion tables: addXL keeps the numbers behind an exhibit for the workbook (the sheet names of the earlier editions) -------
XL <- list()
addXL <- function(name, df) { XL[[name]] <<- as.data.frame(df); invisible(df) }

# gtab(): the table of the paper. `df` is the table as the analysis made it (it goes to the workbook under `name`); `labels` renames columns
# (c(column = "Label")); columns in `dec1` and `dec2` show one and two decimals, every other numeric column shows whole numbers with a thousands separator.
gtab <- function(df, name = NULL, labels = NULL, dec1 = character(), dec2 = character(), group = NULL, raw = NULL) {
  if (!is.null(name)) addXL(name, if (is.null(raw)) df else raw)
  d <- as.data.frame(df)
  num <- names(d)[vapply(d, is.numeric, logical(1))]
  g <- if (is.null(group)) gt::gt(d) else gt::gt(d, groupname_col = group)
  d0 <- setdiff(num, c(dec1, dec2))
  if (length(d0)) g <- g |> gt::fmt_number(columns = tidyselect::all_of(d0), decimals = 0, use_seps = TRUE)
  if (length(dec1)) g <- g |> gt::fmt_number(columns = tidyselect::all_of(dec1), decimals = 1, use_seps = TRUE)
  if (length(dec2)) g <- g |> gt::fmt_number(columns = tidyselect::all_of(dec2), decimals = 2, use_seps = TRUE)
  if (!is.null(labels)) g <- g |> gt::cols_label(.list = as.list(labels))
  g |> gt::sub_missing(columns = tidyselect::everything(), missing_text = "-") |> gfmt()
}

# Members of the national scheme in each year (millions), the totals used by the earlier editions to turn weighted patients into a rate per 100,000
# members; the source file of these totals is not in the folder.
denom <- tibble::tibble(yr = 2015:2024,
  jkn = c(156.79, 171.94, 187.98, 208.05, 224.15, 222.46, 235.72, 248.77, 267.31, 277.86) * 1e6)
jkn24 <- denom$jkn[denom$yr == 2024]
per100k <- function(wt, yr) { d <- denom$jkn[match(yr, denom$yr)]; round(wt / d * 1e5, 0) }
