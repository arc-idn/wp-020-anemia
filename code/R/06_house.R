# Step 6. House look of the exhibits: the chart colours of the paper (the colours of the earlier editions, kept), the English display labels of the data
# categories, the chart theme with black x and y axes and no title (title, unit, limit and source of each exhibit are written in its caption), number
# formats and the helper that writes the numbers behind every exhibit. Reads R/arc_style.R (through R/04_setup.R); writes nothing by itself.

# ---- colours: the colours of the earlier editions; text that names a colour matches these values -------------------------------
NAVY<-"#1E3A5F"; BLUE<-"#7FA8C9"; RED<-"#8f3b17"; AMBER<-"#C9A04F"
TEAL<-"#3d7f86"; GREY<-"#6b7280"; GREEN<-"#5b8a5a"; PURPLE<-"#6b5b95"; ORANGE<-"#c06a3d"
COLS6 <- c(NAVY,BLUE,TEAL,AMBER,RED,PURPLE)
GRP_COLS <- c("Anemia Defisiensi Besi (D50)"=RED,"Anemia Gizi/Tak Spesifik (D64)"=NAVY,"Lainnya"=GREY)
LVL_COLS <- c("FKTP (Primer)"=TEAL,"FKRTL Rawat Jalan"=BLUE,"FKRTL Rawat Inap"=NAVY)
SEX_COLS <- c("Laki-laki"=BLUE,"Perempuan"=RED)

# ---- English display labels of the data categories (the data keep the original category names; only the display changes) ---------
GRP_LAB <- c("Anemia Defisiensi Besi (D50)"="Iron-deficiency anaemia (D50)","Anemia Gizi/Tak Spesifik (D64)"="Nutritional / unspecified anaemia (D64)","Lainnya"="Other")
LVL_LAB <- c("FKTP (Primer)"="Primary care (FKTP)","FKRTL Rawat Jalan"="Hospital outpatient","FKRTL Rawat Inap"="Hospital inpatient")
SEX_LAB <- c("Laki-laki"="Male","Perempuan"="Female")
CHAR_LAB <- c("Jenis Kelamin"="Sex","Kelompok Usia"="Age group","Segmentasi (Membership)"="Membership segment",
  "Kelas Rawat"="Ward class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic group")
WARD_LAB <- c("Kelas III"="Ward class III","Kelas I"="Ward class I","Kelas II"="Ward class II")
SEG_LAB1 <- c("PBI APBN"="PBI central-subsidised","PBPU (Mandiri)"="Informal self-paying (PBPU)",
  "PPU"="Formal-sector employee (PPU)","PBI APBD"="PBI regional-subsidised","Bukan Pekerja"="Non-worker (BP)")
AGE_LAB <- c("Balita (<5)"="Under 5","Anak 5-11"="Children 5-11","Remaja 12-18"="Adolescents 12-18","WUS/Dewasa 19-49"="Adults 19-49","50-59"="50-59",">=60"="60 and over")
AGE_LAB_T1 <- AGE_LAB
REFERRER_LAB <- c("Rumah Sakit"="Hospital","Puskesmas"="Puskesmas","Klinik Pratama"="Primary clinic",
  "Dokter Umum"="General practitioner","Klinik Utama"="Main clinic","Apotik"="Pharmacy",
  "Lainnya"="Other","Pemerintah"="Government","Laboratorium"="Laboratory","Dokter Gigi"="Dentist")
COMORBID_LAB <- c("Gangguan Saluran Cerna/perdarahan (K20-92)"="Gastrointestinal disorder or bleeding (K20-92)",
  "Diabetes (E10-14)"="Diabetes (E10-14)", "Kehamilan/Persalinan (O)"="Pregnancy or delivery (O)",
  "Penyakit Ginjal Kronik (N17-19)"="Chronic kidney disease (N17-19)", "Gagal Jantung (I50)"="Heart failure (I50)",
  "Kanker (C00-97)"="Cancer (C00-97)", "Tuberkulosis (A15-19)"="Tuberculosis (A15-19)",
  "Gangguan Menstruasi/Ginekologi (N92-95)"="Menstrual or gynaecological disorder (N92-95)",
  "Penyakit Autoimun/Reumatik (M05-06)"="Autoimmune or rheumatic disease (M05-06)")
SET_LAB <- c("Rawat Jalan"="Outpatient","Rawat Inap"="Inpatient","Rawat jalan"="Outpatient","Rawat inap"="Inpatient",
  "Rawat Inap (RITL)"="Inpatient","Rawat Jalan (RJTL)"="Outpatient")
OWN_LAB <- c("Pemerintah"="Government","Publik"="Public","Swasta"="Private","TNI/Polri"="Military/Police","BUMN"="State-owned enterprise","Lainnya"="Other")
PATH_LAB <- c("FKTP saja"="Primary care only","FKRTL saja"="Hospital only","FKTP + FKRTL"="Primary care and hospital","FKTP & FKRTL"="Primary care and hospital",
  "FKTP dan FKRTL"="Primary care and hospital","Keduanya"="Both")
COST_LAB <- c("Rawat inap anemia"="Inpatient anaemia claims","Termasuk transfusi darah"="Claims with a blood-related package","Rawat jalan anemia"="Outpatient anaemia claims")
GEO_LAB <- c("Dalam kab/kota"="Same district","Lintas kab/kota (1 prov)"="Other district, same province","Lintas provinsi"="Other province")
ISLAND_LAB <- c("Jawa"="Java","Sumatera"="Sumatra","Tidak diketahui"="Unknown")
SUBTYPE_LAB <- c("Anemia gizi/lain (D64)"="Other anaemias (D64)","Anemia defisiensi besi (D50)"="Iron-deficiency anaemia (D50)")
PBI_LAB <- c("PBI (disubsidi)"="PBI subsidised","Non-PBI"="Non-PBI")
UNK_LAB <- c("Tidak diketahui"="Unknown")

# ---- a chart has no title, subtitle or source line of its own and a table has no header or source note of its own: the caption in the text carries all ----
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) ggplot2::labs(...)
plot_annotation <- function(..., title = NULL, subtitle = NULL, caption = NULL) patchwork::plot_annotation(...)
tab_header <- function(data, ...) data
tab_source_note <- function(data, ...) data

th <- function(b = 12) theme_arc(b)
gfmt <- function(g) gt_arc(g)
CAP <- "Source: BPJS Kesehatan Sample Data 2015-2024 | ICD-10 D50 + D64 | primary (FKTP) + referral (FKRTL) | PSTV15-weighted (national projection)"
## relabel helper: recode a character vector of Indonesian data categories to English for display
relab <- function(x, map){ x <- as.character(x); out <- map[x]; out[is.na(out)] <- x[is.na(out)]; out <- gsub("[\u2013\u2014]", "-", out); unname(out) }
GRP_EN <- function(x) relab(x, GRP_LAB); LVL_EN <- function(x) relab(x, LVL_LAB); SEX_EN <- function(x) relab(x, SEX_LAB)
fmt <- function(x) formatC(round(x), format="d", big.mark=",")
yrx <- function() scale_x_continuous(breaks=2015:2024, labels=function(x) paste0("'",substr(x,3,4)))

# ---- companion tables: addXL keeps the numbers behind an exhibit for the workbook (the sheet names of the earlier editions) -------
addXL <- function(name, df){ XL[[name]] <<- as.data.frame(df); invisible(df) }

## DJSN national JKN denominators (millions) for per-100k rates (as used by the earlier editions; the source file is not in the folder)
denom <- tibble::tibble(yr=2015:2024,
  jkn=c(156.79,171.94,187.98,208.05,224.15,222.46,235.72,248.77,267.31,277.86)*1e6)
jkn24 <- denom$jkn[denom$yr==2024]
