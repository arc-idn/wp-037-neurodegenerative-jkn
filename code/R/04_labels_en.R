# Step 4. English display labels of the categories of the engine, which wrote them in Indonesian. Only the label strings change, never a count, a grouping or
# a weight. Applied to every table of the list A and to the patient table pt. Reads the lists A and pt; changes the labels in them.
EN_LAB <- c(
  "Penyakit Parkinson (G20-G22)"="Parkinson's Disease (G20-G22)",
  "Alzheimer & Demensia (G30/F00-F03)"="Alzheimer's & Dementia (G30/F00-F03)",
  "Penyakit Degeneratif Lain (G23/G31/G32)"="Other Degenerative Disease (G23/G31/G32)",
  "TOTAL neurodegeneratif"="TOTAL neurodegenerative",
  "Semua neurodegeneratif"="All neurodegenerative","Demensia (subgrup)"="Dementia (subgroup)",
  "Kontak pertama: rawat inap (proxy presentasi lambat)"="First contact: inpatient (late-presentation proxy)",
  "Kontak pertama: rawat jalan RS"="First contact: hospital outpatient",
  "Kontak pertama: FKTP (primer)"="First contact: FKTP (primary)",
  "Hipertensi (I10-15)"="Hypertension (I10-15)","Diabetes (E10-14)"="Diabetes (E10-14)",
  "Stroke (I60-69)"="Stroke (I60-69)","Penyakit Jantung Iskemik (I20-25)"="Ischaemic Heart Disease (I20-25)",
  "Gagal Jantung (I50)"="Heart Failure (I50)","Depresi (F32-33)"="Depression (F32-33)",
  "Penyakit Ginjal Kronik (N17-19)"="Chronic Kidney Disease (N17-19)","PPOK (J40-44)"="COPD (J40-44)",
  "FKTP saja"="FKTP only","FKRTL saja"="FKRTL only","Lainnya"="Other",
  "FKTP (Primer)"="FKTP (Primary)","FKRTL Rawat Jalan"="FKRTL Outpatient","FKRTL Rawat Inap"="FKRTL Inpatient",
  "Rawat Jalan (RJTL)"="Outpatient (RJTL)","Rawat Inap (RITL)"="Inpatient (RITL)",
  "Rawat jalan"="Outpatient","Rawat inap"="Inpatient",
  "Publik"="Public","Swasta"="Private",
  "Rumah Sakit"="Hospital","Klinik Pratama"="Primary Clinic","Dokter Umum"="General Practitioner",
  "Klinik Utama"="Main Clinic","Apotik"="Pharmacy","Pemerintah"="Government","Laboratorium"="Laboratory","Dokter Gigi"="Dentist",
  "Puskesmas"="Puskesmas",
  "PBI (disubsidi)"="PBI (subsidised)","PBPU (Mandiri)"="PBPU (Self-paying)","Bukan Pekerja"="Non-worker",
  "PBI APBN"="PBI APBN","PBI APBD"="PBI APBD","PPU"="PPU",
  "Laki-laki"="Male","Perempuan"="Female",
  "Kelas I"="Class I","Kelas II"="Class II","Kelas III"="Class III",
  "RS Kelas A"="Hospital Class A","RS Kelas B"="Hospital Class B","RS Kelas C"="Hospital Class C",
  "RS Kelas D"="Hospital Class D","RS Jiwa (RSJ)"="Psychiatric Hospital","Klinik"="Clinic","RS Khusus/Lain"="Special/Other Hospital",
  "Jawa"="Java","Sumatera"="Sumatra","Bali-Nusra"="Bali-Nusra","Kalimantan"="Kalimantan","Sulawesi"="Sulawesi",
  "Maluku-Papua"="Maluku-Papua","Tidak diketahui"="Unknown",
  "Jenis Kelamin"="Sex","Kelompok Usia"="Age Group","Segmentasi (Membership)"="Membership Segment",
  "Kelas Rawat"="Ward Class","Pulau"="Island","Kelompok Diagnostik"="Diagnostic Group"
)
EN_LAB_COLS <- c("grp","level","grpc","setting","owner","kategori","pbi","segmen","seg_lab","group",
                 "komorbid","perujuk","island","sex_lab","kelas_lab","char","first_setting","kelas_rs")
.relab <- function(x) {
  if (is.factor(x)) { lv <- levels(x); hit <- lv %in% names(EN_LAB); if (any(hit)) { lv[hit] <- unname(EN_LAB[lv[hit]]); levels(x) <- lv }; x }
  else if (is.character(x)) { hit <- !is.na(x) & x %in% names(EN_LAB); if (any(hit)) x[hit] <- unname(EN_LAB[x[hit]]); x }
  else x
}
.relab_df <- function(d) { if (is.data.frame(d)) for (cn in intersect(names(d), EN_LAB_COLS)) d[[cn]] <- .relab(d[[cn]]); d }
A <- lapply(A, function(o) if (is.data.frame(o)) .relab_df(o) else o)
A$pt <- .relab_df(A$pt)
A_old$comorbid <- .relab_df(A_old$comorbid)
OLD <- lapply(OLD, function(o) if (is.data.frame(o)) .relab_df(o) else o)
NEW <- lapply(NEW, function(o) if (is.data.frame(o)) .relab_df(o) else o)
pt <- A$pt
