# ============================================================
# CDNN-Dx: Physics Misconception Diagnostic Platform
# CARA MENJALANKAN:
# 1. Taruh app.R di folder yang SAMA dengan seluruh file .rds/.xlsx
#    hasil pipeline (lihat daftar lengkap yang sudah diberikan).
# 2. setwd() ke folder itu di RStudio, lalu klik "Run App".
# ============================================================

library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(tidyr)
library(DT)

# Tampilan tabel di semua menu: kolom yang dapat mengindikasikan kunci jawaban tidak
# ditampilkan, dan tanda "_" pada nama kolom diganti spasi.
KOLOM_SEMBUNYI <- c("Jenis_Baris", "Key", "Kunci")
rapikan_kolom <- function(df) {
  if (!is.data.frame(df)) return(df)
  df <- df[, setdiff(names(df), KOLOM_SEMBUNYI), drop = FALSE]
  names(df) <- gsub("_", " ", names(df)); df
}
datatable <- function(data, ...) DT::datatable(rapikan_kolom(data), ...)
if (file.exists("prediksi_cdnn.R")) source("prediksi_cdnn.R")
# ------------------------------------------------------------
# 0. FUNGSI BANTU
# ------------------------------------------------------------
muat_aman <- function(path, tipe = "rds") {
  if (!file.exists(path)) return(NULL)
  tryCatch({ if (tipe == "rds") readRDS(path) else NULL }, error = function(e) NULL)
}
muat_excel_aman <- function(path, sheet) {
  if (!file.exists(path)) return(NULL)
  if (!requireNamespace("readxl", quietly = TRUE)) return(NULL)
  tryCatch(readxl::read_excel(path, sheet = sheet), error = function(e) NULL)
}

# Loader kamus yang fleksibel: menerima nama sheet apa pun (fallback ke
# posisi 1/2), dan menormalkan variasi nama kolom (spasi/underscore, dsb.)
normalisasi_kolom <- function(df, pemetaan) {
  if (is.null(df)) return(NULL)
  names(df) <- trimws(names(df))
  for (nm_lama in names(pemetaan)) {
    if (nm_lama %in% names(df)) names(df)[names(df) == nm_lama] <- pemetaan[[nm_lama]]
  }
  df
}
muat_kamus_misc <- function(path) {
  if (!file.exists(path) || !requireNamespace("readxl", quietly = TRUE)) return(NULL)
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) character(0))
  target <- if ("Kamus_Miskonsepsi" %in% sheets) "Kamus_Miskonsepsi" else if (length(sheets) >= 1) sheets[1] else NA
  if (is.na(target)) return(NULL)
  df <- tryCatch(readxl::read_excel(path, sheet = target), error = function(e) NULL)
  normalisasi_kolom(df, list("Kode M" = "Kode_M", "Kelompok Miskonsepsi" = "Kelompok",
                             "Deskripsi Miskonsepsi" = "Deskripsi_Miskonsepsi",
                             "Saran Tindakan" = "Saran_Tindakan"))
}
muat_kamus_atr <- function(path) {
  if (!file.exists(path) || !requireNamespace("readxl", quietly = TRUE)) return(NULL)
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) character(0))
  target <- if ("Deskripsi_Atribut" %in% sheets) "Deskripsi_Atribut" else if (length(sheets) >= 2) sheets[2] else NA
  if (is.na(target)) return(NULL)
  df <- tryCatch(readxl::read_excel(path, sheet = target), error = function(e) NULL)
  normalisasi_kolom(df, list("Kode Atribut" = "Kode_Atribut", "Nama Atribut" = "Nama_Atribut"))
}
aman_setnames <- function(values, labels) {
  if (is.null(values) || length(values) == 0) return(character(0))
  tryCatch(stats::setNames(values, labels), error = function(e) character(0))
}

# ------------------------------------------------------------
# 1. MUAT SEMUA DATA (aman, tidak crash bila file belum ada)
# ------------------------------------------------------------
# Buku panduan (opsional). Tombol unduh muncul bila file ini ada di folder aplikasi.
FILE_PANDUAN <- "Buku_Panduan_CDNN-Dx.pdf"

D <- list(
  cdm_A   = muat_aman("cdm_A_shiny.rds"),
  cdm_B   = muat_aman("cdm_B_shiny.rds"),
  eval_A  = muat_aman("eval_A_shiny.rds"),
  eval_B  = muat_aman("eval_B_shiny.rds"),
  tabel4skema  = muat_aman("tabel_4skema_optimasi.rds"),
  riwayat_grid = muat_aman("riwayat_grid_cv.rds"),
  baseline     = muat_aman("baseline_cdnn.rds"),
  model_cdnn   = muat_aman("model_cdnn_final.rds"),
  qmatrix_stage2 = muat_aman("qmatrix_stage2.rds"),
  
  cfa5_fitobj    = muat_aman("cfa_5faktor_fitobj.rds"),
  
  kamus_misc = muat_kamus_misc("kamus_35_kode_miskonsepsi_New.xlsx"),
  kamus_atr  = muat_kamus_atr("kamus_35_kode_miskonsepsi_New.xlsx"),
  kamus_rek_atr = muat_excel_aman("kamus_35_kode_miskonsepsi_New.xlsx", "Rekomendasi_Atribut"),
  kamus_rek_kat = muat_excel_aman("kamus_35_kode_miskonsepsi_New.xlsx", "Rekomendasi_Kategori"),
  kamus_rujukan = muat_excel_aman("kamus_35_kode_miskonsepsi_New.xlsx", "Daftar_Rujukan"),
  
  val_aiken    = muat_aman("validitas_isi_aikenV.rds"),
  val_cvr      = muat_aman("validitas_isi_cvr.rds"),
  qm_aiken     = muat_aman("qmatrix_validitas_aikenV.rds"),
  qm_cvr       = muat_aman("qmatrix_validitas_cvr.rds"),
  ctt_diff     = muat_aman("ctt_difficulty.rds"),
  ctt_disc     = muat_aman("ctt_discrimination.rds"),
  ctt_distr    = muat_aman("ctt_distractor.rds"),
  cfa5         = muat_aman("cfa_5faktor.rds"),
  irt          = muat_aman("irt_models.rds"),
  fci_fmce     = muat_aman("validitas_fci_fmce.rds"),
  reliabilitas = muat_aman("reliabilitas_fci_lengkap.rds")
)

# PENTING: paksa mastery_prob_mp & misc_prob_mp jadi MATRIX (bukan data.frame).
# Mengindeks 1 baris dari data.frame tetap menghasilkan data.frame (bukan
# vektor), yang menyebabkan sort()/order() gagal ("cannot xtfrm data frames").
# Matrix dengan drop=TRUE (default) otomatis menghasilkan vektor bernama.
for (kondisi in c("cdm_A", "cdm_B")) {
  if (!is.null(D[[kondisi]])) {
    if (!is.null(D[[kondisi]]$mastery_prob_mp)) D[[kondisi]]$mastery_prob_mp <- as.matrix(D[[kondisi]]$mastery_prob_mp)
    if (!is.null(D[[kondisi]]$misc_prob_mp))    D[[kondisi]]$misc_prob_mp    <- as.matrix(D[[kondisi]]$misc_prob_mp)
    if (!is.null(D[[kondisi]]$misc_kode))       D[[kondisi]]$misc_kode       <- as.matrix(D[[kondisi]]$misc_kode)
    if (!is.null(D[[kondisi]]$manifes_ni))      D[[kondisi]]$manifes_ni      <- as.matrix(D[[kondisi]]$manifes_ni)
    if (!is.null(D[[kondisi]]$prop_benar))      D[[kondisi]]$prop_benar      <- as.matrix(D[[kondisi]]$prop_benar)
    if (!is.null(D[[kondisi]]$pilih_kode))      D[[kondisi]]$pilih_kode      <- as.matrix(D[[kondisi]]$pilih_kode)
  }
}

status_file <- data.frame(Komponen = names(D), Tersedia = sapply(D, function(x) !is.null(x)))

konsep_cols <- if (!is.null(D$cdm_B) && !is.null(colnames(D$cdm_B$mastery_prob_mp))) {
  colnames(D$cdm_B$mastery_prob_mp)
} else paste0("A", 1:6)

misc_cols <- if (!is.null(D$cdm_B) && !is.null(colnames(D$cdm_B$misc_prob_mp))) {
  colnames(D$cdm_B$misc_prob_mp)
} else paste0("M", 1:35)

nama_atribut <- function(kode) {
  if (is.null(D$kamus_atr)) return(kode)
  idx <- match(kode, D$kamus_atr$Kode_Atribut)
  ifelse(is.na(idx), kode, D$kamus_atr$Nama_Atribut[idx])
}

# Ambil kategori miskonsepsi (y2) untuk sekumpulan ID siswa secara konsisten.
# - Jika y2 punya nama (ID siswa), diambil berdasarkan nama.
# - Jika tidak, diambil berdasarkan posisi baris di mastery_prob_mp
#   (diasumsikan urutan y2 sama dengan urutan baris mastery_prob_mp).
ambil_y2 <- function(obj, ids) {
  y2 <- obj$y2
  if (is.null(y2) || length(ids) == 0) return(rep(NA_character_, length(ids)))
  if (is.data.frame(y2) || is.matrix(y2)) {
    nm <- rownames(y2); y2 <- y2[, 1]; names(y2) <- nm
  }
  nm <- names(y2)
  y2 <- as.character(y2); names(y2) <- nm
  if (!is.null(nm) && all(ids %in% nm)) return(unname(y2[ids]))
  unname(y2[match(ids, rownames(obj$mastery_prob_mp))])
}
# Kategori yang dipakai untuk rekomendasi: kategori CDNN (prediksi out-of-fold) bila
# tersedia, selain itu kategori dari kode CDM (mahasiswa yang hanya ada di Kondisi A).
ambil_kategori <- function(obj, ids) {
  k_cdm <- ambil_y2(obj, ids)
  if (is.null(obj$y2_cdnn)) return(k_cdm)
  k_nn <- unname(as.character(obj$y2_cdnn[ids]))
  ifelse(is.na(k_nn), k_cdm, k_nn)
}
# Kode tidak teridentifikasi yang opsinya DIPILIH mahasiswa (lapis 2, indikasi)
ni_dipilih <- function(obj, siswa) {
  m <- obj$manifes_ni
  if (is.null(m) || ncol(m) == 0 || !siswa %in% rownames(m)) return(character(0))
  colnames(m)[m[siswa, ] == 1]
}
urut_kode <- function(k) k[order(as.numeric(gsub("[^0-9]", "", k)))]
kode_ni_global <- function() {
  x <- D$qmatrix_stage2$kode_tidak_teridentifikasi
  if (is.null(x)) character(0) else x
}

# ------------------------------------------------------------
# 2. TEMA CSS -- sidebar navy dengan ikon (gaya referensi sphereML)
# ------------------------------------------------------------
navy_css <- "
  body { font-family: Arial, sans-serif; }
  .skin-blue .main-header .logo {
    background-color: #16264A; color: #FFFFFF; font-weight: 700;
    border-bottom: 0px;
  }
  .skin-blue .main-header .logo:hover { background-color: #16264A; }
  .skin-blue .main-header .navbar { background-color: #1F3864; }
  .skin-blue .main-sidebar { background-color: #16264A; }

  .skin-blue .sidebar-menu > li > a { color: #DCE3F2; }
  .skin-blue .sidebar-menu > li > a:hover {
    background-color: #2E4C85 !important; color: #FFFFFF !important;
  }
  .skin-blue .sidebar-menu > li.active > a {
    background-color: #2E4C85 !important; color: #FFFFFF !important;
    border-left: 4px solid #E8703A;
  }

  .skin-blue .sidebar-menu > li > .treeview-menu { background-color: #101D3A !important; }
  .skin-blue .sidebar-menu > li > .treeview-menu > li > a { color: #C6D0E5 !important; }
  .skin-blue .sidebar-menu > li > .treeview-menu > li > a:hover,
  .skin-blue .sidebar-menu > li > .treeview-menu > li.active > a {
    background-color: #E8703A !important; color: #FFFFFF !important;
  }

  .content-wrapper, .right-side { background-color: #F4F6FA; }
  .box { border-top: 3px solid #1F3864; }
  h2, h3, h4 { color: #1F3864; }
  .well { background-color: #EDF0F7; border-color: #C6D0E5; }
  .btn-primary { background-color: #1F3864 !important; border-color: #1F3864 !important; color: #FFFFFF !important; }
  table.dataTable thead { background-color: #1F3864; color: white; }
  table.dataTable { font-size: 12px; }
  table.dataTable td, table.dataTable th { padding: 6px 8px !important; }
"

# ------------------------------------------------------------
# 3. RADAR CHART (garis lurus, skala kontinu, label di dalam)
# ------------------------------------------------------------
coord_radar <- function(theta = "x", start = 0, direction = 1) {
  theta <- match.arg(theta, c("x", "y"))
  r <- if (theta == "x") "y" else "x"
  ggproto("CoordRadar", CoordPolar, theta = theta, r = r,
          start = start, direction = sign(direction), is_linear = function(coord) TRUE)
}

radar_chart <- function(nilai, label_sumbu, judul, subjudul = NULL, warna = "#1F3864", ukuran_label = 9,
                        besar = NULL, nilai2 = NULL, warna2 = "#C55A11", keterangan = NULL) {
  df <- data.frame(Sumbu = factor(label_sumbu, levels = label_sumbu), Nilai = as.numeric(nilai),
                   Besar = if (is.null(besar)) FALSE else as.logical(besar))
  df_closed <- rbind(df, df[1, ])
  breaks_skala <- seq(0.2, 1.0, 0.2)
  df_label <- data.frame(Sumbu = factor(label_sumbu[1], levels = label_sumbu),
                         Nilai = breaks_skala, label = sprintf("%.1f", breaks_skala))
  g <- ggplot(df_closed, aes(x = Sumbu, y = Nilai, group = 1)) +
    geom_polygon(fill = warna, alpha = 0.18, color = warna, linewidth = 0.9)
  # [TAMBAH] garis kedua (putus-putus), misalnya proporsi jawaban benar per atribut
  if (!is.null(nilai2)) {
    d2 <- data.frame(Sumbu = factor(label_sumbu, levels = label_sumbu), Nilai = as.numeric(nilai2))
    d2 <- rbind(d2, d2[1, ])
    g <- g + geom_polygon(data = d2, aes(x = Sumbu, y = Nilai, group = 1), inherit.aes = FALSE,
                          fill = NA, color = warna2, linewidth = 0.8, linetype = "dashed") +
             geom_point(data = d2, aes(x = Sumbu, y = Nilai), inherit.aes = FALSE,
                        color = warna2, size = 1.6, shape = 17)
  }
  g +
    geom_point(aes(size = Besar), color = warna, show.legend = FALSE) +
    scale_size_manual(values = c(`FALSE` = 2, `TRUE` = 4.5)) +
    geom_text(data = df_label, aes(x = Sumbu, y = Nilai, label = label),
              inherit.aes = FALSE, size = 2.6, color = "grey40", hjust = -0.15, vjust = -0.3) +
    coord_radar() +
    scale_y_continuous(limits = c(0, 1), breaks = breaks_skala) +
    labs(title = judul, subtitle = subjudul, caption = keterangan, x = NULL, y = NULL) +
    theme_minimal(base_size = 11) +
    theme(axis.text.y = element_blank(), panel.grid.minor = element_blank(),
          axis.text.x = element_text(size = ukuran_label),
          plot.caption = element_text(hjust = 0.5, size = 8.5, color = "grey25"),
          plot.margin = margin(8, 40, 8, 40))          # ruang agar label sumbu tidak terpotong
}

# ------------------------------------------------------------
# 4. GENERATOR INTERPRETASI
# ------------------------------------------------------------
generate_interpretasi_populasi <- function(atribut, top3_kode) {
  if (is.null(D$kamus_misc) || length(top3_kode) == 0) {
    return(HTML("<p><i>Data kamus miskonsepsi belum tersedia.</i></p>"))
  }
  nama_atr <- nama_atribut(atribut)
  baris <- lapply(top3_kode, function(k) {
    idx <- match(k, D$kamus_misc$Kode_M)
    if (is.na(idx)) return(NULL)
    tags$li(tags$b(paste0("(", D$kamus_misc$Kelompok[idx], ") ")), D$kamus_misc$Saran_Tindakan[idx])
  })
  tagList(
    tags$p(HTML(paste0(
      "Untuk atribut konsep <b>", nama_atr, "</b>, pengajar secara umum disarankan ",
      "memberi penekanan khusus pada tiga miskonsepsi berikut saat mengajar atau ",
      "merancang remediasi:"))),
    tags$ol(baris)
  )
}
generate_interpretasi_individu <- function(top_kode) {
  if (is.null(D$kamus_misc) || length(top_kode) == 0) {
    return(HTML("<p><i>Tidak ada miskonsepsi menonjol terdeteksi.</i></p>"))
  }
  baris <- lapply(top_kode, function(k) {
    idx <- match(k, D$kamus_misc$Kode_M)
    if (is.na(idx)) return(NULL)
    tags$li(D$kamus_misc$Deskripsi_Miskonsepsi[idx])
  })
  tags$ol(baris)
}
# ------------------------------------------------------------
# 4b. REKOMENDASI PERLAKUAN UNTUK PENGAJAR
# ------------------------------------------------------------
# [UBAH] Miskonsepsi dilaporkan bila kode itu KODE FINAL: terdeteksi CDM DAN didukung
# pengecoh yang dipilih mahasiswa sendiri (aturan MANIFES). Ambang 0,5 lama dihapus.
TEKS_KODE_FINAL <- "kode final (terdeteksi CDM dan didukung jawaban mahasiswa)"

# Kode final satu mahasiswa, diurutkan menurut peluang CDM
kode_menonjol <- function(nilai, kode = NULL, maks = 3) {
  if (is.null(kode)) return(character(0))
  pilih <- names(kode)[!is.na(kode) & kode == 1]
  if (length(pilih) == 0) return(character(0))
  pilih <- pilih[order(-nilai[pilih])]
  pilih[seq_len(min(maks, length(pilih)))]
}

# Ambil isi sel kamus; NULL bila kolom tidak ada atau sel kosong
isi_sel <- function(df, baris, kolom) {
  if (is.null(df) || !(kolom %in% names(df)) || length(baris) == 0 || is.na(baris)) return(NULL)
  v <- as.character(df[[kolom]][baris])
  if (is.na(v) || !nzchar(trimws(v))) NULL else v
}

generate_rekomendasi_individu <- function(kategori, belum_dikuasai, top_kode) {
  kat <- D$kamus_rek_kat; atr <- D$kamus_rek_atr; misc <- D$kamus_misc
  i_kat <- if (!is.null(kat) && length(kategori) == 1 && !is.na(kategori)) match(kategori, kat$Kategori) else NA
  
  # --- Bagian 1: rekomendasi umum menurut kategori (Rendah/Sedang/Tinggi) ---
  tingkat <- isi_sel(kat, i_kat, "Tingkat_Intervensi")
  bagian1 <- if (is.na(i_kat)) p(em("Rekomendasi kategori belum tersedia.")) else tagList(
    p(isi_sel(kat, i_kat, "Rekomendasi_Umum")),
    if (!is.null(isi_sel(kat, i_kat, "Bentuk_Perlakuan")))
      p(strong("Bentuk perlakuan: "), isi_sel(kat, i_kat, "Bentuk_Perlakuan")),
    if (!is.null(isi_sel(kat, i_kat, "Contoh_Aktivitas")))
      p(strong("Contoh aktivitas: "), isi_sel(kat, i_kat, "Contoh_Aktivitas"))
  )
  
  # --- Bagian 2: atribut konsep yang belum dikuasai ---
  bagian2 <- if (length(belum_dikuasai) == 0) {
    p(em("Seluruh atribut konsep telah dikuasai; berikan pengayaan sesuai rekomendasi umum."))
  } else if (is.null(atr)) {
    p(em("Kamus rekomendasi atribut belum tersedia."))
  } else {
    tags$ol(lapply(belum_dikuasai, function(a) {
      j <- which(atr$Kode_Atribut == a & atr$Status == "Belum Dikuasai")[1]
      contoh <- isi_sel(atr, j, "Contoh_Aktivitas")
      tags$li(strong(paste0(a, " — ", nama_atribut(a), ": ")),
              isi_sel(atr, j, "Rekomendasi_Pengajar"),
              if (!is.null(contoh)) tagList(tags$br(), em(paste0("Contoh aktivitas: ", contoh))))
    }))
  }
  
  # --- Bagian 3: miskonsepsi menonjol (probabilitas >= ambang) ---
  bagian3 <- if (length(top_kode) == 0) {
    p(em(paste0("Tidak ada ", TEKS_KODE_FINAL,
                "; perlakuan cukup mengikuti rekomendasi umum di atas.")))
  } else if (is.null(misc)) {
    p(em("Kamus miskonsepsi belum tersedia."))
  } else {
    tags$ol(lapply(top_kode, function(k) {
      m <- match(k, misc$Kode_M)
      tags$li(strong(paste0(k, " (", isi_sel(misc, m, "Kelompok"), "): ")),
              isi_sel(misc, m, "Saran_Tindakan"))
    }))
  }
  
  # --- Rujukan (dari kolom Rujukan pada kategori, dicocokkan ke Daftar_Rujukan) ---
  rujukan <- NULL
  kode_ruj <- isi_sel(kat, i_kat, "Rujukan")
  if (!is.null(kode_ruj)) {
    kode_ruj <- trimws(strsplit(kode_ruj, ";")[[1]])
    lengkap <- if (!is.null(D$kamus_rujukan))
      D$kamus_rujukan$Rujukan_Lengkap[match(kode_ruj, D$kamus_rujukan$Kode_Rujukan)] else rep(NA, length(kode_ruj))
    lengkap <- ifelse(is.na(lengkap), kode_ruj, lengkap)
    rujukan <- tags$details(tags$summary(strong("Rujukan")),
                            tags$ul(style = "font-size: 12px;", lapply(lengkap, tags$li)))
  }
  
  div(class = "well",
      h5(strong(paste0("1. Rekomendasi umum \u2014 kategori ", kategori,
                       if (!is.null(tingkat)) paste0(" (", tingkat, ")") else ""))),
      bagian1,
      h5(strong("2. Rekomendasi per atribut konsep yang belum dikuasai")),
      bagian2,
      h5(strong("3. Saran tindakan untuk miskonsepsi yang terdeteksi (kode final)")),
      bagian3
  )
}
# Baca file unggahan pengajar (.xlsx sheet "Data", atau .csv)
baca_data_baru <- function(path, nama_file) {
  ext <- tolower(tools::file_ext(nama_file))
  df <- if (ext == "csv") {
    utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"))
  } else {
    sh <- readxl::excel_sheets(path)
    readxl::read_excel(path, sheet = if ("Data" %in% sh) "Data" else 1)
  }
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  names(df) <- trimws(names(df))
  # buang baris yang benar-benar kosong (sisa baris template)
  kosong <- apply(df, 1, function(r) all(is.na(r) | trimws(as.character(r)) == ""))
  df[!kosong, , drop = FALSE]
}

# Rekomendasi umum per kategori (dari sheet Rekomendasi_Kategori), untuk satu kelas
blok_rekomendasi_kategori <- function(kategori, n) {
  kat <- D$kamus_rek_kat
  i <- if (!is.null(kat)) match(kategori, kat$Kategori) else NA
  warna <- c(Rendah = "#4CAF50", Sedang = "#E8A33D", Tinggi = "#C0392B")[kategori]
  div(class = "well", style = paste0("border-left: 5px solid ", warna, ";"),
      h5(strong(paste0("Kategori ", kategori, " — ", n, " mahasiswa",
                       if (!is.null(isi_sel(kat, i, "Tingkat_Intervensi")))
                         paste0(" (", isi_sel(kat, i, "Tingkat_Intervensi"), ")") else ""))),
      if (is.na(i)) p(em("Rekomendasi kategori belum tersedia di kamus.")) else tagList(
        p(isi_sel(kat, i, "Rekomendasi_Umum")),
        if (!is.null(isi_sel(kat, i, "Bentuk_Perlakuan")))
          p(strong("Bentuk perlakuan: "), isi_sel(kat, i, "Bentuk_Perlakuan")),
        if (!is.null(isi_sel(kat, i, "Contoh_Aktivitas")))
          p(strong("Contoh aktivitas: "), isi_sel(kat, i, "Contoh_Aktivitas"))
      )
  )
}
AMBANG_TAMPIL_PDF <- 0.01   # kode miskonsepsi < 1% tidak dicantumkan di PDF

# Kumpulkan seluruh isi profil satu siswa (dipakai oleh PDF)
# Radar profil individu, dipakai bersama oleh layar dan PDF agar selalu identik
plot_radar_penguasaan <- function(obj, siswa) {
    nilai <- obj$mastery_prob_mp[siswa, ]
    ket <- if (all(nilai < 0.05)) "Peluang penguasaan mendekati 0 pada semua atribut" else
           if (all(nilai > 0.95)) "Peluang penguasaan mendekati 1 pada semua atribut" else NULL
    # [TAMBAH] garis kedua: proporsi jawaban benar pada butir setiap atribut (bukti mentah)
    pb <- if (!is.null(obj$prop_benar) && siswa %in% rownames(obj$prop_benar))
            obj$prop_benar[siswa, konsep_cols] else NULL
    radar_chart(nilai, paste0(konsep_cols, "\n", nama_atribut(konsep_cols)),
                paste0("Profil Penguasaan — ", siswa), subjudul = ket, nilai2 = pb,
                keterangan = if (!is.null(pb)) paste0("Garis utuh: peluang penguasaan (CDM, dasar diagnosis)\n",
                                                      "Garis putus-putus: proporsi jawaban benar pada butir atribut"))
}
plot_radar_miskonsepsi <- function(obj, siswa) {
    nilai <- obj$misc_prob_mp[siswa, ]
    # [UBAH] Radar = kode yang sama dengan daftar keterangan, yaitu kode final
    # (terdeteksi CDM dan didukung jawaban). Radar butuh minimal 3 sumbu, sehingga
    # bila kode final kurang dari 3, ditambah sumbu pelengkap bernilai 0 (kode dengan
    # peluang tertinggi berikutnya), seperti tampilan versi sebelumnya.
    semua <- setdiff(misc_cols, kode_ni_global())
    final <- if (!is.null(obj$misc_kode)) obj$misc_kode[siswa, semua] == 1 else nilai[semua] >= 0.5
    nilai_tampil <- ifelse(final, nilai[semua], 0); names(nilai_tampil) <- semua
    kode_tampil <- semua[final]
    if (length(kode_tampil) < 3) {
      sisa <- setdiff(semua, kode_tampil)
      sisa <- sisa[order(-nilai[sisa], as.numeric(gsub("[^0-9]", "", sisa)))]
      kode_tampil <- c(kode_tampil, sisa[seq_len(3 - length(kode_tampil))])
    }
    kode_tampil <- kode_tampil[order(as.numeric(gsub("[^0-9]", "", kode_tampil)))]
    # [TAMBAH] label sumbu memuat jumlah soal: dipilih / kesempatan
    label <- kode_tampil
    if (!is.null(obj$pilih_kode) && !is.null(obj$kesempatan_kode) && siswa %in% rownames(obj$pilih_kode))
      label <- paste0(kode_tampil, "\n(", obj$pilih_kode[siswa, kode_tampil], "/",
                      obj$kesempatan_kode[kode_tampil], " soal)")
    radar_chart(nilai_tampil[kode_tampil], label, paste0("Profil Miskonsepsi — ", siswa),
                warna = "#C0504D", ukuran_label = if (length(kode_tampil) > 15) 7 else 9)
}

data_profil_individu <- function(obj, siswa, kondisi) {
  mastery <- obj$mastery_prob_mp[siswa, ]
  y1      <- unlist(obj$y1[siswa, ])
  misc    <- obj$misc_prob_mp[siswa, ]
  kode    <- if (!is.null(obj$misc_kode)) obj$misc_kode[siswa, ] else NULL
  kategori <- ambil_kategori(obj, siswa)
  k_nn  <- if (!is.null(obj$y2_cdnn)) unname(as.character(obj$y2_cdnn[siswa])) else NA
  batas <- !is.na(k_nn) && k_nn != as.character(ambil_y2(obj, siswa))
  dem <- obj$demografi
  pt  <- if (!is.null(dem) && !is.null(dem$PT)) dem$PT[match(siswa, dem$ID)] else NA
  
  # Penguasaan atribut (semua atribut)
  atribut <- vapply(seq_along(konsep_cols), function(k) {
    a <- konsep_cols[k]
    paste0(a, " ", nama_atribut(a), ": ", formatC(100 * mastery[k], format = "f", digits = 1), "%",
           if (y1[k] == 1) " (dikuasai)" else " (belum dikuasai)")
  }, character(1))
  
  # Atribut miskonsepsi: semua kode >= 1%, urut menurun
  m <- sort(misc[!is.na(misc) & misc >= AMBANG_TAMPIL_PDF], decreasing = TRUE)
  m <- m[!names(m) %in% kode_ni_global()]
  kel <- if (!is.null(D$kamus_misc)) D$kamus_misc$Kelompok[match(names(m), D$kamus_misc$Kode_M)] else NA
  miskonsepsi <- if (length(m) == 0) "Tidak ada kode miskonsepsi dengan probabilitas >= 1%." else
    paste0(names(m), ifelse(is.na(kel), "", paste0(" (", kel, ")")), ": ",
           formatC(100 * m, format = "f", digits = 1), "%",
           if (is.null(kode)) "" else ifelse(kode[names(m)] %in% 1, " *", ""),
           if (is.null(obj$pilih_kode) || !siswa %in% rownames(obj$pilih_kode)) "" else
             paste0(" (pengecoh dipilih di ", obj$pilih_kode[siswa, names(m)], " dari ",
                    obj$kesempatan_kode[names(m)], " soal)"))
  ni <- ni_dipilih(obj, siswa)
  if (length(ni) > 0) miskonsepsi <- c(if (length(m) > 0) miskonsepsi,
    paste0(ni, ": pengecoh terkait dipilih, tetapi kode ini tidak dapat dipastikan oleh model"))
  
  # Rekomendasi (isi sama dengan panel di layar)
  kat <- D$kamus_rek_kat; atr <- D$kamus_rek_atr; km <- D$kamus_misc
  i_kat <- if (!is.null(kat) && !is.na(kategori)) match(kategori, kat$Kategori) else NA
  rek_umum <- if (is.na(i_kat)) "Rekomendasi kategori belum tersedia." else c(
    paste0(isi_sel(kat, i_kat, "Tingkat_Intervensi"), ". ", isi_sel(kat, i_kat, "Rekomendasi_Umum")),
    if (!is.null(isi_sel(kat, i_kat, "Bentuk_Perlakuan"))) paste0("Bentuk perlakuan: ", isi_sel(kat, i_kat, "Bentuk_Perlakuan")),
    if (!is.null(isi_sel(kat, i_kat, "Contoh_Aktivitas"))) paste0("Contoh aktivitas: ", isi_sel(kat, i_kat, "Contoh_Aktivitas")))
  
  belum <- konsep_cols[y1 != 1]
  rek_atr <- if (length(belum) == 0) "Seluruh atribut konsep telah dikuasai; berikan pengayaan sesuai rekomendasi umum." else
    vapply(seq_along(belum), function(k) {
      a <- belum[k]; j <- if (!is.null(atr)) which(atr$Kode_Atribut == a & atr$Status == "Belum Dikuasai")[1] else NA
      paste0(k, ". ", a, " ", nama_atribut(a), ": ", isi_sel(atr, j, "Rekomendasi_Pengajar"),
             if (!is.null(isi_sel(atr, j, "Contoh_Aktivitas"))) paste0(" Contoh aktivitas: ", isi_sel(atr, j, "Contoh_Aktivitas")) else "")
    }, character(1))
  
  top <- kode_menonjol(misc, kode, maks = Inf)   # semua kode final
  saran <- if (length(top) == 0) "Tidak ada kode final; perlakuan mengikuti rekomendasi umum." else
                                          vapply(seq_along(top), function(k) {
                                            i <- if (!is.null(km)) match(top[k], km$Kode_M) else NA
                                            paste0(k, ". ", top[k], " (", isi_sel(km, i, "Kelompok"), "): ", isi_sel(km, i, "Saran_Tindakan"))
                                          }, character(1))
  
  list(id = siswa, kondisi = kondisi, pt = pt, kategori = kategori, dekat_batas = batas,
       atribut = atribut, miskonsepsi = miskonsepsi,
       rek_umum = rek_umum, rek_atr = rek_atr, saran = saran)
}

# Gambar PDF berformat tabel (A4 lanskap, berpindah halaman otomatis bila panjang)
tulis_pdf_profil <- function(file, d) {
  bersih <- function(x) {
    x <- enc2utf8(as.character(x)); x[is.na(x)] <- "-"
    dari <- c("≥", "≤", "—", "–", "→", "Σ", "·",
              "‘", "’", "“", "”")
    ke   <- c(">=", "<=", "-", "-", "->", "Sum", "x", "'", "'", "\"", "\"")
    for (k in seq_along(dari)) x <- gsub(dari[k], ke[k], x, fixed = TRUE, useBytes = TRUE)
    Encoding(x) <- "UTF-8"
    x
  }
  W <- 11.69; H <- 8.27; mx <- 0.55; my <- 0.55; tw <- W - 2 * mx
  fs <- 9; lh <- fs / 72 * 1.4; pad <- 0.08
  lebar_kol <- tw * c(0.13, 0.14, 0.33, 0.40)
  
  if (capabilities("cairo")) grDevices::cairo_pdf(file, width = W, height = H, onefile = TRUE)
  else grDevices::pdf(file, width = W, height = H, paper = "a4r")
  on.exit(grDevices::dev.off(), add = TRUE)
  daftar <- if (!is.null(d$id)) list(d) else d          # satu profil atau daftar profil
  
  lebar_teks <- function(s, face) grid::convertWidth(grid::grobWidth(grid::textGrob(
    s, gp = grid::gpar(fontsize = fs, fontface = face))), "inches", valueOnly = TRUE)
  bungkus <- function(teks, w, face = 1) {
    out <- character(0)
    for (par in bersih(teks)) {
      kata <- strsplit(par, " ", fixed = TRUE)[[1]]; baris <- ""
      for (k in kata) {
        coba <- if (baris == "") k else paste(baris, k)
        if (lebar_teks(coba, face) <= w - 2 * pad || baris == "") baris <- coba
        else { out <- c(out, baris); baris <- k }
      }
      out <- c(out, baris)
    }
    out
  }
  in_ <- function(v) grid::unit(v, "inches")
  for (d in daftar) {
    # --- Halaman radar (bila disertakan) ---
    if (!is.null(d$radar)) {
      grid::grid.newpage()
      grid::grid.text("PROFIL CDM MAHASISWA", x = grid::unit(W / 2, "inches"), y = grid::unit(H - my - 0.1, "inches"),
                      gp = grid::gpar(fontsize = 14, fontface = 2))
      grid::grid.text(bersih(paste0("CDNN-Dx  |  ", d$kondisi, "  |  ID: ", d$id, "  |  Kategori: ", d$kategori,
                                    "  |  Dicetak: ", format(Sys.Date(), "%d-%m-%Y"))),
                      x = grid::unit(W / 2, "inches"), y = grid::unit(H - my - 0.38, "inches"),
                      gp = grid::gpar(fontsize = 8, col = "grey35"))
      print(d$radar[[1]], vp = grid::viewport(x = 0.26, y = 0.46, width = 0.47, height = 0.82))
      print(d$radar[[2]], vp = grid::viewport(x = 0.74, y = 0.46, width = 0.47, height = 0.82))
    }
    y <- 0
    halaman_baru <- function(lanjutan = FALSE) {
      grid::grid.newpage()
      grid::grid.text(paste0("DATA PROFIL INDIVIDU", if (lanjutan) " (lanjutan)" else ""),
                      x = in_(W / 2), y = in_(H - my - 0.1), gp = grid::gpar(fontsize = 14, fontface = 2))
      grid::grid.text(bersih(paste0("CDNN-Dx  |  Kondisi ", d$kondisi,
                                    if (!is.na(d$pt)) paste0("  |  Asal PT: PT ", d$pt) else "",
                                    "  |  Dicetak: ", format(Sys.Date(), "%d-%m-%Y"))),
                      x = in_(W / 2), y = in_(H - my - 0.38), gp = grid::gpar(fontsize = 8, col = "grey35"))
      y <<- my + 0.55
    }
    sisa <- function() H - my - y
    kotak <- function(x, w, h) grid::grid.rect(x = in_(x), y = in_(H - y), width = in_(w), height = in_(h),
                                               just = c("left", "top"), gp = grid::gpar(fill = NA, lwd = 0.8))
    tulis <- function(baris, x, face = 1, tengah = FALSE, w = 0) {
      for (k in seq_along(baris))
        grid::grid.text(baris[k], x = in_(if (tengah) x + w / 2 else x + pad), y = in_(H - y - pad - (k - 0.5) * lh),
                        just = if (tengah) "centre" else "left", gp = grid::gpar(fontsize = fs, fontface = face))
    }
  
    halaman_baru()
    # --- Baris judul kolom ---
    judul <- c("ID SISWA", "KATEGORI MISKONSEPSI", "PENGUASAAN ATRIBUT KONSEP (%)", "ATRIBUT MISKONSEPSI (%)")
    jb <- lapply(seq_along(judul), function(k) bungkus(judul[k], lebar_kol[k], 2))
    h <- max(lengths(jb)) * lh + 2 * pad; x0 <- mx
    for (k in seq_along(judul)) {
      kotak(x0, lebar_kol[k], h); tulis(jb[[k]], x0, 2, TRUE, lebar_kol[k]); x0 <- x0 + lebar_kol[k]
    }
    y <- y + h
  
    # --- Baris isi (ID, kategori, penguasaan, miskonsepsi) ---
    # Daftar miskonsepsi panjang (> 12 kode) ditata dua kolom agar tetap satu halaman
    dua <- length(d$miskonsepsi) > 12
    wm  <- if (dua) lebar_kol[4] / 2 else lebar_kol[4]
    bm  <- unlist(lapply(d$miskonsepsi, bungkus, w = wm))
    setengah <- if (dua) ceiling(length(bm) / 2) else length(bm)
    kolA <- bm[seq_len(setengah)]; kolB <- if (dua) bm[-seq_len(setengah)] else character(0)
    catatan <- c("* = miskonsepsi terdeteksi (CDM dan didukung jawaban mahasiswa)",
                 "Tanpa * = pengecoh dipilih, bukti belum konsisten di beberapa butir")
    kat_teks <- c(bungkus(d$kategori, lebar_kol[2], 2),
                  if (isTRUE(d$dekat_batas)) bungkus("(dekat batas kategori)", lebar_kol[2]))
    isi <- list(bungkus(d$id, lebar_kol[1]), kat_teks,
                unlist(lapply(d$atribut, bungkus, w = lebar_kol[3])))
    n_m <- max(length(kolA), length(kolB)) + 1 + length(catatan)
    h <- max(c(lengths(isi), n_m)) * lh + 2 * pad; x0 <- mx
    for (k in seq_along(isi)) {
      kotak(x0, lebar_kol[k], h); tulis(isi[[k]], x0, if (k == 2) 2 else 1); x0 <- x0 + lebar_kol[k]
    }
    kotak(x0, lebar_kol[4], h)
    tulis(c(kolA, rep("", n_m - length(catatan) - length(kolA)), catatan), x0)
    if (dua) tulis(kolB, x0 + wm)
    y <- y + h
  
    # --- Baris rekomendasi (lebar penuh, dapat berlanjut ke halaman berikutnya) ---
    bagian <- function(judul_b, teks) {
      baris <- unlist(lapply(teks, bungkus, w = tw))
      pertama <- TRUE
      repeat {
        muat <- floor((sisa() - 2 * pad) / lh) - 1
        if (muat < 2) { halaman_baru(TRUE); next }
        ambil <- baris[seq_len(min(muat, length(baris)))]
        h <- (length(ambil) + 1) * lh + 2 * pad
        kotak(mx, tw, h)
        tulis(paste0(judul_b, if (!pertama) " (lanjutan)" else ""), mx, 2)
        y <<- y + lh; tulis(ambil, mx); y <<- y - lh + h
        baris <- baris[-seq_len(length(ambil))]; pertama <- FALSE
        if (length(baris) == 0) break
        halaman_baru(TRUE)
      }
    }
    bagian("REKOMENDASI UMUM:", d$rek_umum)
    bagian("REKOMENDASI PER ATRIBUT KONSEP YANG BELUM DIKUASAI:", d$rek_atr)
    bagian("SARAN TINDAKAN UNTUK MISKONSEPSI:", d$saran)
    invisible(file)
  }
}


# ------------------------------------------------------------
# 5. TABEL HASIL GRID SEARCH (dari riwayat_grid_cv.rds, untuk Demo Ringan)
# ------------------------------------------------------------
# [UBAH] Sumber demo = riwayat inner CV skema GRID pada model final (riwayat_grid_cv.rds):
# 20 konfigurasi (size x decay), skor = rata-rata QWK pada 5 lipatan dalam.
buat_tabel_grid <- function(riwayat) {
  if (is.null(riwayat) || nrow(riwayat) == 0) return(NULL)
  riwayat[, c("Config", "QWK_dalam")]
}

# Format APA 7: nama jurnal + volume miring; nomor, halaman, DOI tegak
ref_item <- function(penulis, tahun, judul, sumber = NULL, detail = NULL, doi = NULL) {
  tags$p(class = "ref-apa",
         penulis, " (", tahun, "). ", judul, ". ",
         if (!is.null(sumber)) em(sumber),
         if (!is.null(detail)) detail,
         if (!is.null(sumber) || !is.null(detail)) ". ",
         if (!is.null(doi)) a(paste0("https://doi.org/", doi),
                              href = paste0("https://doi.org/", doi),
                              target = "_blank")
  )
}


# ============================================================
# UI
# ============================================================
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "CDNN-Dx"),
  
  dashboardSidebar(
    sidebarMenu(id = "sidebar",
                menuItem("Pengantar", tabName = "pengantar", icon = icon("house")),
                menuItem("Research Dataset", tabName = "dataprep", icon = icon("file-import")),
                menuItem("Data Validation", icon = icon("check-double"), startExpanded = FALSE,
                         menuSubItem("Validitas Isi", tabName = "val_isi"),
                         menuSubItem("Validitas Konstruk (CFA)", tabName = "val_cfa"),
                         menuSubItem("CTT", tabName = "val_ctt"),
                         menuSubItem("IRT", tabName = "val_irt"),
                         menuSubItem("Reliabilitas", tabName = "val_reliab"),
                         menuSubItem("Validitas Kriteria (FCI-FMCE)", tabName = "val_fmce"),
                         menuSubItem("Q-Matrix Validation", tabName = "val_qmatrix")
                ),
                menuItem("Model Asesmen CDNN", icon = icon("brain"), startExpanded = TRUE,
                         menuSubItem("Optimasi Hyperparameter", tabName = "cdnn_opt"),
                         menuSubItem("Performa Model", tabName = "cdnn_perf"),
                         menuSubItem("Profil Individu", tabName = "cdnn_indiv"),
                         menuSubItem("Profil per Kelompok (PT)", tabName = "cdnn_kelompok")
                ),
                menuItem("Learning Analytics", tabName = "datainput", icon = icon("upload")),
                menuItem("Referensi", tabName = "referensi", icon = icon("book"))
    )
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML(navy_css))),
    tabItems(
      
      # ---------------- PENGANTAR ----------------
      tabItem(tabName = "pengantar",
              h2("CDNN-Dx: Physics Misconception Diagnostic Platform"),
              p("CDNN-Dx: Physics Misconception Diagnostic Platform adalah sebuah platform yang membantu ",
                "pengajar Fisika di pendidikan tinggi mendiagnosis miskonsepsi pada topik Mekanika Newton ",
                "berbasis ", em("Force Concept Inventory"), " (FCI). Platform ini menggunakan model hybrid ",
                em("Cognitive Diagnostic Model"), " dan ", em("Artificial Neural Network"),
                " (akronim CDNN: ", em("Cognitive Diagnostic Neural Network"), "), sehingga selain melaporkan ",
                "hasil diagnosis miskonsepsi, juga sekaligus menyajikan profil penguasaan atribut konsep pada ",
                "materi yang diukur."),
              h4("Force Concept Inventory (FCI)"),
              p("FCI merupakan instrumen tes yang dikembangkan oleh Hestenes dan Halloun pada tahun 1992 di ",
                "Arizona State University, bermula dari pengembangan ", em("Mechanics Diagnostic Test"), " (MDT). ",
                "FCI tersedia dalam versi 1992 (29 item) dan versi 1995 (30 item). Versi 1995 yang telah ",
                "diterjemahkan ke dalam Bahasa Indonesia digunakan dalam penelitian ini. FCI dapat diakses ",
                "melalui laman ", a("physport.org", href = "https://www.physport.org/", target = "_blank"), "."),
              h4("ANN, CDM, dan Q-Matrix"),
              tags$ul(
                tags$li(tags$b("ANN: "), "Multilayer Perceptron (MLP) satu lapisan tersembunyi dengan ",
                        em("weight decay"), " (paket nnet), dilatih dan dievaluasi dengan ", em("nested cross-validation")),
                tags$li(tags$b("CDM: "), "dua tahap, ", em("Generalized Deterministic Input, Noisy-And Gate Model"),
                        " (G-DINA) untuk penguasaan atribut dan DINA untuk kode miskonsepsi, dengan parameter ",
                        "yang dibekukan sehingga mahasiswa baru didiagnosis tanpa estimasi ulang")
              ),
              h4("Sumber Data"),
              p("Data respons jawaban FCI yang digunakan dalam penelitian ini telah dipublikasikan melalui ",
                "Mendeley Data dengan judul \"Students' Multiple Choice Responses for Learning Analytics in ",
                "Physics Education Research (SMCR-LAPER) Dataset\", dapat diakses pada tautan ",
                a("data.mendeley.com/datasets/j6x6n422sh/6",
                  href = "https://data.mendeley.com/datasets/j6x6n422sh/6", target = "_blank"), "."),
              hr(),
              h4("Status Komponen Data"),
              p(em("Ringkasan file pendukung yang berhasil dimuat pada sesi ini:")),
              uiOutput("ringkasan_status")
      ),
      
      # ---------------- DATA PREPARATION ----------------
      tabItem(tabName = "dataprep",
              h3("Research Dataset"),
              h4("Data untuk Model CDNN"),
              p("Data respons jawaban FCI yang digunakan dalam penelitian telah dipublikasikan melalui ",
                "Mendeley Data (lihat tautan pada halaman Pengantar)."),
      ),
      
      # ---------------- VALIDITAS ISI ----------------
      tabItem(tabName = "val_isi",
              h4("Validitas Isi"),
              selectInput("isi_pilih_indeks", "Choice of the index:",
                          choices = c("Aiken's V" = "aiken", "Lawshe's CVR" = "cvr")),
              textOutput("isi_overall"),
              br(),
              DTOutput("tabel_isi_gabungan")
      ),
      
      # ---------------- CFA ----------------
      tabItem(tabName = "val_cfa",
              h4("Validitas Konstruk (CFA)"),
              p(strong("Model: 5-Faktor (Eaton & Willoughby, 2018)")),
              tabBox(width = 12,
                     tabPanel("Model Fit", DTOutput("tabel_cfa_fit")),
                     tabPanel("Unstandardized Estimate", DTOutput("tabel_cfa_unstd")),
                     tabPanel("Standardized Estimate", DTOutput("tabel_cfa_std")),
                     tabPanel("Modification Indices",
                              p(em("Menampilkan 20 indeks modifikasi tertinggi.")), DTOutput("tabel_cfa_mi")),
                     tabPanel("Plot",
                              div(style = "overflow-x: auto;",
                                  plotOutput("plot_cfa_diagram", height = "750px", width = "1400px")))
              )
      ),
      
      # ---------------- CTT ----------------
      tabItem(tabName = "val_ctt",
              h4("Classical Test Theory (CTT)"),
              tabBox(width = 12,
                     tabPanel("Difficulty", DTOutput("tabel_ctt_diff")),
                     tabPanel("Discrimination", DTOutput("tabel_ctt_disc")),
                     tabPanel("Distractor", DTOutput("tabel_ctt_distr"))
              )
      ),
      
      # ---------------- IRT ----------------
      tabItem(tabName = "val_irt",
              h4("Item Response Theory (IRT)"),
              fluidRow(
                column(4, h5("Perbandingan Model"),
                       div(style = "overflow-x: auto;", DTOutput("tabel_irt_comparison")), br(),
                       uiOutput("irt_best_model_text")),
                column(8,
                       selectInput("irt_item_pilih", "Pilih item untuk ICC/IIF:", choices = NULL),
                       plotOutput("plot_icc", height = "280px"),
                       plotOutput("plot_iif", height = "280px"))
              )
      ),
      
      # ---------------- RELIABILITAS ----------------
      tabItem(tabName = "val_reliab",
              h4("Reliabilitas"),
              uiOutput("reliabilitas_ringkasan"),
              DTOutput("tabel_reliabilitas_item")
      ),
      
      # ---------------- FCI vs FMCE ----------------
      tabItem(tabName = "val_fmce",
              h4("Validitas Kriteria (FCI–FMCE)"),
              uiOutput("fci_fmce_teks"),
              plotOutput("plot_fci_fmce", height = "420px")
      ),
      
      # ---------------- Q-MATRIX VALIDATION ----------------
      tabItem(tabName = "val_qmatrix",
              h4("Validasi Q-Matrix"),
              selectInput("qm_pilih_indeks", "Choice of the index:",
                          choices = c("Aiken's V" = "aiken", "Lawshe's CVR" = "cvr")),
              DTOutput("tabel_qm_gabungan")
      ),
      
      # ---------------- OPTIMASI HYPERPARAMETER ----------------
      tabItem(tabName = "cdnn_opt",
              h4("Hasil Resmi (Laporan Disertasi)"),
              p("Perbandingan 4 skema optimasi hyperparameter (RQ2a). Setiap skema memilih size dan decay ",
                "melalui ", em("inner cross-validation"), ", lalu dinilai pada lipatan luar yang tidak ikut ",
                "dipakai memilih (", em("nested CV"), " 5 lipatan, 483 mahasiswa Kondisi B). Skema GRID ",
                "ditetapkan sebelumnya sebagai model utama CDNN."),
              DTOutput("tabel_4skema"),
              hr(),
              h4("Demo Ringan: Simulasi Proses Grid Search"),
              div(class = "well",
                  p(icon("circle-info"),
                    strong(" Catatan: "), "Panel ini menampilkan replay/simulasi dari hasil yang telah ",
                    "dihitung sebelumnya (bukan pelatihan model secara real-time), untuk mengilustrasikan ",
                    "cara kerja Grid Search pada model final: 20 kombinasi size dan decay, masing-masing dinilai ",
                    "dengan rata-rata QWK pada 5 lipatan dalam. Konfigurasi terbaik pada demo ini adalah ",
                    "konfigurasi model CDNN yang dipakai di menu Learning Analytics.")
              ),
              actionButton("mulai_demo", "Mulai Demo", icon = icon("play"), class = "btn-primary"),
              br(), br(),
              textOutput("demo_status"),
              br(),
              DTOutput("demo_table"),
              uiOutput("demo_terbaik")
      ),
      
      # ---------------- PERFORMA MODEL ----------------
      tabItem(tabName = "cdnn_perf",
              radioButtons("kondisi_performa", "Filter data:",
                           choices = c("Kondisi A (tanpa filter waktu)" = "A",
                                       "Kondisi B (dengan filter waktu)" = "B",
                                       "Bandingkan keduanya" = "both"),
                           selected = "B", inline = TRUE),
              uiOutput("ui_performa")
      ),
      
      # ---------------- PROFIL INDIVIDU ----------------
      tabItem(tabName = "cdnn_indiv",
              fluidRow(
                column(3,
                       selectInput("pi_kondisi", "Kondisi:", choices = c("Kondisi B" = "B", "Kondisi A" = "A")),
                       selectInput("pi_pt", "Asal PT:", choices = NULL),
                       selectInput("pi_siswa", "Pilih siswa:", choices = NULL),
                       br(),
                       actionButton("pi_run", "Tampilkan", icon = icon("play"), class = "btn-primary"),
                       br(), br(),
                       downloadButton("unduh_profil_individu", "Unduh file profil Individu",
                                      class = "btn-primary")
                ),
                      column(9,
                       fluidRow(
                         column(6, plotOutput("radar_mastery_individu", height = "380px")),
                         column(6, plotOutput("radar_misc_individu", height = "380px"))
                       ),
                       h4(strong("Interpretasi")),
                       h5(strong("Profil penguasaan atribut konsep:")),
                       uiOutput("teks_mastery_individu"),
                       h5(strong("Profil atribut miskonsepsi:")),
                       uiOutput("teks_misc_individu"),
                       hr(),
                       h4(strong("Rekomendasi Perlakuan untuk Pengajar")),
                       uiOutput("rekomendasi_individu")
                )
              )
      ),
      
      # ---------------- PROFIL PER KELOMPOK (PT) ----------------
      tabItem(tabName = "cdnn_kelompok",
              fluidRow(
                column(3,
                       selectInput("pk_kondisi", "Kondisi:", choices = c("Kondisi B" = "B", "Kondisi A" = "A")),
                       selectInput("pk_kelompok", "Kelompok:", choices = NULL),
                       selectInput("pk_atribut", "Pilih atribut:", choices = NULL),
                       br(),
                       actionButton("pk_run", "Tampilkan", icon = icon("play"), class = "btn-primary")
                ),
                column(9,
                       plotOutput("plot_figure7", height = "420px"),
                       h4(strong("Interpretasi")),
                       uiOutput("teks_interpretasi_kelompok"),
                       hr(),
                       downloadButton("unduh_hasil_kelompok", "Unduh Hasil Analisis (Excel)", class = "btn-primary")
                )
              )
      ),
      
      # ---------------- LEARNING ANALYTICS ----------------
      tabItem(tabName = "datainput",
              h3("Learning Analytics: Diagnosis Kategori Miskonsepsi Mahasiswa Baru"),
              p("Halaman ini menerapkan model CDNN yang telah dilatih untuk mendiagnosis kategori ",
                "miskonsepsi (Rendah/Sedang/Tinggi) dari jawaban FCI mahasiswa baru, lalu menerjemahkannya ",
                "menjadi rekomendasi perlakuan bagi pengajar."),
              uiOutput("la_halaman")
      ),
      
      # ---------------- REFERENSI ----------------
      tabItem(tabName = "referensi",
              tags$head(tags$style(HTML("
                .ref-apa { padding-left: 2em; text-indent: -2em; margin-bottom: 10px; line-height: 1.5; }
              "))),
              h3("Referensi"),
              p("Daftar referensi utama yang mendasari pengembangan CDNN-Dx."),
              
              h4("Instrumen Force Concept Inventory (FCI)"),
              ref_item("Halloun, I., Hake, R., Mosca, E., & Hestenes, D.", 1995,
                       "Force Concept Inventory (Revised)"),
              ref_item("Fazio, C., & Battaglia, O. R.", 2019,
                       "Conceptual understanding of Newtonian mechanics through cluster analysis of FCI student answers",
                       sumber = "International Journal of Science and Mathematics Education, 17",
                       detail = "(8), 1497–1517",
                       doi = "10.1007/s10763-018-09944-1"),
              ref_item("Eaton, P., & Willoughby, S. D.", 2018,
                       "Confirmatory factor analysis applied to the Force Concept Inventory",
                       sumber = "Physical Review Physics Education Research, 14",
                       detail = "(1), 010124",
                       doi = "10.1103/PhysRevPhysEducRes.14.010124"),
              ref_item("Haladyna, T. M., & Downing, S. M.", 1993,
                       "How many options is enough for a multiple-choice test item?",
                       sumber = "Educational and Psychological Measurement, 53",
                       detail = "(4), 999–1010",
                       doi = "10.1177/0013164493053004013"),
              
              h4("Cognitive Diagnostic Model (CDM)"),
              ref_item("Jielili, K., Yao, Z., Zhang, S., Lan, M., & Yao, J.", 2026,
                       "Dual-diagnostic approach for jointly estimating students’ conceptual understanding and misconceptions in forces and motion",
                       sumber = "Physical Review Physics Education Research, 22",
                       detail = "(1), 010133",
                       doi = "10.1103/hrx4-gpd2"),
              ref_item("Kuo, B.-C., Chen, C.-H., & de la Torre, J.", 2018,
                       "A cognitive diagnosis model for identifying coexisting skills and misconceptions",
                       sumber = "Applied Psychological Measurement, 42",
                       detail = "(3), 179–191",
                       doi = "10.1177/0146621617722791"),
              
              h4("Artificial Intelligence untuk Diagnosis Miskonsepsi"),
              ref_item("Demirezen, M. U., Yilmaz, O., & Ince, E.", 2023,
                       "New models developed for detection of misconceptions in physics with artificial intelligence",
                       sumber = "Neural Computing and Applications",
                       doi = "10.1007/s00521-023-08414-2"),
              ref_item("Kökver, Y., Pektaş, H. M., & Çelik, H.", 2024,
                       "Artificial intelligence applications in education: Natural language processing in detecting misconceptions",
                       sumber = "Education and Information Technologies",
                       doi = "10.1007/s10639-024-12919-1"),
              ref_item("Wu, T.-K., Huang, S.-C., & Meng, Y.-R.", 2008,
                       "Evaluation of ANN and SVM classifiers as predictors to the diagnosis of students with learning disabilities",
                       sumber = "Expert Systems with Applications, 34",
                       detail = "(3), 1846–1856",
                       doi = "10.1016/j.eswa.2007.02.026"),
              
              h4("Pemodelan dan Evaluasi"),
              ref_item("de la Torre, J.", 2011, "The generalized DINA model framework",
                       sumber = "Psychometrika, 76", detail = "(2), 179–199", doi = "10.1007/s11336-011-9207-7"),
              ref_item("Venables, W. N., & Ripley, B. D.", 2002, "Modern applied statistics with S (4th ed.)",
                       sumber = "Springer", doi = "10.1007/978-0-387-21706-2"),
              ref_item("Krogh, A., & Hertz, J. A.", 1992, "A simple weight decay can improve generalization",
                       sumber = "Advances in Neural Information Processing Systems, 4", detail = ", 950–957"),
              ref_item("Varma, S., & Simon, R.", 2006, "Bias in error estimation when using cross-validation for model selection",
                       sumber = "BMC Bioinformatics, 7", detail = ", 91", doi = "10.1186/1471-2105-7-91"),
              ref_item("Cawley, G. C., & Talbot, N. L. C.", 2010,
                       "On over-fitting in model selection and subsequent selection bias in performance evaluation",
                       sumber = "Journal of Machine Learning Research, 11", detail = ", 2079–2107"),
              ref_item("Cohen, J.", 1968, "Weighted kappa: Nominal scale agreement with provision for scaled disagreement or partial credit",
                       sumber = "Psychological Bulletin, 70", detail = "(4), 213–220", doi = "10.1037/h0026256"),
              ref_item("Livingston, S. A., & Zieky, M. J.", 1982,
                       "Passing scores: A manual for setting standards of performance on educational and occupational tests",
                       sumber = "Educational Testing Service"),

              h4("Dataset Penelitian"),
              ref_item("Mutmainna", 2025,
                       "Students’ Multiple Choice Responses for Learning Analytics in Physics Education Research (SMCR-LAPER) Dataset (Version 6) [Data set]",
                       sumber = "Mendeley Data",
                       doi = "10.17632/j6x6n422sh.6")
      )
    )
  )
)

# ============================================================
# SERVER
# ============================================================
server <- function(input, output, session) {
  
  output$ringkasan_status <- renderUI({
    kosong <- status_file$Komponen[!status_file$Tersedia]
    if (length(kosong) == 0) {
      div(class = "well", style = "border-left: 4px solid #4CAF50;",
          icon("circle-check"), strong(" Semua komponen file telah tersedia."))
    } else {
      div(class = "well", style = "border-left: 4px solid #C0392B;",
          icon("triangle-exclamation"),
          strong(" Masih terdapat file pendukung yang belum tersedia: "),
          paste(kosong, collapse = ", "))
    }
  })
  
  # ---------- Validitas Isi (gabungan, dipilih via dropdown) ----------
  output$isi_overall <- renderText({
    if (input$isi_pilih_indeks == "aiken") {
      if (is.null(D$val_aiken)) "Data belum tersedia." else paste0("Overall Aiken's V: ", D$val_aiken$overall)
    } else {
      if (is.null(D$val_cvr)) "Data belum tersedia." else paste0("Overall CVR: ", D$val_cvr$overall)
    }
  })
  output$tabel_isi_gabungan <- renderDT({
    df <- if (input$isi_pilih_indeks == "aiken") {
      req(D$val_aiken); D$val_aiken$tabel
    } else {
      req(D$val_cvr); D$val_cvr$tabel
    }
    datatable(df, options = list(pageLength = 10, dom = "tip"), rownames = FALSE, class = "compact stripe")
  })
  
  # ---------- CFA ----------
  cfa_terpilih <- reactive({ D$cfa5 })
  cfa_fitobj_terpilih <- reactive({ D$cfa5_fitobj })
  
  output$tabel_cfa_fit <- renderDT({
    obj <- cfa_terpilih(); req(obj)
    fm <- obj$fit_measures
    df <- data.frame(Indeks = names(fm), Nilai = round(as.numeric(fm), 4))
    datatable(df, options = list(dom = "t", pageLength = 20), rownames = FALSE)
  })
  output$tabel_cfa_unstd <- renderDT({
    fit <- cfa_fitobj_terpilih()
    if (is.null(fit) || !requireNamespace("lavaan", quietly = TRUE))
      return(datatable(data.frame(Info = "Objek fit atau paket 'lavaan' belum tersedia.")))
    df <- lavaan::parameterEstimates(fit)
    df[, sapply(df, is.numeric)] <- round(df[, sapply(df, is.numeric)], 4)
    datatable(df, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })
  output$tabel_cfa_std <- renderDT({
    fit <- cfa_fitobj_terpilih()
    if (is.null(fit) || !requireNamespace("lavaan", quietly = TRUE))
      return(datatable(data.frame(Info = "Objek fit atau paket 'lavaan' belum tersedia.")))
    df <- lavaan::standardizedSolution(fit)
    df[, sapply(df, is.numeric)] <- round(df[, sapply(df, is.numeric)], 4)
    datatable(df, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })
  output$tabel_cfa_mi <- renderDT({
    fit <- cfa_fitobj_terpilih()
    if (is.null(fit) || !requireNamespace("lavaan", quietly = TRUE))
      return(datatable(data.frame(Info = "Objek fit atau paket 'lavaan' belum tersedia.")))
    df <- lavaan::modificationIndices(fit)
    df <- df[order(-df$mi), ][1:min(20, nrow(df)), ]
    df[, sapply(df, is.numeric)] <- round(df[, sapply(df, is.numeric)], 4)
    datatable(df, options = list(dom = "t", scrollX = TRUE), rownames = FALSE)
  })
  output$plot_cfa_diagram <- renderPlot({
    fit <- cfa_fitobj_terpilih()
    if (is.null(fit)) { plot.new(); text(0.5, 0.5, "Objek fit belum tersedia."); return(invisible()) }
    if (!requireNamespace("semPlot", quietly = TRUE)) {
      plot.new()
      text(0.5, 0.5, "Paket 'semPlot' belum terpasang.\nJalankan install.packages(\"semPlot\").", cex = 1.1)
      return(invisible())
    }
    semPlot::semPaths(fit, whatLabels = "std", layout = "tree", rotation = 2,
                      residuals = FALSE, intercepts = FALSE, thresholds = FALSE,
                      edge.label.cex = 0.8, edge.label.position = 0.65,
                      sizeMan = 4, sizeMan2 = 2.2, sizeLat = 7, nCharNodes = 0,
                      label.cex = 0.9, asize = 1.5, curve = 2.5,
                      edge.color = "gray40", fade = FALSE,
                      mar = c(2, 6, 2, 4),
                      color = list(lat = "#1F3864", man = "#EDF0F7"))
  }, height = 1100, width = 900)
  
  # ---------- CTT ----------
  output$tabel_ctt_diff  <- renderDT({ req(D$ctt_diff);  datatable(D$ctt_diff,  rownames = FALSE) })
  output$tabel_ctt_disc  <- renderDT({ req(D$ctt_disc);  datatable(D$ctt_disc,  rownames = FALSE) })
  # [UBAH] Analisis pengecoh ditampilkan sebagai ringkasan per butir, tanpa huruf opsi dan
  # tanpa kunci, agar kunci jawaban FCI tidak dapat dibaca dari aplikasi. Kriteria berfungsi
  # (Haladyna & Downing, 1993) dipilih minimal 5% kelompok bawah dan lebih banyak dipilih
  # kelompok bawah daripada kelompok atas.
  output$tabel_ctt_distr <- renderDT({
    req(D$ctt_distr)
    x <- as.data.frame(D$ctt_distr); nm <- names(x)
    k_item <- nm[grepl("^item", nm, ignore.case = TRUE)][1]
    k_opsi <- nm[grepl("option|opsi", nm, ignore.case = TRUE)][1]
    k_key  <- nm[grepl("key|kunci", nm, ignore.case = TRUE)][1]
    k_up   <- nm[grepl("upper|atas", nm, ignore.case = TRUE)][1]
    k_lo   <- nm[grepl("lower|bawah", nm, ignore.case = TRUE)][1]
    validate(need(!anyNA(c(k_item, k_opsi, k_key, k_up, k_lo)), "Struktur tabel pengecoh tidak dikenali."))
    pg <- x[as.character(x[[k_opsi]]) != as.character(x[[k_key]]), ]
    pg$fungsi <- pg[[k_lo]] >= 0.05 & pg[[k_lo]] > pg[[k_up]]
    it <- unique(as.character(x[[k_item]]))
    tb <- data.frame(
      Butir = it,
      Jumlah_pengecoh = as.integer(table(factor(pg[[k_item]], it))),
      Pengecoh_berfungsi = as.integer(tapply(pg$fungsi, factor(pg[[k_item]], it), sum)),
      stringsAsFactors = FALSE)
    tb$Persentase_berfungsi <- round(100 * tb$Pengecoh_berfungsi / tb$Jumlah_pengecoh, 1)
    datatable(tb, rownames = FALSE, options = list(pageLength = 15),
              caption = htmltools::tags$caption(style = "caption-side: bottom; color: #555;",
                "Pengecoh berfungsi jika dipilih minimal 5% kelompok bawah dan lebih banyak dipilih kelompok bawah ",
                "daripada kelompok atas (Haladyna & Downing, 1993). Huruf opsi dan kunci tidak ditampilkan ",
                "untuk menjaga kerahasiaan instrumen FCI."))
  })
  
  # ---------- IRT ----------
  output$tabel_irt_comparison <- renderDT({
    req(D$irt)
    df <- as.data.frame(D$irt$perbandingan)
    # Pindahkan kolom Model ke paling kiri
    if ("Model" %in% names(df)) df <- df[, c("Model", setdiff(names(df), "Model"))]
    # Format p-value: < 0.001 atau 3 desimal; baris pembanding (1PL) dibiarkan kosong
    if ("p" %in% names(df)) {
      p_num <- suppressWarnings(as.numeric(df$p))
      df$p <- ifelse(is.na(p_num), "", ifelse(p_num < 0.001, "< 0.001", sprintf("%.3f", p_num)))
    }
    # Bulatkan semua kolom angka ke 2 desimal
    num <- sapply(df, is.numeric)
    df[num] <- lapply(df[num], round, 2)
    datatable(df, options = list(dom = "t", scrollX = TRUE, ordering = FALSE), rownames = FALSE)
  })
  output$irt_best_model_text <- renderUI({
    req(D$irt)
    tagList(p(strong("Model terbaik: "), D$irt$model_terbaik),
            p(strong("Reliabilitas empiris: "), D$irt$reliabilitas))
  })
  model_irt_terpilih <- reactive({
    req(D$irt)
    lst <- list(`1PL` = D$irt$mod_1pl, `2PL` = D$irt$mod_2pl, `3PL` = D$irt$mod_3pl)
    lst[[D$irt$model_terbaik]]
  })
  # Daftar item diambil dari model IRT itu sendiri (bukan ditulis tetap 1-30)
  observe({
    req(D$irt)
    mod <- model_irt_terpilih()
    n_item <- 30; nama_item <- paste0("Item ", 1:30)
    if (!is.null(mod) && requireNamespace("mirt", quietly = TRUE)) {
      n_item <- tryCatch(mirt::extract.mirt(mod, "nitems"), error = function(e) 30)
      nama_item <- tryCatch(mirt::extract.mirt(mod, "itemnames"), error = function(e) paste0("Item ", seq_len(n_item)))
    }
    updateSelectInput(session, "irt_item_pilih", choices = aman_setnames(seq_len(n_item), nama_item))
  })
  # Plot per item memakai mirt::itemplot() -- fungsi yang diekspor resmi oleh mirt
  plot_item_irt <- function(tipe, judul) {
    req(D$irt, input$irt_item_pilih)
    if (!requireNamespace("mirt", quietly = TRUE)) {
      plot.new(); text(0.5, 0.5, "Paket 'mirt' diperlukan untuk plot ini."); return(invisible())
    }
    mod <- model_irt_terpilih()
    if (is.null(mod)) { plot.new(); text(0.5, 0.5, "Objek model IRT tidak ditemukan."); return(invisible()) }
    i <- as.integer(input$irt_item_pilih)
    nama <- tryCatch(mirt::extract.mirt(mod, "itemnames")[i], error = function(e) paste0("Item ", i))
    print(mirt::itemplot(mod, item = i, type = tipe, main = paste0(judul, " - ", nama)))
  }
  output$plot_icc <- renderPlot({ plot_item_irt("trace", "ICC") })
  output$plot_iif <- renderPlot({ plot_item_irt("info",  "IIF") })
  
  # ---------- Reliabilitas ----------
  output$reliabilitas_ringkasan <- renderUI({
    req(D$reliabilitas)
    rt <- D$reliabilitas$ringkasan_total
    tagList(
      p(strong("Cronbach's Alpha (raw): "), round(rt$raw_alpha, 3)),
      p(strong("Standardized Alpha: "), round(rt$std.alpha, 3)),
      p(strong("Guttman's G6 (smc): "), round(rt$`G6(smc)`, 3)),
      p(strong("Average r: "), round(rt$average_r, 3))
    )
  })
  output$tabel_reliabilitas_item <- renderDT({
    req(D$reliabilitas)
    tb <- as.data.frame(D$reliabilitas$item_stats)
    tb <- tb[, setdiff(names(tb), "n"), drop = FALSE]                      # kolom n tidak ditampilkan
    num <- vapply(tb, is.numeric, logical(1)); tb[num] <- lapply(tb[num], round, 3)
    datatable(tb, options = list(pageLength = 15), rownames = TRUE)
  })
  
  # ---------- FCI vs FMCE ----------
  output$fci_fmce_teks <- renderUI({
    req(D$fci_fmce)
    r    <- as.numeric(D$fci_fmce$korelasi)
    pval <- as.numeric(D$fci_fmce$p_value)
    alpha <- 0.05
    simbol <- if (grepl("spearman", tolower(D$fci_fmce$metode))) "ρ" else "r"
    
    # Kekuatan korelasi mengikuti kriteria Cohen (1988)
    arah <- if (r >= 0) "positif" else "negatif"
    kekuatan <- if (abs(r) < 0.10) "sangat lemah" else if (abs(r) < 0.30) "lemah" else
      if (abs(r) < 0.50) "sedang" else "kuat"
    teks_p <- if (pval < 0.001) "p < 0.001" else paste0("p = ", round(pval, 3))
    statistik <- paste0("(", simbol, " = ", round(r, 3), ", ", teks_p, ")")
    
    kalimat <- if (pval >= alpha) {
      paste0("Hasil uji korelasi tidak menunjukkan hubungan yang signifikan antara skor FCI dan FMCE ",
             statistik, ", sehingga bukti validitas kriteria belum dapat disimpulkan dari data ini.")
    } else if (r < 0) {
      paste0("Hasil uji korelasi menunjukkan hubungan negatif yang signifikan dengan kekuatan ", kekuatan,
             " ", statistik, ". Arah hubungan ini tidak sesuai harapan dan perlu ditelaah lebih lanjut.")
    } else if (abs(r) < 0.30) {
      paste0("Hasil uji korelasi menunjukkan hubungan positif yang signifikan namun dengan kekuatan ",
             kekuatan, " ", statistik, " antara skor FCI dan FMCE. Arah hubungan mendukung validitas ",
             "kriteria FCI, tetapi kekuatannya yang terbatas menunjukkan bahwa kedua instrumen tidak ",
             "sepenuhnya mengukur aspek yang sama.")
    } else {
      paste0("Hasil uji korelasi menunjukkan hubungan positif yang signifikan dengan kekuatan ", kekuatan,
             " ", statistik, " antara skor FCI dan FMCE, mendukung validitas kriteria FCI dalam ",
             "mengukur pemahaman konseptual mekanika Newton.")
    }
    
    tagList(
      p(strong("Metode: "), tools::toTitleCase(D$fci_fmce$metode)),
      p(strong(paste0("Koefisien korelasi (", simbol, "): ")), round(r, 3)),
      p(strong("p-value: "), format.pval(pval, digits = 4)),
      p(kalimat)
    )
  })
  output$plot_fci_fmce <- renderPlot({
    req(D$fci_fmce)
    ggplot(D$fci_fmce$data, aes(x = FCI_Score, y = FMCE_Score)) +
      geom_point(alpha = 0.6, color = "#1F3864") +
      geom_smooth(method = "lm", se = TRUE, color = "#C0504D") +
      labs(title = "FCI vs FMCE Scores (Predictive Validity)", x = "FCI Score", y = "FMCE Score") +
      theme_minimal(base_size = 12)
  })
  
  # ---------- Q-Matrix Validation ----------
  # ---------- Q-Matrix Validation (gabungan, dipilih via dropdown) ----------
  output$tabel_qm_gabungan <- renderDT({
    df <- if (input$qm_pilih_indeks == "aiken") {
      req(D$qm_aiken); D$qm_aiken$tabel_aiken
    } else {
      req(D$qm_cvr); D$qm_cvr$tabel_cvr
    }
    datatable(df, options = list(pageLength = 10, dom = "tip"), rownames = FALSE, class = "compact stripe")
  })
  
  # ---------- Optimasi Hyperparameter (Hasil Resmi) ----------
  output$tabel_4skema <- renderDT({
    req(D$tabel4skema); datatable(D$tabel4skema, options = list(dom = "t"), rownames = FALSE)
  })
  
  # ---------- Demo Ringan (replay, BUKAN training real-time) ----------
  grid_demo_df <- reactive({ buat_tabel_grid(D$riwayat_grid) })
  
  demo_counter <- reactiveVal(0)
  demo_running <- reactiveVal(FALSE)
  
  observeEvent(input$mulai_demo, {
    req(grid_demo_df())
    demo_counter(0)
    demo_running(TRUE)
  })
  
  observe({
    req(demo_running())
    invalidateLater(300, session)
    isolate({
      total <- nrow(grid_demo_df())
      cur <- demo_counter()
      if (cur < total) demo_counter(cur + 1) else demo_running(FALSE)
    })
  })
  
  output$demo_status <- renderText({
    df <- grid_demo_df()
    if (is.null(df)) return("Data riwayat_grid_cv.rds belum tersedia.")
    cur <- demo_counter()
    if (cur == 0) "Klik \"Mulai Demo\" untuk melihat simulasi proses pencarian konfigurasi."
    else if (cur >= nrow(df) && !demo_running()) paste0("Selesai — ", nrow(df), " konfigurasi telah dievaluasi.")
    else paste0("Mengevaluasi konfigurasi ", cur, " dari ", nrow(df), ": ", df$Config[cur])
  })
  
  output$demo_table <- renderDT({
    df <- grid_demo_df(); req(df)
    cur <- demo_counter(); req(cur > 0)
    shown <- df[seq_len(cur), c("Config", "QWK_dalam")]
    names(shown) <- c("Konfigurasi", "QWK rata-rata (inner CV)")
    datatable(shown, options = list(dom = "t", pageLength = 30), rownames = FALSE)
  })
  
  output$demo_terbaik <- renderUI({
    df <- grid_demo_df(); req(df)
    cur <- demo_counter(); req(cur > 0)
    shown <- df[seq_len(cur), ]
    baris <- shown[which.max(shown$QWK_dalam), ]
    div(class = "well",
        strong("Konfigurasi terbaik sejauh ini: "),
        paste0(baris$Config, " — QWK = ", sprintf("%.3f", baris$QWK_dalam)))
  })
  
  # ---------- Performa Model ----------
  nilai_qwk <- function(e) if (!is.null(e$qwk)) e$qwk else if (!is.null(e$metrik)) unname(e$metrik["QWK"]) else NA
  buat_ringkasan_eval <- function(eval_obj, label) {
    if (is.null(eval_obj)) return(NULL)
    ci <- eval_obj$ci_qwk
    data.frame(Kondisi = label,
               QWK = if (is.null(ci)) round(nilai_qwk(eval_obj), 3) else
                 sprintf("%.3f [%.3f, %.3f]", nilai_qwk(eval_obj), ci[1], ci[2]),
               Akurasi = paste0(round(eval_obj$cm$overall["Accuracy"] * 100, 1), "%"),
               F1_Macro = round(mean(eval_obj$cm$byClass[, "F1"], na.rm = TRUE), 3),
               Kappa = round(eval_obj$cm$overall["Kappa"], 3),
               AUC_rata2 = round(mean(eval_obj$auc_vals, na.rm = TRUE), 3))
  }
  # Baris = label rujukan, kolom = prediksi, persen per baris; Rendah di sudut kiri bawah
  plot_cm <- function(eval_obj, label) {
    cm_df <- as.data.frame(eval_obj$cm$table); colnames(cm_df) <- c("Prediksi", "Aktual", "N")
    cm_df$Persen <- 100 * cm_df$N / ave(cm_df$N, cm_df$Aktual, FUN = sum)
    lv <- levels(cm_df$Aktual)
    ggplot(cm_df, aes(x = Prediksi, y = Aktual, fill = Persen)) +
      geom_tile(color = "white", linewidth = 1) +
      geom_text(aes(label = sprintf("%d\n(%.1f%%)", N, Persen)), size = 4.2, fontface = "bold", color = "#1F3864") +
      scale_fill_gradient(low = "#EAF1FB", high = "#5B7DB8", limits = c(0, 100)) +
      scale_y_discrete(limits = lv) + scale_x_discrete(limits = lv) +
      labs(title = paste0("Confusion Matrix — ", label), subtitle = "Persentase per baris label rujukan",
           x = "Prediksi CDNN", y = "Label rujukan CDM") +
      theme_minimal(base_size = 11) + theme(legend.position = "none", panel.grid = element_blank())
  }
  plot_roc <- function(eval_obj, label) {
    kelas <- names(eval_obj$roc_list)
    p <- ggplot() + geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray60")
    for (k in kelas) {
      rk <- eval_obj$roc_list[[k]]; if (is.null(rk)) next
      df_roc <- data.frame(FPR = 1 - rk$specificities, TPR = rk$sensitivities,
                           Kelas = paste0(k, " (AUC=", round(eval_obj$auc_vals[k], 3), ")"))
      p <- p + geom_line(data = df_roc, aes(x = FPR, y = TPR, color = Kelas), linewidth = 1)
    }
    p + labs(title = paste0("Kurva ROC — ", label), x = "False Positive Rate", y = "True Positive Rate") +
      theme_minimal(base_size = 11) + theme(legend.position = "bottom")
  }
  
  # ---------- Kartu statistik besar (gaya "Laporan Akurasi Model") ----------
  kartu_akurasi <- function(eval_obj) {
    if (is.null(eval_obj)) return(div(em("Data belum tersedia.")))
    # angka ditampilkan dengan jumlah desimal tetap (0.830, bukan 0.83; 83.0%, bukan 83%)
    acc     <- sprintf("%.1f", eval_obj$cm$overall["Accuracy"] * 100)
    f1      <- sprintf("%.3f", mean(eval_obj$cm$byClass[, "F1"], na.rm = TRUE))
    qwk     <- sprintf("%.3f", nilai_qwk(eval_obj))
    auc_avg <- sprintf("%.3f", mean(eval_obj$auc_vals, na.rm = TRUE))
    tagList(
      valueBox(qwk, "QWK (metrik utama)", icon = icon("star"), color = "blue", width = 3),
      valueBox(paste0(acc, "%"), "Akurasi", icon = icon("bullseye"), color = "light-blue", width = 3),
      valueBox(f1, "F1 Macro", icon = icon("chart-line"), color = "teal", width = 3),
      valueBox(auc_avg, "AUC (rata-rata kelas)", icon = icon("chart-area"), color = "olive", width = 3)
    )
  }
  
  output$ui_performa <- renderUI({
    if (input$kondisi_performa == "both") {
      tagList(
        h4("Kondisi A"),
        fluidRow(kartu_akurasi(D$eval_A)),
        h4("Kondisi B"),
        fluidRow(kartu_akurasi(D$eval_B)),
        h4("Tabel Perbandingan"),
        DTOutput("tabel_ring_both"),
        fluidRow(
          column(6, plotOutput("cm_A", height = "320px"), plotOutput("roc_A", height = "320px")),
          column(6, plotOutput("cm_B", height = "320px"), plotOutput("roc_B", height = "320px"))
        ))
    } else {
      eo <- if (input$kondisi_performa == "A") D$eval_A else D$eval_B
      tagList(
        fluidRow(kartu_akurasi(eo)),
        DTOutput("tabel_ring_single"),
        plotOutput("cm_single", height = "350px"), plotOutput("roc_single", height = "350px"),
        if (input$kondisi_performa == "B") tagList(
          h4("Perbandingan dengan Baseline (Kondisi B)"),
          p("Selisih QWK CDNN dikurangi baseline, dengan selang kepercayaan bootstrap 95%. ",
            "Selang yang tidak memuat 0 menunjukkan perbedaan yang bermakna."),
          DTOutput("tabel_baseline")))
    }
  })
  output$tabel_baseline <- renderDT({
    req(D$baseline)
    b <- D$baseline
    kolom <- intersect(c("Model", "QWK", "QWK_CI95", "Akurasi", "F1_makro", "Selisih_QWK_utama_minus_model"), names(b))
    b <- b[, kolom, drop = FALSE]
    names(b) <- c(Model = "Model", QWK = "QWK", QWK_CI95 = "CI 95%", Akurasi = "Akurasi",
                  F1_makro = "F1 makro", Selisih_QWK_utama_minus_model = "Selisih QWK CDNN - model [CI]")[kolom]
    datatable(b, options = list(dom = "t", pageLength = 20), rownames = FALSE)
  })
  output$tabel_ring_both <- renderDT({
    ring <- rbind(buat_ringkasan_eval(D$eval_A, "A"), buat_ringkasan_eval(D$eval_B, "B"))
    req(ring); datatable(ring, options = list(dom = "t"), rownames = FALSE)
  })
  output$cm_A <- renderPlot({ req(D$eval_A); plot_cm(D$eval_A, "Kondisi A") })
  output$roc_A <- renderPlot({ req(D$eval_A); plot_roc(D$eval_A, "Kondisi A") })
  output$cm_B <- renderPlot({ req(D$eval_B); plot_cm(D$eval_B, "Kondisi B") })
  output$roc_B <- renderPlot({ req(D$eval_B); plot_roc(D$eval_B, "Kondisi B") })
  output$tabel_ring_single <- renderDT({
    eo <- if (input$kondisi_performa == "A") D$eval_A else D$eval_B
    req(eo); datatable(buat_ringkasan_eval(eo, input$kondisi_performa), options = list(dom = "t"), rownames = FALSE)
  })
  output$cm_single <- renderPlot({
    eo <- if (input$kondisi_performa == "A") D$eval_A else D$eval_B
    req(eo); plot_cm(eo, paste0("Kondisi ", input$kondisi_performa))
  })
  output$roc_single <- renderPlot({
    eo <- if (input$kondisi_performa == "A") D$eval_A else D$eval_B
    req(eo); plot_roc(eo, paste0("Kondisi ", input$kondisi_performa))
  })
  
  # ---------- Profil Individu ----------
  cdm_pi <- reactive({ if (input$pi_kondisi == "B") D$cdm_B else D$cdm_A })
  
  observe({
    dem <- tryCatch(cdm_pi()$demografi, error = function(e) NULL)
    if (is.null(dem) || is.null(dem$PT) || length(dem$PT) == 0) {
      updateSelectInput(session, "pi_pt", choices = c("Semua PT" = "all")); return()
    }
    pt_vals <- sort(unique(dem$PT))
    updateSelectInput(session, "pi_pt", choices = c("Semua PT" = "all", aman_setnames(pt_vals, paste0("PT ", pt_vals))))
  })
  observe({
    dem <- tryCatch(cdm_pi()$demografi, error = function(e) NULL)
    req(input$pi_pt)
    if (is.null(dem) || is.null(dem$ID)) { updateSelectInput(session, "pi_siswa", choices = character(0)); return() }
    ids <- if (input$pi_pt == "all") dem$ID else dem$ID[as.character(dem$PT) == input$pi_pt]
    updateSelectInput(session, "pi_siswa", choices = ids)
  })
  
  # Hanya diperbarui saat tombol "Tampilkan" diklik -- bukan otomatis
  pi_terpilih <- eventReactive(input$pi_run, {
    obj <- if (input$pi_kondisi == "B") D$cdm_B else D$cdm_A
    validate(need(!is.null(obj), "Data untuk kondisi ini belum tersedia."))
    validate(need(!is.null(input$pi_siswa) && input$pi_siswa != "", "Pilih siswa terlebih dahulu."))
    validate(need(input$pi_siswa %in% rownames(obj$mastery_prob_mp),
                  paste0("ID '", input$pi_siswa, "' tidak ditemukan pada data profil (mastery_prob_mp).")))
    list(obj = obj, siswa = input$pi_siswa)
  }, ignoreNULL = TRUE)
  
  output$radar_mastery_individu <- renderPlot({
    sel <- pi_terpilih(); req(sel)
    plot_radar_penguasaan(sel$obj, sel$siswa)
  })
  output$radar_misc_individu <- renderPlot({
    sel <- pi_terpilih(); req(sel)
    plot_radar_miskonsepsi(sel$obj, sel$siswa)
  })
  output$teks_mastery_individu <- renderUI({
    sel <- pi_terpilih(); req(sel)
    y1 <- sel$obj$y1[sel$siswa, ]
    dikuasai <- konsep_cols[y1 == 1]
    if (length(dikuasai) == 0) p("Belum ada atribut konsep yang dikuasai.")
    else tags$ol(lapply(dikuasai, function(a) tags$li(nama_atribut(a))))
  })
  output$teks_misc_individu <- renderUI({
    sel <- pi_terpilih(); req(sel)
    k_cdm  <- ambil_y2(sel$obj, sel$siswa)
    k_cdnn <- if (!is.null(sel$obj$y2_cdnn)) unname(sel$obj$y2_cdnn[sel$siswa]) else NA
    n_kode <- if (!is.null(sel$obj$n_kode)) unname(sel$obj$n_kode[sel$siswa]) else NA
    nilai <- sel$obj$misc_prob_mp[sel$siswa, ]
    kode  <- if (!is.null(sel$obj$misc_kode)) sel$obj$misc_kode[sel$siswa, ] else NULL
    top_kode <- kode_menonjol(nilai, kode, maks = Inf)
    # Satu keputusan kategori. CDNN dipakai bila tersedia, selain itu kategori dari kode CDM.
    kategori <- if (is.na(k_cdnn)) as.character(k_cdm) else k_cdnn
    dekat_batas <- !is.na(k_cdnn) && k_cdnn != as.character(k_cdm)
    tagList(
      p(strong(paste0("Kategori miskonsepsi: ", kategori))),
      generate_interpretasi_individu(top_kode))
  })
  output$rekomendasi_individu <- renderUI({
    sel <- pi_terpilih(); req(sel)
    kategori <- ambil_kategori(sel$obj, sel$siswa)
    y1 <- sel$obj$y1[sel$siswa, ]
    belum <- konsep_cols[y1 != 1]
    kode <- if (!is.null(sel$obj$misc_kode)) sel$obj$misc_kode[sel$siswa, ] else NULL
    top_kode <- kode_menonjol(sel$obj$misc_prob_mp[sel$siswa, ], kode, maks = Inf)
    generate_rekomendasi_individu(kategori, belum, top_kode)
  })
  output$unduh_profil_individu <- downloadHandler(
    filename = function() paste0("Profil_Individu_", input$pi_siswa, "_Kondisi", input$pi_kondisi, ".pdf"),
    content = function(file) {
      obj <- if (input$pi_kondisi == "B") D$cdm_B else D$cdm_A
      req(obj, input$pi_siswa, input$pi_siswa %in% rownames(obj$mastery_prob_mp))
      d <- data_profil_individu(obj, input$pi_siswa, input$pi_kondisi)
      tulis_pdf_profil(file, d)
    }
  )
  
  # ---------- Profil per Kelompok (PT) ----------
  cdm_pk <- reactive({ if (input$pk_kondisi == "B") D$cdm_B else D$cdm_A })
  
  observe({
    dem <- tryCatch(cdm_pk()$demografi, error = function(e) NULL)
    pilihan <- c("Seluruh Populasi (Data Model)" = "all")
    if (!is.null(dem) && !is.null(dem$PT) && length(dem$PT) > 0) {
      pt_vals <- sort(unique(dem$PT))
      pilihan <- c(pilihan, aman_setnames(as.character(pt_vals), paste0("PT ", pt_vals)))
    }
    updateSelectInput(session, "pk_kelompok", choices = pilihan)
  })
  observe({
    if (length(konsep_cols) == 0) return()
    updateSelectInput(session, "pk_atribut",
                      choices = aman_setnames(konsep_cols, paste0(konsep_cols, " — ", nama_atribut(konsep_cols))))
  })
  
  data_populasi_pk <- eventReactive(input$pk_run, {
    obj <- if (input$pk_kondisi == "B") D$cdm_B else D$cdm_A
    validate(need(!is.null(obj), "Data untuk kondisi ini belum tersedia."))
    validate(need(!is.null(obj$mastery_prob_mp) && nrow(obj$mastery_prob_mp) > 0,
                  "mastery_prob_mp kosong pada berkas ini -- data tidak dapat ditampilkan."))
    kode_all <- if (!is.null(obj$misc_kode)) obj$misc_kode else (obj$misc_prob_mp >= 0.5) * 1
    y1_all   <- as.matrix(obj$y1); rownames(y1_all) <- rownames(obj$mastery_prob_mp)
    if (input$pk_kelompok == "all") {
      ids <- rownames(obj$mastery_prob_mp)
      list(mastery = obj$mastery_prob_mp, misc = obj$misc_prob_mp, kode = kode_all[ids, , drop = FALSE],
           prev = if (!is.null(obj$misc_prevalensi)) as.matrix(obj$misc_prevalensi)[ids, , drop = FALSE] else NULL,
           ni = if (!is.null(obj$manifes_ni)) obj$manifes_ni[ids, , drop = FALSE] else NULL,
           y1 = y1_all[ids, , drop = FALSE], atribut = input$pk_atribut, subset = "semua",
           y2 = ambil_kategori(obj, ids), ids = ids)
    } else {
      dem <- obj$demografi
      validate(need(!is.null(dem) && !is.null(dem$PT), "Data demografi (PT) tidak tersedia pada berkas ini."))
      idx <- dem$ID[as.character(dem$PT) == input$pk_kelompok]
      idx <- intersect(as.character(idx), rownames(obj$mastery_prob_mp))
      validate(need(length(idx) > 0, "Tidak ada data mahasiswa untuk PT ini pada data profil."))
      list(mastery = obj$mastery_prob_mp[idx, , drop = FALSE],
           misc = obj$misc_prob_mp[idx, , drop = FALSE], kode = kode_all[idx, , drop = FALSE],
           prev = if (!is.null(obj$misc_prevalensi)) as.matrix(obj$misc_prevalensi)[idx, , drop = FALSE] else NULL,
           ni = if (!is.null(obj$manifes_ni)) obj$manifes_ni[idx, , drop = FALSE] else NULL,
           y1 = y1_all[idx, , drop = FALSE], atribut = input$pk_atribut, subset = "semua",
           y2 = ambil_kategori(obj, idx), ids = idx)
    }
  }, ignoreNULL = TRUE)
  
  kode_terkait_atribut <- function(a) {
    qm <- D$qmatrix_stage2; if (is.null(qm)) return(character(0))
    if (!is.null(qm$kode_per_atribut)) return(qm$kode_per_atribut[[a]])   # struktur Stage 2 model
    item_a <- qm$item_cols[qm$Q_item_v1[, a] == 1]
    misc_a <- c()
    for (it in item_a) {
      idx_rows <- grep(paste0("^", it, "_"), rownames(qm$mat_v1))
      sub <- qm$mat_v1[idx_rows, qm$misc_cols, drop = FALSE]
      misc_a <- union(misc_a, qm$misc_cols[colSums(sub) > 0])
    }
    misc_a
  }
  
  fig7_data <- reactive({
    pop <- data_populasi_pk(); a <- pop$atribut
    # [UBAH] G3: Stage 2 berlaku untuk semua mahasiswa; subset non-master tetap tersedia sebagai pilihan
    idx <- if (identical(pop$subset, "nonmaster")) rownames(pop$y1)[pop$y1[, a] == 0] else rownames(pop$y1)
    n_nm <- length(idx)
    validate(need(n_nm > 0, "Tidak ada mahasiswa pada subset terpilih untuk atribut ini."))
    if (is.null(D$qmatrix_stage2)) validate(need(FALSE, "qmatrix_stage2.rds belum tersedia."))
    misc_a <- kode_terkait_atribut(a)
    validate(need(length(misc_a) > 0, "Tidak ditemukan kode miskonsepsi terkait atribut ini."))
    # [UBAH] Estimasi prevalensi berbasis model (rata-rata peluang posterior CDM).
    # Kode tidak teridentifikasi: proporsi mahasiswa yang memilih opsinya.
    dasar <- if (!is.null(pop$prev)) pop$prev else pop$kode
    prop_kode <- colMeans(dasar[idx, misc_a, drop = FALSE], na.rm = TRUE)
    urutan <- misc_a[order(as.numeric(gsub("[^0-9]", "", misc_a)))]
    ni <- kode_ni_global()
    list(df = data.frame(Kode = factor(urutan, levels = rev(urutan)), Prob = as.numeric(prop_kode[urutan]),
                         Label = ifelse(urutan %in% ni, sprintf("%.2f*", prop_kode[urutan]),
                                        sprintf("%.2f", prop_kode[urutan]))),
         ada_ni = any(urutan %in% ni), berbasis_model = !is.null(pop$prev),
         n = n_nm, atribut = a, subset = pop$subset,
         top3 = setdiff(names(sort(prop_kode[prop_kode > 0], decreasing = TRUE)), ni)[seq_len(min(3, sum(prop_kode > 0)))])
  })
  
  output$plot_figure7 <- renderPlot({
    fd <- fig7_data()
    ggplot(fd$df, aes(x = Kode, y = Prob)) +
      geom_col(fill = "#E8703A", width = 0.7) +
      geom_text(aes(label = Label), hjust = -0.15, size = 3) +
      coord_flip() +
      scale_y_continuous(limits = c(0, 1.1), breaks = seq(0, 1, 0.2)) +
      labs(title = paste0(fd$atribut, " \u2022 Estimasi prevalensi miskonsepsi"),
           subtitle = paste0("Rata-rata peluang CDM, semua mahasiswa, N = ", fd$n,
                             if (fd$ada_ni) " | * proporsi mahasiswa yang memilih opsinya" else ""),
           x = NULL, y = "Estimasi prevalensi") +
      theme_minimal(base_size = 11) +
      theme(panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank())
  })
  output$teks_interpretasi_kelompok <- renderUI({
    fd <- fig7_data(); generate_interpretasi_populasi(fd$atribut, stats::na.omit(fd$top3))
  })
  
  # ---------- Unduh hasil analisis kelompok (Excel) ----------
  has_writexl <- requireNamespace("writexl", quietly = TRUE)
  output$unduh_hasil_kelompok <- downloadHandler(
    filename = function() paste0("Hasil_Analisis_CDNN-Dx_", Sys.Date(), if (has_writexl) ".xlsx" else ".csv"),
    content = function(file) {
      pop <- data_populasi_pk()
      interpretasi <- vapply(pop$ids, function(sid) {
        top_kode <- kode_menonjol(pop$misc[sid, ], pop$kode[sid, ], maks = 3)
        if (length(top_kode) == 0 || is.null(D$kamus_misc)) return("-")
        idx <- match(top_kode, D$kamus_misc$Kode_M)
        deskripsi <- D$kamus_misc$Deskripsi_Miskonsepsi[idx[!is.na(idx)]]
        if (length(deskripsi) == 0) "-" else paste(deskripsi, collapse = "; ")
      }, character(1))
      kode_teks <- vapply(pop$ids, function(sid) {
        k <- names(which(pop$kode[sid, ] == 1)); if (length(k) == 0) "-" else paste(k, collapse = ", ") }, character(1))
      belum_teks <- vapply(pop$ids, function(sid) {
        b <- colnames(pop$y1)[pop$y1[sid, ] == 0]; if (length(b) == 0) "-" else paste(b, collapse = ", ") }, character(1))
      df_export <- data.frame(
        No = seq_along(pop$ids),
        ID_Siswa = pop$ids,
        Kategori_Miskonsepsi = as.character(pop$y2),
        Atribut_Belum_Dikuasai = belum_teks,
        Kode_Miskonsepsi_Final = kode_teks,
        Interpretasi_Miskonsepsi = interpretasi
      )
      df_export <- rapikan_kolom(df_export)
      if (has_writexl) writexl::write_xlsx(df_export, file) else write.csv(df_export, file, row.names = FALSE)
    }
  )

  # ---------- Learning Analytics: akses terbatas (login pengajar) ----------
  # Akun disimpan di akun_pengajar.rds (dibuat dengan buat_akun_pengajar.R), berisi
  # user, salt dan hash SHA-256 kata sandi. Tanpa file akun, menu ini terkunci.
  la_masuk <- reactiveVal(FALSE); la_gagal <- reactiveVal(0L)
  cek_akun <- function(u, pw) {
    if (!file.exists("akun_pengajar.rds") || !requireNamespace("digest", quietly = TRUE)) return(FALSE)
    ak <- readRDS("akun_pengajar.rds"); i <- match(trimws(u), ak$user)
    !is.na(i) && identical(digest::digest(paste0(ak$salt[i], pw), algo = "sha256", serialize = FALSE), ak$hash[i])
  }
  observeEvent(input$la_login, {
    if (la_gagal() >= 5) return()
    if (cek_akun(input$la_user, input$la_pw)) { la_masuk(TRUE); la_gagal(0L) }
    else { la_gagal(la_gagal() + 1L)
      showNotification(if (la_gagal() >= 5) "Terlalu banyak percobaan. Muat ulang halaman untuk mencoba lagi."
                       else "Nama pengguna atau kata sandi salah.", type = "error") }
  })
  observeEvent(input$la_logout, { la_masuk(FALSE); session$reload() })
  output$la_halaman <- renderUI({
    if (!la_masuk()) return(div(class = "well", style = "max-width: 420px;",
      p(icon("lock"), strong(" Akses terbatas untuk pengajar")),
      p("Menu ini memproses jawaban FCI mahasiswa. Untuk menjaga kerahasiaan instrumen FCI, ",
        "akses diberikan kepada pengajar yang telah terdaftar. Hubungi pengelola CDNN-Dx untuk memperoleh akun."),
      if (!file.exists("akun_pengajar.rds")) p(em("Belum ada akun pengajar yang terdaftar pada server ini.")),
      textInput("la_user", "Nama pengguna"),
      passwordInput("la_pw", "Kata sandi"),
      actionButton("la_login", "Masuk", icon = icon("right-to-bracket"), class = "btn-primary")))
    tagList(
      div(style = "text-align: right;", actionLink("la_logout", "Keluar", icon = icon("right-from-bracket"))),
              div(class = "well",
                  strong("Langkah penggunaan:"),
                  tags$ol(
                    tags$li("Unduh format data, lalu isi jawaban FCI mahasiswa pada sheet 'Data'."),
                    tags$li("Unggah file yang telah diisi (.xlsx atau .csv)."),
                    tags$li("Klik 'Diagnosis', lalu tinjau hasil dan rekomendasi; hasil dapat diunduh.")
                  ),
                  downloadButton("unduh_template2", "Unduh Format Data (Excel)", class = "btn-primary")
              ),
              fluidRow(
                column(4,
                       fileInput("la_file", "Unggah data mahasiswa (.xlsx / .csv):",
                                 accept = c(".xlsx", ".xls", ".csv"),
                                 buttonLabel = "Pilih file...", placeholder = "Belum ada file"),
                       actionButton("la_run", "Diagnosis", icon = icon("play"), class = "btn-primary")
                ),
                column(8, uiOutput("la_ringkasan"))
              ),
              uiOutput("la_hasil_ui"),
              hr(),
              div(class = "well", style = "font-size: 13px;",
                  p(icon("book"), strong(" Cara membaca hasil: "),
                    "panduan membaca hasil diagnosis beserta keterbatasannya tersedia dalam ",
                    em("Buku Panduan Penggunaan CDNN-Dx"), "."),
                  if (file.exists(FILE_PANDUAN))
                    downloadButton("unduh_panduan", "Unduh Buku Panduan CDNN-Dx", class = "btn-primary")
              )
    )
  })
  la_hasil <- eventReactive(input$la_run, {
    req(la_masuk())
    validate(need(!is.null(input$la_file), "Unggah file data terlebih dahulu."))
    validate(need(exists("diagnosis_cdnn"), "File prediksi_cdnn.R (versi 2) belum tersedia di folder aplikasi."))
    validate(need(!is.null(D$model_cdnn), "Model CDNN (model_cdnn_final.rds) belum tersedia."))
    df <- tryCatch(baca_data_baru(input$la_file$datapath, input$la_file$name),
                   error = function(e) NULL)
    validate(need(!is.null(df) && nrow(df) > 0, "File tidak dapat dibaca atau tidak berisi data."))
    dg <- tryCatch(diagnosis_cdnn(df, D$model_cdnn), error = function(e) e)
    validate(need(!inherits(dg, "error"),
                  paste0("Format data tidak sesuai: ", if (inherits(dg, "error")) conditionMessage(dg))))
    res <- dg$kategori
    res$Sesuai_CDM <- ifelse(is.na(res$Kategori), NA, ifelse(res$Kategori == res$Kategori_CDM, "Ya", "Tidak"))
    batas <- which(res$Sesuai_CDM %in% "Tidak")
    res$Catatan[batas] <- ifelse(res$Catatan[batas] == "", "Dekat batas kategori",
                                 paste0(res$Catatan[batas], "; dekat batas kategori"))
    res$Atribut_Belum_Dikuasai <- NA_character_; res$Kode_Miskonsepsi <- NA_character_
    if (length(dg$id_valid) > 0) {
      ok <- match(dg$id_valid, make.unique(as.character(df$ID)))
      res$Atribut_Belum_Dikuasai[ok] <- apply(as.matrix(dg$penguasaan), 1, function(r) {
        b <- names(r)[r == 0]; if (length(b) == 0) "-" else paste(b, collapse = ", ") })
      res$Kode_Miskonsepsi[ok] <- apply(as.matrix(dg$kode), 1, function(r) {
        k <- names(r)[r == 1]; if (length(k) == 0) "-" else paste(k, collapse = ", ") })
    }
    kat <- D$kamus_rek_kat
    res$Tingkat_Intervensi <- if (!is.null(kat)) kat$Tingkat_Intervensi[match(res$Kategori, kat$Kategori)] else NA
    attr(res, "diagnosis") <- dg
    res
  })
  
  output$la_ringkasan <- renderUI({
    r <- la_hasil()
    n_ok <- sum(!is.na(r$Kategori))
    hitung <- function(k) sum(r$Kategori == k, na.rm = TRUE)
    fluidRow(
      valueBox(nrow(r), "Mahasiswa diunggah", icon = icon("users"), color = "navy", width = 3),
      valueBox(hitung("Rendah"), "Rendah", icon = icon("circle-check"), color = "green", width = 3),
      valueBox(hitung("Sedang"), "Sedang", icon = icon("circle-exclamation"), color = "yellow", width = 3),
      valueBox(hitung("Tinggi"), "Tinggi", icon = icon("triangle-exclamation"), color = "red", width = 3),
      if (n_ok < nrow(r)) column(12, p(icon("triangle-exclamation"),
                                       paste0(nrow(r) - n_ok, " baris tidak didiagnosis karena jawaban kosong/tidak valid (lihat kolom Catatan).")))
    )
  })
  
  output$la_hasil_ui <- renderUI({
    r <- la_hasil()
    kat_ada <- intersect(c("Tinggi", "Sedang", "Rendah"), unique(na.omit(r$Kategori)))
    tagList(
      hr(),
      h4(strong("Hasil Diagnosis per Mahasiswa")),
      DTOutput("la_tabel"),
      br(),
      downloadButton("la_unduh", "Unduh Hasil Diagnosis (Excel)", class = "btn-primary"),
      hr(),
      h4(strong("Profil CDM per Mahasiswa (PDF)")),
      p("Berisi radar penguasaan dan radar miskonsepsi, interpretasi, serta rekomendasi per atribut dan per kode."),
      fluidRow(
        column(4, selectInput("la_siswa", "Pilih mahasiswa:", choices = tryCatch(la_obj()$ids, error = function(e) character(0)))),
        column(8, br(),
               downloadButton("la_pdf_satu", "Unduh PDF Mahasiswa Terpilih", class = "btn-primary"),
               downloadButton("la_pdf_semua", "Unduh PDF Seluruh Mahasiswa", class = "btn-primary"))),
      hr(),
      h4(strong("Rekomendasi Perlakuan untuk Pengajar")),
      p("Rekomendasi disusun berjenjang menurut kategori miskonsepsi (intensitas perlakuan meningkat dari Rendah ke Tinggi)."),
      lapply(kat_ada, function(k) blok_rekomendasi_kategori(k, sum(r$Kategori == k, na.rm = TRUE)))
    )
  })
  
  # Profil CDM mahasiswa baru dalam struktur yang sama dengan cdm_*_shiny.rds
  la_obj <- reactive({
    r <- la_hasil(); dg <- attr(r, "diagnosis")
    validate(need(!is.null(dg) && length(dg$id_valid) > 0, "Tidak ada baris valid untuk dibuat profilnya."))
    ids <- dg$id_valid
    nama_baris <- function(x) { x <- as.matrix(x); rownames(x) <- ids; x }
    kat <- dg$kategori; i <- match(ids, make.unique(as.character(kat$ID)))
    list(kondisi = "Data baru", ids = ids,
         mastery_prob_mp = nama_baris(dg$penguasaan_prob),
         y1 = as.data.frame(nama_baris(dg$penguasaan)),
         misc_prob_mp = nama_baris(dg$misc_prob),
         misc_kode = nama_baris(dg$kode),
         manifes_ni = if (!is.null(dg$manifes_ni)) nama_baris(dg$manifes_ni) else NULL,
         prop_benar = if (!is.null(dg$prop_benar)) nama_baris(dg$prop_benar) else NULL,
         pilih_kode = if (!is.null(dg$pilih_kode)) nama_baris(dg$pilih_kode) else NULL,
         kesempatan_kode = dg$kesempatan_kode,
         n_kode = setNames(kat$N_kode[i], ids),
         y2 = setNames(kat$Kategori_CDM[i], ids),
         y2_cdnn = setNames(kat$Kategori[i], ids),
         demografi = NULL)
  })
  profil_pdf_baru <- function(o, id) {
    d <- data_profil_individu(o, id, "Data baru")
    d$kondisi <- "Data baru"
    d$radar <- list(plot_radar_penguasaan(o, id) + ggplot2::labs(title = paste0("Profil Penguasaan - ", id)),
                    plot_radar_miskonsepsi(o, id) + ggplot2::labs(title = paste0("Profil Miskonsepsi - ", id)))
    d
  }
  output$la_pdf_satu <- downloadHandler(
    filename = function() paste0("Profil_CDM_", input$la_siswa, "_", Sys.Date(), ".pdf"),
    content = function(file) {
      req(la_masuk())
      o <- la_obj(); req(input$la_siswa %in% o$ids)
      tulis_pdf_profil(file, profil_pdf_baru(o, input$la_siswa))
    })
  output$la_pdf_semua <- downloadHandler(
    filename = function() paste0("Profil_CDM_Seluruh_Mahasiswa_", Sys.Date(), ".pdf"),
    content = function(file) {
      req(la_masuk())
      o <- la_obj()
      withProgress(message = "Menyusun PDF profil", value = 0, {
        daftar <- lapply(seq_along(o$ids), function(k) {
          incProgress(1 / length(o$ids)); profil_pdf_baru(o, o$ids[k]) })
      })
      tulis_pdf_profil(file, daftar)
    })

  output$la_tabel <- renderDT({
    r <- la_hasil()
    tampil <- r[, c("ID", "Kategori", "Tingkat_Intervensi",
                    "Atribut_Belum_Dikuasai", "Kode_Miskonsepsi", "Catatan")]
    names(tampil) <- c("ID", "Kategori", "Tingkat Intervensi",
                       "Atribut belum dikuasai", "Kode miskonsepsi", "Catatan")
    datatable(tampil, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE)) %>%
      formatStyle("Kategori", color = "white", fontWeight = "bold",
                  backgroundColor = styleEqual(c("Rendah", "Sedang", "Tinggi"),
                                               c("#4CAF50", "#E8A33D", "#C0392B")))
  })
  
  output$la_unduh <- downloadHandler(
    filename = function() paste0("Hasil_Diagnosis_CDNN-Dx_", Sys.Date(),
                                 if (requireNamespace("writexl", quietly = TRUE)) ".xlsx" else ".csv"),
    content = function(file) {
      req(la_masuk())
      r <- la_hasil()
      kat <- D$kamus_rek_kat
      r$Rekomendasi_Umum <- if (!is.null(kat)) kat$Rekomendasi_Umum[match(r$Kategori, kat$Kategori)] else NA
      attr(r, "diagnosis") <- NULL
      # Rincian per kode: deskripsi dari kamus untuk setiap kode final
      if (!is.null(D$kamus_misc)) r$Deskripsi_Kode <- vapply(r$Kode_Miskonsepsi, function(x) {
        if (is.na(x) || x == "-") return("-")
        k <- trimws(strsplit(x, ",")[[1]]); i <- match(k, D$kamus_misc$Kode_M)
        paste0(k, ": ", ifelse(is.na(i), "-", D$kamus_misc$Deskripsi_Miskonsepsi[i]), collapse = " | ") }, character(1))
      r <- rapikan_kolom(r)
      if (requireNamespace("writexl", quietly = TRUE)) writexl::write_xlsx(r, file)
      else utils::write.csv(r, file, row.names = FALSE)
    }
  )
  # ---------- Unduh Template ----------
  unduh_handler <- function(file) {
    if (file.exists("Template_Input_Data_CDNN-Dx.xlsx")) file.copy("Template_Input_Data_CDNN-Dx.xlsx", file)
  }
  output$unduh_template2 <- downloadHandler(filename = function() "Template_Input_Data_CDNN-Dx.xlsx", content = unduh_handler)
  output$unduh_panduan <- downloadHandler(filename = function() FILE_PANDUAN,
                                          content = function(file) file.copy(FILE_PANDUAN, file))
}

shinyApp(ui, server)