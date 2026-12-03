# ============================================================
# prediksi_cdnn.R  (versi 2, model nested CV)
# ============================================================
if (!exists("skor_cdm", mode = "function")) source("skor_cdm_app.R", local = environment())
loadNamespace("nnet")

# ── Validasi input: kolom ID, Q1..Q30 (A-E), TIME opsional (detik) ──
validasi_input <- function(df, model) {
  ic <- model$item_cols
  names(df) <- trimws(names(df))
  if (!"ID" %in% names(df)) stop("Kolom 'ID' tidak ditemukan.")
  hilang <- setdiff(ic, names(df))
  if (length(hilang) > 0) stop(paste("Kolom tidak ditemukan:", paste(hilang, collapse = ", ")))
  jawab <- as.data.frame(lapply(df[, ic], function(x) toupper(trimws(as.character(x)))),
                         stringsAsFactors = FALSE)
  names(jawab) <- ic
  rownames(jawab) <- make.unique(as.character(df$ID))
  tidak_valid <- !apply(jawab, 1, function(r) all(r %in% LETTERS[1:5]))
  list(df = df, jawab = jawab, tidak_valid = tidak_valid)
}

# ── Respons benar/salah (0/1) dan opsi terpilih (one-hot 150 kolom) ──
siapkan_respons <- function(jawab, model) {
  ic <- model$item_cols
  r01 <- as.data.frame(lapply(ic, function(j) as.integer(jawab[[j]] == model$kunci[[j]])))
  names(r01) <- ic
  kol <- paste0(rep(ic, each = 5), "_", LETTERS[1:5])
  opt <- as.data.frame(lapply(kol, function(k) {
    it <- sub("_[A-E]$", "", k); as.integer(jawab[[it]] == sub("^.*_", "", k)) }))
  names(opt) <- kol
  rownames(r01) <- rownames(opt) <- rownames(jawab)
  list(r01 = r01, opt = opt)
}

# ── Fitur input ANN (sama dengan konstruksi_fitur, mode ONEHOT) ──
buat_fitur <- function(jawab, rs, model) {
  ic <- model$item_cols; kc <- model$konsep_cols; Q <- model$Q_prop
  f_opsi <- as.matrix(rs$opt); colnames(f_opsi) <- paste0("opt_", colnames(rs$opt))
  prop <- sapply(kc, function(a) rowMeans(as.matrix(rs$r01[, ic[Q[ic, a] == 1], drop = FALSE])))
  prop <- matrix(prop, nrow = nrow(jawab), dimnames = list(NULL, paste0("prop_", kc)))
  entropy <- sapply(seq_len(nrow(jawab)), function(i) {
    salah <- which(rs$r01[i, ic] == 0)
    pil   <- as.character(unlist(jawab[i, ic[salah]]))
    pil   <- pil[!is.na(pil) & pil != ""]
    if (length(pil) == 0) return(0)
    p <- table(pil) / length(pil)
    -sum(p * log2(p)) / log2(5)
  })
  X <- cbind(f_opsi, prop, entropy = entropy)
  rownames(X) <- rownames(jawab)
  X[, model$fitur_kolom, drop = FALSE]
}

kategori_dari_kode <- function(n_kode, cutoff) {
  factor(ifelse(n_kode <= cutoff$maks_rendah, "Rendah",
                ifelse(n_kode <= cutoff$maks_sedang, "Sedang", "Tinggi")),
         levels = c("Rendah", "Sedang", "Tinggi"))
}

# ── Diagnosis lengkap ───────────────────────────────────────
diagnosis_cdnn <- function(df, model) {
  v  <- validasi_input(df, model)
  id <- rownames(v$jawab)
  lv <- model$lvl_y2
  kat <- data.frame(ID = as.character(v$df$ID), P_Rendah = NA_real_, P_Sedang = NA_real_,
                    P_Tinggi = NA_real_, Kategori = NA_character_, Kategori_CDM = NA_character_,
                    N_kode = NA_integer_, Catatan = "", stringsAsFactors = FALSE)
  kat$Catatan[v$tidak_valid] <- "Jawaban kosong/tidak valid (harus A-E) - tidak diprediksi"
  ok <- which(!v$tidak_valid)
  out <- list(kategori = kat, penguasaan = NULL, penguasaan_prob = NULL, kode = NULL,
              fitur = NULL, id_valid = id[ok])
  if (length(ok) > 0) {
    j  <- v$jawab[ok, , drop = FALSE]
    rs <- siapkan_respons(j, model)
    sc <- skor_cdm(model$model_cdm, rs$r01, rs$opt)            # komponen CDM
    X  <- buat_fitur(j, rs, model)                              # komponen ANN
    P  <- predict(model$ann, X, type = "raw"); colnames(P) <- lv
    out$kategori[ok, c("P_Rendah", "P_Sedang", "P_Tinggi")] <- round(P[, lv], 4)
    out$kategori$Kategori[ok]     <- lv[max.col(P, ties.method = "first")]
    out$kategori$Kategori_CDM[ok] <- as.character(kategori_dari_kode(sc$n_kode, model$cutoff))
    out$kategori$N_kode[ok]       <- as.integer(sc$n_kode)
    out$penguasaan      <- sc$mastery_map
    out$penguasaan_prob <- sc$mastery_mp
    out$kode            <- sc$misc_map
    # Untuk tampilan profil: peluang CDM hanya pada kode yang didukung jawaban; kode
    # yang tidak teridentifikasi di Stage 2 diberi 0 dan dicatat terpisah (manifes_ni).
    mc  <- model$misc_cols
    kni <- intersect(model$model_cdm$kode_ni_terdeteksi, mc)
    mpt <- as.matrix(sc$misc_mp[, mc]) * as.matrix(sc$manifes[, mc])
    if (length(kni)) mpt[, kni] <- 0
    out$misc_prob  <- mpt
    out$manifes_ni <- as.matrix(sc$manifes[, kni, drop = FALSE])
    # [TAMBAH] bukti mentah untuk radar dan PDF (tanpa model)
    #   prop_benar: proporsi butir benar per atribut | pilih_kode: jumlah soal yang pengecoh
    #   kodenya dipilih | kesempatan_kode: jumlah soal yang punya pengecoh untuk kode itu
    kc <- model$konsep_cols; ic <- model$item_cols
    out$prop_benar <- sapply(kc, function(a) rowMeans(as.matrix(rs$r01[, ic[model$Q_prop[ic, a] == 1], drop = FALSE])))
    out$prop_benar <- matrix(out$prop_benar, nrow = length(ok), dimnames = list(rownames(j), kc))
    mm <- as.matrix(model$model_cdm$mat_misc[, mc]); rn <- intersect(colnames(rs$opt), rownames(mm))
    out$pilih_kode <- as.matrix(rs$opt[, rn]) %*% mm[rn, , drop = FALSE]
    out$kesempatan_kode <- sapply(mc, function(k) length(unique(sub("_[A-E]$", "", rownames(mm)[mm[, k] == 1]))))
    out$fitur           <- X
    out$prob_ann        <- P
  }
  if ("TIME" %in% names(v$df)) {
    t <- suppressWarnings(as.numeric(v$df$TIME))
    cepat <- !is.na(t) & t < model$rt_min_detik & !v$tidak_valid
    out$kategori$Catatan[cepat] <- paste0("Waktu < ", model$rt_min_detik / 60,
                                          " menit: kemungkinan menjawab asal (di luar kriteria Kondisi B)")
  }
  out
}

# Antarmuka lama (dipakai Shiny): tabel kategori saja
prediksi_kategori <- function(df, model) diagnosis_cdnn(df, model)$kategori
