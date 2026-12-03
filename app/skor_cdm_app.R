# ============================================================
# skor_cdm_app.R
# Penskoran CDM dua tahap dengan parameter TETAP untuk CDNN-Dx.
# Fungsi di bawah disalin apa adanya dari R1_CDM_KALIBRASI_SKOR.R
# ============================================================

.jepit <- function(p, eps = 1e-6) pmin(pmax(p, eps), 1 - eps)

# Posterior kelas laten untuk data X (N x J) dengan parameter tetap
.posterior <- function(X, par) {
  X  <- as.matrix(X); storage.mode(X) <- "double"
  logL <- X %*% log(par$lc) + (1 - X) %*% log(1 - par$lc)    # N x L
  logL <- sweep(logL, 2, log(pmax(par$prior, 1e-12)), "+")
  logL <- logL - apply(logL, 1, max)                        # stabil numerik
  P <- exp(logL)
  P / rowSums(P)
}

# MAP (pola kelas dengan posterior terbesar) dan mp (peluang marginal)
.ringkas <- function(P, pola, nama) {
  map <- pola[apply(P, 1, which.max), , drop = FALSE]
  mp  <- P %*% pola
  dimnames(map) <- dimnames(mp) <- list(rownames(P), nama)
  list(map = map, mp = mp)
}

# [TAMBAH] kode M yang tampak dari pengecoh yang dipilih (bukti respons individu)
.kode_manifes <- function(Xo, mat_misc) {
  rn <- intersect(colnames(Xo), rownames(mat_misc))
  (Xo[, rn, drop = FALSE] %*% mat_misc[rn, , drop = FALSE]) > 0
}

# [TAMBAH] siapa yang masuk Stage 2 untuk atribut a
.idx_gerbang <- function(gerbang, map_a) {
  if (identical(gerbang, "SEMUA")) seq_along(map_a) else which(map_a == 0)
}

skor_cdm <- function(model, resp01, opt) {
  kc <- model$konsep_cols; mc <- model$misc_cols
  X1 <- as.matrix(resp01[, model$item_cols]); storage.mode(X1) <- "integer"
  Xo <- as.matrix(opt);                       storage.mode(Xo) <- "integer"
  id <- rownames(resp01); rownames(X1) <- rownames(Xo) <- id

  s1 <- .ringkas(.posterior(X1, model$par1), model$par1$pola, kc)

  misc_map <- misc_mp <- matrix(0, nrow(X1), length(mc), dimnames = list(id, mc))
  for (a in names(model$par2)) {
    p   <- model$par2[[a]]
    idx <- .idx_gerbang(model$spek$gerbang, s1$map[, a])   # [UBAH] gerbang sama dgn saat kalibrasi
    if (length(idx) == 0) next
    P2  <- .posterior(Xo[idx, p$baris, drop = FALSE], p)
    s2  <- .ringkas(P2, p$pola, p$kode)
    misc_map[idx, p$kode] <- s2$map             # kode yg sama di >1 atribut: nilai
    misc_mp[idx, p$kode]  <- s2$mp              #   atribut terakhir yg dipakai (= kode induk)
  }

  # [TAMBAH] klaim individu harus didukung respons individu itu sendiri
  manif        <- .kode_manifes(Xo, model$mat_misc)[, mc, drop = FALSE]
  misc_map_cdm <- misc_map                               # sebelum disaring bukti
  tanpa_bukti  <- rowSums(misc_map_cdm == 1 & !manif)    # kode CDM tanpa pengecoh pendukung
  if (identical(model$spek$bukti_kode, "MANIFES")) misc_map <- misc_map * manif

  list(mastery_map  = as.data.frame(s1$map),
       mastery_mp   = as.data.frame(s1$mp),
       y1           = setNames(as.data.frame(s1$map), paste0("y1_", kc)),
       misc_map     = as.data.frame(misc_map),           # kode final (sesuai bukti_kode)
       misc_mp      = as.data.frame(misc_mp),            # peluang CDM, tidak disaring
       misc_map_cdm = as.data.frame(misc_map_cdm),       # kode CDM sebelum disaring
       manifes      = as.data.frame(manif * 1L),         # kode dari pengecoh yang dipilih
       n_tanpa_bukti = tanpa_bukti,
       n_kode       = rowSums(misc_map),
       skor_misc    = rowMeans(misc_map))                # proporsi kode final dari 35
}
