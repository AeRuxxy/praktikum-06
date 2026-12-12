# data_saya.R: membangkitkan data tugas (Bagian B) yang unik untuk setiap mahasiswa.
# Pemrograman Statistika (K242310), Politeknik Statistika STIS.
#
# Pemakaian di laporan praktikum (letakkan file ini di folder proyek):
#   source("data_saya.R")
#   nim <- "222410123"                # ganti dengan NIM sendiri
#   seed_saya <- seed_nim(nim, 5)     # 5 = nomor modul
#   buat_data_saya(nim, 5)            # menulis data ke folder data-tugas/
#
# Semua data di sini adalah data simulasi, bukan data resmi. NIM "contoh"
# menghasilkan data yang sama persis dengan data di modul.

if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

# seed untuk satu NIM dan satu modul; NIM "contoh" memakai seed modul
seed_nim <- function(nim, modul) {
  nim <- as.character(nim)
  if (identical(nim, "contoh")) {
    return(c(`1` = 2026, `2` = 2026, `3` = 2026, `4` = 2026, `5` = 2026,
             `6` = 2026, `7` = 2026, `8` = 2026, `9` = 2026, `10` = 2026,
             `11` = 11, `12` = 12, `13` = 13, `14` = 140)[[as.character(modul)]])
  }
  angka <- gsub("[^0-9]", "", nim)
  if (nchar(angka) < 5 || nchar(angka) > 14) {
    stop("NIM harus berisi 5 sampai 14 angka. Isi `nim` dengan NIM Anda.",
         call. = FALSE)
  }
  as.integer((as.numeric(angka) * 31 + modul) %% 2147483647)
}

# ---- pembangkit tabel dari resep (sama dengan modulstis + tipe kolom v0.3.12) ----
.gen_tabular <- function(recipe, seed) {
  set.seed(seed)
  n <- recipe$n %||% 100
  cols <- recipe$columns
  df <- data.frame(row.names = seq_len(n))
  clamp <- function(x, c1) {
    if (!is.null(c1$min)) x <- pmax(x, c1$min)
    if (!is.null(c1$max)) x <- pmin(x, c1$max)
    x
  }
  for (nm in names(cols)) {
    c1 <- cols[[nm]]; type <- c1$type %||% "numeric"
    x <- switch(type,
      integer  = as.integer(round(stats::runif(n, c1$min %||% 0, c1$max %||% 100))),
      category = { lv <- c1$levels; pr <- c1$probs %||% rep(1 / length(lv), length(lv))
                   factor(sample(lv, n, replace = TRUE, prob = pr), levels = lv) },
      balanced = factor(rep(rep(c1$levels, each = c1$each %||% 1), length.out = n),
                        levels = c1$levels),
      normal   = round(clamp(stats::rnorm(n, c1$mean %||% 0, c1$sd %||% 1), c1),
                       c1$digits %||% 2),
      sequence = as.integer(seq(c1$start %||% 1, by = c1$by %||% 1, length.out = n)),
      formula  = {
        val <- eval(parse(text = c1$expr), envir = df, enclos = globalenv())
        if (!is.null(c1$levels)) { df[[nm]] <- factor(val, levels = c1$levels); next }
        val <- val + stats::rnorm(n, 0, c1$sd %||% 0)
        val <- clamp(val, c1)
        if (isTRUE(c1$integer)) as.integer(round(val)) else round(val, c1$digits %||% 2)
      },
      stop(sprintf("tipe kolom '%s' tidak dikenal", type), call. = FALSE))
    df[[nm]] <- x
  }
  df
}

.resep <- list(
  data_pelatihan = list(n = 60, seed = 2025, columns = list(
    peserta = list(type = "sequence", start = 1001),
    kelompok = list(type = "balanced", levels = c("Kontrol", "Perlakuan"), each = 1),
    wilayah = list(type = "category", levels = c("Perkotaan", "Perdesaan"), probs = c(0.5, 0.5)),
    jam_belajar = list(type = "normal", mean = 10, sd = 3, min = 2, max = 20, digits = 1),
    nilai_pre = list(type = "normal", mean = 65, sd = 8, min = 40, max = 90, digits = 1),
    nilai_post = list(type = "formula", expr = "nilai_pre + 2 + 5 * (kelompok == 'Perlakuan') + 0.4 * (jam_belajar - 10)",
                      sd = 4, min = 40, max = 100, digits = 1))),
  data_survei = list(n = 200, seed = 2025, columns = list(
    wilayah = list(type = "category", levels = c("Perkotaan", "Perdesaan"), probs = c(0.5, 0.5)),
    akses_internet = list(type = "formula", levels = c("Ya", "Tidak"),
                          expr = "ifelse(runif(length(wilayah)) < ifelse(wilayah == 'Perkotaan', 0.75, 0.50), 'Ya', 'Tidak')"),
    pendidikan = list(type = "category", levels = c("SD", "SMP", "SMA", "PT"), probs = c(0.22, 0.26, 0.32, 0.20)),
    umur = list(type = "normal", mean = 42, sd = 12, min = 17, max = 80, digits = 0),
    pengeluaran = list(type = "formula", digits = 1,
                       expr = "exp(log(1800) + 0.25 * (wilayah == 'Perkotaan') + rnorm(length(wilayah), 0, ifelse(wilayah == 'Perkotaan', 0.50, 0.30)))"))),
  data_panen = list(n = 90, seed = 2025, columns = list(
    varietas = list(type = "balanced", levels = c("V1", "V2", "V3"), each = 30),
    pupuk = list(type = "balanced", levels = c("Organik", "Anorganik"), each = 15),
    hasil = list(type = "formula", sd = 4.5, digits = 2,
                 expr = "50 + c(V1 = 0, V2 = 3, V3 = 7)[as.character(varietas)] + 3 * (pupuk == 'Organik') + 8 * (varietas == 'V3' & pupuk == 'Organik')"),
    tinggi = list(type = "formula", sd = 12, digits = 1,
                  expr = "120 + c(V1 = 0, V2 = 8, V3 = 4)[as.character(varietas)]"))),
  data_wilayah = list(n = 80, seed = 2025, columns = list(
    wilayah = list(type = "category", levels = c("Perkotaan", "Perdesaan"), probs = c(0.5, 0.5)),
    lama_sekolah = list(type = "formula", expr = "9 + 2 * (wilayah == 'Perkotaan')", sd = 3, min = 0, max = 16, digits = 1),
    pendapatan = list(type = "formula", expr = "1500 + 220 * lama_sekolah + 600 * (wilayah == 'Perkotaan')", sd = 900, min = 800, digits = 1),
    umur_krt = list(type = "integer", min = 25, max = 70),
    pengeluaran = list(type = "formula", expr = "300 + 0.55 * pendapatan + 40 * lama_sekolah", sd = 350, min = 500, digits = 1))),
  data_rumahtangga = list(n = 60, seed = 2025, columns = list(
    wilayah = list(type = "category", levels = c("Perkotaan", "Perdesaan"), probs = c(0.45, 0.55)),
    provinsi = list(type = "category", levels = c("Provinsi A", "Provinsi B", "Provinsi C"), probs = c(0.4, 0.35, 0.25)),
    umur_krt = list(type = "normal", mean = 45, sd = 11, min = 22, max = 80, digits = 0),
    lama_sekolah = list(type = "formula", expr = "8 + 2.5 * (wilayah == 'Perkotaan')", sd = 3, min = 0, max = 16, integer = TRUE),
    art = list(type = "formula", expr = "1 + rpois(length(wilayah), 2.8)", integer = TRUE),
    pendapatan = list(type = "formula", digits = 1,
                      expr = "exp(log(2600) + 0.06 * lama_sekolah + 0.15 * (wilayah == 'Perkotaan') + rnorm(length(wilayah), 0, 0.45))"),
    pengeluaran = list(type = "formula", expr = "600 + 0.45 * pendapatan + 90 * art", sd = 900, min = 300, digits = 1))),
  data_upah = list(n = 200, seed = 2025, columns = list(
    sektor = list(type = "category", levels = c("Formal", "Informal"), probs = c(0.55, 0.45)),
    wilayah = list(type = "category", levels = c("Perkotaan", "Perdesaan"), probs = c(0.55, 0.45)),
    lama_sekolah = list(type = "normal", mean = 10, sd = 3, min = 0, max = 18, digits = 0),
    pengalaman = list(type = "integer", min = 0, max = 35),
    upah = list(type = "formula", sd = 500, min = 400, digits = 0,
                expr = "1000 + 100 * lama_sekolah + 10 * pengalaman + 6 * lama_sekolah * pengalaman + 120 * lama_sekolah * (sektor == 'Formal') + 900 * (sektor == 'Formal' & wilayah == 'Perkotaan')")))
)

# ---- data khusus modul ----
.gen_survei_kab <- function(survei, seed) {          # Modul 2
  set.seed(seed)
  kab <- data.frame(kode_rt = sprintf("RT%03d", seq_len(nrow(survei))), survei)
  kab$pengeluaran[sample(nrow(kab), 6)] <- NA
  kab
}

.gen_modul04 <- function(seed) {                     # Modul 4 dan 9
  set.seed(seed)
  kab <- data.frame(
    kode_kab = c("9901", "9902", "9903", "9904", "9905"),
    nama_kab = c("Merapi", "Sindoro", "Lawu", "Slamet", "Ciremai"),
    luas_km2 = c(1120.5, 845.2, 1530.8, 960.1, 702.4),
    penduduk_ribu = c(1250.3, 780.6, 940.2, 1610.7, 655.9))
  n <- 150
  kode <- sample(c(kab$kode_kab, "9906"), n, replace = TRUE,
                 prob = c(0.22, 0.17, 0.18, 0.24, 0.14, 0.05))
  nama_resmi <- c(setNames(kab$nama_kab, kab$kode_kab), "9906" = "Sumbing")
  gaya <- sample(1:4, n, replace = TRUE)
  nama_isian <- ifelse(gaya == 1, paste("Kab.", nama_resmi[kode]),
                ifelse(gaya == 2, paste0("  KABUPATEN ", toupper(nama_resmi[kode]), " "),
                ifelse(gaya == 3, tolower(nama_resmi[kode]),
                       paste("Kabupaten", nama_resmi[kode]))))
  wilayah <- ifelse(runif(n) < 0.45, "Perkotaan", "Perdesaan")
  art <- pmax(1, pmin(9, round(rnorm(n, 4, 1.5))))
  efek_kab <- c("9901" = 1.15, "9902" = 0.9, "9903" = 0.95, "9904" = 1.1,
                "9905" = 0.85, "9906" = 1.0)
  per_kapita <- round(exp(rnorm(n, log(1800), 0.45)) *
                        ifelse(wilayah == "Perkotaan", 1.3, 1) * efek_kab[kode], 1)
  pengeluaran_rt <- round(per_kapita * art, 1)
  pengeluaran_rt[sample(n, 7)] <- NA
  tgl <- as.Date("2026-03-01") + sample(0:44, n, replace = TRUE)
  rt <- data.frame(id_rt = sprintf("RT%03d", 1:n), kode_kab = kode,
                   nama_kab_isian = unname(nama_isian), wilayah = wilayah, art = art,
                   pengeluaran_rt = unname(pengeluaran_rt),
                   tgl_wawancara = format(tgl, "%d/%m/%Y"))
  ipm <- data.frame(nama_kab = kab$nama_kab)
  dasar <- c(71.2, 68.4, 69.9, 72.6, 66.8)
  for (th in 2021:2024) {
    ipm[[as.character(th)]] <- round(dasar + (th - 2021) * c(0.62, 0.55, 0.48, 0.71, 0.66) +
                                       rnorm(5, 0, 0.08), 2)
  }
  list(rt_modul04 = rt, kab_modul04 = kab, ipm_lebar = ipm)
}

.gen_modul06 <- function(seed) {                     # Modul 6, 7, dan 10
  set.seed(seed)
  nama <- c("Merapi","Sindoro","Sumbing","Lawu","Ciremai","Slamet","Arjuno","Kelud",
            "Semeru","Bromo","Rinjani","Tambora","Kerinci","Dempo","Marapi","Talang",
            "Singgalang","Sibayak","Sinabung","Leuser","Lokon","Soputan","Klabat","Ambang",
            "Rantemario","Latimojong","Bawakaraeng","Lompobattang","Gamalama","Binaiya")
  n <- length(nama)
  wilayah <- rep(c("Barat","Tengah","Timur"), each = 10)
  tipe <- ifelse(seq_len(n) %% 5 == 0, "Kota", "Kabupaten")
  dasar_ipm <- 66 + 3 * (wilayah == "Barat") + 1.5 * (wilayah == "Tengah") +
    5 * (tipe == "Kota") + rnorm(n, 0, 1.8)
  laju <- runif(n, 0.35, 0.8)
  tahun <- 2019:2024
  d <- expand.grid(i = seq_len(n), tahun = tahun)
  d$kode_kab <- sprintf("99%02d", d$i)
  d$nama_kab <- nama[d$i]
  d$wilayah <- wilayah[d$i]
  d$tipe <- tipe[d$i]
  efek_covid <- ifelse(d$tahun == 2020, -0.6, ifelse(d$tahun == 2021, -0.3, 0))
  d$ipm <- round(dasar_ipm[d$i] + laju[d$i] * (d$tahun - 2019) + efek_covid +
                   rnorm(nrow(d), 0, 0.15), 2)
  d$kemiskinan <- round(pmax(3, 63.5 - 0.75 * d$ipm + 1.2 * (d$tahun == 2020) +
                               0.8 * (d$tahun == 2021) + rnorm(nrow(d), 0, 1.3)), 2)
  d$penduduk_ribu <- round(rep(exp(rnorm(n, 6.4, 0.6)), times = length(tahun)) *
                             (1 + 0.011) ^ (d$tahun - 2019), 1)
  d$pengeluaran <- round(exp(6.9 + 0.045 * (d$ipm - 70) + rnorm(nrow(d), 0, 0.06)), 1)
  d[order(d$kode_kab, d$tahun), c("kode_kab","nama_kab","wilayah","tipe","tahun",
                                   "ipm","kemiskinan","pengeluaran","penduduk_ribu")]
}

.gen_integrasi <- function(seed) {                   # Modul 4 dan 9: integrasi
  set.seed(seed)
  kode <- c("9901", "9902", "9903", "9904", "9905")
  nama <- c("Merapi", "Sindoro", "Lawu", "Slamet", "Ciremai")
  pend <- round(c(1215.4, 760.2, 915.8, 1566.0, 638.9) *
                  exp(rnorm(5, 0, 0.15)), 1)
  pct <- c(9.8, 12.4, 13.1, 8.6, 14.2) + rnorm(5, 0, 1.2)
  tumbuh <- runif(5, 0.008, 0.016)
  turun <- runif(5, 0.2, 0.6)
  satu_tahun <- function(th) {
    p <- round(pend * (1 + tumbuh)^(th - 2021) * exp(rnorm(5, 0, 0.002)), 1)
    m <- round(p * (pct - turun * (th - 2021) + rnorm(5, 0, 0.1)) / 100, 2)
    data.frame(kode_kab = kode, nama_kab = nama, penduduk_ribu = p,
               miskin_ribu = m)
  }
  k21 <- satu_tahun(2021)
  k22 <- satu_tahun(2022)
  names(k22)[names(k22) == "penduduk_ribu"] <- "jml_penduduk"
  k23 <- satu_tahun(2023)
  # pemekaran 2023: sebagian wilayah Lawu (9903) menjadi Wilis (9907)
  bagian <- runif(1, 0.32, 0.42)
  i <- which(k23$kode_kab == "9903")
  p_wilis <- round(k23$penduduk_ribu[i] * bagian, 1)
  pct_lawu <- 100 * k23$miskin_ribu[i] / k23$penduduk_ribu[i]
  m_wilis <- round(p_wilis * (pct_lawu + runif(1, 2, 4)) / 100, 2)
  wilis <- data.frame(kode_kab = "9907", nama_kab = "Wilis",
                      penduduk_ribu = p_wilis, miskin_ribu = m_wilis)
  k23$penduduk_ribu[i] <- round(k23$penduduk_ribu[i] - p_wilis, 1)
  k23$miskin_ribu[i] <- round(k23$miskin_ribu[i] - m_wilis, 2)
  k23 <- rbind(k23, wilis)
  konk <- data.frame(kode_lama = c(kode, "9903"),
                     kode_baru = c(kode, "9907"),
                     nama_baru = c(nama, "Wilis"))
  konk <- konk[order(konk$kode_lama, konk$kode_baru), ]
  rownames(konk) <- NULL
  list(kab_2021 = k21, kab_2022 = k22, kab_2023 = k23,
       konkordansi_kab = konk)
}

# data yang dipakai tugas setiap modul
.data_modul <- list(
  `1` = "data_survei", `2` = c("data_survei", "survei_kab"), `3` = "data_survei",
  `4` = c("rt_modul04", "kab_modul04", "ipm_lebar", "kab_2021", "kab_2022",
          "kab_2023", "konkordansi_kab"), `5` = "data_survei",
  `6` = c("data_kab_modul06", "data_survei", "data_upah"),
  `7` = c("data_kab_modul06", "data_survei", "kab2024_modul07"), `8` = "data_survei",
  `9` = c("rt_modul04", "kab_modul04", "ipm_lebar", "kab_2021", "kab_2022",
          "kab_2023", "konkordansi_kab"),
  `10` = c("data_kab_modul06", "data_survei", "data_upah"),
  `11` = c("data_pelatihan", "data_survei"),
  `12` = c("data_pelatihan", "data_rumahtangga", "data_survei"),
  `13` = c("data_panen", "data_rumahtangga"),
  `14` = c("data_rumahtangga", "data_survei", "data_wilayah"))

# membangkitkan semua data tugas satu modul; mengembalikan list data frame
data_saya <- function(nim, modul) {
  contoh <- identical(as.character(nim), "contoh")
  s <- seed_nim(nim, modul)
  # seed setiap data: data modul untuk "contoh", turunan seed NIM untuk mahasiswa
  seed_data <- function(asli, k) if (contoh) asli else (s + 7919L * k) %% 2147483647L
  perlu <- .data_modul[[as.character(modul)]]
  out <- list()
  ambil <- function(nama, k) .gen_tabular(.resep[[nama]], seed_data(.resep[[nama]]$seed, k))
  if (any(c("data_survei", "survei_kab") %in% perlu)) out$data_survei <- ambil("data_survei", 1)
  if ("survei_kab" %in% perlu) out$survei_kab <- .gen_survei_kab(out$data_survei, seed_data(202, 2))
  if ("data_pelatihan" %in% perlu) out$data_pelatihan <- ambil("data_pelatihan", 3)
  if ("data_rumahtangga" %in% perlu) out$data_rumahtangga <- ambil("data_rumahtangga", 4)
  if ("data_panen" %in% perlu) out$data_panen <- ambil("data_panen", 5)
  if ("data_wilayah" %in% perlu) out$data_wilayah <- ambil("data_wilayah", 6)
  if ("data_upah" %in% perlu) out$data_upah <- ambil("data_upah", 9)
  if ("rt_modul04" %in% perlu) out <- c(out, .gen_modul04(seed_data(4042, 7)))
  if ("kab_2021" %in% perlu) out <- c(out, .gen_integrasi(seed_data(2023, 10)))
  if (any(c("data_kab_modul06", "kab2024_modul07") %in% perlu)) {
    kab <- .gen_modul06(seed_data(20260606, 8))
    if ("data_kab_modul06" %in% perlu) out$data_kab_modul06 <- kab
    if ("kab2024_modul07" %in% perlu) {
      k24 <- kab[kab$tahun == 2024, c("kode_kab", "nama_kab", "wilayah", "tipe", "ipm", "kemiskinan")]
      rownames(k24) <- NULL
      out$kab2024_modul07 <- k24
    }
  }
  out[perlu]
}

# menulis data tugas ke folder (bawaan: data-tugas/) dengan format yang sama dengan data modul
buat_data_saya <- function(nim, modul, folder = "data-tugas") {
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  d <- data_saya(nim, modul)
  for (nama in names(d)) {
    f <- file.path(folder, paste0(nama, ".csv"))
    if (nama == "survei_kab") {
      teks <- d[[nama]]
      teks$pengeluaran <- ifelse(is.na(teks$pengeluaran), "-",
        formatC(teks$pengeluaran, format = "f", digits = 1, decimal.mark = ","))
      utils::write.table(teks, f, sep = ";", row.names = FALSE, quote = FALSE,
                         na = "-", fileEncoding = "UTF-8")
    } else {
      utils::write.csv(d[[nama]], f, row.names = FALSE, quote = nama != "kab2024_modul07")
    }
  }
  message("Data tugas Modul ", modul, " untuk NIM ", nim, " ditulis ke ", folder, "/: ",
          paste0(names(d), ".csv", collapse = ", "))
  invisible(file.path(folder, paste0(names(d), ".csv")))
}

# variasi untuk data bawaan R (misalnya PlantGrowth atau airquality): NIM "contoh"
# mengembalikan data utuh; NIM lain mengambil sebagian baris secara acak (urutan asli dipertahankan)
variasi_data <- function(df, nim, modul, prop = 0.8) {
  if (identical(as.character(nim), "contoh")) return(df)
  set.seed((seed_nim(nim, modul) + 104729L) %% 2147483647L)
  pilih <- sort(sample(nrow(df), round(prop * nrow(df))))
  out <- df[pilih, , drop = FALSE]
  rownames(out) <- NULL
  out
}
