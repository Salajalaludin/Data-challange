# =====================================================================
# PERAMALAN JUMLAH PERJALANAN WISATAWAN NUSANTARA PROVINSI BANTEN 2026
# Skrip final (mandiri, satu file)
# ---------------------------------------------------------------------
# Model terpilih : tren linear + AR(1) + Lebaran H s.d. H+7 pada log perjalanan
# Pembanding     : tren + AR(1), SARIMA(0,1,2)(1,0,1)[12] + drift, SARIMAX Lebaran
#                  H+-10, naif, dan naif musiman
# Validasi       : rolling origin, titik awal Des 2024 - Nov 2025, target <= Des 2025;
#                  diperiksa ulang dengan titik awal Des 2023 - Nov 2024
# Uji            : latih Jan 2021 - Des 2025, uji Jan - Sep 2026 (aktual tersedia)
# Ramalan        : Jan - Des 2026 (12 bulan) beserta interval prediksi 80% dan 95%
#
# Cara pakai: Rscript Peramalan_Wisatawan_Banten_2026_FINAL.R dari folder proyek,
# atau buka di RStudio lalu Source. Waktu jalan kurang dari 1 menit.
# Paket yang dibutuhkan: forecast, urca.
# =====================================================================

# 0. KONFIGURASI -------------------------------------------------------
# Folder proyek = folder yang memuat "data": folder kerja, atau folder skrip ini.
cari_folder <- function() {
  arg <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  sumber <- unlist(lapply(sys.frames(), function(f) f$ofile))
  calon <- c(".", dirname(c(arg, sumber)))
  ada <- calon[dir.exists(file.path(calon, "data"))]
  if (!length(ada)) stop("Folder 'data' tidak ditemukan. Atur folder kerja ke folder proyek.")
  ada[1]
}
folder_proyek <- cari_folder()
data_dir <- file.path(folder_proyek, "data")
output_dir <- file.path(folder_proyek, "hasil_final_2026")
grafik_dir <- file.path(output_dir, "grafik_slide")
dir.create(grafik_dir, recursive = TRUE, showWarnings = FALSE)

lib_proyek <- file.path(folder_proyek, ".R-library")
if (dir.exists(lib_proyek)) .libPaths(c(lib_proyek, .libPaths()))
if (!requireNamespace("forecast", quietly = TRUE)) {
  stop("Paket forecast belum tersedia. Jalankan install.packages('forecast').")
}

daftar_tahun <- 2021:2026
prefix_file <- paste0("Jumlah Perjalanan Wisatawan Nusantara Menurut ",
                      "Kabupaten_Kota Tujuan di Provinsi Banten, ")
nama_total <- "Provinsi Banten"
akhir_latih <- as.Date("2025-12-01")
awal_rolling <- as.Date("2024-12-01") # orde SARIMA dibekukan dengan data s.d. Des 2024
horizon <- 12L
awal_cek <- as.Date("2023-12-01") # titik awal pertama untuk pemeriksaan ulang validasi
# Jendela Lebaran (hari terhadap 1 Syawal).
jendela_h7 <- c(0, 7)     # H s.d. H+7, dipakai model terpilih
jendela_h10 <- c(-10, 10) # H-10 s.d. H+10, dipakai SARIMAX pembanding

# Tanggal 1 Syawal menurut sidang isbat pemerintah (sumber: laporan penelitian).
idulfitri <- as.Date(c("2021-05-13", "2022-05-02", "2023-04-22",
                       "2024-04-10", "2025-03-31", "2026-03-21"))

bulan_id <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni", "Juli",
              "Agustus", "September", "Oktober", "November", "Desember")
bln <- c("Jan", "Feb", "Mar", "Apr", "Mei", "Jun", "Jul", "Agu", "Sep", "Okt", "Nov", "Des")

# Warna grafik (selaras dengan template presentasi).
warna <- c(navy = "#1F3864", merah = "#8B2F35", emas = "#D99A00",
           hijau = "#2E7D7A", abu = "#8C8C8C", abu_muda = "#D9D9D9")

simpan_csv <- function(df, nama) {
  write.csv(df, file.path(output_dir, nama), row.names = FALSE, na = "")
}
persen <- function(a, b) 100 * (a / b - 1)

# 1. IMPOR DAN VALIDASI DATA -------------------------------------------------
baca_tahun <- function(tahun) {
  f <- file.path(data_dir, paste0(prefix_file, tahun, ".csv"))
  isi <- read.csv(f, skip = 3, header = TRUE, check.names = FALSE,
                  colClasses = "character", na.strings = c("", "-"),
                  fileEncoding = "UTF-8-BOM")
  names(isi)[1] <- "wilayah"
  do.call(rbind, lapply(1:12, function(b) {
    teks <- trimws(isi[[b + 1]])
    nilai <- suppressWarnings(as.numeric(teks))
    stopifnot(!any(!is.na(teks) & is.na(nilai)))
    data.frame(tanggal = as.Date(sprintf("%d-%02d-01", tahun, b)), tahun = tahun,
               bulan = b, wilayah = trimws(isi$wilayah), perjalanan = nilai)
  }))
}
data_long <- do.call(rbind, lapply(daftar_tahun, baca_tahun))
data_long <- data_long[order(data_long$tanggal, data_long$wilayah), ]
stopifnot(anyDuplicated(data_long[, c("tanggal", "wilayah")]) == 0,
          length(unique(data_long$wilayah)) == 9,
          all(data_long$perjalanan >= 0, na.rm = TRUE))
wilayah_kab <- setdiff(sort(unique(data_long$wilayah)), nama_total)

# Total provinsi BPS vs jumlah delapan kabupaten/kota.
prov <- subset(data_long, wilayah == nama_total & !is.na(perjalanan))
prov <- prov[order(prov$tanggal), ]
jumlah_kab <- sapply(prov$tanggal, function(t) {
  sum(data_long$perjalanan[data_long$tanggal == t & data_long$wilayah != nama_total])
})
selisih_total <- data.frame(tanggal = prov$tanggal, total_bps = prov$perjalanan,
                            jumlah_8_wilayah = jumlah_kab,
                            selisih = prov$perjalanan - jumlah_kab)
anomali <- subset(selisih_total, selisih != 0)
simpan_csv(selisih_total, "01_validasi_total_vs_8_wilayah.csv")
cat("Bulan tidak konsisten:", nrow(anomali), "\n")
print(anomali, row.names = FALSE)

# Kab Pandeglang Juli 2025 tercatat 307 (diduga salah satuan). CSV tidak diubah.
# Seri model memakai total provinsi BPS sehingga tidak terpengaruh. Nilai
# rekonsiliasi (total - 7 wilayah lain) hanya dipakai untuk grafik kontribusi wilayah.
stopifnot(nrow(anomali) == 1, anomali$tanggal == as.Date("2025-07-01"))
data_wilayah <- data_long
for (i in seq_len(nrow(anomali))) {
  t <- anomali$tanggal[i]
  baris <- data_wilayah$tanggal == t & data_wilayah$wilayah == "Kab Pandeglang"
  data_wilayah$perjalanan[baris] <- data_wilayah$perjalanan[baris] + anomali$selisih[i]
}

N <- nrow(prov)
y <- ts(prov$perjalanan, start = c(2021, 1), frequency = 12)
k_latih <- match(akhir_latih, prov$tanggal)
k_rolling <- match(awal_rolling, prov$tanggal)
k_cek <- match(awal_cek, prov$tanggal)
stopifnot(identical(prov$tanggal, seq(as.Date("2021-01-01"), by = "month", length.out = N)),
          k_latih == 60L)
cat("Data provinsi:", format(prov$tanggal[1], "%b %Y"), "-",
    format(prov$tanggal[N], "%b %Y"), "(", N, "bulan )\n")

# 2. RINGKASAN DATA -------------------------------------------------------------
tahunan <- aggregate(perjalanan ~ tahun, data = prov, FUN = sum)
tahunan$bulan_tersedia <- as.vector(table(prov$tahun))
tahunan$pertumbuhan_persen <- c(NA, persen(tahunan$perjalanan[-1], head(tahunan$perjalanan, -1)))
tahunan$pertumbuhan_persen[tahunan$bulan_tersedia < 12] <- NA
# 2026 belum lengkap: bandingkan bulan yang sama.
th_parsial <- tahunan$tahun[tahunan$bulan_tersedia < 12]
for (th in th_parsial) {
  b <- prov$bulan[prov$tahun == th]
  tahunan$pertumbuhan_bulan_sama[tahunan$tahun == th] <- persen(
    sum(prov$perjalanan[prov$tahun == th]),
    sum(prov$perjalanan[prov$tahun == th - 1 & prov$bulan %in% b]))
}
simpan_csv(tahunan, "02_total_tahunan.csv")

y24 <- prov$perjalanan[prov$tahun == 2024]
y25 <- prov$perjalanan[prov$tahun == 2025]
yoy_2025 <- persen(y25, y24)
# Pertumbuhan per bulan 2025 vs 2024 (dasar klaim "11 dari 12 bulan tumbuh > 20%").
pertumbuhan_bulanan <- data.frame(bulan = bulan_id, tahun_2024 = y24, tahun_2025 = y25,
                                  pertumbuhan_persen = yoy_2025)
simpan_csv(pertumbuhan_bulanan, "02b_pertumbuhan_bulanan_2025.csv")
cat("Bulan 2025 yang tumbuh > 20%:", sum(yoy_2025 > 20), "dari 12\n")

kontribusi <- do.call(rbind, lapply(wilayah_kab, function(w) {
  a <- sum(data_wilayah$perjalanan[data_wilayah$wilayah == w & data_wilayah$tahun == 2025])
  b <- sum(data_wilayah$perjalanan[data_wilayah$wilayah == w & data_wilayah$tahun == 2024])
  data.frame(wilayah = w, tahun_2024 = b, tahun_2025 = a, kenaikan = a - b,
             pertumbuhan_persen = persen(a, b))
}))
kontribusi$porsi_kenaikan_persen <- 100 * kontribusi$kenaikan / sum(kontribusi$kenaikan)
kontribusi <- kontribusi[order(-kontribusi$kenaikan), ]
simpan_csv(kontribusi, "03_kontribusi_wilayah_2025.csv")

# 3. LEBARAN EXPOSURE ---------------------------------------------------------------
# Banyak hari dalam bulan yang termasuk jendela di sekitar 1 Syawal.
bulan_kal <- seq(as.Date("2021-01-01"), as.Date("2026-12-01"), by = "month")
hitung_exposure <- function(jendela) {
  hari <- do.call(c, lapply(idulfitri, function(t) {
    seq(t + jendela[1], t + jendela[2], by = "day")
  }))
  n <- sapply(seq_along(bulan_kal), function(i) {
    akhir <- seq(bulan_kal[i], by = "month", length.out = 2)[2]
    sum(hari >= bulan_kal[i] & hari < akhir)
  })
  stopifnot(sum(n) == length(idulfitri) * (diff(jendela) + 1))
  n
}
lebaran_h7 <- hitung_exposure(jendela_h7)
lebaran_h10 <- hitung_exposure(jendela_h10)
# Untuk penanda grafik: bulan yang memuat sebagian besar pekan sesudah Idulfitri (H s.d. H+7).
bulan_lebaran <- as.Date(format(idulfitri + 3, "%Y-%m-01"))

# Tabel exposure: hanya bulan yang terkena jendela Lebaran.
# Contoh: Lebaran 2025 (31 Mar). Jendela H+-10 terbagi 11 hari di Maret dan 10 hari di
# April, padahal lonjakan hanya terjadi di April. Jendela H s.d. H+7 menempatkan
# 7 dari 8 harinya di April.
tabel_exposure <- data.frame(tanggal = bulan_kal, hari_h7 = lebaran_h7, hari_h10 = lebaran_h10,
                             penanda_grafik = bulan_kal %in% bulan_lebaran)
tabel_exposure$perjalanan <- prov$perjalanan[match(bulan_kal, prov$tanggal)]
tabel_exposure <- subset(tabel_exposure, hari_h10 > 0)
simpan_csv(tabel_exposure, "14_lebaran_exposure.csv")
cat("\n=== LEBARAN EXPOSURE (jumlah hari per bulan) ===\n")
print(tabel_exposure, row.names = FALSE)

# Apakah bulan Lebaran memang lebih tinggi daripada bulan di sekitarnya?
efek_lebaran <- do.call(rbind, lapply(match(bulan_lebaran, prov$tanggal), function(k) {
  setahun <- prov$perjalanan[prov$tahun == prov$tahun[k]]
  data.frame(bulan_lebaran = prov$tanggal[k], perjalanan = prov$perjalanan[k],
             rata_bulan_sebelum_sesudah = mean(prov$perjalanan[c(k - 1, k + 1)]),
             selisih_persen = persen(prov$perjalanan[k], mean(prov$perjalanan[c(k - 1, k + 1)])),
             peringkat_dalam_tahun = sum(setahun > prov$perjalanan[k]) + 1,
             bulan_tersedia = length(setahun))
}))
simpan_csv(efek_lebaran, "15_bulan_lebaran_vs_sekitar.csv")
cat("\n=== BULAN LEBARAN VS BULAN SEBELUM DAN SESUDAH ===\n")
print(efek_lebaran, row.names = FALSE, digits = 4)

# 3b. UJI STASIONERITAS DAN PEMERIKSAAN DIFFERENCING ----------------------------------
# Diuji pada log perjalanan data latih (Jan 2021 - Des 2025), sama dengan seri model.
if (!requireNamespace("urca", quietly = TRUE)) {
  stop("Paket urca belum tersedia. Jalankan install.packages('urca').")
}
z_latih <- log(window(y, end = time(y)[k_latih]))
uji_adf <- function(x, tipe, ket) {
  u <- urca::ur.df(x, type = tipe, selectlags = "AIC")
  stat <- unname(u@teststat[1]); kritis <- unname(u@cval[1, "5pct"])
  data.frame(uji = "ADF (H0: ada akar unit)", seri = ket, statistik = stat, kritis_5persen = kritis,
             kesimpulan = if (stat < kritis) "stasioner" else "tidak stasioner")
}
uji_kpss <- function(x, tipe, ket) {
  u <- urca::ur.kpss(x, type = tipe, lags = "short")
  stat <- unname(u@teststat); kritis <- unname(u@cval[1, "5pct"])
  data.frame(uji = "KPSS (H0: stasioner)", seri = ket, statistik = stat, kritis_5persen = kritis,
             kesimpulan = if (stat > kritis) "tidak stasioner" else "stasioner")
}
uji_stasioner <- rbind(
  uji_adf(z_latih, "drift", "log level, tanpa tren"),
  uji_kpss(z_latih, "mu", "log level, tanpa tren"),
  uji_adf(z_latih, "trend", "log level, dengan tren"),
  uji_kpss(z_latih, "tau", "log level, dengan tren"),
  uji_adf(diff(z_latih), "drift", "log, differencing 1 kali"),
  uji_kpss(diff(z_latih), "mu", "log, differencing 1 kali")
)
jumlah_diff <- data.frame(
  fungsi = c("ndiffs (KPSS)", "ndiffs (ADF)", "ndiffs (PP)", "nsdiffs (seas)", "nsdiffs (OCSB)"),
  jumlah_differencing = c(forecast::ndiffs(z_latih, test = "kpss"),
                          forecast::ndiffs(z_latih, test = "adf"),
                          forecast::ndiffs(z_latih, test = "pp"),
                          forecast::nsdiffs(z_latih, test = "seas"),
                          forecast::nsdiffs(z_latih, test = "ocsb")))
simpan_csv(uji_stasioner, "12_uji_stasioneritas.csv")
simpan_csv(jumlah_diff, "13_jumlah_differencing.csv")
cat("\n=== UJI STASIONERITAS (log, data latih) ===\n")
print(uji_stasioner, row.names = FALSE, digits = 4)
print(jumlah_diff, row.names = FALSE)
# Tanpa tren, level tidak stasioner. Dengan tren linear, ADF dan KPSS sama-sama
# menyimpulkan stasioner, jadi seri ini stasioner di sekitar tren dan tidak perlu
# differencing. Buktinya: pada model d = 1, akar MA menempel di lingkaran satuan
# (ma1 + ma2 = -1), tanda differencing berlebih.
cek_diff <- do.call(rbind, lapply(list(c(0, 1, 1), c(0, 1, 2)), function(o) {
  musim <- if (o[3] == 2) c(1, 0, 1) else c(0, 0, 0)
  f <- forecast::Arima(z_latih, order = o, seasonal = musim, include.drift = TRUE)
  ma <- coef(f)[grep("^ma", names(coef(f)))]
  data.frame(model = if (o[3] == 2) "SARIMA(0,1,2)(1,0,1)[12] + drift" else "ARIMA(0,1,1) + drift",
             jumlah_koefisien_ma = sum(ma), modulus_akar_ma_terkecil = min(Mod(polyroot(c(1, ma)))))
}))
simpan_csv(cek_diff, "16_cek_differencing_berlebih.csv")
cat("\n=== CEK DIFFERENCING BERLEBIH (modulus 1 = akar satuan) ===\n")
print(cek_diff, row.names = FALSE, digits = 5)

# 4. MODEL ---------------------------------------------------------------------------
label_model <- c(
  Tren_Lebaran = "Tren + AR(1) + Lebaran H s.d. H+7 (log)",
  Tren = "Tren + AR(1) (log)",
  SARIMA_log = "SARIMA(0,1,2)(1,0,1)[12] + drift (log)",
  SARIMAX_Lebaran = "SARIMAX Lebaran H\u00b110 (log)",
  Naif = "Naif",
  Naif_Musiman = "Naif musiman"
)
# Dengan d = 0, include.drift pada forecast::Arima berarti tren linear.
spesifikasi <- list(
  Tren_Lebaran = list(order = c(1, 0, 0), seasonal = c(0, 0, 0), lebaran = lebaran_h7),
  Tren = list(order = c(1, 0, 0), seasonal = c(0, 0, 0), lebaran = NULL),
  SARIMA_log = list(order = c(0, 1, 2), seasonal = c(1, 0, 1), lebaran = NULL),
  SARIMAX_Lebaran = list(order = c(0, 1, 2), seasonal = c(1, 0, 1), lebaran = lebaran_h10)
)
ramal <- function(model, y_latih, h, spek = spesifikasi[[model]]) {
  k <- length(y_latih)
  lv <- c(80, 95)
  if (model == "Naif") {
    fc <- forecast::naive(y_latih, h = h, level = lv)
    fit <- NULL
  } else if (model == "Naif_Musiman") {
    fc <- forecast::snaive(y_latih, h = h, level = lv)
    fit <- NULL
  } else {
    argumen <- list(y = y_latih, order = spek$order, include.drift = TRUE, lambda = 0,
                    seasonal = list(order = spek$seasonal, period = 12))
    if (!is.null(spek$lebaran)) argumen$xreg <- cbind(lebaran = spek$lebaran[seq_len(k)])
    # do.call menyimpan nilai (bukan nama variabel) di call; dibutuhkan predict.Arima.
    fit <- tryCatch(do.call(forecast::Arima, argumen),
                    error = function(e) do.call(forecast::Arima, c(argumen, method = "ML")))
    fc <- if (!is.null(spek$lebaran)) {
      forecast::forecast(fit, xreg = cbind(lebaran = spek$lebaran[k + seq_len(h)]), level = lv)
    } else forecast::forecast(fit, h = h, level = lv)
  }
  list(fit = fit, fc = fc,
       hasil = data.frame(prediksi = as.numeric(fc$mean),
                          bawah_80 = as.numeric(fc$lower[, 1]), atas_80 = as.numeric(fc$upper[, 1]),
                          bawah_95 = as.numeric(fc$lower[, 2]), atas_95 = as.numeric(fc$upper[, 2])))
}
metrik <- function(aktual, prediksi, skala) {
  e <- aktual - prediksi
  c(MAE = mean(abs(e)), RMSE = sqrt(mean(e^2)), MAPE = 100 * mean(abs(e / aktual)),
    MASE = mean(abs(e) / skala))
}
# Skala MASE = MAE naif musiman (lag 12) pada data latih.
skala_mase <- function(y_latih) mean(abs(diff(as.numeric(y_latih), lag = 12)))

# 5. VALIDASI ROLLING ORIGIN (DASAR PEMILIHAN MODEL) -------------------------------------
# Target tidak pernah melewati Des 2025, sehingga data uji 2026 tidak ikut memilih model.
jalankan_rolling <- function(asal, model = names(label_model), spek = spesifikasi) {
  do.call(rbind, lapply(asal, function(k) {
    y_latih <- window(y, end = time(y)[k])
    h <- min(horizon, k_latih - k)
    do.call(rbind, lapply(model, function(m) {
      r <- suppressWarnings(ramal(m, y_latih, h, spek[[m]]))
      data.frame(model = m, asal = prov$tanggal[k], h = seq_len(h),
                 target = prov$tanggal[k + seq_len(h)],
                 aktual = as.numeric(y[k + seq_len(h)]), prediksi = r$hasil$prediksi,
                 skala = skala_mase(y_latih))
    }))
  }))
}
ringkas_rolling <- function(rolling) {
  hasil <- do.call(rbind, lapply(names(label_model), function(m) {
    d <- rolling[rolling$model == m, ]
    e <- d$aktual - d$prediksi
    data.frame(model = label_model[[m]], kode = m, n_ramalan = nrow(d),
               MAE = mean(abs(e)), RMSE = sqrt(mean(e^2)),
               MAPE = 100 * mean(abs(e / d$aktual)), MASE = mean(abs(e) / d$skala))
  }))
  hasil[order(hasil$MASE), ]
}
asal <- k_rolling:(k_latih - 1L)
rolling <- jalankan_rolling(asal)
simpan_csv(rolling, "04_rolling_origin_detail.csv")
tabel_rolling <- ringkas_rolling(rolling)
model_terbaik <- tabel_rolling$kode[1]
simpan_csv(tabel_rolling, "05_evaluasi_rolling_origin.csv")
cat("\n=== VALIDASI ROLLING ORIGIN (", length(asal), "titik awal ) ===\n")
print(tabel_rolling, row.names = FALSE, digits = 4)
cat("Model terbaik:", label_model[[model_terbaik]], "\n")

# Pemeriksaan ulang: titik awal satu tahun lebih awal. Periode ini memuat lompatan
# Des 2024 - Jan 2025, sehingga galat semua model lebih besar.
asal_cek <- k_cek:(k_rolling - 1L)
tabel_cek <- ringkas_rolling(jalankan_rolling(asal_cek))
simpan_csv(tabel_cek, "05b_evaluasi_rolling_origin_2024.csv")
cat("\n=== PEMERIKSAAN ULANG (titik awal Des 2023 - Nov 2024) ===\n")
print(tabel_cek, row.names = FALSE, digits = 4)

# Apakah hasil bergantung pada pilihan jendela Lebaran?
sensitivitas <- do.call(rbind, lapply(
  list(c(-10, 10), c(-10, 0), c(-7, 7), c(-3, 3), c(0, 3), c(0, 7), c(0, 10), c(0, 14)),
  function(j) {
    spek <- spesifikasi["Tren_Lebaran"]
    spek$Tren_Lebaran$lebaran <- hitung_exposure(j)
    f <- ramal("Tren_Lebaran", window(y, end = time(y)[k_latih]), 1, spek$Tren_Lebaran)$fit
    mase <- function(a) {
      d <- jalankan_rolling(a, "Tren_Lebaran", spek)
      mean(abs(d$aktual - d$prediksi) / d$skala)
    }
    b <- coef(f)[["lebaran"]]
    z <- b / sqrt(f$var.coef["lebaran", "lebaran"])
    data.frame(jendela = sprintf("H%+d s.d. H%+d", j[1], j[2]), koefisien_per_hari = b, z = z,
               p = 2 * pnorm(-abs(z)), AICc = f$aicc, MASE_validasi = mase(asal),
               MASE_cek_2024 = mase(asal_cek))
  }))
simpan_csv(sensitivitas, "17_sensitivitas_jendela_lebaran.csv")
cat("\n=== SENSITIVITAS JENDELA LEBARAN ===\n")
print(sensitivitas, row.names = FALSE, digits = 3)

# 6. UJI JAN - SEP 2026 DAN RAMALAN JAN - DES 2026 -----------------------------------------
y_latih <- window(y, end = time(y)[k_latih])
bulan_ramal <- seq(as.Date("2026-01-01"), by = "month", length.out = horizon)
aktual_2026 <- prov$perjalanan[match(bulan_ramal, prov$tanggal)]
ada <- !is.na(aktual_2026)
hasil <- lapply(setNames(names(label_model), names(label_model)), function(m) {
  suppressWarnings(ramal(m, y_latih, horizon))
})
tabel_uji <- do.call(rbind, lapply(names(label_model), function(m) {
  mt <- metrik(aktual_2026[ada], hasil[[m]]$hasil$prediksi[ada], skala_mase(y_latih))
  data.frame(model = label_model[[m]], kode = m, t(mt),
             galat_maret_persen = 100 * (aktual_2026[3] - hasil[[m]]$hasil$prediksi[3]) / aktual_2026[3],
             total_ramalan_2026 = sum(hasil[[m]]$hasil$prediksi))
}))
simpan_csv(tabel_uji, "06_evaluasi_uji_jan_sep_2026.csv")
cat("\n=== UJI JAN - SEP 2026 ===\n")
print(tabel_uji, row.names = FALSE, digits = 4)

ramalan <- data.frame(tanggal = bulan_ramal, bulan = bulan_id,
                      round(hasil[[model_terbaik]]$hasil), aktual = aktual_2026)
ramalan$selisih <- ramalan$aktual - ramalan$prediksi
ramalan$galat_persen <- 100 * abs(ramalan$selisih) / ramalan$aktual
ramalan$dalam_interval_95 <- ramalan$aktual >= ramalan$bawah_95 & ramalan$aktual <= ramalan$atas_95
simpan_csv(ramalan, "07_ramalan_2026_model_terbaik.csv")
semua_ramalan <- data.frame(tanggal = bulan_ramal, aktual = aktual_2026,
                            sapply(hasil, function(r) round(r$hasil$prediksi)))
simpan_csv(semua_ramalan, "08_ramalan_2026_semua_model.csv")
cat("\n=== RAMALAN 2026:", label_model[[model_terbaik]], "===\n")
print(ramalan[, -1], row.names = FALSE)
cat("Total ramalan 2026:", sum(ramalan$prediksi), "\n")

# Koefisien beserta uji z (p-value) untuk satu model ARIMA.
tabel_koef <- function(fit) {
  se <- sqrt(diag(fit$var.coef))
  data.frame(parameter = names(coef(fit)), estimasi = coef(fit), galat_baku = se,
             z = coef(fit) / se, p = 2 * pnorm(-abs(coef(fit) / se)), row.names = NULL)
}
# AICc, BIC, dan uji Ljung-Box residual (lag 24; fitdf = banyak parameter ARMA).
# AICc hanya sebanding antarmodel dengan differencing yang sama.
tabel_diagnostik <- function(fit) {
  lb <- Box.test(residuals(fit), lag = 24, type = "Ljung-Box", fitdf = sum(fit$arma[1:4]))
  data.frame(d = fit$arma[6], AICc = fit$aicc, BIC = fit$bic,
             ljung_box_lag24 = unname(lb$statistic), p_ljung_box = lb$p.value)
}

# Diagnostik model terbaik (data latih Jan 2021 - Des 2025).
fit_terbaik <- hasil[[model_terbaik]]$fit
if (!is.null(fit_terbaik)) {
  koef <- tabel_koef(fit_terbaik)
  diagnostik <- tabel_diagnostik(fit_terbaik)
  simpan_csv(koef, "09_koefisien_model_terbaik.csv")
  simpan_csv(diagnostik, "10_diagnostik_model_terbaik.csv")
  cat("\n=== KOEFISIEN DAN DIAGNOSTIK ===\n")
  print(koef, row.names = FALSE, digits = 4)
  print(diagnostik, row.names = FALSE, digits = 4)
}

# Koefisien 'lebaran' = perubahan log perjalanan per 1 hari exposure.
if ("lebaran" %in% names(coef(fit_terbaik))) {
  b <- coef(fit_terbaik)[["lebaran"]]
  sb <- sqrt(fit_terbaik$var.coef["lebaran", "lebaran"])
  n_hari <- diff(jendela_h7) + 1
  ef <- 100 * (exp(n_hari * (b + c(0, -1, 1) * qnorm(0.975) * sb)) - 1)
  cat(sprintf("Efek satu Lebaran penuh (%d hari): +%.1f%% (IK 95%%: %.1f%% - %.1f%%)\n",
              n_hari, ef[1], ef[2], ef[3]))
}

# Model ARIMA pembanding.
pembanding <- setdiff(names(spesifikasi), model_terbaik)
gabung <- function(f) do.call(rbind, lapply(pembanding, function(m) {
  data.frame(model = label_model[[m]], f(hasil[[m]]$fit))
}))
koef_pembanding <- gabung(tabel_koef)
diagnostik_pembanding <- gabung(tabel_diagnostik)
simpan_csv(koef_pembanding, "09b_koefisien_pembanding.csv")
simpan_csv(diagnostik_pembanding, "10b_diagnostik_pembanding.csv")
cat("\n=== KOEFISIEN DAN DIAGNOSTIK PEMBANDING ===\n")
print(koef_pembanding, row.names = FALSE, digits = 4)
print(diagnostik_pembanding, row.names = FALSE, digits = 4)

# Pembaruan: latih ulang dengan seluruh data (s.d. bulan terakhir), ramal sisa 2026.
h_sisa <- 12L - as.integer(format(prov$tanggal[N], "%m"))
if (h_sisa > 0) {
  baru <- suppressWarnings(ramal(model_terbaik, y, h_sisa))
  pembaruan <- data.frame(tanggal = seq(prov$tanggal[N], by = "month", length.out = h_sisa + 1)[-1],
                          round(baru$hasil))
  simpan_csv(pembaruan, "11_ramalan_pembaruan_sisa_2026.csv")
  cat("\n=== PEMBARUAN SISA 2026 (latih s.d.", format(prov$tanggal[N], "%b %Y"), ") ===\n")
  print(pembaruan, row.names = FALSE)
  total_pembaruan <- sum(aktual_2026[ada]) + sum(pembaruan$prediksi)
  cat("Total 2026 versi pembaruan (aktual Jan - Sep + ramalan sisa):", total_pembaruan, "\n")
  # Interval total: jumlah batas bulanan bukan interval total, jadi dihitung lewat simulasi.
  set.seed(2026)
  x_sisa <- spesifikasi[[model_terbaik]]$lebaran
  if (!is.null(x_sisa)) x_sisa <- cbind(lebaran = x_sisa[N + seq_len(h_sisa)])
  sim <- replicate(5000, sum(simulate(baru$fit, nsim = h_sisa, xreg = x_sisa, future = TRUE)))
  q <- sum(aktual_2026[ada]) + quantile(sim, c(0.1, 0.9, 0.025, 0.975), names = FALSE)
  total_2026 <- data.frame(aktual_berjalan = sum(aktual_2026[ada]), ramalan_sisa = sum(pembaruan$prediksi),
                           total = total_pembaruan, bawah_80 = round(q[1]), atas_80 = round(q[2]),
                           bawah_95 = round(q[3]), atas_95 = round(q[4]),
                           pertumbuhan_persen = persen(total_pembaruan, sum(y25)),
                           tumbuh_bawah_95 = persen(q[3], sum(y25)), tumbuh_atas_95 = persen(q[4], sum(y25)))
  simpan_csv(total_2026, "18_total_2026.csv")
  print(total_2026, row.names = FALSE, digits = 4)
}

# 7. GRAFIK UNTUK SLIDE (PNG 16:9, siap tempel di Canva) ---------------------------------
mulai_png <- function(nama, w = 1800, h = 900) {
  png(file.path(grafik_dir, nama), width = w, height = h, res = 180, family = "sans")
  par(mar = c(3.2, 4.6, 1.2, 1), mgp = c(2.6, 0.7, 0), las = 1, bty = "n",
      col.axis = "#404040", col.lab = "#404040", cex.axis = 0.9)
}
sumbu_juta <- function(rentang) {
  at <- pretty(rentang)
  axis(2, at = at, labels = format(at / 1e6, decimal.mark = ","), col = NA, col.ticks = NA)
  abline(h = at, col = "#EDEDED")
}

# G1. Seri waktu 2021 - Sep 2026 dengan periode 2025 dan bulan Lebaran.
mulai_png("G1_tren_2021_2026.png")
rentang <- range(prov$perjalanan)
plot(prov$tanggal, prov$perjalanan, type = "n", axes = FALSE, xlab = "",
     ylab = "Juta perjalanan", ylim = rentang)
rect(as.Date("2025-01-01"), rentang[1] - 1e6, as.Date("2025-12-31"), rentang[2] + 1e6,
     col = "#F6EDE1", border = NA)
sumbu_juta(rentang)
axis(1, at = as.Date(paste0(2021:2026, "-01-01")), labels = 2021:2026, col = NA, col.ticks = NA)
lines(prov$tanggal, prov$perjalanan, lwd = 2.5, col = warna[["navy"]])
leb_bulan <- prov$tanggal %in% bulan_lebaran
points(prov$tanggal[leb_bulan], prov$perjalanan[leb_bulan], pch = 21, cex = 1.6,
       bg = warna[["emas"]], col = "white", lwd = 1.5)
text(as.Date("2025-07-01"), rentang[1] + 0.03 * diff(rentang),
     sprintf("2025: +%s%%", format(round(tahunan$pertumbuhan_persen[tahunan$tahun == 2025], 2),
                                  decimal.mark = ",")),
     col = warna[["merah"]], font = 2, cex = 1)
legend("topleft", c("Perjalanan bulanan", "Bulan Lebaran"), lwd = c(2.5, NA),
       pch = c(NA, 21), pt.bg = c(NA, warna[["emas"]]), col = c(warna[["navy"]], "white"),
       pt.cex = 1.6, bty = "n", cex = 0.9, inset = c(0.01, 0))
dev.off()

# G2. Kontribusi wilayah terhadap kenaikan 2025.
mulai_png("G2_kontribusi_wilayah_2025.png")
par(mar = c(3.6, 12.5, 1.2, 1))
d <- kontribusi[nrow(kontribusi):1, ]
b <- barplot(d$porsi_kenaikan_persen, horiz = TRUE, names.arg = d$wilayah, las = 1, border = NA,
             col = ifelse(rank(-d$porsi_kenaikan_persen) <= 3, warna[["navy"]], "#9DB0CF"),
             xlim = c(0, max(d$porsi_kenaikan_persen) * 1.6), axes = FALSE,
             xlab = "", cex.names = 0.95)
mtext("Porsi dari total kenaikan 2025 (%)  |  dalam kurung: pertumbuhan wilayah 2025 vs 2024",
      side = 1, line = 1.2, cex = 0.85, col = "#404040")
text(d$porsi_kenaikan_persen, b, sprintf("%s%%  (tumbuh +%s%%)",
                                          format(round(d$porsi_kenaikan_persen, 1), decimal.mark = ","),
                                          format(round(d$pertumbuhan_persen, 1), decimal.mark = ",")),
     pos = 4, cex = 0.85, col = "#404040")
dev.off()

# G3. Pola bulanan per tahun: puncak mengikuti Lebaran.
mulai_png("G3_puncak_mengikuti_lebaran.png")
tahun_g3 <- 2023:2026
warna_g3 <- c("#B7C3D9", "#6F86B3", warna[["navy"]], warna[["merah"]])
rentang <- range(prov$perjalanan[prov$tahun %in% tahun_g3])
plot(1:12, type = "n", xlim = c(1, 12.6), ylim = rentang, axes = FALSE, xlab = "",
     ylab = "Juta perjalanan")
sumbu_juta(rentang)
axis(1, at = 1:12, labels = bln, col = NA, col.ticks = NA)
for (i in seq_along(tahun_g3)) {
  s <- prov[prov$tahun == tahun_g3[i], ]
  lines(s$bulan, s$perjalanan, lwd = 2.5, col = warna_g3[i])
  idx <- which(s$tanggal %in% bulan_lebaran)
  points(s$bulan[idx], s$perjalanan[idx], pch = 21, cex = 1.8, bg = warna[["emas"]], col = "white")
}
# Label tahun di ujung garis, dari nilai tertinggi; digeser turun bila terlalu rapat.
ujung <- do.call(rbind, lapply(seq_along(tahun_g3), function(i) {
  s <- prov[prov$tahun == tahun_g3[i], ]
  data.frame(x = max(s$bulan), y = tail(s$perjalanan, 1), i = i)
}))
ujung <- ujung[order(-ujung$y), ]
for (j in seq_len(nrow(ujung))[-1]) {
  atas <- which(ujung$x[seq_len(j - 1)] == ujung$x[j])
  if (length(atas)) ujung$y[j] <- min(ujung$y[j], ujung$y[max(atas)] - 0.06 * diff(rentang))
}
text(ujung$x + 0.15, ujung$y, tahun_g3[ujung$i], col = warna_g3[ujung$i], font = 2, adj = 0, cex = 0.9)
legend("topright", "Bulan Lebaran (pekan sesudah Idulfitri)", pch = 21, pt.bg = warna[["emas"]],
       col = "white", pt.cex = 1.8, bty = "n", cex = 0.9)
dev.off()

# G4. Uji Jan - Sep 2026: aktual vs tiga model (yang lain ada di tabel 06).
mulai_png("G4_uji_2026_tiga_model.png")
model_g4 <- c("Tren_Lebaran", "SARIMA_log", "Naif")
warna_model <- c(Tren_Lebaran = warna[["merah"]], SARIMA_log = warna[["hijau"]], Naif = warna[["abu"]])
lty_model <- c(Tren_Lebaran = 1, SARIMA_log = 2, Naif = 3)
rentang <- range(c(aktual_2026, sapply(hasil[model_g4], function(r) r$hasil$prediksi)), na.rm = TRUE)
rentang[2] <- rentang[2] + 0.3 * diff(rentang) # ruang legenda di atas data
plot(1:12, type = "n", ylim = rentang, axes = FALSE, xlab = "", ylab = "Juta perjalanan")
sumbu_juta(rentang)
axis(1, at = 1:12, labels = bln, col = NA, col.ticks = NA)
rect(9.5, rentang[1] - 1e6, 12.5, rentang[2] + 1e6, col = "#F4F4F4", border = NA)
text(11, rentang[1], "aktual belum tersedia", col = "#8C8C8C", cex = 0.8)
for (m in model_g4) {
  lines(1:12, hasil[[m]]$hasil$prediksi, lwd = 2.5, col = warna_model[[m]], lty = lty_model[[m]])
}
points(which(ada), aktual_2026[ada], pch = 19, cex = 1.4, col = warna[["navy"]])
legend("topright", c("Aktual", label_model[model_g4]), pch = c(19, NA, NA, NA), lwd = c(NA, 2.5, 2.5, 2.5),
       lty = c(NA, lty_model), col = c(warna[["navy"]], warna_model), bty = "n", cex = 0.85,
       seg.len = 2.5)
dev.off()

# G5. Ramalan 2026 model terbaik dengan interval prediksi.
mulai_png("G5_ramalan_2026.png")
r <- hasil[[model_terbaik]]$hasil
x_hist <- prov$tanggal[prov$tanggal >= as.Date("2023-01-01")]
y_hist <- prov$perjalanan[prov$tanggal >= as.Date("2023-01-01")]
rentang <- range(c(y_hist, r$bawah_95, r$atas_95))
plot(range(c(x_hist, bulan_ramal)), rentang, type = "n", axes = FALSE, xlab = "",
     ylab = "Juta perjalanan")
sumbu_juta(rentang)
axis(1, at = as.Date(paste0(2023:2026, "-01-01")), labels = 2023:2026, col = NA, col.ticks = NA)
polygon(c(bulan_ramal, rev(bulan_ramal)), c(r$bawah_95, rev(r$atas_95)),
        col = adjustcolor(warna[["merah"]], 0.12), border = NA)
polygon(c(bulan_ramal, rev(bulan_ramal)), c(r$bawah_80, rev(r$atas_80)),
        col = adjustcolor(warna[["merah"]], 0.22), border = NA)
lines(x_hist[x_hist <= akhir_latih], y_hist[x_hist <= akhir_latih], lwd = 2.5, col = warna[["navy"]])
lines(c(akhir_latih, bulan_ramal), c(y[k_latih], r$prediksi), lwd = 2.5, lty = 2, col = warna[["merah"]])
points(bulan_ramal[ada], aktual_2026[ada], pch = 19, cex = 1.2, col = warna[["navy"]])
abline(v = akhir_latih, lty = 3, col = "#8C8C8C")
legend("topleft", c("Aktual", "Ramalan 2026", "Interval 80%", "Interval 95%"),
       lwd = c(2.5, 2.5, NA, NA), lty = c(1, 2, NA, NA), pch = c(19, NA, 15, 15), pt.cex = c(1.2, 1, 2.2, 2.2),
       col = c(warna[["navy"]], warna[["merah"]], adjustcolor(warna[["merah"]], 0.45),
               adjustcolor(warna[["merah"]], 0.2)), bty = "n", cex = 0.85)
dev.off()

# G6. Diagnostik residual model terbaik.
if (!is.null(fit_terbaik)) {
  mulai_png("G6_residual_model_terbaik.png", w = 1800, h = 800)
  par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.2, 1))
  res <- residuals(fit_terbaik)
  plot(prov$tanggal[seq_len(k_latih)], as.numeric(res), type = "h", lwd = 3, col = warna[["navy"]],
       axes = FALSE, xlab = "", ylab = "Residual (log)", main = "Residual", font.main = 1, cex.main = 1)
  axis(1, at = as.Date(paste0(2021:2026, "-01-01")), labels = 2021:2026, col = NA, col.ticks = NA)
  axis(2, col = NA, col.ticks = NA)
  abline(h = 0, col = "#8C8C8C")
  a <- acf(as.numeric(res), lag.max = 24, plot = FALSE)
  batas <- qnorm(0.975) / sqrt(length(res))
  plot(a$lag[-1], a$acf[-1], type = "h", lwd = 4, col = warna[["navy"]], ylim = c(-0.5, 0.5),
       axes = FALSE, xlab = "Lag (bulan)", ylab = "ACF", main = "Autokorelasi residual",
       font.main = 1, cex.main = 1)
  axis(1, at = c(1, 6, 12, 18, 24), col = NA, col.ticks = NA)
  axis(2, col = NA, col.ticks = NA)
  abline(h = c(-batas, batas), lty = 2, col = warna[["merah"]])
  abline(h = 0, col = "#8C8C8C")
  dev.off()
}

# G7. Dua cara membuat seri stasioner: mengeluarkan tren vs differencing 1 kali.
mulai_png("G7_differencing.png", w = 1800, h = 1100)
par(mfrow = c(2, 2), mar = c(3.4, 4.4, 2.4, 1))
t_latih <- prov$tanggal[seq_len(k_latih)]
dz_latih <- diff(z_latih)
waktu <- seq_along(z_latih)
garis_tren <- fitted(lm(as.numeric(z_latih) ~ waktu))
sisa_tren <- as.numeric(z_latih) - garis_tren
ringkas_uji <- function(ket) {
  u <- uji_stasioner[uji_stasioner$seri == ket, ]
  sprintf("ADF %s  |  KPSS %s", format(round(u$statistik[1], 2), decimal.mark = ","),
          format(round(u$statistik[2], 3), decimal.mark = ","))
}
panel_seri <- function(x, nilai, judul, ylab, garis_nol = FALSE) {
  plot(x, nilai, type = "l", lwd = 2.2, col = warna[["navy"]], axes = FALSE, xlab = "",
       ylab = ylab, main = judul, font.main = 2, cex.main = 1)
  axis(1, at = as.Date(paste0(2021:2026, "-01-01")), labels = 2021:2026, col = NA, col.ticks = NA)
  axis(2, at = axTicks(2), labels = format(axTicks(2), decimal.mark = ","), col = NA, col.ticks = NA)
  if (garis_nol) abline(h = mean(nilai), lty = 2, col = warna[["merah"]])
}
panel_acf <- function(nilai, judul) {
  a <- acf(nilai, lag.max = 24, plot = FALSE)
  batas <- qnorm(0.975) / sqrt(length(nilai))
  plot(a$lag[-1], a$acf[-1], type = "h", lwd = 4, col = warna[["navy"]], ylim = c(-0.6, 1),
       axes = FALSE, xlab = "", ylab = "ACF", main = judul, font.main = 1, cex.main = 0.95)
  axis(1, at = c(1, 6, 12, 18, 24), col = NA, col.ticks = NA)
  mtext("Lag (bulan)", side = 1, line = 2.2, cex = 0.75, col = "#404040")
  axis(2, at = axTicks(2), labels = format(axTicks(2), decimal.mark = ","), col = NA, col.ticks = NA)
  abline(h = c(-batas, batas), lty = 2, col = warna[["merah"]])
  abline(h = 0, col = "#8C8C8C")
}
panel_seri(t_latih, as.numeric(z_latih), "Log perjalanan dan tren linear", "ln(perjalanan)")
lines(t_latih, garis_tren, lty = 2, lwd = 2, col = warna[["merah"]])
panel_seri(t_latih[-1], as.numeric(dz_latih), "Differencing 1 kali", "\u0394 ln(perjalanan)",
           garis_nol = TRUE)
panel_acf(sisa_tren, paste("ACF sesudah tren dikeluarkan  |", ringkas_uji("log level, dengan tren")))
panel_acf(as.numeric(dz_latih), paste("ACF lag 1 negatif: differencing berlebih  |",
                                      ringkas_uji("log, differencing 1 kali")))
dev.off()

writeLines(capture.output(sessionInfo()), file.path(output_dir, "sesi_R.txt"))
cat("\nSelesai. Tabel di", output_dir, "| grafik di", grafik_dir, "\n")
