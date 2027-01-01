# Peramalan perjalanan wisatawan nusantara ke Provinsi Banten, 2026

Analisis jumlah perjalanan wisatawan nusantara bulanan ke Banten (BPS, Januari 2021 - September 2026) dan ramalannya sampai Desember 2026.

## Hasil utama

- **Ramalan 2026:** sekitar **67,2 juta perjalanan**, naik 7,4% dari 2025 (interval 95%: 64,1 - 71,1 juta). Angka ini gabungan data aktual Januari - September dan ramalan Oktober - Desember.
- **Ketepatan:** saat diuji pada Januari - September 2026, rata-rata kesalahan model (MAPE) adalah **3,5%**.
- **Lebaran:** satu Lebaran penuh menaikkan perjalanan sekitar **20%** (interval 95%: 7% - 34%). Kenaikan terjadi pada hari H dan sesudahnya, bukan sebelum Lebaran.
- **Tahun 2025:** total naik 29,6%. Lompatannya terjadi antara November 2024 dan Januari 2025. Setelah itu kenaikannya lebih lambat: Januari - September 2026 hanya naik 5,6% dari periode yang sama pada 2025.

![Ramalan 2026](hasil_final_2026/grafik_slide/G5_ramalan_2026.png)

## Perbandingan model

Model dipilih dari validasi rolling origin dengan target sampai Desember 2025. Data 2026 hanya dipakai untuk uji akhir. MASE dan MAPE yang lebih kecil berarti lebih baik.

| Model | MASE validasi | MASE cek ulang | MAPE uji 2026 |
|---|---:|---:|---:|
| **Tren + AR(1) + Lebaran H s.d. H+7** | **0,494** | **0,975** | **3,5%** |
| Tren + AR(1) | 0,568 | 1,053 | 5,3% |
| SARIMA(0,1,2)(1,0,1)[12] + drift | 0,627 | 1,056 | 6,9% |
| SARIMAX Lebaran H±10 | 0,632 | 1,023 | 5,4% |
| Naif | 0,676 | 1,580 | 7,2% |
| Naif musiman | 1,872 | 1,419 | 9,9% |

Cek ulang memakai titik awal Desember 2023 - November 2024.

### Mengapa tanpa differencing?

Dengan tren linear, uji ADF dan KPSS sama-sama menyimpulkan seri stasioner. Saat seri tetap di-differencing, jumlah koefisien MA menjadi -1, tanda differencing berlebih. Residual model SARIMA juga masih berkorelasi (Ljung-Box p = 0,02), sedangkan residual model terpilih tidak (p = 0,16).

### Mengapa jendela Lebaran H s.d. H+7?

Jendela H-10 s.d. H tidak berpengaruh (p = 0,89), sedangkan semua jendela yang dimulai dari hari H berpengaruh (p < 0,01). Jendela yang lebih panjang, seperti H s.d. H+14, sedikit lebih baik pada validasi. H+7 tetap dipakai karena sama dengan definisi bulan Lebaran pada grafik dan hasilnya hampir sama. Rinciannya ada di `17_sensitivitas_jendela_lebaran.csv`.

## Keterbatasan

- Hanya ada lima Lebaran pada data latih, jadi besar efeknya belum pasti. Pada 2023, bulan Lebaran justru menjadi bulan terendah, dan penyebabnya tidak bisa dijelaskan dari data ini.
- Model menganggap tren naik tetap sekitar 1,2% per bulan. Sejak 2025 kenaikannya lebih lambat, jadi ramalan akhir 2026 mungkin terlalu tinggi. Ramalan September 2026 lebih tinggi 8,2% dari aktual.
- Interval prediksi bulanan lebar karena data 2021 - 2022 sangat naik turun.
- Penyebab lompatan awal 2025 belum diketahui. Periksa catatan metodologi BPS sebelum menyebutnya sebagai pertumbuhan wisata.
- Data uji hanya sembilan bulan dengan satu Lebaran.

## Catatan data

Kabupaten Pandeglang pada Juli 2025 tercatat 307 perjalanan, diduga salah satuan. Berkas CSV tidak diubah. Model memakai total provinsi sehingga tidak terpengaruh. Untuk grafik kontribusi wilayah, nilainya dihitung dari total provinsi dikurangi tujuh wilayah lain, yaitu 306.686.

## Menjalankan

Butuh R dengan paket `forecast` dan `urca`.

```r
install.packages(c("forecast", "urca"))
```

```bash
Rscript Peramalan_Wisatawan_Banten_2026_FINAL.R
```

Jalankan dari folder proyek, atau buka skripnya di RStudio lalu klik Source. Waktunya kurang dari satu menit.

## Isi repo

| Lokasi | Isi |
|---|---|
| `data/` | Data BPS per tahun |
| `Peramalan_Wisatawan_Banten_2026_FINAL.R` | Seluruh analisis |
| `hasil_final_2026/` | Tabel hasil, diberi nomor sesuai urutan analisis |
| `hasil_final_2026/grafik_slide/` | Grafik untuk presentasi |
