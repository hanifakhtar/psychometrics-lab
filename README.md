# Psychometrics Learning Lab (versi web 3.0.0)

Laboratorium interaktif untuk belajar psikometrika lewat simulasi: IRT Playground, Reliability Explorer, Factor Analysis Lab, DIF Explorer, Validity Lab, dan Scale Development Lab.

Versi ini adalah tulis ulang dari aplikasi Shiny v2.0.0 ke HTML/JavaScript murni. Seluruh perhitungan berjalan di browser, tanpa server R, sehingga aplikasi bisa di-hosting gratis di GitHub Pages dan dibuka bersamaan oleh satu kelas tanpa antrean.

© 2026 Hanif Akhtar

---

## Menerbitkan di GitHub Pages

1. Buat repository baru di GitHub, misalnya `psychometrics-lab` (Public).
2. Ekstrak file zip, lalu unggah **isi** folder `psychometrics-lab` (bukan foldernya) ke repository: `index.html`, `README.md`, `.nojekyll`, folder `assets`, `css`, `js`, dan bila mau `tests`.
   Di Mac, file `.nojekyll` tersembunyi. Tekan Cmd + Shift + . di Finder untuk menampilkannya. File ini tidak wajib, tetapi membuat GitHub Pages menyajikan file apa adanya.
3. Buka **Settings → Pages**. Pada *Build and deployment*, pilih *Deploy from a branch*, branch `main`, folder `/ (root)`, lalu **Save**.
4. Tunggu satu sampai dua menit. Aplikasi tersedia di `https://<username>.github.io/psychometrics-lab/`.

### Tautan ke CAT Teaching & Simulation Lab

Tombol **Lanjut ke CAT Lab** (di IRT Playground) dan kartu CAT di Beranda mengarah ke:

```
https://hanifakhtar.github.io/cat-lab/
```

Bila repository CAT Lab memakai nama atau akun lain, ubah satu baris di awal `js/app.js`:

```js
var CAT_LAB_URL = "https://hanifakhtar.github.io/cat-lab/";
```

## Menjalankan di komputer sendiri

Buka terminal di folder aplikasi, jalankan `python3 -m http.server 8000`, lalu buka `http://localhost:8000`. Membuka `index.html` langsung dengan klik ganda juga berfungsi untuk sebagian besar browser.

## Struktur file

```
index.html            halaman tunggal: Beranda dan enam modul
assets/logo.svg       logo (juga dipakai sebagai favicon)
css/style.css         tampilan terang dan gelap
js/rng.js             generator acak yang identik dengan R (Mersenne-Twister, set.seed, rnorm, rbinom, runif, sample)
js/psy-engine.js      seluruh perhitungan psikometrik
js/charts.js          grafik SVG dengan unduhan PNG
js/tables.js          tabel dengan urut, filter, dan unduhan CSV
js/app.js             antarmuka dan teks interpretasi
tests/                pengujian terhadap keluaran R
```

## Kesesuaian dengan versi Shiny

Mesin perhitungan diterjemahkan dari `app.R` v2.0.0 dan diuji terhadap keluaran R 4.3.3 pada 261 pemeriksaan:

- Data simulasi (Likert, struktur faktor, DIF, validity) identik dengan R untuk seed yang sama, karena generator acaknya meniru R secara persis.
- Alpha, interval Feldt, kurva panjang tes, item analysis, Mantel-Haenszel, regresi logistik (`glm`), parallel analysis, dan seluruh fungsi IRT sama sampai pembulatan mesin.
- `factanal` dengan rotasi promax berbeda paling banyak 0.00003 pada loading; omega (CFA satu faktor, sama dengan `lavaan::cfa`) berbeda paling banyak 0.000001.

Syntax R yang ditampilkan di tiap modul sudah dijalankan di R dan menghasilkan angka yang sama dengan layar.

Untuk menjalankan pengujian: `node tests/test_engine.js`. Untuk membuat ulang referensi dari R: `LANG=C.UTF-8 Rscript tests/ref/make_reference.R tests/ref/app_shiny_v2.0.0.R > tests/ref/reference.json`.

## Perubahan dari versi Shiny 2.0.0

**Modul yang dihapus**

- **CTT Laboratory**, sesuai permintaan.
- **Measurement Invariance**. Modul ini membutuhkan CFA multi-group dengan lavaan (configural, metric, scalar, dan uji perbedaan model). Menulis ulang estimator itu di JavaScript dengan tingkat kepercayaan yang sama terlalu berisiko untuk bahan ajar. Topik ini lebih tepat diajarkan langsung di R atau JASP.
- **Panduan** dipindah ke Beranda (bagian *Cara memakai*), sehingga tidak perlu tab terpisah.

**Tambahan dan perbaikan**

- IRT Playground kini menerima sampai 20 item, dengan empat contoh tes siap pakai: 3 item (default lama), 20 item dengan b tersebar, 20 item dengan b terpusat, dan 10 item sulit. Kartu parameter item dapat dilipat.
- Tombol **Lanjut ke CAT Lab** di IRT Playground dan kartu CAT Lab di Beranda.
- Label diseragamkan: *Peluang benar*, *Skor benar harapan* (dikotomus) atau *Skor total harapan* (politomus), *SE perkiraan*.
- Menu tidak lagi terlipat menjadi beberapa baris; pada layar sempit menu dapat digeser ke samping dan menu aktif otomatis terlihat.
- Grafik dengan huruf lebih besar, tooltip, dan unduhan PNG; tabel dengan unduhan CSV.
- Mode gelap, logo, dan tampilan baru. Badge Posit dihapus.
- Tombol **Salin tautan** di setiap modul menyimpan seluruh setelan (termasuk parameter item IRT) dalam satu tautan.
- DIF Explorer: variabel matching pada regresi logistik dipusatkan pada reratanya (`match_c`), sehingga koefisien `groupFocal` dibaca sebagai uniform DIF pada kemampuan rata-rata. Pada versi Shiny, koefisien ini diuji pada skor 0, yang hampir tidak pernah muncul dan membuat p-value group sering tidak signifikan meskipun DIF-nya besar.
- Validity Lab: tampilan khusus ketika belum ada seleksi (100%), sehingga grafik range restriction tidak menyesatkan.
- Scale Development Lab: label nomor item pada diagnostik hanya untuk item yang perlu ditinjau agar tidak bertumpuk; item lain dapat dilihat lewat tooltip.
