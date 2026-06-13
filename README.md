# 🌲 Aceh LandWatch

**Aceh LandWatch** adalah aplikasi dashboard interaktif berbasis web yang dibangun menggunakan **R Shiny**. Dashboard ini dirancang untuk memantau, menganalisis, dan memvisualisasikan hubungan antara alih fungsi lahan (kehilangan tutupan hutan), sektor pertanian, sektor perkebunan, serta intensitas bencana alam relevan (banjir, tanah longsor, dan kebakaran hutan/lahan) di 23 Kabupaten/Kota Provinsi Aceh selama periode **2021–2025**.

Aplikasi ini menggunakan pendekatan analisis berbasis data spasial (GIS) dan visualisasi interaktif untuk membantu para akademisi, pembuat kebijakan, maupun masyarakat umum dalam mengidentifikasi wilayah prioritas mitigasi bencana dan perlindungan lingkungan di Aceh.

---

## 🚀 Fitur Utama Dashboard

Dashboard terbagi menjadi beberapa modul utama yang interaktif:

1. **Overview (Ringkasan Wilayah)**
   * **KPI Utama:** Menampilkan total kehilangan hutan (Ha), jumlah desa terdampak bencana, dan total produksi padi secara *real-time* sesuai filter tahun.
   * **Peta Sebaran Dinamis:** Peta spasial interaktif Provinsi Aceh menggunakan **Leaflet** dengan indikator yang dapat diganti (Status Klasifikasi Lahan, Kehilangan Hutan, Bencana Relevan, Luas Panen). Mendukung fitur *click-to-sync* (klik wilayah pada peta akan menyinkronkan filter daerah pada dropdown).
   * **Tren Wilayah:** Grafik dual-axis interaktif yang memperlihatkan tren historis tahunan kehilangan hutan vs kejadian bencana pada daerah terpilih.
   * **Proporsi Bencana:** Diagram lingkaran (*Donut Chart*) proporsi kejadian bencana alam relevan di wilayah terpilih.

2. **Sektor Pertanian**
   * **Bubble Chart Pertanian:** Memetakan efisiensi pertanian padi dengan sumbu X (Luas Panen), sumbu Y (Produksi Padi), dan ukuran bubble (Produktivitas).
   * **Top 3 Penghasil Padi:** Kartu peringkat interaktif menampilkan 3 kabupaten dengan kontribusi produksi padi tertinggi pada tahun terpilih.

3. **Sektor Bencana**
   * **Bubble Chart Kerawanan:** Menampilkan posisi daerah berdasarkan kehilangan hutan vs frekuensi bencana, dengan ukuran bubble mewakili jumlah desa yang terdampak.
   * **Top 3 Wilayah Rawan:** Peringkat daerah dengan indeks kerawanan tertinggi berdasarkan kalkulasi kombinasi kehilangan hutan dan bencana.

4. **Sektor Perkebunan**
   * **Komoditas Utama:** Grafik batang horizontal *Top 10 Komoditas Perkebunan Rakyat* di tingkat Provinsi Aceh.
   * **Analisis Sawit Kabupaten (Opsional):** Jika data level kabupaten tersedia, visualisasi akan otomatis menampilkan pemeringkatan kabupaten penghasil kelapa sawit terbesar berdasarkan tahun terpilih.

5. **Analisis Hubungan (Korelasi)**
   * **Deforestation vs Disasters Scatter Plot:** Menampilkan visualisasi korelasi linier beserta koefisien korelasi ($R$) untuk mengukur kekuatan hubungan antara kehilangan tutupan hutan dan kejadian bencana.

---

## 🛠️ Logika Klasifikasi Wilayah

Untuk membantu memprioritaskan pengawasan, dashboard mengklasifikasikan 23 Kabupaten/Kota menjadi 3 tingkat status menggunakan pendekatan *rule-based* berbasis kuartil ketiga (persentil 75):
* 🔴 **Darurat Pengawasan (Merah):** Wilayah dengan kehilangan hutan tinggi ($\ge Q3$) **dan** frekuensi bencana tinggi ($\ge Q3$).
* 🟡 **Waspada (Oranye):** Wilayah di mana salah satu indikator (kehilangan hutan atau frekuensi bencana) bernilai tinggi ($\ge Q3$).
* 🟢 **Aman (Hijau):** Wilayah dengan kedua indikator berada di bawah ambang batas persentil 75.

---

## 📊 Struktur Proyek

Proyek ini telah dimodularisasi demi keterbacaan kode yang optimal:

```bash
aceh-landwatch/
│
├── app.R                       # Entry point aplikasi Shiny (UI & Server shell)
├── data_loader.R               # Logika pemuatan library, import Excel/GeoJSON, & pembersihan data
├── ui_components.R             # Fungsi komponen UI & modul tab panel dashboard
├── styles.css                  # Custom CSS (responsivitas mobile & visual premium)
├── .gitignore                  # File pengecualian pelacakan Git
│
├── Data BPS Aceh 2021-2025.xlsx # Sumber data mentah BPS (Var1 - Var6 & Sawit)
└── Peta/
    └── aceh_simplified.geojson # Data batas wilayah administratif kabupaten/kota di Aceh
```

---

## ⚙️ Persyaratan Sistem & Instalasi

### 1. Prasyarat (Prerequisites)
Pastikan Anda sudah menginstal **R** (versi $\ge 4.3.0$) dan **RStudio** (sangat disarankan) di komputer Anda.

### 2. Instalasi Package yang Dibutuhkan
Buka R console atau RStudio, lalu jalankan perintah berikut untuk menginstal seluruh dependency library:

```R
install.packages(c("shiny", "bslib", "leaflet", "dplyr", "sf", 
                   "plotly", "readxl", "stringr", "tidyr", "scales", "htmltools"))
```

### 3. Menjalankan Aplikasi
Setelah dependensi terinstal, Anda dapat menjalankan aplikasi langsung dari R/RStudio dengan cara:

* **Melalui RStudio:** Buka berkas `app.R` lalu klik tombol **"Run App"** di pojok kanan atas editor.
* **Melalui R Console:**
  ```R
  library(shiny)
  runApp("path/to/aceh-landwatch")
  ```

---

## 📝 Sumber Data

1. **Statistik Sektoral:** Diolah dari publikasi resmi Badan Pusat Statistik (BPS) *Provinsi Aceh Dalam Angka (Aceh Province in Figures)* tahun rilis 2021 hingga 2025.
2. **Peta Spasial:** Menggunakan data batas administratif wilayah tingkat II (Kabupaten/Kota) Indonesia yang disederhanakan (*simplified*) demi performa rendering peta yang cepat.
