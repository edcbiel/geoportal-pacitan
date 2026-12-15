# Geoportal Mitigasi Bencana Kabupaten Pacitan

Aplikasi web untuk melihat sebaran tingkat bahaya bencana di Kabupaten Pacitan, mencari permukiman dan fasilitas kesehatan yang berada di zona bahaya tinggi, dan mengakses data lewat layanan standar OGC (WMS, WFS, WCS).

Dibuat dengan R Shiny, data disimpan di PostgreSQL/PostGIS, dan layanan peta disajikan lewat GeoServer.

## KELOMPOK 5

Mata kuliah Infrastruktur Informasi Geospasial(P).

- Daffina Putri Affandi (5016241101)
- Arthandia Pratma Tiara Risqita (5016241105)
- Elsa Amanta Aulia (5016241108)
- Nabilla Putri Badrina (5016241130)

## Fitur

Aplikasi punya 5 halaman:

| Halaman | Isi |
|---|---|
| Peta Interaktif | Peta Leaflet dengan 4 peta dasar, batas kabupaten dan kecamatan, area permukiman, dan fasilitas kesehatan |
| Ringkasan | Jumlah kecamatan, luas wilayah, peringkat kecamatan berdasarkan indeks bahaya, dan grafiknya |
| Katalog Data | Metadata setiap dataset (sumber, CRS, lisensi, dan lainnya), dibaca dari tabel `dataset_metadata` |
| Layanan OGC | Alamat WMS, WFS, WCS, daftar layer, dan tombol cek koneksi GeoServer |
| Tentang | Cara penggunaan, catatan penting, dan identitas pembuat |

Menu analisis di halaman Peta Interaktif:

| Tab | Fungsi |
|---|---|
| Data | Pilih kecamatan, peta otomatis zoom ke wilayah yang dipilih |
| Bahaya | Tampilkan indeks bahaya (0 sampai 1) sebagai peta tematik per kecamatan, raster dari PostGIS, atau raster dari WMS GeoServer |
| Radius | Cari permukiman yang berada dalam radius 500 m sampai 5 km dari sebuah fasilitas kesehatan |
| Paparan | Hitung luas permukiman yang berada di zona bahaya tinggi (ambang bisa diatur) |
| Faskes | Cari fasilitas kesehatan yang berada di zona bahaya tinggi |

Jenis bahaya yang tersedia: kekeringan, gempa bumi, cuaca ekstrem, banjir bandang, banjir, tanah longsor, tsunami, dan multibahaya (untuk halaman Ringkasan).

Hasil analisis bisa diunduh sebagai CSV atau GeoJSON.

## Teknologi

- R dengan Shiny dan shinydashboard
- Leaflet untuk peta
- PostgreSQL + PostGIS untuk data vektor dan raster
- GeoServer untuk layanan WMS, WFS, dan WCS
- Package R: `shiny`, `shinydashboard`, `leaflet`, `sf`, `DBI`, `RPostgres`, `dplyr`, `dotenv`, `terra`, `raster`, `base64enc`

## Struktur Folder

```
Geoportal_Pacitan/
├── app.R               # Aplikasi utama (UI dan server)
├── config.R            # Koneksi ke database
├── data.R              # Ambil data vektor dari PostGIS
├── raster.R            # Ambil raster dari PostGIS untuk Leaflet
├── uji_ogc_klien.R     # Skrip uji layanan WMS, WFS, WCS
├── manifest.json       # Dipakai saat deploy
├── hasil_klien/        # Hasil keluaran uji_ogc_klien.R
├── .env                # Setting database lokal (tidak di-commit)
└── Geoportal_Pacitan.Rproj
```

## Cara Menjalankan

### 1. Siapkan yang dibutuhkan

- R dan RStudio
- Database PostgreSQL dengan ekstensi PostGIS yang sudah berisi data Pacitan
- GeoServer yang menyala (hanya perlu kalau mau memakai mode WMS dan halaman Layanan OGC)

### 2. Pasang package R

```r
install.packages(c(
  "shiny", "shinydashboard", "leaflet", "sf", "DBI", "RPostgres",
  "dplyr", "dotenv", "terra", "raster", "base64enc"
))
```

### 3. Buat file `.env`

Buat file bernama `.env` di folder yang sama dengan `app.R`, lalu isi sesuai database kamu:

```
PGHOST=localhost
PGPORT=5432
PGDATABASE=nama_database
PGUSER=nama_user
PGPASSWORD=password_kamu
PGSSLMODE=prefer
```

Untuk database online (Supabase atau Neon), isi `PGSSLMODE=require`.

File `.env` sudah masuk `.gitignore`, jangan di-commit.

### 4. Atur alamat GeoServer (opsional)

Kalau GeoServer tidak di `http://localhost:8080/geoserver` atau workspace-nya bukan `Pacitan`, isi dua variabel ini di `.env`:

```
GEOSERVER_URL=http://alamat-geoserver/geoserver
GEOSERVER_WS=Pacitan
```

### 5. Jalankan aplikasi

Buka `Geoportal_Pacitan.Rproj` di RStudio, lalu di Console:

```r
shiny::runApp()
```

Saat pertama dibuka, aplikasi memuat data dari PostGIS dulu, jadi tunggu beberapa detik.

## Data yang Dibutuhkan di Database

Tabel di schema `public`:

| Tabel | Isi |
|---|---|
| `KabupatenPacitan` | Batas kabupaten |
| `Batas_Kecamatan_Pacitan` | Batas kecamatan (kolom nama: `wadmkc`) |
| `Pemukiman` | Area permukiman |
| `fasilitas_kesehatan` | Titik fasilitas kesehatan |
| `analisis_multibencana` | Indeks rata-rata bahaya per kecamatan |
| `dataset_metadata` | Metadata untuk halaman Katalog Data |
| `hazard_drought`, `hazard_earthquake`, `hazard_extreme_weather`, `hazard_flash_flood`, `hazard_flood`, `hazard_landslide`, `hazard_tsunami` | Raster indeks bahaya (SRID 3395) |

Fungsi SQL yang dipanggil aplikasi:

- `fn_permukiman_dalam_radius`
- `fn_keterpaparan_permukiman`
- `fn_zona_terpapar`
- `fn_faskes_terpapar`
- `fn_ringkasan_kecamatan`

## Layanan OGC

Alamat layanan dibentuk dari `GEOSERVER_URL` dan `GEOSERVER_WS`:

| Layanan | Alamat |
|---|---|
| WMS | `{GEOSERVER_URL}/{GEOSERVER_WS}/wms` |
| WFS | `{GEOSERVER_URL}/{GEOSERVER_WS}/ows` |
| WCS | `{GEOSERVER_URL}/{GEOSERVER_WS}/ows` |

Cara membuka di QGIS: Layer, Data Source Manager, pilih WMS/WMTS, WFS, atau WCS, klik New, tempel alamat di atas, lalu Connect.

Layer raster di GeoServer bernama `HAZARD_INDEX_*` (misalnya `HAZARD_INDEX_FLOOD`).

## Menguji Layanan OGC

Skrip `uji_ogc_klien.R` menguji semua operasi layanan dari sisi klien.

1. Pastikan GeoServer menyala
2. Buka `Geoportal_Pacitan.Rproj` di RStudio
3. Jalankan di Console:

```r
source("uji_ogc_klien.R")
```

Yang diuji: WMS GetCapabilities dan GetMap, WFS GetFeature (dengan dan tanpa filter CQL), WFS DescribeFeatureType, serta WCS GetCapabilities dan GetCoverage untuk semua raster. Hasilnya tersimpan di folder `hasil_klien/`, ringkasannya di `ringkasan_uji_klien_R.csv`.

## Deploy ke Server

1. Sediakan database online (misalnya Neon atau Supabase)
2. Isi `PGHOST`, `PGPORT`, `PGDATABASE`, `PGUSER`, `PGPASSWORD`, dan `PGSSLMODE=require` lewat environment variable atau secrets di server. File `.env` tidak ikut di-deploy
3. Isi juga `GEOSERVER_URL` dan `GEOSERVER_WS` dengan alamat GeoServer yang bisa diakses dari internet
4. Deploy folder project ini (sudah ada `manifest.json`)

## Sumber Data

| Dataset | Sumber | Tahun | CRS | Lisensi / ketentuan |
|---|---|---|---|---|
| Batas kecamatan dan kabupaten | Badan Informasi Geospasial | 2026 | EPSG:32749 | Mengikuti ketentuan BIG |
| Permukiman | Badan Informasi Geospasial | 2017 | EPSG:32749 | Mengikuti ketentuan BIG |
| Fasilitas kesehatan | Badan Informasi Geospasial | 2022 | EPSG:32749 | Mengikuti ketentuan BIG |
| Indeks bahaya (7 raster) | BNPB, InaRISK | 2026 | EPSG:3395 | Mengikuti disclaimer InaRISK |
| Analisis multibencana | Olahan Kelompok 5 | 2026 | EPSG:32749 | Memperhatikan ketentuan data asal |

## Relasi Data

![ERD](docs/erd.png)

## Memulihkan Database

Buat database kosong bernama `Pacitan`, lalu:

    pg_restore -U postgres --no-owner -d Pacitan database/backup.dump

Kalau raster tidak tampil, jalankan:

    ALTER DATABASE "Pacitan" SET postgis.gdal_enabled_drivers = 'ENABLE_ALL';
    
## Catatan

- Indeks bahaya berskala 0 sampai 1, ambang "tinggi" ditentukan pengguna (bawaan 0,7)
- Raster berukuran sel 100 m, jadi hasilnya bersifat indikatif dan bukan penentu keputusan
- Permukiman dihitung berdasarkan luas kawasan, bukan jumlah bangunan atau penduduk
- Raster dari PostGIS dimuat saat dipilih dan disimpan di cache, jadi pemuatan pertama lebih lama
