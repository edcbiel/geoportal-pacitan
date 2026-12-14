# Geoportal Mitigasi Bencana Kabupaten Pacitan

Kelompok 5, Infrastruktur Informasi Geospasial (CM234971), Teknik Geomatika ITS

- Daffina Putri Affandi (5016241101)
- Arthandia Pratma Tiara Risqita (5016241105)
- Elsa Amanta Aulia (5016241108)
- Nabilla Putri Badrina (5016241130)

## Ringkasan
Geoportal untuk melihat sebaran indeks bahaya bencana di Kabupaten Pacitan, mengetahui permukiman
dan fasilitas kesehatan yang berada di zona bahaya tinggi, serta mengakses data lewat WMS, WFS, dan WCS.

## Perangkat lunak
PostgreSQL 18 + PostGIS, GeoServer, R/RStudio, QGIS.

Paket R:

    install.packages(c("shiny","shinydashboard","leaflet","sf","DBI","RPostgres",
                       "dplyr","dotenv","terra","raster","base64enc"))

## Cara menjalankan
1. Buat basis data lalu pulihkan cadangan:

        createdb -U postgres Pacitan
        psql -U postgres -d Pacitan -c "CREATE EXTENSION postgis; CREATE EXTENSION postgis_raster;"
        pg_restore -U postgres --no-owner -d Pacitan database/backup.dump

2. Bila raster tidak tampil, aktifkan driver GDAL:

        ALTER DATABASE "Pacitan" SET postgis.gdal_enabled_drivers = 'ENABLE_ALL';

3. Buat berkas `.env` di folder proyek (jangan diunggah):

        PGHOST=localhost
        PGPORT=5432
        PGDATABASE=Pacitan
        PGUSER=postgres
        PGPASSWORD=isi_password_sendiri

4. Nyalakan GeoServer, buat workspace `Pacitan`, terbitkan layer, lalu pasang gaya
   `geoserver/indeks_bahaya.sld` pada layer `HAZARD_INDEX_*`.
5. Buka folder proyek di RStudio, lalu jalankan `shiny::runApp()`.

## Berkas utama
| Berkas | Fungsi |
|---|---|
| `app.R` | Tampilan dan proses aplikasi |
| `data.R` | Mengambil data vektor dari PostGIS |
| `raster.R` | Mengambil raster indeks bahaya |
| `config.R` | Koneksi basis data |
| `uji_ogc_klien.R` | Uji WMS, WFS, WCS dari R |
| `docs/erd.png` | Diagram relasi data |

## Analisis spasial
| No | Pertanyaan | Fungsi |
|---|---|---|
| 1 | Permukiman mana yang terjangkau dari faskes dalam radius tertentu? | `fn_permukiman_dalam_radius` |
| 2 | Berapa luas permukiman di zona bahaya tinggi per kecamatan? | `fn_keterpaparan_permukiman`, `fn_zona_terpapar` |
| 3 | Faskes mana yang berada di zona bahaya tinggi? | `fn_faskes_terpapar` |

## Layanan OGC
- WMS: `http://localhost:8080/geoserver/Pacitan/wms`
- WFS dan WCS: `http://localhost:8080/geoserver/Pacitan/ows`

## Data
| Dataset | Sumber | Tahun | CRS | Lisensi / ketentuan |
|---|---|---|---|---|
| Batas kecamatan dan kabupaten | Badan Informasi Geospasial | 2026 | EPSG:32749 | mengikuti ketentuan BIG |
| Permukiman | Badan Informasi Geospasial | 2017 | EPSG:32749 | mengikuti ketentuan BIG |
| Fasilitas kesehatan | Badan Informasi Geospasial | 2022 | EPSG:32749 | mengikuti ketentuan BIG |
| Indeks bahaya (7 raster) | BNPB, InaRISK | 2026 | EPSG:3395 | mengikuti disclaimer InaRISK |
| Analisis multibencana | olahan Kelompok 5 | 2026 | EPSG:32749 | memperhatikan ketentuan data asal |

## Keterbatasan
- Raster beresolusi 100 m dan ambang "tinggi" (bawaan 0,7) dipilih pengguna.
- Permukiman berupa poligon kawasan, sehingga hasilnya luas, bukan jumlah rumah atau penduduk.
- Radius dihitung garis lurus, bukan mengikuti jalan.
- Nama dan alamat fasilitas kesehatan kosong pada data sumber.