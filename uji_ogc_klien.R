# ============================================================
# uji_ogc_klien.R
# Klien OGC versi R (pengganti owslib_klien.py di paket Minggu 10).
# Menguji layanan GeoServer: GetCapabilities, GetMap, GetFeature (+ filter),
# dan GetCoverage (WCS). Hasil disimpan di folder hasil_klien/.
#
# Cara pakai (GeoServer harus menyala):
#   1. Buka Geoportal_Pacitan.Rproj di RStudio
#   2. Letakkan file ini di folder project, lalu di Console:
#        source("uji_ogc_klien.R")
# Paket yang dibutuhkan: sf
# ============================================================

# ---------- PENGATURAN (sesuaikan bila perlu) ----------
base     <- "http://localhost:8080/geoserver"
ws       <- "Pacitan"                                   # nama workspace (huruf besar/kecil harus sama)
lay_wms  <- c("Pacitan:Batas_Kecamatan_Pacitan", "Pacitan:Pemukiman")
lay_wfs  <- "Pacitan:Batas_Kecamatan_Pacitan"
lay_ref  <- "Pacitan:KabupatenPacitan"                  # dipakai untuk menghitung bbox peta
cql      <- "wadmkc='Punung'"                           # filter uji (nilai teks pakai kutip tunggal)
cov_id   <- "auto"   # "auto" = skrip mencari sendiri semua raster di GeoServer (tidak perlu diubah)
out_dir  <- "hasil_klien"
# --------------------------------------------------------

if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Paket sf belum terpasang. Jalankan: install.packages(\"sf\")")
}
options(timeout = 120)
dir.create(out_dir, showWarnings = FALSE)

hasil <- data.frame(operasi = character(), status = character(),
                    keterangan = character(), stringsAsFactors = FALSE)

catat <- function(op, ok, ket = "") {
  hasil[nrow(hasil) + 1, ] <<- list(op, if (ok) "BERHASIL" else "GAGAL", ket)
  cat(sprintf("[%s] %s  %s\n", if (ok) "OK   " else "GAGAL", op, ket))
}

unduh <- function(url, file) {
  tryCatch({
    suppressWarnings(utils::download.file(url, file, mode = "wb", quiet = TRUE))
    file.exists(file) && file.size(file) > 0
  }, error = function(e) FALSE)
}

awal <- function(f, n = 4) if (file.exists(f)) readBin(f, "raw", n) else raw(0)
adalah_png <- function(f) { a <- awal(f); length(a) == 4 && identical(a, as.raw(c(0x89, 0x50, 0x4e, 0x47))) }
adalah_tif <- function(f) { a <- awal(f); length(a) == 4 && (identical(a[1:2], as.raw(c(0x49, 0x49))) || identical(a[1:2], as.raw(c(0x4d, 0x4d)))) }
baca_teks  <- function(f) paste(readLines(f, warn = FALSE, n = 40), collapse = " ")

cat("\n=== UJI KLIEN OGC (R) ===\n")
cat("Server:", base, " | Workspace:", ws, "\n\n")

# ---------- 1. GetCapabilities (WMS) ----------
f_cap <- file.path(out_dir, "wms_capabilities.xml")
u_cap <- sprintf("%s/%s/ows?service=WMS&version=1.3.0&request=GetCapabilities", base, ws)
if (unduh(u_cap, f_cap)) {
  txt <- paste(readLines(f_cap, warn = FALSE), collapse = " ")
  if (grepl("WMS_Capabilities", txt)) {
    m <- gregexpr("<Layer queryable", txt, fixed = TRUE)[[1]]
    catat("WMS GetCapabilities", TRUE, sprintf("%d layer ditemukan", sum(m > 0)))
  } else catat("WMS GetCapabilities", FALSE, "respons bukan dokumen Capabilities (buka file hasilnya)")
} else catat("WMS GetCapabilities", FALSE, "tidak bisa terhubung. Apakah GeoServer menyala?")

# ---------- 2. WFS GetFeature (layer acuan) -> hitung bbox peta ----------
bbox_cadangan <- c(ymin = -8.4, xmin = 110.8, ymax = -7.7, xmax = 111.6)  # urutan WMS 1.3.0: lintang dulu
bb <- bbox_cadangan

f_ref <- file.path(out_dir, "wfs_kabupaten.geojson")
u_ref <- sprintf("%s/%s/ows?service=WFS&version=2.0.0&request=GetFeature&typeNames=%s&outputFormat=application/json",
                 base, ws, lay_ref)
if (unduh(u_ref, f_ref)) {
  ok <- tryCatch({
    x <- sf::st_read(f_ref, quiet = TRUE)
    if (is.na(sf::st_crs(x))) sf::st_crs(x) <- 32749
    x4326 <- sf::st_transform(x, 4326)
    b <- sf::st_bbox(x4326)
    # pastikan masuk akal untuk Pacitan (lon 100-125, lat -12 sampai -5)
    if (b["xmin"] > 100 && b["xmax"] < 125 && b["ymin"] > -12 && b["ymax"] < -5) {
      bb <- c(ymin = unname(b["ymin"]) - 0.02, xmin = unname(b["xmin"]) - 0.02,
              ymax = unname(b["ymax"]) + 0.02, xmax = unname(b["xmax"]) + 0.02)
    }
    nrow(x)
  }, error = function(e) NA)
  catat("WFS GetFeature (layer acuan)", !is.na(ok), if (!is.na(ok)) sprintf("%d fitur dibaca oleh sf", ok) else "GeoJSON tidak terbaca")
} else catat("WFS GetFeature (layer acuan)", FALSE, "gagal diunduh. Cek nama layer dan workspace")

# ---------- 3. WMS GetMap ----------
f_map <- file.path(out_dir, "wms_getmap.png")
u_map <- sprintf(paste0("%s/%s/wms?service=WMS&version=1.3.0&request=GetMap&layers=%s&styles=",
                        "&crs=EPSG:4326&bbox=%s&width=800&height=560&format=image/png"),
                 base, ws, paste(lay_wms, collapse = ","),
                 paste(sprintf("%.5f", c(bb["ymin"], bb["xmin"], bb["ymax"], bb["xmax"])), collapse = ","))
if (unduh(u_map, f_map) && adalah_png(f_map)) {
  catat("WMS GetMap", TRUE, sprintf("PNG %.0f KB disimpan: %s", file.size(f_map) / 1024, f_map))
} else {
  pesan <- if (file.exists(f_map)) substr(baca_teks(f_map), 1, 200) else "tidak ada respons"
  catat("WMS GetMap", FALSE, paste("bukan gambar PNG:", pesan))
}

# ---------- 4. WFS GetFeature + CQL_FILTER ----------
f_all <- file.path(out_dir, "wfs_semua.geojson")
f_flt <- file.path(out_dir, "wfs_filter.geojson")
u_all <- sprintf("%s/%s/ows?service=WFS&version=2.0.0&request=GetFeature&typeNames=%s&outputFormat=application/json",
                 base, ws, lay_wfs)
u_flt <- paste0(u_all, "&CQL_FILTER=", utils::URLencode(cql, reserved = TRUE))
n_all <- if (unduh(u_all, f_all)) tryCatch(nrow(sf::st_read(f_all, quiet = TRUE)), error = function(e) NA) else NA
n_flt <- if (unduh(u_flt, f_flt)) tryCatch(nrow(sf::st_read(f_flt, quiet = TRUE)), error = function(e) NA) else NA
if (!is.na(n_all)) {
  catat("WFS GetFeature (semua fitur)", TRUE, sprintf("%d fitur", n_all))
} else catat("WFS GetFeature (semua fitur)", FALSE, "gagal")
if (!is.na(n_flt) && n_flt > 0) {
  catat("WFS GetFeature + CQL_FILTER", TRUE, sprintf("filter %s -> %d fitur", cql, n_flt))
} else catat("WFS GetFeature + CQL_FILTER", FALSE,
             "0 fitur atau gagal. Cek huruf besar/kecil nilai dan nama kolom (DescribeFeatureType)")

# ---------- 5. WFS DescribeFeatureType ----------
f_dft <- file.path(out_dir, "wfs_describe.xml")
u_dft <- sprintf("%s/%s/ows?service=WFS&version=2.0.0&request=DescribeFeatureType&typeNames=%s", base, ws, lay_wfs)
if (unduh(u_dft, f_dft) && grepl("schema", baca_teks(f_dft), ignore.case = TRUE)) {
  catat("WFS DescribeFeatureType", TRUE, "skema atribut diterima")
} else catat("WFS DescribeFeatureType", FALSE, "gagal")

# ---------- 6. WCS GetCapabilities + GetCoverage (semua raster yang terbit) ----------
f_wcs <- file.path(out_dir, "wcs_capabilities.xml")
u_wcs <- sprintf("%s/%s/ows?service=WCS&version=2.0.1&request=GetCapabilities", base, ws)
ids <- character(0)
if (identical(cov_id, "auto")) {
  if (unduh(u_wcs, f_wcs)) {
    txt <- paste(readLines(f_wcs, warn = FALSE), collapse = " ")
    m <- regmatches(txt, gregexpr("<(wcs:)?CoverageId>[^<]+</(wcs:)?CoverageId>", txt))[[1]]
    ids <- gsub("<[^>]+>", "", m)
  }
} else {
  ids <- cov_id
}

if (length(ids) == 0) {
  catat("WCS GetCapabilities", FALSE, "tidak ada coverage ditemukan (raster belum terbit?)")
} else {
  catat("WCS GetCapabilities", TRUE, sprintf("%d coverage ditemukan", length(ids)))
  for (id in ids) {
    f_cov <- file.path(out_dir, paste0("wcs_", id, ".tif"))
    u_cov <- sprintf("%s/%s/ows?service=WCS&version=2.0.1&request=GetCoverage&coverageId=%s&format=image/tiff",
                     base, ws, id)
    if (unduh(u_cov, f_cov) && adalah_tif(f_cov)) {
      catat(paste("WCS GetCoverage", id), TRUE, sprintf("GeoTIFF %.0f KB", file.size(f_cov) / 1024))
    } else {
      catat(paste("WCS GetCoverage", id), FALSE, "gagal (cek nama coverage atau bounding box layer)")
    }
  }
}

# ---------- RINGKASAN ----------
cat("\n=== RINGKASAN (salin ke checklist_uji_layanan, kolom klien R) ===\n")
print(hasil, row.names = FALSE)
utils::write.csv(hasil, file.path(out_dir, "ringkasan_uji_klien_R.csv"), row.names = FALSE)
cat("\nBerkas hasil ada di folder:", normalizePath(out_dir), "\n")# UJI KLIEN OGC (R)
# Klien OGC versi R (pengganti owslib_klien.py di paket Minggu 10)
# Menguji layanan GeoServer: WMS GetCapabilities dan GetMap, WFS GetFeature (+ filter)
# dan DescribeFeatureType, serta WCS GetCapabilities dan GetCoverage
# Hasil disimpan di folder hasil_klien/
#
# Cara pakai (GeoServer harus menyala):
#   1. Buka Geoportal_Pacitan.Rproj di RStudio
#   2. Taruh file ini di folder project
#   3. Jalankan di Console: source("uji_ogc_klien.R")
# Package yang dibutuhkan: sf

# PENGATURAN (sesuaikan kalau perlu)

base     <- "http://localhost:8080/geoserver"
ws       <- "Pacitan"                                   # Nama workspace (huruf besar/kecil harus sama)
lay_wms  <- c("Pacitan:Batas_Kecamatan_Pacitan", "Pacitan:Pemukiman")
lay_wfs  <- "Pacitan:Batas_Kecamatan_Pacitan"
lay_ref  <- "Pacitan:KabupatenPacitan"                  # Dipakai untuk menghitung bbox peta
cql      <- "wadmkc='Punung'"                           # Filter uji (nilai teks pakai kutip tunggal)
cov_id   <- "auto"   # "auto" = cari sendiri semua raster di GeoServer (tidak perlu diubah)
out_dir  <- "hasil_klien"

# PERSIAPAN

# Cek package, atur timeout, siapkan folder hasil dan tabel hasil uji
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("Paket sf belum terpasang. Jalankan: install.packages(\"sf\")")
}
options(timeout = 120)
dir.create(out_dir, showWarnings = FALSE)

hasil <- data.frame(operasi = character(), status = character(),
                    keterangan = character(), stringsAsFactors = FALSE)

# FUNGSI BANTU

# Catat hasil satu uji ke tabel hasil dan tampilkan di Console
catat <- function(op, ok, ket = "") {
  hasil[nrow(hasil) + 1, ] <<- list(op, if (ok) "BERHASIL" else "GAGAL", ket)
  cat(sprintf("[%s] %s  %s\n", if (ok) "OK   " else "GAGAL", op, ket))
}

# Unduh url ke file, hasilnya TRUE kalau berhasil dan file tidak kosong
unduh <- function(url, file) {
  tryCatch({
    suppressWarnings(utils::download.file(url, file, mode = "wb", quiet = TRUE))
    file.exists(file) && file.size(file) > 0
  }, error = function(e) FALSE)
}

# Cek jenis file dari byte pertamanya (PNG dan GeoTIFF), dan baca isi file sebagai teks
awal <- function(f, n = 4) if (file.exists(f)) readBin(f, "raw", n) else raw(0)
adalah_png <- function(f) { a <- awal(f); length(a) == 4 && identical(a, as.raw(c(0x89, 0x50, 0x4e, 0x47))) }
adalah_tif <- function(f) { a <- awal(f); length(a) == 4 && (identical(a[1:2], as.raw(c(0x49, 0x49))) || identical(a[1:2], as.raw(c(0x4d, 0x4d)))) }
baca_teks  <- function(f) paste(readLines(f, warn = FALSE, n = 40), collapse = " ")

# Tampilkan server dan workspace yang diuji
cat("\n=== UJI KLIEN OGC (R) ===\n")
cat("Server:", base, " | Workspace:", ws, "\n\n")

# UJI 1: WMS GetCapabilities

f_cap <- file.path(out_dir, "wms_capabilities.xml")
u_cap <- sprintf("%s/%s/ows?service=WMS&version=1.3.0&request=GetCapabilities", base, ws)
if (unduh(u_cap, f_cap)) {
  # Cek dokumennya benar Capabilities, lalu hitung jumlah layer
  txt <- paste(readLines(f_cap, warn = FALSE), collapse = " ")
  if (grepl("WMS_Capabilities", txt)) {
    m <- gregexpr("<Layer queryable", txt, fixed = TRUE)[[1]]
    catat("WMS GetCapabilities", TRUE, sprintf("%d layer ditemukan", sum(m > 0)))
  } else catat("WMS GetCapabilities", FALSE, "respons bukan dokumen Capabilities (buka file hasilnya)")
} else catat("WMS GetCapabilities", FALSE, "tidak bisa terhubung. Apakah GeoServer menyala?")

# UJI 2: WFS GetFeature layer acuan (untuk hitung bbox peta)

# Bbox cadangan, dipakai kalau bbox dari layer acuan gagal dihitung
bbox_cadangan <- c(ymin = -8.4, xmin = 110.8, ymax = -7.7, xmax = 111.6)  # Urutan WMS 1.3.0: lintang dulu
bb <- bbox_cadangan

f_ref <- file.path(out_dir, "wfs_kabupaten.geojson")
u_ref <- sprintf("%s/%s/ows?service=WFS&version=2.0.0&request=GetFeature&typeNames=%s&outputFormat=application/json",
                 base, ws, lay_ref)
if (unduh(u_ref, f_ref)) {
  ok <- tryCatch({
    x <- sf::st_read(f_ref, quiet = TRUE)
    # Kalau CRS tidak terbaca, anggap UTM 49S (EPSG:32749)
    if (is.na(sf::st_crs(x))) sf::st_crs(x) <- 32749
    x4326 <- sf::st_transform(x, 4326)
    b <- sf::st_bbox(x4326)
    # Pakai bbox layer (ditambah 0,02 derajat) kalau masuk akal untuk Pacitan
    # (lon 100-125, lat -12 sampai -5)
    if (b["xmin"] > 100 && b["xmax"] < 125 && b["ymin"] > -12 && b["ymax"] < -5) {
      bb <- c(ymin = unname(b["ymin"]) - 0.02, xmin = unname(b["xmin"]) - 0.02,
              ymax = unname(b["ymax"]) + 0.02, xmax = unname(b["xmax"]) + 0.02)
    }
    nrow(x)
  }, error = function(e) NA)
  catat("WFS GetFeature (layer acuan)", !is.na(ok), if (!is.na(ok)) sprintf("%d fitur dibaca oleh sf", ok) else "GeoJSON tidak terbaca")
} else catat("WFS GetFeature (layer acuan)", FALSE, "gagal diunduh. Cek nama layer dan workspace")

# UJI 3: WMS GetMap

f_map <- file.path(out_dir, "wms_getmap.png")
u_map <- sprintf(paste0("%s/%s/wms?service=WMS&version=1.3.0&request=GetMap&layers=%s&styles=",
                        "&crs=EPSG:4326&bbox=%s&width=800&height=560&format=image/png"),
                 base, ws, paste(lay_wms, collapse = ","),
                 paste(sprintf("%.5f", c(bb["ymin"], bb["xmin"], bb["ymax"], bb["xmax"])), collapse = ","))
# Berhasil kalau file yang diterima benar-benar PNG (bukan pesan error XML)
if (unduh(u_map, f_map) && adalah_png(f_map)) {
  catat("WMS GetMap", TRUE, sprintf("PNG %.0f KB disimpan: %s", file.size(f_map) / 1024, f_map))
} else {
  pesan <- if (file.exists(f_map)) substr(baca_teks(f_map), 1, 200) else "tidak ada respons"
  catat("WMS GetMap", FALSE, paste("bukan gambar PNG:", pesan))
}

# UJI 4: WFS GetFeature + CQL_FILTER

f_all <- file.path(out_dir, "wfs_semua.geojson")
f_flt <- file.path(out_dir, "wfs_filter.geojson")
u_all <- sprintf("%s/%s/ows?service=WFS&version=2.0.0&request=GetFeature&typeNames=%s&outputFormat=application/json",
                 base, ws, lay_wfs)
u_flt <- paste0(u_all, "&CQL_FILTER=", utils::URLencode(cql, reserved = TRUE))
# Unduh versi semua fitur dan versi terfilter, lalu hitung jumlah fiturnya
n_all <- if (unduh(u_all, f_all)) tryCatch(nrow(sf::st_read(f_all, quiet = TRUE)), error = function(e) NA) else NA
n_flt <- if (unduh(u_flt, f_flt)) tryCatch(nrow(sf::st_read(f_flt, quiet = TRUE)), error = function(e) NA) else NA
if (!is.na(n_all)) {
  catat("WFS GetFeature (semua fitur)", TRUE, sprintf("%d fitur", n_all))
} else catat("WFS GetFeature (semua fitur)", FALSE, "gagal")
if (!is.na(n_flt) && n_flt > 0) {
  catat("WFS GetFeature + CQL_FILTER", TRUE, sprintf("filter %s -> %d fitur", cql, n_flt))
} else catat("WFS GetFeature + CQL_FILTER", FALSE,
             "0 fitur atau gagal. Cek huruf besar/kecil nilai dan nama kolom (DescribeFeatureType)")

# UJI 5: WFS DescribeFeatureType

f_dft <- file.path(out_dir, "wfs_describe.xml")
u_dft <- sprintf("%s/%s/ows?service=WFS&version=2.0.0&request=DescribeFeatureType&typeNames=%s", base, ws, lay_wfs)
if (unduh(u_dft, f_dft) && grepl("schema", baca_teks(f_dft), ignore.case = TRUE)) {
  catat("WFS DescribeFeatureType", TRUE, "skema atribut diterima")
} else catat("WFS DescribeFeatureType", FALSE, "gagal")

# UJI 6: WCS GetCapabilities dan GetCoverage (semua raster yang terbit)

f_wcs <- file.path(out_dir, "wcs_capabilities.xml")
u_wcs <- sprintf("%s/%s/ows?service=WCS&version=2.0.1&request=GetCapabilities", base, ws)
# Ambil daftar coverage ID (otomatis dari Capabilities, atau pakai cov_id)
ids <- character(0)
if (identical(cov_id, "auto")) {
  if (unduh(u_wcs, f_wcs)) {
    txt <- paste(readLines(f_wcs, warn = FALSE), collapse = " ")
    m <- regmatches(txt, gregexpr("<(wcs:)?CoverageId>[^<]+</(wcs:)?CoverageId>", txt))[[1]]
    ids <- gsub("<[^>]+>", "", m)
  }
} else {
  ids <- cov_id
}

if (length(ids) == 0) {
  catat("WCS GetCapabilities", FALSE, "tidak ada coverage ditemukan (raster belum terbit?)")
} else {
  catat("WCS GetCapabilities", TRUE, sprintf("%d coverage ditemukan", length(ids)))
  # Unduh tiap coverage sebagai GeoTIFF
  for (id in ids) {
    f_cov <- file.path(out_dir, paste0("wcs_", id, ".tif"))
    u_cov <- sprintf("%s/%s/ows?service=WCS&version=2.0.1&request=GetCoverage&coverageId=%s&format=image/tiff",
                     base, ws, id)
    if (unduh(u_cov, f_cov) && adalah_tif(f_cov)) {
      catat(paste("WCS GetCoverage", id), TRUE, sprintf("GeoTIFF %.0f KB", file.size(f_cov) / 1024))
    } else {
      catat(paste("WCS GetCoverage", id), FALSE, "gagal (cek nama coverage atau bounding box layer)")
    }
  }
}

# RINGKASAN

cat("\n=== RINGKASAN (salin ke checklist_uji_layanan, kolom klien R) ===\n")
print(hasil, row.names = FALSE)
utils::write.csv(hasil, file.path(out_dir, "ringkasan_uji_klien_R.csv"), row.names = FALSE)
cat("\nBerkas hasil ada di folder:", normalizePath(out_dir), "\n")