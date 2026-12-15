# ============================================================
# audit_data_pacitan.R
# Audit kualitas data Geoportal Pacitan (jalur R, pengganti audit_data.R Minggu 10).
# Membaca tabel dari PostGIS lewat connect_db() di config.R, lalu menulis
# hasil_audit/laporan_audit.csv.
#
# Cara pakai: buka Geoportal_Pacitan.Rproj, taruh file ini di folder proyek, lalu
#   source("audit_data_pacitan.R")
# Paket: sf, DBI, RPostgres (sudah dipakai app)
# ============================================================

suppressPackageStartupMessages({ library(sf); library(DBI) })
source("config.R")                     # menyediakan connect_db()

out_dir <- "hasil_audit"
dir.create(out_dir, showWarnings = FALSE)

srid_target  <- 32749
tabel_vektor <- c("Batas_Kecamatan_Pacitan", "KabupatenPacitan", "Pemukiman",
                  "fasilitas_kesehatan", "analisis_multibencana")
ambang_kosong <- 0.5                   # kolom dengan > 50% kosong dicatat

temuan <- data.frame(dataset = character(), pemeriksaan = character(),
                     hasil = character(), status = character(),
                     stringsAsFactors = FALSE)
catat <- function(d, p, h, ok) {
  temuan[nrow(temuan) + 1, ] <<- list(d, p, as.character(h), if (ok) "OK" else "TEMUAN")
}

con <- connect_db()
on.exit(DBI::dbDisconnect(con), add = TRUE)

# ---------- VEKTOR ----------
for (t in tabel_vektor) {
  x <- tryCatch(
    sf::st_read(con, query = sprintf('SELECT * FROM public."%s"', t), quiet = TRUE),
    error = function(e) NULL
  )
  if (is.null(x)) { catat(t, "Tabel terbaca", "gagal dibaca", FALSE); next }
  
  catat(t, "Jumlah fitur", nrow(x), nrow(x) > 0)
  
  epsg <- sf::st_crs(x)$epsg
  catat(t, "CRS (EPSG)", ifelse(is.na(epsg), "tidak terbaca", epsg),
        !is.na(epsg) && epsg == srid_target)
  
  tipe <- unique(as.character(sf::st_geometry_type(x)))
  catat(t, "Tipe geometri", paste(tipe, collapse = ", "), length(tipe) == 1)
  
  ada_z <- tryCatch(!is.na(sf::st_z_range(x)[1]), error = function(e) NA)
  catat(t, "Dimensi Z/M", ifelse(isTRUE(ada_z), "ada Z", "tidak ada"), !isTRUE(ada_z))
  
  n_kosong <- sum(sf::st_is_empty(x))
  catat(t, "Geometri kosong", n_kosong, n_kosong == 0)
  
  n_invalid <- sum(!sf::st_is_valid(x), na.rm = TRUE)
  catat(t, "Geometri tidak valid", n_invalid, n_invalid == 0)
  
  n_dup <- sum(duplicated(sf::st_as_binary(sf::st_geometry(x))))
  catat(t, "Geometri duplikat", n_dup, n_dup == 0)
  
  atr <- sf::st_drop_geometry(x)
  frak <- vapply(atr, function(k) mean(is.na(k) | trimws(as.character(k)) == ""), numeric(1))
  buruk <- names(frak)[frak > ambang_kosong]
  catat(t, "Kolom atribut > 50% kosong",
        if (length(buruk)) paste0(buruk, " (", round(100 * frak[buruk]), "%)", collapse = "; ") else "tidak ada",
        length(buruk) == 0)
}

# ---------- RASTER (tabel hazard_*) ----------
rst <- DBI::dbGetQuery(con, "SELECT table_name FROM information_schema.tables
                             WHERE table_schema='public' AND table_name LIKE 'hazard_%'")$table_name
for (t in rst) {
  r <- tryCatch(
    DBI::dbGetQuery(con, sprintf("SELECT ST_SRID(rast) AS srid, count(*) AS n FROM public.%s GROUP BY 1", t)),
    error = function(e) NULL
  )
  if (is.null(r)) { catat(t, "Raster terbaca", "gagal", FALSE); next }
  catat(t, "SRID raster (tile)", paste0(r$srid, " x", r$n, collapse = "; "), nrow(r) == 1 && r$srid[1] > 0)
}

# ---------- HASIL ----------
print(temuan, row.names = FALSE)
cat("\nTEMUAN:", sum(temuan$status == "TEMUAN"), "dari", nrow(temuan), "pemeriksaan\n")
utils::write.csv(temuan, file.path(out_dir, "laporan_audit.csv"), row.names = FALSE)
cat("Laporan disimpan di:", normalizePath(file.path(out_dir, "laporan_audit.csv")), "\n")