# KONFIGURASI DATABASE POSTGRESQL / POSTGIS
# Lokal : baca dari file .env (satu folder dengan app.R)
# Online: baca dari environment variable di server (Variables / Secrets)

# 1. CEK PACKAGE

required_packages <- c("DBI", "RPostgres")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Package belum terpasang: ", paste(missing_packages, collapse = ", "))
}

# 2. BACA FILE .env

# Hanya dibaca kalau ada (di server online biasanya tidak ada)
if (file.exists(".env") && requireNamespace("dotenv", quietly = TRUE)) {
  # Hapus variabel lama dulu supaya yang dipakai isi .env
  Sys.unsetenv(c("PGHOST", "PGPORT", "PGDATABASE", "PGUSER", "PGPASSWORD", "PGSSLMODE"))
  dotenv::load_dot_env(file = ".env")
}

# 3. AMBIL SETTING DATABASE

pg_host <- Sys.getenv("PGHOST")
pg_port <- Sys.getenv("PGPORT")
pg_db   <- Sys.getenv("PGDATABASE")
pg_user <- Sys.getenv("PGUSER")
pg_pass <- Sys.getenv("PGPASSWORD")
# SSL: lokal pakai "prefer", database online (Supabase/Neon) isi PGSSLMODE=require
pg_ssl  <- Sys.getenv("PGSSLMODE", unset = "prefer")

# 4. CEK KELENGKAPAN SETTING

if (any(c(pg_host, pg_port, pg_db, pg_user, pg_pass) == "")) {
  stop("Konfigurasi database belum lengkap. Periksa PGHOST, PGPORT, PGDATABASE, PGUSER, PGPASSWORD.")
}
if (is.na(suppressWarnings(as.integer(pg_port)))) {
  stop("PGPORT harus berupa angka, misalnya 5432.")
}

# 5. FUNGSI KONEKSI

# Buka koneksi baru ke database (ditutup oleh pemanggil dengan dbDisconnect)
connect_db <- function() {
  DBI::dbConnect(
    RPostgres::Postgres(),
    dbname = pg_db,
    host = pg_host,
    port = as.integer(pg_port),
    user = pg_user,
    password = pg_pass,
    sslmode = pg_ssl
  )
}