# PENGAMBILAN DATA GEOSPASIAL
# Baca data dari PostGIS dan rapikan geometrinya

# 1. FUNGSI PEMBERSIH GEOMETRI

# Rapikan geometri dan ubah CRS ke EPSG:4326 (untuk peta)
clean_geometry <- function(x) {
  x <- sf::st_zm(x, drop = TRUE, what = "ZM")
  x <- sf::st_make_valid(x)
  x <- x[!sf::st_is_empty(x), ]
  sf::st_transform(x, 4326)
}

# 2. FUNGSI AMBIL DATA

# Ambil semua data dari database, hasilnya berupa list
load_geo_data <- function() {
  con <- connect_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  # Langkah 1: baca data dari database
  
  # Batas administrasi
  kabupaten <- sf::st_read(
    con,
    query = 'SELECT * FROM public."KabupatenPacitan"',
    quiet = TRUE
  )
  
  kecamatan <- sf::st_read(
    con,
    query = 'SELECT * FROM public."Batas_Kecamatan_Pacitan"',
    quiet = TRUE
  )
  
  # Permukiman
  permukiman <- sf::st_read(
    con,
    query = 'SELECT * FROM public."Pemukiman"',
    quiet = TRUE
  )
  
  # Fasilitas kesehatan (digabung dengan nama kecamatannya)
  faskes <- sf::st_read(
    con,
    query = '
      SELECT DISTINCT ON (f.id)
             f.id, f.namobj, f.remark, f.rsalamat, f.tiprst,
             k.wadmkc AS kecamatan, f.geom
      FROM public.fasilitas_kesehatan f
      LEFT JOIN public."Batas_Kecamatan_Pacitan" k
             ON ST_Intersects(k.geom, f.geom)
      ORDER BY f.id
    ',
    quiet = TRUE
  )
  
  # Hasil analisis multibencana (tabel biasa, tanpa geometri)
  analisis <- DBI::dbGetQuery(
    con,
    'SELECT
       wadmkc,
       drought_mean,
       earthquake_mean,
       weather_mean,
       flashflood_mean,
       flood_mean,
       landslide_mean,
       tsunami_mean,
       multi_mean
     FROM public."analisis_multibencana"'
  )
  
  # Langkah 2: rapikan geometri dan samakan CRS
  kabupaten <- clean_geometry(kabupaten)
  kecamatan <- clean_geometry(kecamatan)
  permukiman <- clean_geometry(permukiman)
  faskes <- clean_geometry(faskes)
  
  # Langkah 3: buang kecamatan yang namanya kosong
  if ("wadmkc" %in% names(kecamatan)) {
    kecamatan <- kecamatan[
      !is.na(kecamatan$wadmkc) & trimws(kecamatan$wadmkc) != "",
    ]
  }
  
  # Langkah 4: kembalikan semua data dalam satu list
  list(
    kabupaten = kabupaten,
    kecamatan = kecamatan,
    permukiman = permukiman,
    faskes = faskes,
    analisis = analisis
  )
}