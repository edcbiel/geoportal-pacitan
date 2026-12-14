# GEOPORTAL MITIGASI BENCANA KABUPATEN PACITAN
# Tampilan pakai shinydashboard dan leaflet

# 1. IDENTITAS KELOMPOK

info_kelompok <- list(
  judul   = "Geoportal Mitigasi Bencana Kabupaten Pacitan",
  kelompok = "Kelompok 5",
  anggota  = c(
    "Daffina Putri Affandi (5016241101)",
    "Arthandia Pratma Tiara Risqita (5016241105)",
    "Elsa Amanta Aulia (5016241108)",
    "Nabilla Putri Badrina (5016241130)"
  ),
  matkul   = "Infrastruktur Informasi Geospasial - Departemen Teknik Geomatika ITS"
)


# 2. PACKAGE DAN SCRIPT PENDUKUNG

# Cek semua package sudah terpasang
packages <- c(
  "shiny", "shinydashboard", "leaflet", "sf", "DBI", "RPostgres",
  "dplyr", "dotenv", "terra", "raster", "base64enc"
)

missing <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing) > 0) {
  stop("Install package: ", paste(missing, collapse = ", "))
}

# Panggil package
library(shiny)
library(shinydashboard)
library(leaflet)
library(sf)
library(DBI)
library(RPostgres)
library(dplyr)
library(terra)
library(raster)

# Panggil script pendukung (koneksi database, ambil data, raster)
source("config.R")
source("data.R")
source("raster.R")

# Alamat GeoServer (bisa diganti lewat environment variable)
gs_url <- sub("/+$", "", Sys.getenv("GEOSERVER_URL", "http://localhost:8080/geoserver"))
gs_ws  <- Sys.getenv("GEOSERVER_WS", "Pacitan")
wms_url <- paste0(gs_url, "/", gs_ws, "/wms")
wfs_url <- paste0(gs_url, "/", gs_ws, "/ows")
wcs_url <- paste0(gs_url, "/", gs_ws, "/ows")


# 3. MEMUAT DATA

message("Memuat data dari PostGIS...")

# Ambil semua data dari PostGIS
geo <- load_geo_data()

# Pisahkan hasilnya per layer
kabupaten <- geo$kabupaten
kecamatan <- geo$kecamatan
permukiman <- geo$permukiman
faskes <- geo$faskes
analisis <- geo$analisis

# Pilihan kecamatan untuk dropdown
daftar_kecamatan <- sort(unique(na.omit(kecamatan$wadmkc)))

if (length(daftar_kecamatan) == 0) {
  stop("Data kecamatan tidak ditemukan.")
}

pilihan_kecamatan <- c(
  "Seluruh Kecamatan" = "all",
  setNames(daftar_kecamatan, daftar_kecamatan)
)

# Jenis faskes (kalau tiprst kosong, pakai remark)
faskes$jenis <- ifelse(
  !is.na(faskes$tiprst) & faskes$tiprst != "", faskes$tiprst,
  ifelse(!is.na(faskes$remark) & faskes$remark != "", faskes$remark, "-")
)

# Singkat nama jenis faskes supaya muat di dropdown
singkat_jenis <- function(x) {
  x <- ifelse(is.na(x) | x == "", "-", x)
  x <- sub("^Rumah Sakit Khusus$", "RS Khusus", x)
  sub("^Fasilitas Kesehatan Lainnya$", "Faskes lain", x)
}

# Pilihan faskes untuk dropdown
pilihan_faskes <- setNames(
  as.character(faskes$id),
  paste0(
    "Faskes ", faskes$id, " - ",
    ifelse(is.na(faskes$kecamatan), "?", faskes$kecamatan),
    " (", singkat_jenis(faskes$jenis), ")"
  )
)

# Kolom indeks rata-rata bahaya tiap kecamatan (skala 0 - 1) dan nama tampilannya
nama_bencana <- c(
  drought_mean = "Kekeringan",
  earthquake_mean = "Gempa Bumi",
  weather_mean = "Cuaca Ekstrem",
  flashflood_mean = "Banjir Bandang",
  flood_mean = "Banjir",
  landslide_mean = "Tanah Longsor",
  tsunami_mean = "Tsunami",
  multi_mean = "Multibahaya"
)

# Daftar jenis bahaya untuk menu pilihan
jenis_valid <- names(raster_tables)
jenis_ringkasan <- c(names(raster_tables), "Multibencana")

# Nama layer raster di GeoServer
wms_layer <- c(
  "Kekeringan"     = "HAZARD_INDEX_DROUGHT",
  "Gempa Bumi"     = "HAZARD_INDEX_EARTHQUAKE",
  "Cuaca Ekstrem"  = "HAZARD_INDEX_EXTREME_WEATHER",
  "Banjir Bandang" = "HAZARD_INDEX_FLASH_FLOOD",
  "Banjir"         = "HAZARD_INDEX_FLOOD",
  "Tanah Longsor"  = "HAZARD_INDEX_LANDSLIDE",
  "Tsunami"        = "HAZARD_INDEX_TSUNAMI"
)

# Luas kabupaten dan permukiman (km2) untuk halaman Ringkasan
luas_kab_km2 <- as.numeric(sum(sf::st_area(sf::st_transform(kabupaten, 32749)))) / 1e6
luas_pem_km2 <- as.numeric(sum(sf::st_area(sf::st_transform(permukiman, 32749)))) / 1e6

# Format angka gaya Indonesia (titik untuk ribuan, koma untuk desimal)
format_id <- function(x, d = 1) {
  format(round(x, d), big.mark = ".", decimal.mark = ",", nsmall = d)
}

# Pilihan peta dasar
basemaps <- c(
  "OpenStreetMap"     = "OpenStreetMap",
  "Citra Satelit"     = "Esri.WorldImagery",
  "Satelit + Label"   = "Esri.WorldImagery",
  "Esri World Street" = "Esri.WorldStreetMap"
)

# Lapisan nama tempat untuk Satelit + Label
url_label <- paste0(
  "https://server.arcgisonline.com/ArcGIS/rest/services/",
  "Reference/World_Boundaries_and_Places/MapServer/tile/{z}/{y}/{x}"
)

# Grup lapisan yang muncul di kontrol peta
grup_overlay <- c(
  "Batas Kabupaten", "Batas Kecamatan", "Area Permukiman", "Fasilitas Kesehatan",
  "Tematik Kecamatan", "Indeks Bahaya", "Indeks Bahaya (WMS)",
  "Radius Jangkauan", "Permukiman Terjangkau",
  "Permukiman Terpapar", "Faskes Terpapar"
)


# 4. FUNGSI BANTU

# Ambil data dari database (nilai dikirim lewat parameter)
query_df <- function(sql, params = NULL) {
  con <- connect_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbGetQuery(con, sql, params = params)
}

# Sama seperti query_df, tapi untuk data yang punya geometri
query_sf <- function(sql, params = NULL) {
  df <- query_df(sql, params)
  if (nrow(df) == 0) {
    return(df)
  }
  df$geom <- sf::st_as_sfc(structure(df$geom, class = "WKB"), EWKB = TRUE)
  sf::st_as_sf(df, sf_column_name = "geom")
}

# Buang geometri, hasilnya data frame biasa
tanpa_geom <- function(x) {
  if (inherits(x, "sf")) sf::st_drop_geometry(x) else as.data.frame(x)
}

# Simpan hasil ke GeoJSON (EPSG:4326)
tulis_geojson <- function(x, file) {
  validate(need(inherits(x, "sf") && nrow(x) > 0, "Tidak ada data untuk diunduh."))
  sf::st_write(
    sf::st_transform(x, 4326), file,
    driver = "GeoJSON", delete_dsn = TRUE, quiet = TRUE
  )
}

# Cek GeoServer aktif atau tidak
cek_geoserver <- function(url) {
  op <- options(timeout = 5)
  on.exit(options(op), add = TRUE)
  
  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  
  tryCatch({
    suppressWarnings(utils::download.file(
      paste0(url, "?service=WMS&version=1.3.0&request=GetCapabilities"),
      tmp, quiet = TRUE, mode = "wb"
    ))
    file.exists(tmp) && file.size(tmp) > 0 &&
      any(grepl("Capabilities", readLines(tmp, n = 20, warn = FALSE)))
  }, error = function(e) FALSE)
}

# Cache hasil hitungan supaya tidak dihitung ulang
.cache_analisis <- new.env(parent = emptyenv())

hitung_terpapar <- function(jenis, ambang) {
  # Langkah 1: pakai hasil cache kalau sudah pernah dihitung
  kunci <- paste("terpapar", jenis, ambang, sep = "|")
  if (exists(kunci, envir = .cache_analisis, inherits = FALSE)) {
    return(get(kunci, envir = .cache_analisis, inherits = FALSE))
  }
  
  # Langkah 2: hitung di database (tabel ringkasan dan zona terpapar)
  tabel <- query_df(
    "SELECT * FROM public.fn_keterpaparan_permukiman($1::text, $2::double precision)",
    list(jenis, ambang)
  )
  zona <- query_sf(
    "SELECT kecamatan, ST_AsEWKB(ST_Transform(geom, 4326)) AS geom
     FROM public.fn_zona_terpapar($1::text, $2::double precision)",
    list(jenis, ambang)
  )
  
  # Langkah 3: simpan ke cache
  hasil <- list(tabel = tabel, zona = zona, jenis = jenis, ambang = ambang)
  assign(kunci, hasil, envir = .cache_analisis)
  hasil
}


# 5. TAMPILAN APLIKASI

css <- "
  /* Warna utama */
  .skin-blue .main-header .logo { background:#0B3C5D; font-weight:600; letter-spacing:.3px; }
  .skin-blue .main-header .logo:hover { background:#0B3C5D; }
  .skin-blue .main-header .navbar { background:#145374; }
  .skin-blue .main-sidebar { background:#0F2A3D; }
  .skin-blue .sidebar-menu > li > a { color:#C9D6DF; font-size:14px; }
  .skin-blue .sidebar-menu > li.active > a,
  .skin-blue .sidebar-menu > li:hover > a {
    background:#16384F; color:#fff; border-left-color:#2EC4B6;
  }
  .content-wrapper, .right-side { background:#EEF3F7; }
  .content { padding:0; }
  .sidebar-foot { padding:14px 16px; font-size:11.5px; color:#8FA5B3; line-height:1.5; }

  /* Halaman peta */
  .peta-wrap { position:relative; height:calc(100vh - 50px); }
  .peta-wrap #peta { height:100% !important; }
  .panel-kontrol {
    background:rgba(255,255,255,.97); border-radius:10px; padding:12px 14px;
    box-shadow:0 4px 18px rgba(0,0,0,.28); z-index:1100;
    max-height:calc(100vh - 80px); overflow-y:auto;
  }
  .panel-kontrol .nav-pills > li > a { padding:6px 9px; font-size:12.5px; }
  .panel-kontrol .nav-pills > li.active > a { background:#145374; }
  .panel-kontrol h4 { font-size:15px; margin:10px 0 6px; font-weight:600; color:#0B3C5D; }
  .panel-kontrol .form-group { margin-bottom:10px; }
  .panel-kontrol table { font-size:12.5px; }
  .panel-kontrol .btn-primary { background:#145374; border-color:#0B3C5D; }
  .panel-kontrol .btn-default { font-size:12px; padding:3px 9px; }
  #info_bencana { overflow-x:auto; width:100%; }
  #info_bencana table { white-space:nowrap; }

  /* Halaman lain */
  .halaman { padding:20px; }
  .halaman .box { border-top-color:#145374; }
  .kartu-teks { background:#fff; border-radius:8px; padding:18px 22px;
                box-shadow:0 1px 4px rgba(0,0,0,.12); margin-bottom:16px; }
  .kartu-teks h3 { margin-top:0; color:#0B3C5D; font-size:19px; }
  .url-ogc { background:#F4F7FA; border:1px solid #D5DFE8; border-radius:6px;
             padding:7px 11px; font-family:Consolas,monospace; font-size:12.5px;
             word-break:break-all; margin-bottom:8px; }
  .status-ok { color:#1E8449; font-weight:600; }
  .status-gagal { color:#B03A2E; font-weight:600; }

  /* Tampilan tambahan (sebagian menimpa gaya di atas) */
  body, h1, h2, h3, h4, h5, .main-header .logo {
    font-family:'Plus Jakarta Sans','Segoe UI',Roboto,Arial,sans-serif;
  }
  .skin-blue .main-header .logo,
  .skin-blue .main-header .logo:hover { background:#0B2545; font-weight:700; }
  .skin-blue .main-header .navbar {
    background:linear-gradient(90deg,#0B2545 0%,#13604F 100%);
  }
  .judul-navbar { float:left; color:#fff; line-height:50px; font-size:14px;
                  padding-left:6px; opacity:.9; white-space:nowrap; }
  @media (max-width:900px) { .judul-navbar { display:none; } }
  .skin-blue .main-sidebar { background:#0B2545; }
  .skin-blue .sidebar-menu > li > a {
    margin:3px 10px; border-radius:8px; border-left:0; color:#C7D5E5;
  }
  .skin-blue .sidebar-menu > li.active > a,
  .skin-blue .sidebar-menu > li:hover > a {
    background:#1B7F6B; color:#fff; border-left:0;
  }
  .content-wrapper, .right-side { background:#F3F6F9; }

  .panel-kontrol {
    background:rgba(255,255,255,.96); border-radius:16px; padding:14px 16px;
    border:1px solid rgba(11,37,69,.08);
    box-shadow:0 12px 32px rgba(11,37,69,.22);
  }
  .panel-judul { display:flex; justify-content:space-between; align-items:center;
                 font-weight:700; font-size:15px; color:#0B2545; cursor:pointer; }
  .panel-isi { margin-top:12px; }
  .panel-kontrol .nav-pills {
    display:flex; background:#EEF2F6; border-radius:10px; padding:3px;
  }
  .panel-kontrol .nav-pills > li { flex:1; text-align:center; margin:0; }
  .panel-kontrol .nav-pills > li > a {
    padding:7px 2px; border-radius:8px; color:#475569; font-weight:600;
  }
  .panel-kontrol .nav-pills > li.active > a,
  .panel-kontrol .nav-pills > li.active > a:hover {
    background:#fff; color:#13604F; box-shadow:0 1px 4px rgba(11,37,69,.18);
  }
  .panel-kontrol h4 { color:#0B2545; font-weight:700; }
  .form-control, .selectize-input { border-radius:8px !important; border-color:#D6DEE8; }
  .btn { border-radius:8px; font-weight:600; }
  .btn-primary, .panel-kontrol .btn-primary,
  .panel-kontrol .btn-primary:hover, .panel-kontrol .btn-primary:focus {
    background:#1B7F6B; border-color:#13604F; color:#fff;
  }
  .panel-kontrol .btn-primary { width:100%; margin-bottom:6px; }
  .table > thead > tr > th {
    background:#EEF2F6; color:#0B2545; border-bottom:0; font-weight:700;
  }
  .help-block { font-size:12px; color:#7A8A9C; }
  .irs--shiny .irs-bar, .irs--shiny .irs-single { background:#1B7F6B; border-color:#1B7F6B; }

  .halaman { padding:24px; }
  .halaman .box {
    border-top:0; border-radius:14px; overflow:hidden;
    box-shadow:0 4px 16px rgba(11,37,69,.09);
  }
  .halaman .box.box-solid.box-primary { border:0; }
  .halaman .box.box-solid.box-primary > .box-header { background:#0B2545; padding:13px 16px; }
  .halaman .small-box { border-radius:14px; box-shadow:0 6px 18px rgba(11,37,69,.14); }
  .halaman .small-box h3 { font-size:30px; font-weight:700; }
  .halaman .small-box .icon { top:12px; font-size:54px; opacity:.35; }
  .kartu-teks { border-radius:14px; box-shadow:0 4px 16px rgba(11,37,69,.09); }
  .hero { background:linear-gradient(120deg,#0B2545,#1B7F6B); color:#fff;
          border-radius:14px; padding:20px 24px; margin-bottom:18px; }
  .hero h2 { margin:0 0 4px; font-size:22px; font-weight:700; }
  .hero p { margin:0; opacity:.9; }

  .halaman .box-body { overflow-x:auto; }
  #tabel_ringkasan table { font-size:12px; }
  #tabel_ringkasan th, #tabel_ringkasan td { padding:6px 5px; }
  .panel-kontrol .nav-pills > li > a, .panel-kontrol .nav-pills > li.active > a { border-top:0; }
  .halaman .small-box .icon { font-size:40px; top:8px; opacity:.25; }

  .leaflet-popup-content-wrapper { border-radius:12px; }
  .info.legend { border-radius:10px; }

  /* Tabel layer */
  .halaman { display:flow-root; min-height:calc(100vh - 50px); }
  #tabel_layanan table { width:100%; margin:0; }
  #tabel_layanan th, #tabel_layanan td { padding:11px 14px; vertical-align:middle; }
  .cek { display:inline-block; min-width:36px; text-align:center; border-radius:20px;
         padding:2px 9px; font-size:12px; font-weight:700; }
  .cek-ya { background:#DCF3EA; color:#13604F; }
  .cek-tidak { background:#EEF2F6; color:#94A3B8; }

  /* Tampilan di HP (iPhone Safari dan Android) */
  @media (max-width:767px) {
    .peta-wrap {
      height:calc(100vh - 50px);
      height:calc(100dvh - 50px);
    }
    .panel-kontrol {
      top:6px !important;
      bottom:auto !important;
      left:6px !important;
      right:56px !important;
      width:auto !important;
      max-height:45vh;
      max-height:45dvh;
      padding:10px 12px;
    }
    .panel-kontrol .nav-pills > li > a { font-size:12px; padding:6px 2px; }
    .leaflet-control-zoom { display:none; }
  }
"

# Susunan halaman: header, sidebar, lalu isi tiap menu
ui <- dashboardPage(
  title = "Geoportal Pacitan",
  skin = "blue",
  
  dashboardHeader(
    title = "Geoportal Pacitan", titleWidth = 250,
    tags$li(
      class = "dropdown",
      style = "position:absolute; left:50px; top:0; list-style:none;",
      span(class = "judul-navbar", "Peta Mitigasi Bencana Kabupaten Pacitan")
    )
  ),
  
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      id = "tab",
      menuItem("Peta Interaktif", tabName = "peta", icon = icon("map")),
      menuItem("Ringkasan", tabName = "ringkasan", icon = icon("chart-bar")),
      menuItem("Katalog Data", tabName = "katalog", icon = icon("database")),
      menuItem("Layanan OGC", tabName = "ogc", icon = icon("server")),
      menuItem("Tentang", tabName = "tentang", icon = icon("info-circle"))
    ),
    div(
      class = "sidebar-foot",
      "Data: PostgreSQL/PostGIS", br(),
      "Layanan: GeoServer (WMS, WFS, WCS)"
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@400;600;700&display=swap"
      ),
      tags$style(HTML(css))
    ),
    
    tabItems(
      
      # HALAMAN PETA INTERAKTIF
      tabItem(
        tabName = "peta",
        div(
          class = "peta-wrap",
          leafletOutput("peta"),
          
          absolutePanel(
            class = "panel-kontrol",
            top = 12, left = 62, width = 390, fixed = FALSE, draggable = FALSE,
            
            div(
              class = "panel-judul",
              `data-toggle` = "collapse", `data-target` = "#isi_panel",
              span(icon("layer-group"), " Menu Analisis"),
              icon("chevron-down")
            ),
            
            div(id = "isi_panel", class = "panel-isi collapse in",
                tabsetPanel(
                  id = "menu", type = "pills",
                  
                  tabPanel(
                    "Data",
                    br(),
                    selectInput(
                      "pilih_kecamatan", "Wilayah:",
                      choices = pilihan_kecamatan, selected = "all"
                    ),
                    actionButton("reset_peta", "Tampilkan seluruh Pacitan", class = "btn-default"),
                    h4("Informasi Wilayah"),
                    tableOutput("info_wilayah"),
                    helpText(
                      "Ganti peta dasar dan hidupkan lapisan data lewat ikon lapisan",
                      "di pojok kanan atas peta. Area permukiman disembunyikan awalnya",
                      "supaya peta ringan."
                    )
                  ),
                  
                  tabPanel(
                    "Bahaya",
                    br(),
                    selectInput(
                      "jenis_bencana", "Jenis Bahaya:",
                      choices = jenis_valid, selected = "Banjir"
                    ),
                    radioButtons(
                      "mode_bahaya", "Tampilan di peta:",
                      choices = c(
                        "Tidak ditampilkan" = "none",
                        "Peta tematik per kecamatan" = "choro",
                        "Raster dari PostGIS" = "postgis",
                        "Raster dari layanan WMS GeoServer" = "wms"
                      ),
                      selected = "none"
                    ),
                    textOutput("status_raster"),
                    h4("Indeks Rata-rata Bahaya"),
                    helpText("Skala 0 sampai 1. Semakin tinggi, semakin besar tingkat bahaya."),
                    div(id = "info_bencana", tableOutput("info_bencana"))
                  ),
                  
                  tabPanel(
                    "Radius",
                    br(),
                    selectInput(
                      "pilih_faskes", "Fasilitas Kesehatan:",
                      choices = pilihan_faskes
                    ),
                    selectInput(
                      "radius_layanan", "Radius Jangkauan:",
                      choices = c(
                        "500 meter" = 500, "1 kilometer" = 1000, "2 kilometer" = 2000,
                        "3 kilometer" = 3000, "5 kilometer" = 5000
                      ),
                      selected = 1000
                    ),
                    checkboxInput("tampilkan_radius", "Tampilkan hasil analisis", FALSE),
                    h4("Permukiman dalam Radius"),
                    tableOutput("hasil_radius"),
                    downloadButton("unduh_radius_csv", "CSV"),
                    downloadButton("unduh_radius_geojson", "GeoJSON")
                  ),
                  
                  tabPanel(
                    "Paparan",
                    br(),
                    selectInput(
                      "jenis_terpapar", "Jenis Bahaya:",
                      choices = jenis_valid, selected = "Tanah Longsor"
                    ),
                    sliderInput(
                      "ambang_terpapar", "Ambang indeks tinggi:",
                      min = 0.1, max = 0.9, value = 0.7, step = 0.05
                    ),
                    actionButton("hitung_terpapar", "Hitung keterpaparan", class = "btn-primary"),
                    helpText("Perhitungan memerlukan beberapa detik."),
                    textOutput("ringkas_terpapar"),
                    tableOutput("tabel_terpapar"),
                    plotOutput("plot_terpapar", height = "280px"),
                    downloadButton("unduh_terpapar_csv", "CSV"),
                    downloadButton("unduh_terpapar_geojson", "GeoJSON")
                  ),
                  
                  tabPanel(
                    "Faskes",
                    br(),
                    selectInput(
                      "jenis_faskes", "Jenis Bahaya:",
                      choices = jenis_valid, selected = "Tanah Longsor"
                    ),
                    sliderInput(
                      "ambang_faskes", "Ambang indeks tinggi:",
                      min = 0.1, max = 0.9, value = 0.7, step = 0.05
                    ),
                    actionButton("hitung_faskes", "Cari fasilitas terpapar", class = "btn-primary"),
                    br(), br(),
                    textOutput("ringkas_faskes"),
                    tableOutput("tabel_faskes"),
                    downloadButton("unduh_faskes_csv", "CSV"),
                    downloadButton("unduh_faskes_geojson", "GeoJSON")
                  )
                ))
          )
        )
      ),
      
      # HALAMAN RINGKASAN
      tabItem(
        tabName = "ringkasan",
        div(
          class = "halaman",
          div(class = "hero", h2("Ringkasan Wilayah"), p("Gambaran umum dan peringkat tingkat bahaya tiap kecamatan.")),
          fluidRow(
            valueBox(
              nrow(kecamatan), "Kecamatan",
              icon = icon("map"), color = "blue", width = 3
            ),
            valueBox(
              paste(format_id(luas_kab_km2, 0), "km²"), "Luas Kabupaten",
              icon = icon("globe"), color = "teal", width = 3
            ),
            valueBox(
              paste(format_id(luas_pem_km2, 1), "km²"),
              paste0("Permukiman (", format_id(100 * luas_pem_km2 / luas_kab_km2, 1), "% wilayah)"),
              icon = icon("home"), color = "orange", width = 3
            ),
            valueBox(
              nrow(faskes), "Fasilitas Kesehatan",
              icon = icon("plus-square"), color = "green", width = 3
            )
          ),
          fluidRow(
            box(
              title = "Peringkat Kecamatan menurut Indeks Bahaya",
              status = "primary", solidHeader = TRUE, width = 4,
              selectInput(
                "jenis_ringkasan", "Jenis Bahaya:",
                choices = jenis_ringkasan, selected = "Banjir"
              ),
              helpText(
                "Indeks rata-rata skala 0 sampai 1. Kecamatan tanpa nilai berarti",
                "tidak ada sel bahaya tersebut di wilayahnya."
              ),
              tableOutput("tabel_ringkasan"),
              downloadButton("unduh_ringkasan_csv", "Unduh CSV")
            ),
            box(
              title = "Grafik Indeks per Kecamatan",
              status = "primary", solidHeader = TRUE, width = 8,
              plotOutput("plot_ringkasan", height = "560px")
            )
          )
        )
      ),
      
      # HALAMAN KATALOG DATA
      tabItem(
        tabName = "katalog",
        div(
          class = "halaman",
          div(class = "hero", h2("Katalog Data"), p("Sumber, sistem koordinat, dan ketentuan setiap dataset.")),
          box(
            title = "Katalog Metadata Dataset",
            status = "primary", solidHeader = TRUE, width = 12,
            p(
              "Daftar dataset geoportal, dibaca langsung dari tabel",
              tags$code("dataset_metadata"), "di PostgreSQL."
            ),
            actionButton("muat_katalog", "Muat ulang katalog", icon = icon("refresh")),
            downloadButton("unduh_katalog_csv", "Unduh CSV"),
            br(), br(),
            div(style = "overflow-x:auto;", tableOutput("tabel_katalog")),
            hr(),
            selectInput("pilih_dataset", "Lihat detail dataset:", choices = NULL, width = "420px"),
            uiOutput("detail_dataset")
          )
        )
      ),
      
      # HALAMAN LAYANAN OGC
      tabItem(
        tabName = "ogc",
        div(
          class = "halaman",
          div(class = "hero", h2("Layanan OGC"), p("Akses data lewat WMS, WFS, dan WCS dari GeoServer.")),
          div(
            class = "kartu-teks",
            h3("Layanan Peta Standar OGC (GeoServer)"),
            p(
              "Data geoportal ini juga tersedia sebagai layanan web standar sehingga dapat",
              "dibuka di QGIS, ArcGIS, atau aplikasi lain tanpa mengunduh berkas."
            ),
            strong("WMS (peta berupa gambar):"),
            div(class = "url-ogc", wms_url),
            strong("WFS (data vektor):"),
            div(class = "url-ogc", wfs_url),
            strong("WCS (data raster):"),
            div(class = "url-ogc", wcs_url),
            p(
              "Di QGIS: Layer, Data Source Manager, WMS/WMTS atau WFS atau WCS,",
              "New, lalu tempel alamat di atas dan klik Connect."
            ),
            actionButton("cek_gs", "Cek koneksi GeoServer", icon = icon("plug")),
            span(" "),
            htmlOutput("status_gs", inline = TRUE)
          ),
          box(
            title = "Daftar Layer",
            status = "primary", solidHeader = TRUE, width = 12,
            div(style = "overflow-x:auto;", tableOutput("tabel_layanan"))
          )
        )
      ),
      
      # HALAMAN TENTANG
      tabItem(
        tabName = "tentang",
        div(
          class = "halaman",
          div(
            class = "kartu-teks",
            h3(info_kelompok$judul),
            p(
              "Geoportal ini membantu pemangku kepentingan di Kabupaten Pacitan melihat",
              "sebaran tingkat bahaya bencana, mengetahui permukiman dan fasilitas kesehatan",
              "yang berada di zona bahaya tinggi, serta menjangkau data lewat layanan standar OGC."
            ),
            h4("Cara menggunakan"),
            tags$ol(
              tags$li("Buka Peta Interaktif. Pilih tab Data untuk memilih kecamatan."),
              tags$li("Tab Bahaya menampilkan indeks bahaya per kecamatan atau sebagai raster."),
              tags$li("Tab Radius menunjukkan permukiman yang terjangkau dari sebuah fasilitas kesehatan."),
              tags$li("Tab Paparan dan Faskes menghitung permukiman dan fasilitas kesehatan di zona bahaya tinggi."),
              tags$li("Hasil analisis dapat diunduh sebagai CSV atau GeoJSON."),
              tags$li("Katalog Data dan Layanan OGC menjelaskan sumber data dan cara mengaksesnya.")
            ),
            h4("Catatan penting"),
            tags$ul(
              tags$li("Indeks bahaya berskala 0 sampai 1; ambang \"tinggi\" ditentukan pengguna (bawaan 0,7)."),
              tags$li("Raster berukuran sel 100 m, sehingga hasil bersifat indikatif, bukan penentu keputusan."),
              tags$li("Permukiman dihitung berdasarkan luas kawasan, bukan jumlah bangunan atau penduduk.")
            )
          ),
          div(
            class = "kartu-teks",
            h4("Pembuat"),
            p(info_kelompok$kelompok),
            tags$ul(lapply(info_kelompok$anggota, tags$li)),
            p(tags$em(info_kelompok$matkul))
          )
        )
      )
    )
  )
)


# 6. PROSES APLIKASI (SERVER)

server <- function(input, output, session) {
  
  # Tampilkan pesan error di layar
  lapor_galat <- function(prefix, e) {
    showNotification(
      paste(prefix, conditionMessage(e)),
      type = "error",
      duration = NULL
    )
    NULL
  }
  
  
  # FILTER KECAMATAN
  
  kecamatan_terpilih <- reactive({
    req(input$pilih_kecamatan)
    
    if (input$pilih_kecamatan == "all") {
      return(kecamatan)
    }
    
    kecamatan %>%
      filter(wadmkc == input$pilih_kecamatan)
  })
  
  output$info_wilayah <- renderTable({
    
    if (input$pilih_kecamatan == "all") {
      return(data.frame(
        Keterangan = c("Wilayah", "Jumlah Kecamatan"),
        Nilai = c("Kabupaten Pacitan", nrow(kecamatan))
      ))
    }
    
    data.frame(
      Keterangan = c("Kabupaten", "Kecamatan"),
      Nilai = c("Pacitan", input$pilih_kecamatan)
    )
    
  }, striped = TRUE, bordered = TRUE)
  
  
  # INDEKS RATA-RATA BAHAYA PER KECAMATAN
  
  output$info_bencana <- renderTable({
    
    data <- analisis
    
    if (input$pilih_kecamatan != "all") {
      data <- data %>%
        filter(wadmkc == input$pilih_kecamatan)
    }
    
    if (nrow(data) == 0) {
      return(data.frame(
        Keterangan = "Data tidak ditemukan",
        Nilai = "-"
      ))
    }
    
    kolom <- intersect(names(nama_bencana), names(data))
    
    if (input$pilih_kecamatan == "all") {
      hasil <- data.frame(
        Kecamatan = data$wadmkc,
        data[, kolom, drop = FALSE],
        check.names = FALSE
      )
      
      names(hasil)[-1] <- unname(nama_bencana[kolom])
      return(hasil)
    }
    
    data.frame(
      Jenis_Bahaya = unname(nama_bencana[kolom]),
      Indeks = as.numeric(data[1, kolom])
    )
    
  }, striped = TRUE, bordered = TRUE, digits = 3, na = "-")
  
  
  # RASTER INDEKS BAHAYA (dari PostGIS)
  
  raster_terpilih <- reactive({
    req(identical(input$mode_bahaya, "postgis"))
    req(input$jenis_bencana)
    
    tryCatch(
      load_hazard_raster(input$jenis_bencana),
      error = function(e) lapor_galat("Gagal memuat raster:", e)
    )
  })
  
  output$status_raster <- renderText({
    
    mode <- input$mode_bahaya
    
    if (is.null(mode) || mode == "none") {
      return("Pilih cara menampilkan indeks bahaya di peta.")
    }
    
    if (mode == "choro") {
      return(paste("Peta tematik kecamatan:", input$jenis_bencana))
    }
    
    if (mode == "wms") {
      return(paste("Sumber: layanan WMS GeoServer, layer", wms_layer[[input$jenis_bencana]]))
    }
    
    if (is.null(raster_terpilih())) {
      return("Data indeks bahaya gagal dimuat.")
    }
    
    paste("Sumber: raster PostGIS,", input$jenis_bencana)
  })
  
  
  # ANALISIS 1: PERMUKIMAN DALAM RADIUS FASILITAS KESEHATAN
  
  radius_hasil <- reactive({
    
    req(isTRUE(input$tampilkan_radius))
    req(input$pilih_faskes, input$radius_layanan)
    
    # Langkah 1: ambil faskes yang dipilih
    fasilitas <- faskes %>%
      filter(as.character(id) == input$pilih_faskes)
    
    validate(
      need(nrow(fasilitas) == 1, "Fasilitas tidak ditemukan.")
    )
    
    # Langkah 2: ambil koordinat faskes dan cek radius
    koordinat <- st_coordinates(fasilitas)
    
    lon <- koordinat[1, "X"]
    lat <- koordinat[1, "Y"]
    radius <- as.numeric(input$radius_layanan)
    
    validate(
      need(is.finite(radius) && radius > 0 && radius <= 10000, "Radius tidak valid.")
    )
    
    # Langkah 3: cari permukiman dalam radius di database
    hasil <- query_sf(
      "SELECT kecamatan, luas_ha, ST_AsEWKB(ST_Transform(geom, 4326)) AS geom
       FROM public.fn_permukiman_dalam_radius(
              $1::double precision, $2::double precision, $3::double precision)",
      list(lon, lat, radius)
    )
    
    list(data = hasil, lon = lon, lat = lat, radius = radius)
  })
  
  output$hasil_radius <- renderTable({
    
    if (!isTRUE(input$tampilkan_radius)) {
      return(data.frame(
        Keterangan = "Aktifkan analisis untuk melihat hasil."
      ))
    }
    
    hasil <- tryCatch(
      radius_hasil(),
      error = function(e) lapor_galat("Analisis gagal:", e)
    )
    
    if (is.null(hasil) || nrow(hasil$data) == 0) {
      return(data.frame(
        Keterangan = "Tidak ditemukan permukiman dalam radius."
      ))
    }
    
    data.frame(
      Kecamatan = hasil$data$kecamatan,
      `Luas Permukiman (ha)` = round(hasil$data$luas_ha, 2),
      check.names = FALSE
    )
    
  }, striped = TRUE, bordered = TRUE)
  
  output$unduh_radius_csv <- downloadHandler(
    filename = function() paste0("permukiman_radius_", Sys.Date(), ".csv"),
    content = function(file) {
      h <- radius_hasil()
      validate(need(nrow(h$data) > 0, "Tidak ada data untuk diunduh."))
      utils::write.csv(tanpa_geom(h$data), file, row.names = FALSE)
    }
  )
  
  output$unduh_radius_geojson <- downloadHandler(
    filename = function() paste0("permukiman_radius_", Sys.Date(), ".geojson"),
    content = function(file) tulis_geojson(radius_hasil()$data, file)
  )
  
  
  # ANALISIS 2: KETERPAPARAN PERMUKIMAN
  
  terpapar_hasil <- eventReactive(input$hitung_terpapar, {
    
    # Langkah 1: ambil input dan cek isinya
    jenis <- input$jenis_terpapar
    ambang <- as.numeric(input$ambang_terpapar)
    
    validate(
      need(jenis %in% jenis_valid, "Jenis bahaya tidak valid."),
      need(is.finite(ambang) && ambang >= 0 && ambang <= 1, "Ambang tidak valid.")
    )
    
    # Langkah 2: hitung keterpaparan di database
    withProgress(message = "Menghitung keterpaparan permukiman...", value = 0.3, {
      hitung_terpapar(jenis, ambang)
    })
  })
  
  output$ringkas_terpapar <- renderText({
    h <- tryCatch(terpapar_hasil(), error = function(e) NULL)
    
    if (is.null(h)) {
      return("Pilih jenis bahaya dan ambang, lalu tekan tombol hitung.")
    }
    
    total <- sum(h$tabel$luas_permukiman_ha, na.rm = TRUE)
    kena <- sum(h$tabel$luas_terpapar_ha, na.rm = TRUE)
    
    sprintf(
      "%s, ambang %.2f: %s ha dari %s ha permukiman terpapar (%.1f%%).",
      h$jenis, h$ambang,
      format(round(kena, 1), big.mark = ".", decimal.mark = ","),
      format(round(total, 1), big.mark = ".", decimal.mark = ","),
      ifelse(total > 0, 100 * kena / total, 0)
    )
  })
  
  output$tabel_terpapar <- renderTable({
    h <- tryCatch(terpapar_hasil(), error = function(e) NULL)
    req(h)
    
    data.frame(
      Kecamatan = h$tabel$kecamatan,
      `Terpapar (ha)` = h$tabel$luas_terpapar_ha,
      `%` = h$tabel$persen_terpapar,
      check.names = FALSE
    )
  }, striped = TRUE, bordered = TRUE, digits = 1, na = "-")
  
  output$plot_terpapar <- renderPlot({
    h <- tryCatch(terpapar_hasil(), error = function(e) NULL)
    req(h)
    
    d <- h$tabel[order(h$tabel$luas_terpapar_ha), ]
    
    op <- par(mar = c(4, 7, 2, 1))
    on.exit(par(op), add = TRUE)
    
    barplot(
      d$luas_terpapar_ha,
      names.arg = d$kecamatan,
      horiz = TRUE, las = 1, cex.names = 0.8,
      col = "#E07A3F", border = NA,
      xlab = "Permukiman terpapar (ha)",
      main = paste(h$jenis, "- ambang", h$ambang)
    )
  })
  
  output$unduh_terpapar_csv <- downloadHandler(
    filename = function() paste0("keterpaparan_permukiman_", Sys.Date(), ".csv"),
    content = function(file) {
      utils::write.csv(terpapar_hasil()$tabel, file, row.names = FALSE)
    }
  )
  
  output$unduh_terpapar_geojson <- downloadHandler(
    filename = function() paste0("zona_permukiman_terpapar_", Sys.Date(), ".geojson"),
    content = function(file) tulis_geojson(terpapar_hasil()$zona, file)
  )
  
  
  # ANALISIS 3: FASKES DI ZONA BAHAYA TINGGI
  
  faskes_hasil <- eventReactive(input$hitung_faskes, {
    
    # Langkah 1: ambil input dan cek isinya
    jenis <- input$jenis_faskes
    ambang <- as.numeric(input$ambang_faskes)
    
    validate(
      need(jenis %in% jenis_valid, "Jenis bahaya tidak valid."),
      need(is.finite(ambang) && ambang >= 0 && ambang <= 1, "Ambang tidak valid.")
    )
    
    # Langkah 2: cek faskes yang terpapar di database
    withProgress(message = "Memeriksa fasilitas kesehatan...", value = 0.4, {
      data <- query_sf(
        "SELECT id, kecamatan, jenis, alamat, nilai_indeks, terpapar,
                ST_AsEWKB(ST_Transform(geom, 4326)) AS geom
         FROM public.fn_faskes_terpapar($1::text, $2::double precision)",
        list(jenis, ambang)
      )
    })
    
    list(data = data, jenis = jenis, ambang = ambang)
  })
  
  output$ringkas_faskes <- renderText({
    h <- tryCatch(faskes_hasil(), error = function(e) NULL)
    
    if (is.null(h)) {
      return("Pilih jenis bahaya dan ambang, lalu tekan tombol cari.")
    }
    
    d <- tanpa_geom(h$data)
    
    sprintf(
      "%s, ambang %.2f: %d dari %d fasilitas terpapar. %d fasilitas tidak punya data bahaya ini di lokasinya.",
      h$jenis, h$ambang,
      sum(d$terpapar), nrow(d), sum(is.na(d$nilai_indeks))
    )
  })
  
  output$tabel_faskes <- renderTable({
    h <- tryCatch(faskes_hasil(), error = function(e) NULL)
    req(h)
    
    d <- tanpa_geom(h$data)
    d <- d[d$terpapar, , drop = FALSE]
    
    if (nrow(d) == 0) {
      return(data.frame(Keterangan = "Tidak ada fasilitas terpapar."))
    }
    
    data.frame(
      Faskes = d$id,
      Kecamatan = d$kecamatan,
      Jenis = singkat_jenis(d$jenis),
      Indeks = d$nilai_indeks,
      check.names = FALSE
    )
  }, striped = TRUE, bordered = TRUE, digits = 3)
  
  output$unduh_faskes_csv <- downloadHandler(
    filename = function() paste0("faskes_terpapar_", Sys.Date(), ".csv"),
    content = function(file) {
      utils::write.csv(tanpa_geom(faskes_hasil()$data), file, row.names = FALSE)
    }
  )
  
  output$unduh_faskes_geojson <- downloadHandler(
    filename = function() paste0("faskes_terpapar_", Sys.Date(), ".geojson"),
    content = function(file) tulis_geojson(faskes_hasil()$data, file)
  )
  
  
  # HALAMAN RINGKASAN
  
  ringkasan_data <- reactive({
    req(input$jenis_ringkasan)
    
    validate(
      need(input$jenis_ringkasan %in% jenis_ringkasan, "Jenis bahaya tidak valid.")
    )
    
    query_df(
      "SELECT * FROM public.fn_ringkasan_kecamatan($1::text)",
      list(input$jenis_ringkasan)
    )
  })
  
  output$tabel_ringkasan <- renderTable({
    d <- ringkasan_data()
    
    data.frame(
      Peringkat = d$peringkat,
      Kecamatan = d$kecamatan,
      `Indeks rata-rata` = d$indeks_rata2,
      `Indeks maks.` = d$indeks_maks,
      check.names = FALSE
    )
  }, striped = TRUE, bordered = TRUE, digits = 3, na = "-")
  
  output$plot_ringkasan <- renderPlot({
    d <- ringkasan_data()
    d$nilai <- ifelse(is.na(d$indeks_rata2), 0, d$indeks_rata2)
    d <- d[order(d$nilai), ]
    
    op <- par(mar = c(4, 8, 3, 2))
    on.exit(par(op), add = TRUE)
    
    posisi <- barplot(
      d$nilai,
      names.arg = d$kecamatan,
      horiz = TRUE, las = 1,
      xlim = c(0, 1),
      col = colorNumeric(c("#9FD3C7", "#1B7F6B", "#0B2545"), c(0, 1))(d$nilai),
      border = NA,
      xlab = "Indeks rata-rata (0 sampai 1)",
      main = paste("Indeks rata-rata", input$jenis_ringkasan, "per kecamatan")
    )
    text(d$nilai, posisi, sprintf("%.2f", d$nilai), pos = 4, cex = 0.85, xpd = TRUE)
  })
  
  output$unduh_ringkasan_csv <- downloadHandler(
    filename = function() paste0("ringkasan_kecamatan_", Sys.Date(), ".csv"),
    content = function(file) {
      utils::write.csv(ringkasan_data(), file, row.names = FALSE)
    }
  )
  
  
  # HALAMAN KATALOG DATA
  
  katalog <- reactiveVal(NULL)
  
  muat_katalog <- function() {
    hasil <- tryCatch(
      query_df("SELECT * FROM public.dataset_metadata ORDER BY 1"),
      error = function(e) lapor_galat("Katalog gagal dimuat:", e)
    )
    katalog(hasil)
  }
  
  muat_katalog()
  
  observeEvent(input$muat_katalog, muat_katalog())
  
  output$tabel_katalog <- renderTable({
    d <- katalog()
    validate(need(!is.null(d) && nrow(d) > 0, "Katalog kosong atau tidak dapat dimuat."))
    
    kolom <- intersect(
      c("dataset_id", "judul", "tipe_geometri", "jumlah_fitur", "produsen",
        "tahun_data", "crs_epsg", "lisensi", "atribusi"),
      names(d)
    )
    d <- d[, kolom, drop = FALSE]
    
    names(d) <- gsub("_", " ", names(d))
    d
  }, striped = TRUE, bordered = TRUE, na = "-")
  
  # Detail dataset: isi pilihan dropdown, lalu tampilkan detail dataset yang dipilih
  observe({
    d <- katalog()
    req(!is.null(d), nrow(d) > 0, "dataset_id" %in% names(d))
    
    updateSelectInput(
      session, "pilih_dataset",
      choices = setNames(d$dataset_id, paste0(d$dataset_id, " - ", d$judul))
    )
  })
  
  output$detail_dataset <- renderUI({
    d <- katalog()
    req(!is.null(d), nrow(d) > 0, "dataset_id" %in% names(d), input$pilih_dataset)
    
    r <- d[d$dataset_id == input$pilih_dataset, , drop = FALSE]
    req(nrow(r) == 1)
    
    label <- c(
      abstrak = "Abstrak", kata_kunci = "Kata kunci", nama_tabel = "Nama tabel",
      skala_resolusi = "Skala / resolusi", kualitas_catatan = "Kualitas dan keterbatasan",
      kontak = "Kontak", tanggal_rilis = "Tanggal rilis",
      periode_pembaruan = "Periode pembaruan", format_distribusi = "Format distribusi",
      batasan_penggunaan = "Batasan penggunaan",
      layanan_wms = "Layanan WMS", layanan_wfs = "Layanan WFS"
    )
    
    isi <- lapply(names(label), function(k) {
      if (!k %in% names(r)) return(NULL)
      nilai <- r[[k]]
      nilai <- if (is.na(nilai) || !nzchar(as.character(nilai))) "-" else as.character(nilai)
      tagList(tags$dt(label[[k]]), tags$dd(nilai))
    })
    
    div(class = "kartu-teks", tags$dl(isi))
  })
  
  output$unduh_katalog_csv <- downloadHandler(
    filename = function() paste0("katalog_metadata_", Sys.Date(), ".csv"),
    content = function(file) {
      utils::write.csv(katalog(), file, row.names = FALSE)
    }
  )
  
  
  # HALAMAN LAYANAN OGC
  
  status_gs <- reactiveVal("")
  
  observeEvent(input$cek_gs, {
    status_gs(
      if (cek_geoserver(wms_url)) {
        "<span class='status-ok'>Terhubung: GeoServer merespons.</span>"
      } else {
        "<span class='status-gagal'>Tidak terjangkau: pastikan GeoServer menyala.</span>"
      }
    )
  })
  
  output$status_gs <- renderUI(HTML(status_gs()))
  
  output$tabel_layanan <- renderTable({
    d <- katalog()
    validate(need(!is.null(d) && nrow(d) > 0, "Katalog kosong atau tidak dapat dimuat."))
    
    nt <- if ("nama_tabel" %in% names(d)) d$nama_tabel else d$judul
    
    # Nama layer di GeoServer (raster hazard memakai awalan HAZARD_INDEX_)
    layer_gs <- ifelse(
      grepl("^hazard_", nt),
      toupper(sub("^hazard_", "HAZARD_INDEX_", nt)),
      nt
    )
    
    # Penanda ya / tidak untuk kolom layanan
    tanda <- function(ada) {
      ifelse(
        ada,
        "<span class='cek cek-ya'>ya</span>",
        "<span class='cek cek-tidak'>-</span>"
      )
    }
    
    # Layanan per layer: raster lewat WMS dan WCS, vektor lewat WMS dan WFS
    raster <- grepl("^hazard_", nt)
    ada_wms <- !is.na(d$layanan_wms) & d$layanan_wms != ""
    ada_wfs <- !is.na(d$layanan_wfs) & d$layanan_wfs != ""
    
    data.frame(
      `Nama layer` = paste0(gs_ws, ":", layer_gs),
      Jenis = ifelse(raster, "Raster", "Vektor"),
      CRS = ifelse(is.na(d$crs_epsg), "-", paste0("EPSG:", d$crs_epsg)),
      WMS = tanda(ada_wms),
      WFS = tanda(ada_wfs & !raster),
      WCS = tanda(ada_wms & raster),
      check.names = FALSE
    )
  }, striped = TRUE, hover = TRUE, width = "100%",
  sanitize.text.function = function(x) x)
  
  
  # PETA UTAMA
  
  output$peta <- renderLeaflet({
    
    bb <- st_bbox(kabupaten)
    
    peta <- leaflet(options = leafletOptions(zoomSnap = 0.25))
    
    # Atur urutan lapisan supaya titik faskes di atas
    peta <- peta %>%
      addMapPane("bahaya", zIndex = 350) %>%
      addMapPane("titik", zIndex = 450)
    
    # Tambah peta dasar
    for (i in seq_along(basemaps)) {
      # Tambah lapisan label (untuk Satelit + Label)
      peta <- peta %>%
        addProviderTiles(
          providers[[basemaps[[i]]]],
          group = names(basemaps)[i]
        )
    }
    
    peta <- peta %>%
      addTiles(urlTemplate = url_label, group = "Satelit + Label")
    
    # Tambah lapisan data, kontrol lapisan, skala, dan alat ukur, lalu zoom awal ke Pacitan
    # (sisi kiri diberi ruang untuk panel kontrol di layar lebar)
    peta %>%
      addPolygons(
        data = kabupaten,
        group = "Batas Kabupaten",
        fill = FALSE,
        color = "#1B1B1B",
        weight = 3,
        popup = "Kabupaten Pacitan"
      ) %>%
      addPolygons(
        data = kecamatan,
        group = "Batas Kecamatan",
        fillColor = "#DCE6F1",
        fillOpacity = 0.35,
        color = "#4A5A6A",
        weight = 1,
        label = ~wadmkc,
        popup = ~paste0("<b>Kecamatan:</b> ", wadmkc),
        highlightOptions = highlightOptions(
          weight = 3, color = "#145374", bringToFront = FALSE
        )
      ) %>%
      addPolygons(
        data = permukiman,
        group = "Area Permukiman",
        fillColor = "#D96B5F",
        fillOpacity = 0.75,
        color = "#A94438",
        weight = 0.3,
        popup = "Area Permukiman"
      ) %>%
      addCircleMarkers(
        data = faskes,
        group = "Fasilitas Kesehatan",
        options = pathOptions(pane = "titik"),
        radius = 5,
        color = "#FFFFFF",
        weight = 1,
        fillColor = "#1B7F6B",
        fillOpacity = 0.95,
        popup = ~paste0(
          "<b>Fasilitas Kesehatan ", id, "</b>",
          "<br>Kecamatan: ", ifelse(is.na(kecamatan), "-", kecamatan),
          "<br>Jenis: ", jenis,
          "<br>Alamat: ", ifelse(is.na(rsalamat) | rsalamat == "", "-", rsalamat)
        )
      ) %>%
      addLayersControl(
        baseGroups = names(basemaps),
        overlayGroups = grup_overlay,
        options = layersControlOptions(collapsed = TRUE),
        position = "topright"
      ) %>%
      hideGroup("Area Permukiman") %>%
      addScaleBar(position = "bottomleft") %>%
      addMeasure(
        position = "topright",
        primaryLengthUnit = "kilometers",
        primaryAreaUnit = "hectares"
      ) %>%
      fitBounds(
        unname(bb[["xmin"]]), unname(bb[["ymin"]]),
        unname(bb[["xmax"]]), unname(bb[["ymax"]]),
        options = list(paddingTopLeft = c(if (isTRUE(session$clientData$output_peta_width > 900)) 460 else 20, 20))
      )
  })
  
  # Zoom ke kecamatan terpilih dan sorot kecamatan itu
  observeEvent(input$pilih_kecamatan, {
    
    proxy <- leafletProxy("peta") %>%
      clearGroup("Kecamatan Terpilih")
    
    if (input$pilih_kecamatan == "all") {
      area <- kabupaten
    } else {
      area <- kecamatan_terpilih()
      
      proxy <- proxy %>%
        addPolygons(
          data = area,
          group = "Kecamatan Terpilih",
          fillColor = "#3498DB",
          fillOpacity = 0.3,
          color = "#145374",
          weight = 3,
          popup = ~paste0("<b>Kecamatan:</b> ", wadmkc)
        )
    }
    
    bb <- st_bbox(area)
    
    proxy %>%
      fitBounds(
        unname(bb[["xmin"]]), unname(bb[["ymin"]]),
        unname(bb[["xmax"]]), unname(bb[["ymax"]])
      )
  }, ignoreInit = TRUE)
  
  # Kembali ke tampilan seluruh Pacitan
  observeEvent(input$reset_peta, {
    updateSelectInput(session, "pilih_kecamatan", selected = "all")
    
    bb <- st_bbox(kabupaten)
    
    leafletProxy("peta") %>%
      clearGroup("Kecamatan Terpilih") %>%
      fitBounds(
        unname(bb[["xmin"]]), unname(bb[["ymin"]]),
        unname(bb[["xmax"]]), unname(bb[["ymax"]])
      )
  })
  
  
  # LAPISAN INDEKS BAHAYA (tematik, raster PostGIS, atau WMS GeoServer)
  observe({
    
    # Bersihkan lapisan dan legenda sebelumnya
    proxy <- leafletProxy("peta") %>%
      clearGroup(c("Indeks Bahaya", "Indeks Bahaya (WMS)", "Tematik Kecamatan")) %>%
      removeControl("legend_bahaya")
    
    mode <- input$mode_bahaya
    
    # Mode "Tidak ditampilkan": cukup bersihkan lapisan
    if (is.null(mode) || mode == "none") {
      return()
    }
    
    jenis <- input$jenis_bencana
    req(jenis %in% jenis_valid)
    
    # Mode peta tematik per kecamatan
    if (mode == "choro") {
      
      kol <- names(nama_bencana)[match(jenis, nama_bencana)]
      req(kol %in% names(analisis))
      
      d <- kecamatan %>%
        left_join(analisis[, c("wadmkc", kol)], by = "wadmkc")
      d$nilai <- d[[kol]]
      
      pal <- colorBin(
        "YlOrRd", domain = c(0, 1), bins = c(0, 0.2, 0.4, 0.6, 0.8, 1),
        na.color = "#BDBDBD"
      )
      
      lab <- lapply(
        sprintf(
          "<b>%s</b><br>Indeks %s: %s",
          d$wadmkc, jenis,
          ifelse(is.na(d$nilai), "tidak ada data", sprintf("%.3f", d$nilai))
        ),
        htmltools::HTML
      )
      
      proxy %>%
        addPolygons(
          data = d,
          group = "Tematik Kecamatan",
          fillColor = ~pal(nilai),
          fillOpacity = 0.8,
          color = "#FFFFFF",
          weight = 1.5,
          label = lab,
          highlightOptions = highlightOptions(
            weight = 4, color = "#333333", bringToFront = TRUE
          )
        ) %>%
        addLegend(
          "bottomright", pal = pal, values = d$nilai,
          title = paste("Indeks", jenis),
          na.label = "Tidak ada data",
          opacity = 1,
          layerId = "legend_bahaya"
        )
      
      return()
    }
    
    # Mode WMS GeoServer
    if (mode == "wms") {
      
      pal <- colorNumeric("YlOrRd", domain = c(0, 1))
      
      proxy %>%
        addWMSTiles(
          baseUrl = wms_url,
          layers = paste0(gs_ws, ":", wms_layer[[jenis]]),
          group = "Indeks Bahaya (WMS)",
          options = WMSTileOptions(
            format = "image/png", transparent = TRUE, opacity = 0.75,
            pane = "bahaya"
          ),
          attribution = "Layanan WMS GeoServer"
        ) %>%
        addLegend(
          "bottomright", pal = pal, values = c(0, 1),
          title = paste("Indeks", jenis, "(WMS)"),
          opacity = 1,
          layerId = "legend_bahaya"
        )
      
      return()
    }
    
    # Mode raster PostGIS
    r <- raster_terpilih()
    req(r)
    
    vals <- raster::values(r)
    vals <- vals[is.finite(vals)]
    req(length(vals) > 0)
    
    pal <- colorNumeric("YlOrRd", domain = vals, na.color = "transparent")
    
    proxy %>%
      addRasterImage(
        r,
        colors = pal,
        opacity = 0.7,
        project = FALSE,
        options = gridOptions(pane = "bahaya"),
        group = "Indeks Bahaya",
        maxBytes = 15 * 1024 * 1024
      ) %>%
      addLegend(
        "bottomright",
        pal = pal,
        values = vals,
        title = paste("Indeks", jenis),
        labFormat = labelFormat(digits = 3),
        opacity = 1,
        layerId = "legend_bahaya"
      )
  })
  
  
  # LAPISAN RADIUS JANGKAUAN
  observe({
    
    proxy <- leafletProxy("peta") %>%
      clearGroup(c("Radius Jangkauan", "Permukiman Terjangkau"))
    
    if (!isTRUE(input$tampilkan_radius)) {
      return()
    }
    
    hasil <- tryCatch(radius_hasil(), error = function(e) NULL)
    req(hasil)
    
    # Radius (meter) diubah ke derajat, dikali 1,3 supaya ada ruang di tepi
    d <- hasil$radius / 111320 * 1.3
    
    proxy <- proxy %>%
      addCircles(
        lng = hasil$lon,
        lat = hasil$lat,
        radius = hasil$radius,
        color = "#8E44AD",
        weight = 2,
        fillColor = "#AF7AC5",
        fillOpacity = 0.08,
        group = "Radius Jangkauan"
      ) %>%
      fitBounds(hasil$lon - d, hasil$lat - d, hasil$lon + d, hasil$lat + d)
    
    if (nrow(hasil$data) > 0) {
      proxy %>%
        addPolygons(
          data = hasil$data,
          group = "Permukiman Terjangkau",
          fillColor = "#F1C40F",
          fillOpacity = 0.65,
          color = "#B7950B",
          weight = 1,
          popup = ~paste0(
            "<b>Kecamatan:</b> ", kecamatan,
            "<br><b>Luas:</b> ", round(luas_ha, 2), " ha"
          )
        )
    }
  })
  
  
  # LAPISAN PERMUKIMAN TERPAPAR
  observe({
    
    proxy <- leafletProxy("peta") %>%
      clearGroup("Permukiman Terpapar")
    
    h <- tryCatch(terpapar_hasil(), error = function(e) NULL)
    req(h)
    req(nrow(h$zona) > 0)
    
    proxy %>%
      addPolygons(
        data = h$zona,
        group = "Permukiman Terpapar",
        fillColor = "#C0392B",
        fillOpacity = 0.8,
        color = "#7B241C",
        weight = 1,
        popup = ~paste0(
          "<b>Permukiman terpapar</b><br>Kecamatan: ", kecamatan,
          "<br>", h$jenis, ", ambang ", h$ambang
        )
      )
  })
  
  
  # LAPISAN FASILITAS KESEHATAN TERPAPAR
  observe({
    
    proxy <- leafletProxy("peta") %>%
      clearGroup("Faskes Terpapar") %>%
      removeControl("legend_faskes")
    
    h <- tryCatch(faskes_hasil(), error = function(e) NULL)
    req(h)
    req(nrow(h$data) > 0)
    
    d <- h$data
    # Warna titik: merah terpapar, hijau tidak terpapar, abu-abu tidak ada data
    d$warna <- ifelse(
      d$terpapar, "#C0392B",
      ifelse(is.na(d$nilai_indeks), "#7F8C8D", "#27AE60")
    )
    
    proxy %>%
      addCircleMarkers(
        data = d,
        group = "Faskes Terpapar",
        options = pathOptions(pane = "titik"),
        radius = 8,
        color = "#FFFFFF",
        weight = 1.5,
        fillColor = ~warna,
        fillOpacity = 0.95,
        popup = ~paste0(
          "<b>Fasilitas Kesehatan ", id, "</b>",
          "<br>Kecamatan: ", ifelse(is.na(kecamatan), "-", kecamatan),
          "<br>Jenis: ", jenis,
          "<br>Indeks ", h$jenis, ": ",
          ifelse(is.na(nilai_indeks), "tidak ada data", nilai_indeks),
          "<br>Status: ", ifelse(terpapar, "TERPAPAR", "tidak terpapar")
        )
      ) %>%
      addLegend(
        "bottomleft",
        colors = c("#C0392B", "#27AE60", "#7F8C8D"),
        labels = c("Terpapar", "Tidak terpapar", "Tidak ada data"),
        title = paste("Faskes -", h$jenis),
        opacity = 1,
        layerId = "legend_faskes"
      )
  })
}


# 7. MENJALANKAN APLIKASI

shinyApp(ui, server)