
# ============================================================
# NTB POVERTY INSIGHT
# Dashboard Analisis Kemiskinan Kabupaten/Kota NTB 2021-2025
# ============================================================


# 1. PENGATURAN DIREKTORI DAN PACKAGE -------------------------

setwd("~/Documents/NTB_Poverty_Insight")

library(shiny)
library(bslib)
library(readr)
library(dplyr)
library(plotly)
library(DT)
library(leaflet)


# 2. MEMBACA DATA ---------------------------------------------

data_ntb <- read_csv(
  "data/data_kemiskinan_ntb_2021_2025.csv",
  show_col_types = FALSE
)

data_ntb <- data_ntb %>%
  mutate(
    tahun = as.integer(tahun),
    kabupaten_kota = as.character(kabupaten_kota),
    periode_referensi = as.character(periode_referensi)
  )

# Validasi data
stopifnot(
  nrow(data_ntb) == 50,
  length(unique(data_ntb$tahun)) == 5,
  length(unique(data_ntb$kabupaten_kota)) == 10
)

# Pilihan tahun dan wilayah dari seluruh data
daftar_tahun <- sort(unique(data_ntb$tahun))
daftar_wilayah <- sort(unique(data_ntb$kabupaten_kota))


# 3. PILIHAN INDIKATOR ----------------------------------------

daftar_indikator <- c(
  "Jumlah Penduduk Miskin" =
    "jumlah_penduduk_miskin_ribu_jiwa",
  
  "Persentase Penduduk Miskin (P0)" =
    "persentase_penduduk_miskin_p0",
  
  "Indeks Kedalaman Kemiskinan (P1)" =
    "indeks_kedalaman_kemiskinan_p1",
  
  "Indeks Keparahan Kemiskinan (P2)" =
    "indeks_keparahan_kemiskinan_p2",
  
  "Garis Kemiskinan" =
    "garis_kemiskinan_rp_perkapita_bulan"
)


# 4. FUNGSI BANTU ---------------------------------------------

satuan_indikator <- function(x) {
  
  if (x == "jumlah_penduduk_miskin_ribu_jiwa") {
    return("Ribu Jiwa")
    
  } else if (x == "persentase_penduduk_miskin_p0") {
    return("%")
    
  } else if (x %in% c(
    "indeks_kedalaman_kemiskinan_p1",
    "indeks_keparahan_kemiskinan_p2"
  )) {
    return("Indeks")
    
  } else {
    return("Rupiah")
  }
}


format_angka <- function(x, digits = 2) {
  
  format(
    round(x, digits),
    big.mark = ".",
    decimal.mark = ",",
    nsmall = digits,
    scientific = FALSE,
    trim = TRUE
  )
}


# 5. KOORDINAT KABUPATEN/KOTA -------------------------------

koordinat_ntb <- tibble(
  kabupaten_kota = c(
    "Lombok Barat",
    "Lombok Tengah",
    "Lombok Timur",
    "Sumbawa",
    "Dompu",
    "Bima",
    "Sumbawa Barat",
    "Lombok Utara",
    "Kota Mataram",
    "Kota Bima"
  ),
  
  longitude = c(
    116.10, 116.30, 116.53, 117.42, 118.46,
    118.72, 116.90, 116.25, 116.12, 118.73
  ),
  
  latitude = c(
    -8.65, -8.70, -8.53, -8.49, -8.54,
    -8.46, -8.75, -8.35, -8.58, -8.45
  )
)


# 6. TEMA DASHBOARD -------------------------------------------

tema_ntb <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#116B65",
  secondary = "#526575",
  success = "#1C9B83",
  warning = "#E9A23B",
  danger = "#C94C45",
  bg = "#F5F7F8",
  fg = "#293746",
  base_font = font_google("Nunito Sans")
)


# 7. USER INTERFACE -------------------------------------------

ui <- page_sidebar(
  
  title = "NTB Poverty Insight",
  theme = tema_ntb,
  
  sidebar = sidebar(
    title = "Filter Data",
    width = 250,
    
    selectInput(
      "pilih_tahun",
      "Pilih Tahun",
      
      choices = c(
        "Semua Tahun" = "Semua",
        setNames(
          as.character(daftar_tahun),
          as.character(daftar_tahun)
        )
      ),
      
      selected = "2025"
    ),
    
    selectInput(
      "pilih_wilayah",
      "Pilih Kabupaten/Kota",
      
      choices = c(
        "Semua Wilayah" = "Semua",
        setNames(
          daftar_wilayah,
          daftar_wilayah
        )
      ),
      
      selected = "Semua"
    ),
    
    hr(),
    
    p(
      "Sumber: BPS Provinsi Nusa Tenggara Barat",
      style = "font-size: 12px; color: #687782;"
    )
  ),
  
  
  navset_tab(
    
    
    # ========================================================
    # TAB 1: OVERVIEW
    # ========================================================
    
    nav_panel(
      "Overview",
      
      h3("Dashboard Kemiskinan NTB"),
      
      p(
        "Gambaran umum kondisi kemiskinan kabupaten/kota di Provinsi Nusa Tenggara Barat."
      ),
      
      uiOutput("kpi_overview"),
      
      layout_columns(
        
        card(
          card_header("Tren Persentase Penduduk Miskin"),
          plotlyOutput(
            "grafik_tren_overview",
            height = "300px"
          )
        ),
        
        card(
          card_header("Persentase Penduduk Miskin per Kabupaten/Kota"),
          plotlyOutput(
            "grafik_wilayah_overview",
            height = "300px"
          )
        ),
        
        col_widths = c(6, 6)
      ),
      
      card(
        card_header(
          "Peta Persebaran Kemiskinan Kabupaten/Kota NTB"
        ),
        
        p(
          "Persebaran persentase penduduk miskin berdasarkan kabupaten/kota pada tahun yang dipilih."
        ),
        
        leafletOutput(
          "peta_kemiskinan",
          height = "450px"
        ),
        
        p(
          "Keterangan: Hijau menunjukkan persentase rendah, oranye menunjukkan persentase sedang, dan merah menunjukkan persentase tinggi.",
          style = "font-size: 13px; color: #687782;"
        )
      )
    ),
    
    
    # ========================================================
    # TAB 2: REGIONAL COMPARISON
    # ========================================================
    
    nav_panel(
      "Regional Comparison",
      
      h3("Perbandingan Antarwilayah"),
      
      p(
        "Membandingkan kondisi kemiskinan antar kabupaten/kota berdasarkan indikator yang dipilih."
      ),
      
      selectInput(
        "indikator_perbandingan",
        "Pilih Indikator",
        choices = daftar_indikator,
        selected = "persentase_penduduk_miskin_p0"
      ),
      
      card(
        card_header("Perbandingan Indikator Antarwilayah"),
        plotlyOutput(
          "grafik_perbandingan",
          height = "450px"
        )
      ),
      
      card(
        card_header("Peringkat Kabupaten/Kota"),
        DTOutput("tabel_peringkat")
      )
    ),
    
    
    # ========================================================
    # TAB 3: POVERTY ANALYSIS
    # ========================================================
    
    nav_panel(
      "Poverty Analysis",
      
      h3("Analisis Perkembangan Kemiskinan"),
      
      p(
        "Melihat perubahan indikator kemiskinan selama periode 2021–2025."
      ),
      
      selectInput(
        "indikator_analisis",
        "Pilih Indikator",
        choices = daftar_indikator,
        selected = "indeks_kedalaman_kemiskinan_p1"
      ),
      
      card(
        card_header("Tren Indikator Kemiskinan 2021–2025"),
        plotlyOutput(
          "grafik_analisis",
          height = "400px"
        )
      ),
      
      card(
        card_header("Ringkasan Indikator Berdasarkan Tahun"),
        DTOutput("tabel_analisis")
      )
    ),
    
    
    # ========================================================
    # TAB 4: DATA CENTER
    # ========================================================
    
    nav_panel(
      "Data Center",
      
      h3("Pusat Data Kemiskinan NTB"),
      
      p(
        "Informasi dataset dan data lengkap indikator kemiskinan kabupaten/kota di Provinsi Nusa Tenggara Barat periode 2021–2025."
      ),
      
      uiOutput("kpi_data"),
      
      card(
        card_header("Filter dan Unduh Data"),
        
        layout_columns(
          
          selectInput(
            "filter_tahun_data",
            "Pilih Tahun",
            
            choices = c(
              "Semua Tahun" = "Semua",
              setNames(
                as.character(daftar_tahun),
                as.character(daftar_tahun)
              )
            ),
            
            selected = "Semua"
          ),
          
          selectInput(
            "filter_wilayah_data",
            "Pilih Kabupaten/Kota",
            
            choices = c(
              "Semua Wilayah" = "Semua",
              setNames(
                daftar_wilayah,
                daftar_wilayah
              )
            ),
            
            selected = "Semua"
          ),
          
          col_widths = c(6, 6)
        ),
        
        downloadButton(
          "unduh_data",
          "Unduh Data CSV",
          class = "btn-primary"
        )
      ),
      
      card(
        card_header("Data Kemiskinan Kabupaten/Kota NTB"),
        DTOutput("tabel_data")
      ),
      
      card(
        card_header("Sumber Data dan Keterangan Variabel"),
        
        p(
          strong("Sumber: "),
          "BPS Provinsi Nusa Tenggara Barat, Data dan Informasi Kemiskinan Provinsi Nusa Tenggara Barat 2021–2025, Volume 9, 2026."
        ),
        
        p(
          strong("Periode referensi: "),
          "Maret setiap tahun."
        ),
        
        p(
          strong("Jumlah observasi: "),
          "50 observasi yang terdiri atas 10 kabupaten/kota selama 5 tahun."
        ),
        
        tags$ul(
          tags$li("Jumlah penduduk miskin: ribu jiwa."),
          tags$li("Persentase penduduk miskin (P0): persen."),
          tags$li("Indeks kedalaman kemiskinan (P1): indeks."),
          tags$li("Indeks keparahan kemiskinan (P2): indeks."),
          tags$li("Garis kemiskinan: rupiah per kapita per bulan.")
        )
      )
    )
  )
)



# 8. SERVER ---------------------------------------------------

server <- function(input, output, session) {
  
  
  # ==========================================================
  # FILTER UTAMA SIDEBAR
  # ==========================================================
  
  data_filter <- reactive({
    
    hasil <- data_ntb
    
    if (
      !is.null(input$pilih_tahun) &&
      input$pilih_tahun != "Semua"
    ) {
      
      hasil <- hasil %>%
        filter(
          tahun == as.integer(input$pilih_tahun)
        )
    }
    
    if (
      !is.null(input$pilih_wilayah) &&
      input$pilih_wilayah != "Semua"
    ) {
      
      hasil <- hasil %>%
        filter(
          kabupaten_kota == input$pilih_wilayah
        )
    }
    
    hasil
  })
  
  
  # ==========================================================
  # TAB 1: OVERVIEW
  # ==========================================================
  
  # KPI OVERVIEW
  output$kpi_overview <- renderUI({
    
    df <- data_filter()
    
    jumlah_miskin <- sum(
      df$jumlah_penduduk_miskin_ribu_jiwa,
      na.rm = TRUE
    )
    
    rata_p0 <- mean(
      df$persentase_penduduk_miskin_p0,
      na.rm = TRUE
    )
    
    rata_p1 <- mean(
      df$indeks_kedalaman_kemiskinan_p1,
      na.rm = TRUE
    )
    
    rata_p2 <- mean(
      df$indeks_keparahan_kemiskinan_p2,
      na.rm = TRUE
    )
    
    layout_columns(
      
      value_box(
        title = "Jumlah Penduduk Miskin",
        value = paste0(
          format_angka(jumlah_miskin, 2),
          " ribu"
        ),
        showcase = icon("users"),
        theme = "success"
      ),
      
      value_box(
        title = "Rata-rata Persentase Kemiskinan",
        value = paste0(
          format_angka(rata_p0, 2),
          "%"
        ),
        showcase = icon("chart-line"),
        theme = "primary"
      ),
      
      value_box(
        title = "Rata-rata Indeks Kedalaman (P1)",
        value = format_angka(rata_p1, 2),
        showcase = icon("magnifying-glass-chart"),
        theme = "secondary"
      ),
      
      value_box(
        title = "Rata-rata Indeks Keparahan (P2)",
        value = format_angka(rata_p2, 2),
        showcase = icon("chart-column"),
        theme = "warning"
      ),
      
      col_widths = c(3, 3, 3, 3)
    )
  })
  
  
  # ----------------------------------------------------------
  # GRAFIK TREN OVERVIEW
  # SELALU MENAMPILKAN 2021-2025
  # ----------------------------------------------------------
  
  output$grafik_tren_overview <- renderPlotly({
    
    # Gunakan seluruh tahun
    df <- data_ntb
    
    # Filter wilayah tetap berlaku
    if (
      !is.null(input$pilih_wilayah) &&
      input$pilih_wilayah != "Semua"
    ) {
      
      df <- df %>%
        filter(
          kabupaten_kota == input$pilih_wilayah
        )
    }
    
    tren <- df %>%
      group_by(tahun) %>%
      summarise(
        nilai = mean(
          persentase_penduduk_miskin_p0,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      arrange(tahun)
    
    plot_ly(
      data = tren,
      x = ~tahun,
      y = ~nilai,
      type = "scatter",
      mode = "lines+markers",
      
      line = list(
        color = "#147D73",
        width = 3
      ),
      
      marker = list(
        size = 10,
        color = "#E9A23B"
      ),
      
      hovertemplate = paste(
        "Tahun: %{x}",
        "<br>Rata-rata Persentase Kemiskinan: %{y:.2f}%",
        "<extra></extra>"
      )
      
    ) %>%
      
      layout(
        xaxis = list(
          title = "Tahun",
          tickmode = "linear",
          tick0 = 2021,
          dtick = 1,
          range = c(2020.7, 2025.3)
        ),
        
        yaxis = list(
          title = "Persentase (%)"
        ),
        
        margin = list(
          l = 50,
          r = 20,
          b = 50,
          t = 20
        )
      )
  })
  
  
  # GRAFIK WILAYAH OVERVIEW
  output$grafik_wilayah_overview <- renderPlotly({
    
    df <- data_filter() %>%
      group_by(kabupaten_kota) %>%
      summarise(
        nilai = mean(
          persentase_penduduk_miskin_p0,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      arrange(nilai)
    
    plot_ly(
      data = df,
      x = ~nilai,
      y = ~reorder(kabupaten_kota, nilai),
      type = "bar",
      orientation = "h",
      
      marker = list(
        color = "#147D73"
      ),
      
      hovertemplate = paste(
        "%{y}",
        "<br>Persentase: %{x:.2f}%",
        "<extra></extra>"
      )
      
    ) %>%
      
      layout(
        xaxis = list(
          title = "Persentase (%)"
        ),
        
        yaxis = list(
          title = ""
        ),
        
        margin = list(
          l = 120,
          r = 20,
          b = 50,
          t = 20
        )
      )
  })
  
  
  # PETA PERSEBARAN KEMISKINAN
  output$peta_kemiskinan <- renderLeaflet({
    
    df_peta <- data_filter() %>%
      group_by(kabupaten_kota) %>%
      summarise(
        p0 = mean(
          persentase_penduduk_miskin_p0,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      left_join(
        koordinat_ntb,
        by = "kabupaten_kota"
      ) %>%
      mutate(
        warna = case_when(
          p0 <= 10 ~ "#16866F",
          p0 <= 15 ~ "#E9A23B",
          TRUE ~ "#C94C45"
        )
      )
    
    leaflet(df_peta) %>%
      
      addProviderTiles(
        providers$OpenStreetMap
      ) %>%
      
      addCircleMarkers(
        lng = ~longitude,
        lat = ~latitude,
        radius = 9,
        color = ~warna,
        fillColor = ~warna,
        fillOpacity = 0.85,
        weight = 1,
        
        popup = ~paste0(
          "<b>",
          kabupaten_kota,
          "</b>",
          "<br>Persentase penduduk miskin: ",
          round(p0, 2),
          "%"
        )
      ) %>%
      
      addLegend(
        position = "bottomright",
        
        colors = c(
          "#16866F",
          "#E9A23B",
          "#C94C45"
        ),
        
        labels = c(
          "Rendah (≤10%)",
          "Sedang (>10–15%)",
          "Tinggi (>15%)"
        ),
        
        title = "Persentase Kemiskinan"
      ) %>%
      
      setView(
        lng = 117.5,
        lat = -8.6,
        zoom = 7
      )
  })
  
  
  
  # ==========================================================
  # TAB 2: REGIONAL COMPARISON
  # ==========================================================
  
  data_perbandingan <- reactive({
    
    req(input$indikator_perbandingan)
    
    data_filter() %>%
      group_by(kabupaten_kota) %>%
      summarise(
        nilai = mean(
          .data[[input$indikator_perbandingan]],
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      arrange(desc(nilai))
  })
  
  
  # GRAFIK PERBANDINGAN
  output$grafik_perbandingan <- renderPlotly({
    
    df <- data_perbandingan()
    
    plot_ly(
      data = df,
      x = ~nilai,
      y = ~reorder(kabupaten_kota, nilai),
      type = "bar",
      orientation = "h",
      
      marker = list(
        color = "#147D73"
      ),
      
      hovertemplate = paste(
        "%{y}",
        "<br>Nilai: %{x:.2f}",
        "<extra></extra>"
      )
      
    ) %>%
      
      layout(
        xaxis = list(
          title = satuan_indikator(
            input$indikator_perbandingan
          )
        ),
        
        yaxis = list(
          title = ""
        ),
        
        margin = list(
          l = 130,
          r = 20,
          b = 60,
          t = 20
        )
      )
  })
  
  
  # TABEL PERINGKAT
  output$tabel_peringkat <- renderDT({
    
    df <- data_perbandingan() %>%
      mutate(
        Peringkat = row_number(),
        Nilai = round(nilai, 2)
      ) %>%
      select(
        Peringkat,
        Kabupaten_Kota = kabupaten_kota,
        Nilai
      )
    
    datatable(
      df,
      rownames = FALSE,
      
      options = list(
        pageLength = 10,
        searching = FALSE,
        lengthChange = FALSE,
        ordering = FALSE
      )
    )
  })
  
  
  
  # ==========================================================
  # TAB 3: POVERTY ANALYSIS
  # SELALU MENAMPILKAN 2021-2025
  # ==========================================================
  
  data_analisis <- reactive({
    
    req(input$indikator_analisis)
    
    # Gunakan seluruh data tahun 2021-2025
    df <- data_ntb
    
    # Filter wilayah tetap berlaku
    if (
      !is.null(input$pilih_wilayah) &&
      input$pilih_wilayah != "Semua"
    ) {
      
      df <- df %>%
        filter(
          kabupaten_kota == input$pilih_wilayah
        )
    }
    
    df %>%
      group_by(tahun) %>%
      summarise(
        nilai = mean(
          .data[[input$indikator_analisis]],
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      arrange(tahun)
  })
  
  
  # GRAFIK TREN POVERTY ANALYSIS
  output$grafik_analisis <- renderPlotly({
    
    df <- data_analisis()
    
    plot_ly(
      data = df,
      x = ~tahun,
      y = ~nilai,
      type = "scatter",
      mode = "lines+markers",
      
      line = list(
        color = "#147D73",
        width = 3
      ),
      
      marker = list(
        size = 10,
        color = "#E9A23B"
      ),
      
      hovertemplate = paste(
        "Tahun: %{x}",
        "<br>Nilai: %{y:.2f}",
        "<extra></extra>"
      )
      
    ) %>%
      
      layout(
        xaxis = list(
          title = "Tahun",
          tickmode = "linear",
          tick0 = 2021,
          dtick = 1,
          range = c(2020.7, 2025.3)
        ),
        
        yaxis = list(
          title = satuan_indikator(
            input$indikator_analisis
          )
        ),
        
        margin = list(
          l = 60,
          r = 20,
          b = 50,
          t = 20
        )
      )
  })
  
  
  # TABEL ANALISIS
  output$tabel_analisis <- renderDT({
    
    df <- data_analisis() %>%
      mutate(
        Nilai = round(nilai, 2)
      ) %>%
      select(
        Tahun = tahun,
        Nilai
      )
    
    datatable(
      df,
      rownames = FALSE,
      
      options = list(
        pageLength = 5,
        searching = FALSE,
        lengthChange = FALSE,
        ordering = FALSE
      )
    )
  })
  
  
  
  # ==========================================================
  # TAB 4: DATA CENTER
  # ==========================================================
  
  data_center <- reactive({
    
    hasil <- data_ntb
    
    if (
      !is.null(input$filter_tahun_data) &&
      input$filter_tahun_data != "Semua"
    ) {
      
      hasil <- hasil %>%
        filter(
          tahun == as.integer(input$filter_tahun_data)
        )
    }
    
    if (
      !is.null(input$filter_wilayah_data) &&
      input$filter_wilayah_data != "Semua"
    ) {
      
      hasil <- hasil %>%
        filter(
          kabupaten_kota == input$filter_wilayah_data
        )
    }
    
    hasil
  })
  
  
  # KPI DATA CENTER
  output$kpi_data <- renderUI({
    
    df <- data_center()
    
    jumlah_observasi <- nrow(df)
    
    jumlah_wilayah <- n_distinct(
      df$kabupaten_kota
    )
    
    tahun_pengamatan <- paste0(
      min(df$tahun),
      "–",
      max(df$tahun)
    )
    
    layout_columns(
      
      value_box(
        title = "Jumlah Observasi",
        value = jumlah_observasi,
        showcase = icon("database"),
        theme = "success"
      ),
      
      value_box(
        title = "Kabupaten/Kota",
        value = jumlah_wilayah,
        showcase = icon("location-dot"),
        theme = "primary"
      ),
      
      value_box(
        title = "Periode Pengamatan",
        value = tahun_pengamatan,
        showcase = icon("calendar-days"),
        theme = "warning"
      ),
      
      col_widths = c(4, 4, 4)
    )
  })
  
  
  # TABEL DATA CENTER
  output$tabel_data <- renderDT({
    
    df <- data_center() %>%
      select(
        Tahun = tahun,
        `Kabupaten/Kota` = kabupaten_kota,
        
        `Jumlah Penduduk Miskin (Ribu Jiwa)` =
          jumlah_penduduk_miskin_ribu_jiwa,
        
        `Persentase Penduduk Miskin (P0)` =
          persentase_penduduk_miskin_p0,
        
        `Indeks Kedalaman (P1)` =
          indeks_kedalaman_kemiskinan_p1,
        
        `Indeks Keparahan (P2)` =
          indeks_keparahan_kemiskinan_p2,
        
        `Garis Kemiskinan (Rp)` =
          garis_kemiskinan_rp_perkapita_bulan,
        
        `Periode Referensi` = periode_referensi
      )
    
    datatable(
      df,
      rownames = FALSE,
      filter = "top",
      
      options = list(
        pageLength = 10,
        lengthMenu = c(5, 10, 25, 50),
        scrollX = TRUE,
        autoWidth = TRUE
      )
    ) %>%
      
      formatRound(
        columns = c(
          "Jumlah Penduduk Miskin (Ribu Jiwa)",
          "Persentase Penduduk Miskin (P0)",
          "Indeks Kedalaman (P1)",
          "Indeks Keparahan (P2)"
        ),
        digits = 2
      ) %>%
      
      formatCurrency(
        columns = "Garis Kemiskinan (Rp)",
        currency = "Rp ",
        digits = 0,
        mark = ".",
        dec.mark = ",",
        before = TRUE
      )
  })
  
  
  # UNDUH DATA CSV
  output$unduh_data <- downloadHandler(
    
    filename = function() {
      paste0(
        "Data_Kemiskinan_NTB_",
        Sys.Date(),
        ".csv"
      )
    },
    
    content = function(file) {
      
      write.csv(
        data_center(),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
  
}


# 9. MENJALANKAN DASHBOARD ------------------------------------

shinyApp(
  ui = ui,
  server = server
)
