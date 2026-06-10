# ============================================================
#  Muhammad Lutfi Dwi Prayoga - 052345413
#  Aplikasi Visualisasi Data Interaktif — Shiny
#  Dataset: Weather Australia (366 observasi, 22 variabel)
#  Mata Kuliah: STSI4204
# ============================================================

#install.packages(c("shiny", "ggplot2", "dplyr", "plotly","DT", "readxl", "shinythemes"))

library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)
library(DT)
library(readxl)
library(shinythemes)

# ── Muat dataset ─────────────────────────────────────────────
# Ganti path sesuai lokasi file Excel Anda
df <- read_excel("C:/Users/B1402CBA/OneDrive/Desktop/Dataset_Tugas_tutorial_3_STSI4204.xlsx")

# Tambahkan kolom index sebagai "No. Observasi" untuk line/bar
df <- df %>% mutate(Observasi = row_number())

# Identifikasi kolom numerik dan kategorik
num_cols <- df %>% select(where(is.numeric)) %>%
  select(-Observasi) %>% names()
cat_cols <- df %>% select(where(is.character)) %>% names()

# ── Label deskriptif untuk setiap variabel ───────────────────
var_labels <- c(
  MinTemp       = "Suhu Minimum (°C)",
  MaxTemp       = "Suhu Maksimum (°C)",
  Rainfall      = "Curah Hujan (mm)",
  Evaporation   = "Evaporasi (mm)",
  Sunshine      = "Durasi Sinar Matahari (jam)",
  WindGustSpeed = "Kecepatan Angin Paling Kencang (km/h)",
  WindSpeed9am  = "Kecepatan Angin 09.00 (km/h)",
  WindSpeed3pm  = "Kecepatan Angin 15.00 (km/h)",
  Humidity9am   = "Kelembapan 09.00 (%)",
  Humidity3pm   = "Kelembapan 15.00 (%)",
  Pressure9am   = "Tekanan Udara 09.00 (hPa)",
  Pressure3pm   = "Tekanan Udara 15.00 (hPa)",
  Cloud9am      = "Tutupan Awan 09.00 (oktas)",
  Cloud3pm      = "Tutupan Awan 15.00 (oktas)",
  Temp9am       = "Temperatur 09.00 (°C)",
  Temp3pm       = "Temperatur 15.00 (°C)",
  RISK_MM       = "Risiko Hujan Keesokan Hari (mm)"
)

get_label <- function(v) {
  if (v %in% names(var_labels)) var_labels[[v]] else v
}

# ── Palet warna utama (tetap digunakan untuk plot tanpa grouping) ──
BLUE  <- "#2563EB"
TEAL  <- "#0D9488"
AMBER <- "#D97706"
CORAL <- "#DC2626"

# ============================================================
#  FUNGSI PEMBANTU: generate palet warna dinamis
#  Membuat sejumlah n warna yang cukup untuk semua kategori.
#  Menggantikan scale_color_manual / scale_fill_manual yang
#  hardcoded sehingga tidak bergantung pada jumlah tetap warna.
# ============================================================
make_palette <- function(n) {
  if (n <= 2) {
    # 2 kategori: pakai warna kontras manual
    return(c("#2563EB", "#DC2626"))
  } else if (n <= 8) {
    # Sampai 8 kategori: pakai palet kualitatif Set1 dari RColorBrewer
    return(RColorBrewer::brewer.pal(max(3, n), "Set1")[seq_len(n)])
  } else {
    # Lebih dari 8 kategori: generate warna dengan colorRampPalette
    # (interpolasi dari palet warna yang kaya)
    base_colors <- c("#2563EB","#DC2626","#0D9488","#D97706",
                     "#7C3AED","#059669","#DB2777","#EA580C",
                     "#0284C7","#65A30D","#9333EA","#0891B2")
    return(colorRampPalette(base_colors)(n))
  }
}

# ============================================================
#  UI
# ============================================================
ui <- fluidPage(
  theme = shinytheme("flatly"),
  
  # ── Custom CSS ──────────────────────────────────────────────
  tags$head(tags$style(HTML("
    body { background-color: #f8fafc; font-family: 'Segoe UI', sans-serif; }

    .app-header {
      background: linear-gradient(135deg, #1e3a5f 0%, #2563eb 100%);
      color: white;
      padding: 20px 30px;
      margin-bottom: 24px;
      border-radius: 0 0 12px 12px;
      box-shadow: 0 4px 12px rgba(0,0,0,0.15);
    }
    .app-header h2 { margin: 0; font-size: 1.6rem; font-weight: 700; }
    .app-header p  { margin: 4px 0 0; opacity: 0.85; font-size: 0.92rem; }

    .sidebar-panel {
      background: white;
      border-radius: 12px;
      padding: 20px;
      box-shadow: 0 2px 8px rgba(0,0,0,0.08);
    }

    .main-panel {
      background: white;
      border-radius: 12px;
      padding: 20px;
      box-shadow: 0 2px 8px rgba(0,0,0,0.08);
    }

    .stat-box {
      background: #f1f5f9;
      border-left: 4px solid #2563eb;
      border-radius: 8px;
      padding: 12px 16px;
      margin-bottom: 10px;
    }
    .stat-box .stat-label { font-size: 0.78rem; color: #64748b; text-transform: uppercase; letter-spacing: .04em; }
    .stat-box .stat-value { font-size: 1.3rem; font-weight: 700; color: #1e293b; }

    .selectize-input { border-radius: 8px !important; }
    .btn-primary { border-radius: 8px; font-weight: 600; }

    .section-label {
      font-size: 0.78rem;
      font-weight: 600;
      text-transform: uppercase;
      letter-spacing: .06em;
      color: #64748b;
      margin: 16px 0 6px;
    }

    .tab-nav-pill .nav-link.active { background-color: #2563eb; }

    #plot_area { min-height: 440px; }
  "))),
  
  # ── Header ───────────────────────────────────────────────────
  div(class = "app-header",
      h2("🌦 Visualisasi Data Cuaca Australia"),
      p("Dataset: Weather Australia · 366 observasi · 22 variabel · STSI 4204")
  ),
  
  sidebarLayout(
    
    # ── Sidebar ────────────────────────────────────────────────
    sidebarPanel(width = 3,
                 div(class = "sidebar-panel",
                     
                     p(class = "section-label", "Pilih Jenis Plot"),
                     radioButtons("plot_type", label = NULL,
                                  choices = c(
                                    "🔵 Scatter Plot"  = "scatter",
                                    "📈 Line Plot"     = "line",
                                    "📊 Bar Plot"      = "bar",
                                    "📋 Tabel Data"    = "table"
                                  ),
                                  selected = "scatter"
                     ),
                     
                     hr(style = "margin: 14px 0;"),
                     
                     # ── Variabel X ────────────────────────────────────────
                     p(class = "section-label", "Variabel Sumbu X"),
                     conditionalPanel(
                       condition = "input.plot_type == 'scatter' || input.plot_type == 'line'",
                       selectInput("var_x", label = NULL,
                                   choices  = setNames(num_cols, sapply(num_cols, get_label)),
                                   selected = "MinTemp"
                       )
                     ),
                     conditionalPanel(
                       condition = "input.plot_type == 'bar'",
                       selectInput("bar_x", label = NULL,
                                   choices  = setNames(cat_cols, cat_cols),
                                   selected = "RainToday"
                       )
                     ),
                     conditionalPanel(
                       condition = "input.plot_type == 'table'",
                       p(style = "color:#64748b; font-size:0.85rem;",
                         "Tabel menampilkan seluruh dataset dengan fitur pencarian, pengurutan, dan ekspor.")
                     ),
                     
                     # ── Variabel Y (scatter/line) ──────────────────────────
                     conditionalPanel(
                       condition = "input.plot_type == 'scatter' || input.plot_type == 'line'",
                       p(class = "section-label", "Variabel Sumbu Y"),
                       selectInput("var_y", label = NULL,
                                   choices  = setNames(num_cols, sapply(num_cols, get_label)),
                                   selected = "MaxTemp"
                       )
                     ),
                     
                     # ── Variabel Y (bar) ──────────────────────────────────
                     conditionalPanel(
                       condition = "input.plot_type == 'bar'",
                       p(class = "section-label", "Variabel Nilai (Y)"),
                       selectInput("bar_y", label = NULL,
                                   choices  = setNames(num_cols, sapply(num_cols, get_label)),
                                   selected = "Rainfall"
                       ),
                       p(class = "section-label", "Fungsi Agregasi"),
                       selectInput("bar_agg", label = NULL,
                                   choices  = c("Rata-rata" = "mean",
                                                "Total"     = "sum",
                                                "Median"    = "median",
                                                "Maksimum"  = "max",
                                                "Minimum"   = "min"),
                                   selected = "mean"
                       )
                     ),
                     
                     # ── Warna grup (scatter/line) ──────────────────────────
                     conditionalPanel(
                       condition = "input.plot_type == 'scatter' || input.plot_type == 'line'",
                       p(class = "section-label", "Warna Berdasarkan"),
                       selectInput("color_by", label = NULL,
                                   choices  = c("Tidak ada" = "none",
                                                setNames(cat_cols, cat_cols)),
                                   selected = "RainTomorrow"
                       )
                     ),
                     
                     hr(style = "margin: 14px 0;"),
                     
                     # ── Statistik ringkas ──────────────────────────────────
                     uiOutput("stats_box")
                 )
    ),
    
    # ── Main panel ─────────────────────────────────────────────
    mainPanel(width = 9,
              div(class = "main-panel",
                  
                  # Judul dinamis
                  uiOutput("plot_title_ui"),
                  
                  # Area plot / tabel
                  conditionalPanel(
                    condition = "input.plot_type != 'table'",
                    plotlyOutput("plot_area", height = "480px")
                  ),
                  conditionalPanel(
                    condition = "input.plot_type == 'table'",
                    DTOutput("data_table")
                  ),
                  
                  # Interpretasi otomatis
                  br(),
                  wellPanel(
                    style = "background:#f8fafc; border:1px solid #e2e8f0; border-radius:10px;",
                    h5("📝 Interpretasi", style = "font-weight:700; color:#1e293b; margin-top:0;"),
                    uiOutput("interpretation")
                  )
              )
    )
  )
)

# ============================================================
#  SERVER
# ============================================================
server <- function(input, output, session) {
  
  # ── Statistik ringkas di sidebar ──────────────────────────
  output$stats_box <- renderUI({
    req(input$plot_type)
    var <- switch(input$plot_type,
                  scatter = input$var_y,
                  line    = input$var_y,
                  bar     = input$bar_y,
                  NULL
    )
    if (is.null(var) || input$plot_type == "table") {
      div(class = "stat-box",
          div(class = "stat-label", "Observasi"),
          div(class = "stat-value", nrow(df))
      )
    } else {
      vals <- df[[var]]
      tagList(
        div(class = "stat-box",
            div(class = "stat-label", "Rata-rata"),
            div(class = "stat-value", round(mean(vals, na.rm=TRUE), 2))
        ),
        div(class = "stat-box",
            div(class = "stat-label", "Minimum"),
            div(class = "stat-value", round(min(vals, na.rm=TRUE), 2))
        ),
        div(class = "stat-box",
            div(class = "stat-label", "Maksimum"),
            div(class = "stat-value", round(max(vals, na.rm=TRUE), 2))
        ),
        div(class = "stat-box",
            div(class = "stat-label", "Std. Deviasi"),
            div(class = "stat-value", round(sd(vals, na.rm=TRUE), 2))
        )
      )
    }
  })
  
  # ── Judul dinamis ────────────────────────────────────────
  output$plot_title_ui <- renderUI({
    title <- switch(input$plot_type,
                    scatter = paste0("Scatter Plot: ", get_label(input$var_x),
                                     " vs ", get_label(input$var_y)),
                    line    = paste0("Line Plot: ", get_label(input$var_x),
                                     " vs ", get_label(input$var_y)),
                    bar     = paste0("Bar Plot: ", get_label(input$bar_y),
                                     " per ", input$bar_x),
                    table   = "Tabel Data Lengkap"
    )
    h4(title, style = "font-weight:700; color:#1e293b; margin-top:0; margin-bottom:16px;")
  })
  
  # ── A. SCATTER PLOT ─────────────────────────────────────────
  scatter_plot <- reactive({
    req(input$var_x, input$var_y)
    d <- df
    
    p <- if (input$color_by != "none") {
      
      # ── PERBAIKAN ──────────────────────────────────────────
      # Hitung jumlah nilai unik pada kolom warna secara dinamis,
      # lalu generate palet warna yang cukup.
      # Sebelumnya: scale_color_manual(values = c(BLUE, CORAL, TEAL, AMBER))
      #             → ERROR jika jumlah kategori > 4
      n_colors <- length(unique(na.omit(d[[input$color_by]])))
      pal      <- make_palette(n_colors)
      # ── AKHIR PERBAIKAN ────────────────────────────────────
      
      ggplot(d, aes(x = .data[[input$var_x]], y = .data[[input$var_y]],
                    color = .data[[input$color_by]],
                    text  = paste0(
                      "<b>", input$var_x, ":</b> ", .data[[input$var_x]], "<br>",
                      "<b>", input$var_y, ":</b> ", .data[[input$var_y]], "<br>",
                      "<b>", input$color_by, ":</b> ", .data[[input$color_by]]
                    ))) +
        geom_point(alpha = 0.65, size = 2.2) +
        scale_color_manual(values = pal) +          # ← palet dinamis
        labs(color = input$color_by)
    } else {
      ggplot(d, aes(x = .data[[input$var_x]], y = .data[[input$var_y]],
                    text = paste0(
                      "<b>", input$var_x, ":</b> ", .data[[input$var_x]], "<br>",
                      "<b>", input$var_y, ":</b> ", .data[[input$var_y]]
                    ))) +
        geom_point(alpha = 0.65, size = 2.2, color = BLUE)
    }
    
    p <- p +
      geom_smooth(method = "lm", se = TRUE, color = CORAL,
                  alpha = 0.15, linewidth = 1) +
      labs(x = get_label(input$var_x),
           y = get_label(input$var_y)) +
      theme_minimal(base_size = 13) +
      theme(
        plot.background  = element_rect(fill = "white", color = NA),
        panel.grid.major = element_line(color = "#f1f5f9"),
        panel.grid.minor = element_blank(),
        legend.position  = "top"
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", x = 0, y = 1.08))
  })
  
  # ── B. LINE PLOT ────────────────────────────────────────────
  line_plot <- reactive({
    req(input$var_x, input$var_y)
    d <- df %>% arrange(.data[[input$var_x]])
    
    p <- if (input$color_by != "none") {
      
      # ── PERBAIKAN ──────────────────────────────────────────
      # Sama seperti scatter: generate palet sesuai jumlah kategori.
      # Sebelumnya: scale_color_manual(values = c(BLUE, CORAL, TEAL, AMBER))
      #             → ERROR jika kategori > 4
      n_colors <- length(unique(na.omit(d[[input$color_by]])))
      pal      <- make_palette(n_colors)
      # ── AKHIR PERBAIKAN ────────────────────────────────────
      
      ggplot(d, aes(x = .data[[input$var_x]], y = .data[[input$var_y]],
                    color = .data[[input$color_by]],
                    group = .data[[input$color_by]],
                    text  = paste0(
                      "<b>", input$var_x, ":</b> ", .data[[input$var_x]], "<br>",
                      "<b>", input$var_y, ":</b> ", .data[[input$var_y]], "<br>",
                      "<b>", input$color_by, ":</b> ", .data[[input$color_by]]
                    ))) +
        geom_line(alpha = 0.8, linewidth = 0.8) +
        geom_point(alpha = 0.5, size = 1.2) +
        scale_color_manual(values = pal) +          # ← palet dinamis
        labs(color = input$color_by)
    } else {
      ggplot(d, aes(x = .data[[input$var_x]], y = .data[[input$var_y]],
                    text = paste0(
                      "<b>", input$var_x, ":</b> ", .data[[input$var_x]], "<br>",
                      "<b>", input$var_y, ":</b> ", .data[[input$var_y]]
                    ))) +
        geom_line(color = TEAL, linewidth = 0.9, alpha = 0.85) +
        geom_point(color = TEAL, size = 1.2, alpha = 0.6)
    }
    
    p <- p +
      labs(x = get_label(input$var_x),
           y = get_label(input$var_y)) +
      theme_minimal(base_size = 13) +
      theme(
        plot.background  = element_rect(fill = "white", color = NA),
        panel.grid.major = element_line(color = "#f1f5f9"),
        panel.grid.minor = element_blank(),
        legend.position  = "top"
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(orientation = "h", x = 0, y = 1.08))
  })
  
  # ── C. BAR PLOT ─────────────────────────────────────────────
  bar_plot <- reactive({
    req(input$bar_x, input$bar_y, input$bar_agg)
    
    agg_fn <- switch(input$bar_agg,
                     mean   = mean,
                     sum    = sum,
                     median = median,
                     max    = max,
                     min    = min
    )
    
    d_agg <- df %>%
      group_by(.data[[input$bar_x]]) %>%
      summarise(nilai = agg_fn(.data[[input$bar_y]], na.rm = TRUE),
                .groups = "drop") %>%
      arrange(desc(nilai))
    
    agg_label <- switch(input$bar_agg,
                        mean = "Rata-rata", sum = "Total",
                        median = "Median", max = "Maks", min = "Min"
    )
    
    # ── PERBAIKAN ──────────────────────────────────────────
    # Hitung jumlah baris d_agg (= jumlah kategori unik) lalu
    # generate palet yang cukup.
    # Sebelumnya: scale_fill_manual(values = c(BLUE,CORAL,TEAL,AMBER,"#7C3AED","#059669"))
    #             → hanya 6 warna, ERROR jika variabel seperti
    #               WindDir9am memiliki 16+ kategori
    n_bars <- nrow(d_agg)
    pal    <- make_palette(n_bars)
    # ── AKHIR PERBAIKAN ────────────────────────────────────
    
    p <- ggplot(d_agg,
                aes(x = reorder(.data[[input$bar_x]], nilai),
                    y = nilai,
                    fill = .data[[input$bar_x]],
                    text = paste0(
                      "<b>", input$bar_x, ":</b> ", .data[[input$bar_x]], "<br>",
                      "<b>", agg_label, " ", input$bar_y, ":</b> ",
                      round(nilai, 2)
                    ))) +
      geom_col(width = 0.65, alpha = 0.88, show.legend = FALSE) +
      geom_text(aes(label = round(nilai, 1)),
                hjust = -0.15, size = 3.5, color = "#1e293b") +
      coord_flip() +
      scale_fill_manual(values = pal) +              # ← palet dinamis
      labs(x = input$bar_x,
           y = paste(agg_label, get_label(input$bar_y))) +
      theme_minimal(base_size = 13) +
      theme(
        plot.background    = element_rect(fill = "white", color = NA),
        panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(color = "#f1f5f9"),
        panel.grid.minor   = element_blank()
      ) +
      expand_limits(y = max(d_agg$nilai) * 1.15)
    
    ggplotly(p, tooltip = "text") %>%
      layout(showlegend = FALSE)
  })
  
  # ── D. TABEL DATA ───────────────────────────────────────────
  output$data_table <- renderDT({
    datatable(
      df %>% select(-Observasi),
      options  = list(
        pageLength  = 15,
        scrollX     = TRUE,
        dom         = "Bfrtip",
        buttons     = c("copy", "csv", "excel"),
        columnDefs  = list(list(className = "dt-center", targets = "_all")),
        language    = list(
          search      = "Cari:",
          lengthMenu  = "Tampilkan _MENU_ baris",
          info        = "Menampilkan _START_–_END_ dari _TOTAL_ baris",
          paginate    = list(previous = "‹", `next` = "›")
        )
      ),
      extensions = "Buttons",
      rownames   = TRUE,
      class      = "stripe hover compact",
      filter     = "top"
    ) %>%
      formatRound(columns = c("MinTemp","MaxTemp","Rainfall","Evaporation",
                              "Sunshine","WindGustSpeed","WindSpeed9am",
                              "WindSpeed3pm","Humidity9am","Humidity3pm",
                              "Pressure9am","Pressure3pm","Temp9am",
                              "Temp3pm","RISK_MM"),
                  digits = 1)
  })
  
  # ── Render plot utama ────────────────────────────────────────
  output$plot_area <- renderPlotly({
    switch(input$plot_type,
           scatter = scatter_plot(),
           line    = line_plot(),
           bar     = bar_plot()
    )
  })
  
  # ── Interpretasi otomatis ────────────────────────────────────
  output$interpretation <- renderUI({
    switch(input$plot_type,
           
           scatter = {
             req(input$var_x, input$var_y)
             vals_x <- df[[input$var_x]]
             vals_y <- df[[input$var_y]]
             r  <- cor(vals_x, vals_y, use = "complete.obs")
             r2 <- round(r^2 * 100, 1)
             kuat <- ifelse(abs(r) >= 0.7, "kuat",
                            ifelse(abs(r) >= 0.4, "sedang", "lemah"))
             arah <- ifelse(r >= 0, "positif", "negatif")
             HTML(paste0(
               "<b>Korelasi Pearson (r):</b> ", round(r, 3),
               " → hubungan <b>", arah, " ", kuat, "</b>.<br>",
               "Koefisien determinasi (R²): <b>", r2, "%</b> variasi ",
               get_label(input$var_y), " dapat dijelaskan oleh ",
               get_label(input$var_x), ".<br>",
               "Garis merah menunjukkan tren regresi linear beserta interval kepercayaan 95%."
             ))
           },
           
           line = {
             req(input$var_x, input$var_y)
             vals <- df[[input$var_y]]
             HTML(paste0(
               "Line plot menampilkan tren <b>", get_label(input$var_y), "</b> ",
               "terhadap <b>", get_label(input$var_x), "</b>.<br>",
               "Nilai berkisar antara <b>", round(min(vals, na.rm=TRUE), 1),
               "</b> hingga <b>", round(max(vals, na.rm=TRUE), 1), "</b> ",
               "dengan rata-rata <b>", round(mean(vals, na.rm=TRUE), 2), "</b>.<br>",
               "Gunakan fitur zoom Plotly untuk memperbesar area tertentu pada grafik."
             ))
           },
           
           bar = {
             req(input$bar_x, input$bar_y)
             HTML(paste0(
               "Bar plot membandingkan <b>", switch(input$bar_agg,
                                                    mean   = "rata-rata",
                                                    sum    = "total",
                                                    median = "median",
                                                    max    = "nilai maksimum",
                                                    min    = "nilai minimum"),
               " ", get_label(input$bar_y), "</b> ",
               "untuk setiap kategori <b>", input$bar_x, "</b>.<br>",
               "Batang diurutkan dari nilai tertinggi ke terendah. ",
               "Arahkan kursor pada batang untuk melihat nilai persis."
             ))
           },
           
           table = {
             HTML(paste0(
               "Tabel menampilkan <b>", nrow(df), " observasi</b> dan ",
               "<b>", ncol(df) - 1, " variabel</b> cuaca Australia.<br>",
               "Gunakan kotak <b>Cari</b> untuk filter global, atau filter per kolom di baris header tabel. ",
               "Klik tombol <b>CSV / Excel</b> untuk mengunduh data."
             ))
           }
    )
  })
}

# ============================================================
#  JALANKAN APLIKASI
# ============================================================
shinyApp(ui = ui, server = server)