# ==============================================================================
# DASHBOARD KELOMPOK 9
# ==============================================================================
# Topik Penelitian : Kesenjangan Global dalam Penerimaan Pariwisata dan
#                    Faktor-Faktor Penentunya
# Desain & Tema    : Multi-Pastel Harmony (Bilingual: English Default / ID)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. LIBRARY & HELPER UTILITAS DATA
# ------------------------------------------------------------------------------
library(shiny)
library(shinydashboard)

has_dt <- requireNamespace("DT", quietly = TRUE)
if (has_dt) library(DT)

# Membaca baris file secara aman terhadap perbedaan encoding (UTF-8 vs CP1252)
read_lines_safe <- function(path) {
  if (is.na(path) || is.null(path) || !file.exists(path)) return(character(0))
  raw_lines <- readLines(path, warn = FALSE, encoding = "bytes")
  if (all(validUTF8(raw_lines))) return(raw_lines)
  converted <- iconv(raw_lines, from = "CP1252", to = "UTF-8", sub = "")
  na_idx <- is.na(converted)
  if (any(na_idx)) {
    converted[na_idx] <- iconv(raw_lines[na_idx], from = "latin1", to = "UTF-8", sub = "")
  }
  converted
}

# Konversi angka format Indonesia/Eropa (koma desimal & pemisah ribuan) ke numerik
parse_num_id <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  s <- trimws(as.character(x))
  s <- gsub("^<\\s*", "", s)
  # Hanya hapus titik ribuan jika terdapat >=2 titik (mis. 24.352.450) atau kombinasi titik+koma
  has_multi_dot <- grepl("\\.[0-9]{3}\\.[0-9]{3}", s)
  has_dot_comma <- grepl("\\.", s) & grepl(",", s)
  s <- ifelse(has_multi_dot | has_dot_comma, gsub("\\.", "", s), s)
  s <- gsub(",", ".", s, fixed = TRUE)
  suppressWarnings(as.numeric(s))
}

# Pembersih kolom kosong dari hasil read.csv bertitik-koma
drop_empty_cols <- function(df) {
  if (is.null(df) || ncol(df) == 0) return(df)
  keep <- colSums(!is.na(df) & trimws(as.character(df)) != "") > 0
  df[, keep, drop = FALSE]
}

# Parsing blok teks CSV aman
parse_csv_block <- function(lines_vec, dec = ",") {
  if (length(lines_vec) == 0) return(NULL)
  tryCatch({
    df <- read.csv(
      text = paste(lines_vec, collapse = "\n"),
      sep = ";", dec = dec,
      stringsAsFactors = FALSE, check.names = FALSE
    )
    drop_empty_cols(df)
  }, error = function(e) NULL)
}

# ------------------------------------------------------------------------------
# 2. FUNGSI PEMBACA & ANALISIS 7 DATASET PROYEK
# ------------------------------------------------------------------------------

# A. Dataset Utama: Regresi.csv (Model Panel N = 90)
load_regresi_data <- function() {
  f <- if (file.exists("Regresi.csv")) "Regresi.csv" else "regresi.csv"
  lines <- read_lines_safe(f)
  if (length(lines) == 0) return(NULL)
  df <- parse_csv_block(lines, dec = ",")
  if (!is.null(df) && ncol(df) >= 6) {
    # Perbaiki karakter simbol parameter yang mungkin hilang saat encoding ANSI
    if ("Simbol Parameter" %in% names(df)) {
      df$`Simbol Parameter` <- c("B0", "B1", "B2", "B3", "B4", "N", "R2", "Adj R2", "F")[seq_len(nrow(df))]
    }
    if ("Variabel Penelitian" %in% names(df)) {
      df$`Variabel Penelitian` <- gsub("Koefisien Determinasi.*", "Koefisien Determinasi (R2)", df$`Variabel Penelitian`)
    }
  }
  df
}

# B. Dataset Pangsa Pasar Sektor Pariwisata - Artikel 6.csv
load_market_share_data <- function() {
  f <- if (file.exists("Data Pangsa Pasar Sektor Pariwisata - Artikel 6.csv")) {
    "Data Pangsa Pasar Sektor Pariwisata - Artikel 6.csv"
  } else {
    Sys.glob("*Pangsa Pasar*.csv")[1]
  }
  lines <- read_lines_safe(f)
  if (length(lines) == 0) return(list(asean = NULL, top20 = NULL))

  # Blok 1: 10 Negara ASEAN
  idx_asean <- grep("Negara;RCA;RSCA;Pangsa Pasar", lines)
  df_asean <- NULL
  if (length(idx_asean) > 0) {
    df_asean <- parse_csv_block(lines[idx_asean:min(idx_asean + 10, length(lines))])
    if (!is.null(df_asean)) {
      df_asean$RCA_num   <- parse_num_id(df_asean$RCA)
      df_asean$RSCA_num  <- parse_num_id(df_asean$RSCA)
      df_asean$Share_num <- parse_num_id(df_asean$`Pangsa Pasar`)
      total_share <- sum(df_asean$Share_num, na.rm = TRUE)
      df_asean$`Porsi Regional (%)` <- round((df_asean$Share_num / total_share) * 100, 1)
      df_asean$Tier <- ifelse(df_asean$Share_num >= 0.7, "Leader", "Challenger")
    }
  }

  # Blok 2: Top 20 Mitra Dagang Utama Indonesia
  idx_top20 <- grep("No;Negara;Rata-Rata RCA", lines)
  df_top20 <- NULL
  if (length(idx_top20) > 0) {
    top_lines <- lines[idx_top20:length(lines)]
    top_lines <- top_lines[grepl("^[0-9]+;|^No;Negara", top_lines)]
    df_top20 <- parse_csv_block(top_lines)
    if (!is.null(df_top20)) {
      df_top20$RCA_num   <- parse_num_id(df_top20$`Rata-Rata RCA 2019-2021`)
      df_top20$RSCA_num  <- parse_num_id(df_top20$`Rata-Rata RSCA 2019-2021`)
      df_top20$Share_num <- parse_num_id(df_top20$`Market Share 2019-2021`)
    }
  }

  list(asean = df_asean, top20 = df_top20)
}

# C. Artikel 7.csv (Multikolinearitas & Uji Heteroskedastisitas White)
load_artikel_7 <- function() {
  lines <- read_lines_safe("Artikel 7.csv")
  if (length(lines) == 0) return(list(multi = NULL, hetero = NULL))

  idx_multi <- grep("Hasil Uji Multikolinearitas", lines)
  df_multi <- NULL
  if (length(idx_multi) > 0) {
    df_multi <- parse_csv_block(lines[(idx_multi + 1):min(idx_multi + 5, length(lines))])
    if (!is.null(df_multi)) {
      colnames(df_multi)[1] <- "Variabel"
      df_multi$Variabel <- gsub("^LOG\\(PDB$", "LOG(PDB)", df_multi$Variabel)
    }
  }

  idx_het <- grep("Heteroskedastis", lines, ignore.case = TRUE)
  df_hetero <- NULL
  if (length(idx_het) > 0) {
    df_hetero <- parse_csv_block(lines[(idx_het + 1):min(idx_het + 6, length(lines))])
    if (!is.null(df_hetero)) {
      df_hetero$Prob_num <- parse_num_id(df_hetero$Prob.)
    }
  }

  list(multi = df_multi, hetero = df_hetero)
}

# D. Artikel 8.csv (OLS Indonesia, VIF, dan Uji Asumsi Klasik)
load_artikel_8 <- function() {
  lines <- read_lines_safe("Artikel 8.csv")
  if (length(lines) == 0) return(list(regresi = NULL, vif = NULL, asumsi = NULL))

  idx_vif <- grep("Tabel 2. Hasil Uji Multikolinearitas", lines)
  df_vif <- NULL
  if (length(idx_vif) > 0) {
    df_vif <- parse_csv_block(lines[(idx_vif + 1):min(idx_vif + 5, length(lines))])
    if (!is.null(df_vif)) {
      df_vif$Variable <- ifelse(df_vif$Variable == "MISAS", "WISAS (MISAS)", df_vif$Variable)
      df_vif$VIF_num  <- parse_num_id(df_vif$`Centered VIF`)
    }
  }

  idx_reg <- grep("Tabel 7. Hasil Regresi Linier Berganda", lines)
  df_reg <- NULL
  if (length(idx_reg) > 0) {
    r_lines <- lines[(idx_reg + 1):length(lines)]
    r_lines <- r_lines[nzchar(r_lines) & !grepl("^;+$", r_lines)]
    df_reg <- parse_csv_block(r_lines)
    if (!is.null(df_reg)) {
      names(df_reg) <- trimws(names(df_reg))
      df_reg$t_num    <- parse_num_id(df_reg$`t-Statistic`)
      df_reg$Prob_num <- parse_num_id(df_reg$Prob.)
    }
  }

  # Rangkuman Tabel 1, 3, 4, 5, 6 Uji Asumsi Klasik
  df_asumsi <- data.frame(
    Pengujian = c(
      "Heteroskedastisitas (Prob. Chi-Square)",
      "Autokorelasi Awal (Prob. Chi-Square)",
      "Autokorelasi First Difference (Prob. Chi-Square)",
      "Linearitas Awal (Prob. F-Stat)",
      "Linearitas First Difference (Prob. F-Stat)"
    ),
    Nilai_Prob = c(0.2015, 0.0093, 0.3775, 0.0067, 0.2557),
    Status = c(
      "Lolos (Homoskedastik, p > 0.05)",
      "Terdeteksi Awal (p < 0.05)",
      "Lolos Setelah First Diff (p > 0.05)",
      "Perlu Transformasi (p < 0.05)",
      "Lolos Linearitas (p > 0.05)"
    ),
    stringsAsFactors = FALSE
  )

  list(regresi = df_reg, vif = df_vif, asumsi = df_asumsi)
}

# E. Artikel 9.csv (Tren 32 Kuartal 2017-2024, Statistik Deskriptif & Linearitas)
load_artikel_9 <- function() {
  lines <- read_lines_safe("Artikel 9.csv")
  if (length(lines) == 0) return(list(tren = NULL, deskripsi = NULL, linearitas = NULL))

  # Tabel 1: Tren Kuartalan (4 Kuartal x 8 Tahun)
  idx_tren <- grep("Tabel 1. Jumlah Kunjungan Wisatawan", lines)
  df_tren <- NULL
  if (length(idx_tren) > 0) {
    df_tren <- parse_csv_block(lines[(idx_tren + 1):min(idx_tren + 5, length(lines))])
  }

  # Tabel 2: Deskripsi Data (menangani header multi-baris dalam tanda kutip)
  idx_desc <- grep("Tabel 2. Rangkuman Hasil", lines)
  idx_t3   <- grep("Tabel 3. Uji Normalitas", lines)
  df_desc <- NULL
  if (length(idx_desc) > 0 && length(idx_t3) > 0) {
    d_lines <- lines[(idx_desc + 1):(idx_t3 - 1)]
    d_lines <- d_lines[nzchar(d_lines) & !grepl("^;+$", d_lines)]
    df_desc <- parse_csv_block(d_lines)
    if (!is.null(df_desc)) {
      names(df_desc) <- gsub("[\r\n]+", " ", names(df_desc))
    }
  }

  # Tabel 5: Uji Linearitas Jalur
  idx_lin <- grep("Tabel 5. Uji Linearitas", lines)
  df_lin <- NULL
  if (length(idx_lin) > 0) {
    df_lin <- parse_csv_block(lines[(idx_lin + 1):length(lines)], dec = ".")
  }

  list(tren = df_tren, deskripsi = df_desc, linearitas = df_lin)
}

# F. Artikel 10.csv (Fixed Effect & Sebaran Indikator WGI ASEAN)
load_artikel_10 <- function() {
  lines <- read_lines_safe("Artikel 10.csv")
  if (length(lines) == 0) return(list(deskripsi = NULL, fixed_effect = NULL))

  idx_desc <- grep("Tabel 1. Hasil Deskripsi Data", lines)
  df_desc <- NULL
  if (length(idx_desc) > 0) {
    df_desc <- parse_csv_block(lines[(idx_desc + 1):min(idx_desc + 7, length(lines))])
    if (!is.null(df_desc)) {
      colnames(df_desc)[1] <- "Indikator"
      df_desc$Mean_num <- parse_num_id(df_desc$Mean)
      df_desc$Max_num  <- parse_num_id(df_desc$Maksimum)
      df_desc$Min_num  <- parse_num_id(df_desc$Minimum)
    }
  }

  idx_fe <- grep("Tabel 2. Hasil Uji t Model Fixed Effect", lines)
  df_fe <- NULL
  if (length(idx_fe) > 0) {
    fe_lines <- lines[(idx_fe + 1):length(lines)]
    fe_lines <- fe_lines[nzchar(fe_lines) & !grepl("^;+$|^Dengan", fe_lines)]
    df_fe <- parse_csv_block(fe_lines)
    if (!is.null(df_fe)) {
      df_fe$Coef_num <- parse_num_id(df_fe$Coefficient)
      df_fe$Prob_num <- parse_num_id(df_fe$`P-value`)
    }
  }

  list(deskripsi = df_desc, fixed_effect = df_fe)
}

# G. Master 10 Artikel.csv
load_10_artikel <- function() {
  f <- if (file.exists("10 Artikel.csv")) "10 Artikel.csv" else "10 artikel.csv"
  lines <- read_lines_safe(f)
  if (length(lines) == 0) return(NULL)
  df <- parse_csv_block(lines, dec = ",")
  if (!is.null(df)) {
    # Petakan dimensi riset secara eksplisit agar selaras dengan 4 dimensi filter sidebar
    dim_map <- c(
      "1" = "macro", "2" = "volume", "3" = "wgi", "4" = "wgi", "5" = "macro",
      "6" = "volume", "7" = "macro", "8" = "fdi", "9" = "volume", "10" = "wgi"
    )
    df$Dimensi <- unname(dim_map[as.character(df$No)])
    df$Dimensi[is.na(df$Dimensi)] <- "volume"
  }
  df
}

# Muat seluruh dataset saat aplikasi dimulai
db <- list(
  regresi  = load_regresi_data(),
  market   = load_market_share_data(),
  art7     = load_artikel_7(),
  art8     = load_artikel_8(),
  art9     = load_artikel_9(),
  art10    = load_artikel_10(),
  articles = load_10_artikel()
)

# ------------------------------------------------------------------------------
# 3. KAMUS DWIBAHASA (ENGLISH DEFAULT / BAHASA INDONESIA)
# ------------------------------------------------------------------------------
dict <- list(
  en = list(
    app_brand         = "DASHBOARD KELOMPOK 9",
    lang_label        = "Dashboard Language",
    filter_header     = "Dynamic Sidebar Filters",
    filter_dim_lbl    = "Determinant Dimension:",
    filter_alpha_lbl  = "Significance Filter (Alpha):",
    filter_tier_lbl   = "ASEAN Market Tier (Art. 6):",
    filter_reset      = "Reset All Filters",
    tab_overview      = "Executive Summary",
    tab_model         = "Panel Regression (N=90)",
    tab_market_share  = "Market Share & Disparity (Art. 6)",
    tab_empirical     = "Empirical Visuals (Art. 7-10)",
    tab_calculator    = "Forecast Simulator",
    tab_business      = "Business & 10 Articles",
    tab_about         = "Team & Methodology",
    problem_title     = "Research Problem: Global Disparities in Tourism Receipts and Their Determinants",
    problem_sub       = "Click any interactive card below to inspect empirical metrics, explanatory weights (%), and linked literature.",
    prob_1_title      = "1. Volume vs. Yield Disparity",
    prob_1_desc       = "Tourist inflows concentrate in top hubs, causing severe foreign exchange disparities across ASEAN.",
    prob_2_title      = "2. Institutional Governance Divide",
    prob_2_desc       = "Gaps in WGI rule of law and corruption control widen tourism revenue inequality.",
    prob_3_title      = "3. Inflation & FX Volatility",
    prob_3_desc       = "Macroeconomic inflation differentials erode destination price competitiveness.",
    prob_4_title      = "4. FDI & Capital Asymmetry",
    prob_4_desc       = "Uneven foreign and domestic hospitality investments perpetuate infrastructure deficits.",
    kpi_r2_lbl        = "Model Fit (R² / Filtered)",
    kpi_sig_lbl       = "Significant Determinants (%)",
    kpi_gap_lbl       = "Filtered ASEAN Market Share",
    kpi_art_lbl       = "Matched Literature Articles",
    chart_coef_title  = "Interactive Determinants Visualization (Hover / Click Bars)",
    key_findings_title = "Interactive Empirical Determinant Cards",
    insight_tbl_title = "Insight (%) & Cross-Dataset Empirical Matrix",
    reg_formula_title = "Fixed Effect Panel Regression Model (Regresi.csv)",
    reg_formula_sub   = "Panel 6 Asian Economies (2010–2024, N=90) | R² = 99.98% | F-Stat = 112.000 (p < 0.0001)",
    reg_chart_title   = "Parameter Significance (|t-Stat|) & Contribution Weight (%)",
    reg_table_title   = "Regression Parameters & Significance Table",
    reg_hypo_title    = "Interactive Hypothesis Verification Cards",
    ms_title_chart    = "Interactive ASEAN & Global Competitiveness Visuals (Article 6)",
    ms_title_asean    = "Table 1: ASEAN RCA, RSCA & Market Share (%)",
    ms_title_top20    = "Table 2: Top 20 Indonesian Trading Partners",
    emp_select_lbl    = "Select Article Dataset to Visualize & Analyze:",
    calc_input_title  = "Macroeconomic Policy Sliders",
    calc_output_title = "Projected Tourism Receipts (Million USD)",
    calc_decomp_title = "Factor Contribution (%) & Dollar Decomposition",
    biz_header        = "Interactive Business Opportunity Cards (Click Card to Inspect)",
    biz_sub           = "Click any pastel card to view target market, econometric leverage (%), and matching articles.",
    biz_table_title   = "Filtered Synthesis Matrix of 10 Journal Articles",
    about_team_title  = "Research Team & Project Identity",
    about_scope_title = "Econometric Scope & Dataset Coverage"
  ),
  id = list(
    app_brand         = "DASHBOARD KELOMPOK 9",
    lang_label        = "Pilihan Bahasa",
    filter_header     = "Filter Dinamis Sidebar",
    filter_dim_lbl    = "Dimensi Determinan:",
    filter_alpha_lbl  = "Filter Signifikansi (Alpha):",
    filter_tier_lbl   = "Tier Pangsa Pasar ASEAN (Art. 6):",
    filter_reset      = "Reset Semua Filter",
    tab_overview      = "Ringkasan Eksekutif",
    tab_model         = "Regresi Panel (N=90)",
    tab_market_share  = "Pangsa Pasar Pariwisata (Art. 6)",
    tab_empirical     = "Visualisasi Empiris (Art. 7-10)",
    tab_calculator    = "Kalkulator Proyeksi",
    tab_business      = "Peluang Bisnis & 10 Artikel",
    tab_about         = "Profil & Metodologi",
    problem_title     = "Permasalahan Riset: Kesenjangan Global dalam Penerimaan Pariwisata dan Faktor-Faktor Penentunya",
    problem_sub       = "Klik salah satu kartu interaktif di bawah untuk melihat bukti statistik, bobot kontribusi (%), dan rujukan artikel.",
    prob_1_title      = "1. Kesenjangan Volume vs Yield",
    prob_1_desc       = "Arus wisatawan terpusat di segelintir hub utama sehingga menciptakan jurang devisa ASEAN.",
    prob_2_title      = "2. Kesenjangan Tata Kelola (WGI)",
    prob_2_desc       = "Perbedaan kontrol korupsi, stabilitas politik, dan kepastian hukum memperlebar disparitas.",
    prob_3_title      = "3. Erosi Daya Saing Inflasi & Kurs",
    prob_3_desc       = "Lonjakan inflasi menggerus daya saing harga destinasi dan mengalihkan belanja turis.",
    prob_4_title      = "4. Asimetri Investasi Modal (FDI)",
    prob_4_desc       = "Ketimpangan aliran modal asing dan PMDN melanggengkan defisit infrastruktur wisata.",
    kpi_r2_lbl        = "Kebaikan Suai Model (R²)",
    kpi_sig_lbl       = "Faktor Signifikan (%)",
    kpi_gap_lbl       = "Pangsa Pasar ASEAN Terfilter",
    kpi_art_lbl       = "Artikel Jurnal Terkait",
    chart_coef_title  = "Visualisasi Interaktif Penentu Devisa (Arahkan / Klik Grafik)",
    key_findings_title = "Kartu Interaktif Temuan Kunci",
    insight_tbl_title = "Insight (%) & Tabel Data Terintegrasi Lintas Dataset",
    reg_formula_title = "Model Regresi Data Panel Fixed Effect (Regresi.csv)",
    reg_formula_sub   = "Panel 6 Negara Asia (2010–2024, N=90) | R² = 99,98% | Uji F = 112.000 (p < 0,0001)",
    reg_chart_title   = "Kekuatan Uji Parsial (|t-Statistik|) & Bobot Kontribusi (%)",
    reg_table_title   = "Tabel Estimasi Parameter & Uji Signifikansi",
    reg_hypo_title    = "Kartu Interaktif Pengujian Hipotesis",
    ms_title_chart    = "Visualisasi Interaktif Disparitas Pangsa Pasar ASEAN & Global (Artikel 6)",
    ms_title_asean    = "Tabel 1: RCA, RSCA & Pangsa Pasar ASEAN (%)",
    ms_title_top20    = "Tabel 2: Daya Saing di Top 20 Mitra Dagang",
    emp_select_lbl    = "Pilih Dataset Artikel untuk Visualisasi & Analisis:",
    calc_input_title  = "Kontrol Simulasi Kebijakan Makro",
    calc_output_title = "Proyeksi Penerimaan Devisa (Juta USD)",
    calc_decomp_title = "Dekomposisi Kontribusi Faktor (% & Juta USD)",
    biz_header        = "Kartu Interaktif Peluang Bisnis Strategis (Klik Kartu)",
    biz_sub           = "Klik kartu pastel di bawah untuk meninjau target pasar, daya ungkit (%) model, dan daftar artikel rujukan.",
    biz_table_title   = "Matriks Sintesis 10 Artikel Jurnal (Terfilter Sidebar)",
    about_team_title  = "Identitas Tim & Pengembang",
    about_scope_title = "Cakupan Ekonometrika & Integritas Data"
  )
)

# ------------------------------------------------------------------------------
# 4. HELPER UI & RENDER TABEL STANDAR
# ------------------------------------------------------------------------------
render_clean_dt <- function(df, page_len = 8, dom_opt = "tip") {
  if (is.null(df) || nrow(df) == 0) {
    return(DT::datatable(data.frame(Info = "No matching records for active filter"), options = list(dom = "t"), rownames = FALSE))
  }
  # Sembunyikan kolom numerik internal berakhiran _num agar tabel tampilan tetap rapi
  show_cols <- !grepl("_num$", names(df))
  df_display <- df[, show_cols, drop = FALSE]
  DT::datatable(
    df_display,
    options = list(pageLength = page_len, dom = dom_opt, scrollX = TRUE, autoWidth = TRUE),
    rownames = FALSE,
    class = "stripe hover compact"
  )
}

# ------------------------------------------------------------------------------
# 5. USER INTERFACE (PASTEL HARMONY THEME PRESERVED)
# ------------------------------------------------------------------------------
ui <- dashboardPage(
  skin = "black",

  # HEADER
  dashboardHeader(
    title = span(
      style = "font-weight: 800; letter-spacing: 0.5px; color: #2D3748;",
      tagList(
        icon("chart-line", style = "color: #7C3AED; margin-right: 6px;"),
        textOutput("txt_header_title", inline = TRUE)
      )
    ),
    titleWidth = 320
  ),

  # SIDEBAR (LANGUAGE + NAVIGATION + COMPONEN 2: DYNAMIC FILTERS)
  dashboardSidebar(
    width = 300,

    # Language Switcher
    div(
      style = "padding: 14px 18px 10px 18px; border-bottom: 1px solid #E2E8F0; background: #F8FAFC;",
      tags$label(
        style = "color: #64748B; font-size: 11px; font-weight: 700; text-transform: uppercase; letter-spacing: 0.8px; display: block; margin-bottom: 6px;",
        icon("globe", style = "margin-right: 4px; color: #6366F1;"),
        textOutput("txt_lang_label", inline = TRUE)
      ),
      selectInput(
        "lang", NULL,
        choices = c("🇬🇧 English (Default)" = "en", "🇮🇩 Bahasa Indonesia" = "id"),
        selected = "en", width = "100%"
      )
    ),

    # Navigation Menu
    sidebarMenu(
      id = "main_tabs",
      menuItem(textOutput("menu_overview_txt", inline = TRUE), tabName = "overview", icon = icon("chart-pie")),
      menuItem(textOutput("menu_model_txt", inline = TRUE), tabName = "model", icon = icon("calculator")),
      menuItem(textOutput("menu_ms_txt", inline = TRUE), tabName = "market_share", icon = icon("globe-asia")),
      menuItem(textOutput("menu_emp_txt", inline = TRUE), tabName = "empirical", icon = icon("flask")),
      menuItem(textOutput("menu_calculator_txt", inline = TRUE), tabName = "calculator", icon = icon("sliders")),
      menuItem(textOutput("menu_business_txt", inline = TRUE), tabName = "business", icon = icon("briefcase")),
      menuItem(textOutput("menu_about_txt", inline = TRUE), tabName = "about", icon = icon("circle-info"))
    ),

    # KOMPONEN 2: DYNAMIC FILTERS DI SIDEBAR
    div(
      class = "sidebar-filter-box",
      tags$div(
        style = "font-size: 11px; font-weight: 800; color: #6D28D9; text-transform: uppercase; letter-spacing: 0.7px; margin-bottom: 10px; display: flex; align-items: center; gap: 6px;",
        icon("filter"), textOutput("txt_filter_header", inline = TRUE)
      ),
      selectInput(
        "filter_dim",
        label = textOutput("txt_filter_dim_lbl", inline = TRUE),
        choices = c(
          "All Dimensions (4/4)"        = "all",
          "1. Tourist Volume & Share"   = "volume",
          "2. Governance Quality (WGI)" = "wgi",
          "3. Inflation & FX Rate"      = "macro",
          "4. Capital & FDI / PMDN"     = "fdi"
        ),
        selected = "all", width = "100%"
      ),
      selectInput(
        "filter_alpha",
        label = textOutput("txt_filter_alpha_lbl", inline = TRUE),
        choices = c(
          "All Estimates"              = "all",
          "Significant (p < 0.10)"     = "p10",
          "Highly Significant (p < 0.05)" = "p05"
        ),
        selected = "all", width = "100%"
      ),
      selectInput(
        "filter_tier",
        label = textOutput("txt_filter_tier_lbl", inline = TRUE),
        choices = c(
          "All 10 ASEAN Economies"     = "all",
          "Top Leaders (Share >= 0.7%)" = "Leader",
          "Challengers (Share < 0.7%)" = "Challenger"
        ),
        selected = "all", width = "100%"
      ),
      actionButton("btn_reset_filters", textOutput("txt_filter_reset", inline = TRUE),
                   icon = icon("rotate-left"), class = "btn-xs btn-default btn-block",
                   style = "border-radius: 8px; font-weight: 600; color: #475569;")
    ),

    div(
      style = "padding: 12px 18px 18px 18px; font-size: 11px; color: #94A3B8; line-height: 1.5; border-top: 1px solid #E2E8F0; margin-top: 10px;",
      p(strong("Kelompok 9 • Data Science"), br(), "Global Tourism Receipts Disparity")
    )
  ),

  # BODY (MULTI-PASTEL PALETTE)
  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@400;500;600;700;800&family=JetBrains+Mono:wght@500;700&display=swap"),
      tags$style(HTML("
        body, .main-header .logo, .sidebar-menu, h1, h2, h3, h4, h5, h6, .box-title {
          font-family: 'Plus Jakarta Sans', -apple-system, sans-serif !important;
          color: #2D3748;
        }
        .content-wrapper, .right-side { background-color: #F8FAFC !important; }
        .main-header .navbar {
          background: linear-gradient(90deg, #FFFFFF 0%, #F8FAFC 100%) !important;
          border-bottom: 1px solid #E2E8F0 !important;
        }
        .main-header .logo {
          background: #FFFFFF !important;
          border-bottom: 1px solid #E2E8F0 !important;
          border-right: 1px solid #E2E8F0 !important;
        }
        .main-header .sidebar-toggle { color: #64748B !important; }
        .main-header .sidebar-toggle:hover { background-color: #EDF2F7 !important; color: #2D3748 !important; }
        .main-sidebar {
          background-color: #FFFFFF !important;
          border-right: 1px solid #E2E8F0 !important;
          box-shadow: none !important;
        }
        .sidebar-menu > li > a {
          color: #64748B !important; font-weight: 600; font-size: 13.5px; padding: 11px 20px;
          border-left: 3px solid transparent; transition: all 0.2s ease;
        }
        .sidebar-menu > li > a:hover { background-color: #F1F5F9 !important; color: #1E293B !important; }
        .sidebar-menu > li.active > a {
          background-color: #EDE9FE !important; color: #6D28D9 !important;
          border-left-color: #7C3AED !important; font-weight: 700;
        }
        .sidebar-filter-box {
          margin: 12px 14px 4px 14px; padding: 13px 14px;
          background: #F8FAFC; border: 1px solid #E2E8F0; border-radius: 12px;
        }
        .sidebar-filter-box .control-label {
          color: #475569 !important; font-size: 11.5px !important; font-weight: 700 !important; margin-bottom: 3px !important;
        }
        .sidebar-filter-box .form-group { margin-bottom: 9px !important; }
        .box {
          border: 1px solid #E2E8F0 !important; border-radius: 14px !important;
          box-shadow: 0 4px 18px rgba(100, 116, 139, 0.04) !important;
          margin-bottom: 22px; background: #FFFFFF !important;
        }
        .box-header {
          border-bottom: 1px solid #F1F5F9 !important; padding: 16px 22px !important;
          background: #FFFFFF !important; border-top-left-radius: 14px !important; border-top-right-radius: 14px !important;
        }
        .box-header .box-title { font-weight: 700 !important; font-size: 15.5px !important; color: #1E293B !important; }
        .box-body { padding: 20px !important; }

        /* Pastel KPI Cards */
        .pastel-vb-purple { background: #F3E8FF !important; border: 1px solid #E9D5FF !important; border-radius: 14px !important; color: #581C87 !important; }
        .pastel-vb-green  { background: #DCFCE7 !important; border: 1px solid #BBF7D0 !important; border-radius: 14px !important; color: #14532D !important; }
        .pastel-vb-peach  { background: #FFEDD5 !important; border: 1px solid #FED7AA !important; border-radius: 14px !important; color: #7C2D12 !important; }
        .pastel-vb-blue   { background: #E0F2FE !important; border: 1px solid #BAE6FD !important; border-radius: 14px !important; color: #0C4A6E !important; }
        .small-box .inner { padding: 16px 20px !important; }
        .small-box .inner h3 { font-weight: 800 !important; font-size: 27px !important; margin: 0 0 4px 0 !important; }
        .small-box .inner p { font-size: 11.5px !important; font-weight: 700 !important; text-transform: uppercase; margin: 0 !important; opacity: 0.9; }
        .kpi-subnote { font-size: 11px; margin-top: 4px; opacity: 0.8; font-weight: 600; }

        /* Pastel Problem Banner & Interactive Cards */
        .problem-container {
          background: linear-gradient(135deg, #FEF3C7 0%, #FEE2E2 50%, #F3E8FF 100%);
          border: 1px solid #FDE68A; border-radius: 14px; padding: 20px 24px; margin-bottom: 22px;
          box-shadow: 0 4px 20px rgba(217, 119, 6, 0.06);
        }
        .interactive-card {
          background: #FFFFFF; border-radius: 12px; padding: 14px 16px;
          border: 1.5px solid rgba(148, 163, 184, 0.25); height: 100%;
          box-shadow: 0 2px 8px rgba(0,0,0,0.03);
          cursor: pointer; transition: all 0.22s ease; display: block; text-decoration: none !important;
        }
        .interactive-card:hover {
          transform: translateY(-3px);
          box-shadow: 0 10px 22px rgba(124, 58, 237, 0.12);
          border-color: #A78BFA;
        }
        .interactive-card-active {
          border: 2px solid #7C3AED !important;
          box-shadow: 0 8px 20px rgba(124, 58, 237, 0.16) !important;
          background: #FAF5FF !important;
        }
        .card-drawer {
          margin-top: 14px; padding: 14px 18px; border-radius: 10px;
          background: rgba(255,255,255,0.92); border: 1px solid #E9D5FF;
          font-size: 13px; color: #334155; line-height: 1.55;
        }
        .mini-pct-track {
          height: 6px; width: 100%; background: #F1F5F9; border-radius: 999px; margin-top: 9px; overflow: hidden;
        }
        .mini-pct-fill { height: 100%; border-radius: 999px; transition: width 0.3s ease; }

        .hover-readout {
          margin-top: 10px; padding: 10px 14px; border-radius: 10px;
          background: #F8FAFC; border: 1px solid #E2E8F0; border-left: 4px solid #7C3AED;
          font-size: 12.5px; color: #334155;
        }
        .insight-pill-row {
          display: flex; flex-wrap: wrap; gap: 10px; margin-bottom: 14px;
        }
        .insight-pill {
          padding: 7px 12px; border-radius: 999px; font-size: 12px; font-weight: 700;
          border: 1px solid #E2E8F0;
        }
        .formula-card {
          background: #F8FAFC; border: 1px solid #E2E8F0; border-radius: 12px; padding: 16px 22px;
          font-family: 'JetBrains Mono', monospace; font-size: 14px; color: #1E293B; text-align: center; margin-bottom: 14px;
        }
        .biz-pastel-1 { background: #F0FDF4; border: 1.5px solid #BBF7D0; border-radius: 12px; padding: 16px 18px; margin-bottom: 14px; }
        .biz-pastel-2 { background: #EFF6FF; border: 1.5px solid #BFDBFE; border-radius: 12px; padding: 16px 18px; margin-bottom: 14px; }
        .biz-pastel-3 { background: #FFFBEB; border: 1.5px solid #FDE68A; border-radius: 12px; padding: 16px 18px; margin-bottom: 14px; }
        .biz-pastel-4 { background: #FAF5FF; border: 1.5px solid #E9D5FF; border-radius: 12px; padding: 16px 18px; margin-bottom: 14px; }
        .biz-badge-pastel { display: inline-block; padding: 3px 10px; border-radius: 20px; font-size: 11px; font-weight: 700; text-transform: uppercase; margin-bottom: 8px; }
        .highlight-item { padding: 12px 15px; border-radius: 10px; background: #F8FAFC; border-left: 4px solid #CBD5E1; margin-bottom: 10px; cursor: pointer; transition: transform 0.15s ease; }
        .highlight-item:hover { transform: translateX(3px); }
      "))
    ),

    tabItems(
      # ========================================================================
      # TAB 1: EXECUTIVE SUMMARY (ALL 4 COMPONENTS INTEGRATED)
      # ========================================================================
      tabItem(
        tabName = "overview",

        # KOMPONEN 3: INTERACTIVE PROBLEM CARDS (CLICKABLE + LIVE DRAWER)
        div(
          class = "problem-container",
          h4(style = "font-weight: 800; color: #78350F; margin: 0 0 6px 0; display: flex; align-items: center; gap: 8px;",
             icon("triangle-exclamation", style = "color: #D97706;"), textOutput("txt_problem_title", inline = TRUE)),
          p(style = "color: #92400E; font-size: 13px; margin: 0 0 14px 0;", textOutput("txt_problem_sub", inline = TRUE)),
          uiOutput("ui_interactive_problem_cards"),
          uiOutput("ui_problem_drawer")
        ),

        # KOMPONEN 1: DYNAMIC KPI SUMMARY CARDS / METRICS
        uiOutput("ui_kpi_cards"),

        # VISUALISASI INTERAKTIF & KARTU TEMUAN
        fluidRow(
          column(
            7,
            box(
              title = textOutput("title_chart_coef"), status = "primary", width = NULL,
              radioButtons(
                "overview_chart_metric", NULL,
                choices = c(
                  "t-Statistic Strength (|t|)" = "tstat",
                  "Beta Coefficient (B)"       = "beta",
                  "Explanatory Weight (%)"     = "pct"
                ),
                selected = "tstat", inline = TRUE
              ),
              plotOutput("plot_koefisien", height = 310,
                         hover = hoverOpts("hover_coef", delay = 100),
                         click = clickOpts("click_coef")),
              uiOutput("ui_hover_coef_info")
            )
          ),
          column(
            5,
            box(
              title = textOutput("title_key_findings"), status = "info", width = NULL,
              uiOutput("ui_interactive_findings_cards")
            )
          )
        ),

        # KOMPONEN 4: INSIGHT % & DATA TABLE
        fluidRow(
          box(
            title = textOutput("title_insight_tbl"), status = "primary", width = 12,
            uiOutput("ui_insight_pct_pills"),
            if (has_dt) DT::dataTableOutput("tabel_insight_dt") else tableOutput("tabel_insight_basic")
          )
        )
      ),

      # ========================================================================
      # TAB 2: PANEL REGRESSION (REGRESI.CSV)
      # ========================================================================
      tabItem(
        tabName = "model",
        fluidRow(
          box(
            title = textOutput("title_reg_formula"), status = "primary", width = 12,
            div(
              class = "formula-card",
              span(style = "color: #7C3AED; font-weight:700;", "Devisa_it"), " = ",
              span(style = "color: #64748B;", "6.9803"), " + ",
              span(style = "color: #059669; font-weight:700;", "866.0876"), "*(Wisman_it) + ",
              span(style = "color: #7C3AED; font-weight:700;", "29.9538"), "*(WGI_it) - ",
              span(style = "color: #DC2626; font-weight:700;", "39.1656"), "*(Inflasi_it) + ",
              span(style = "color: #2563EB; font-weight:700;", "0.5768"), "*(FDI_it) + e_it"
            ),
            p(style = "color: #64748B; font-size: 13px; text-align: center; margin: 0;", textOutput("txt_reg_formula_sub"))
          )
        ),
        fluidRow(
          column(
            7,
            box(
              title = textOutput("title_reg_chart"), status = "primary", width = NULL,
              plotOutput("plot_regresi_tstat", height = 310,
                         hover = hoverOpts("hover_reg", delay = 100)),
              uiOutput("ui_hover_reg_info")
            )
          ),
          column(
            5,
            box(
              title = textOutput("title_reg_hypo"), status = "info", width = NULL,
              uiOutput("ui_interactive_hypo_cards")
            )
          )
        ),
        fluidRow(
          box(
            title = textOutput("title_reg_table"), status = "primary", width = 12,
            if (has_dt) DT::dataTableOutput("tabel_regresi_dt") else tableOutput("tabel_regresi_basic")
          )
        )
      ),

      # ========================================================================
      # TAB 3: DATA PANGSA PASAR SEKTOR PARIWISATA (ARTIKEL 6)
      # ========================================================================
      tabItem(
        tabName = "market_share",
        fluidRow(
          box(
            title = textOutput("title_ms_chart"), status = "primary", width = 12,
            radioButtons(
              "ms_viz_mode", NULL,
              choices = c(
                "ASEAN Market Share (%)"              = "asean_bar",
                "Disparity Quadrant (RSCA vs Share)"  = "quadrant",
                "Top 20 Indonesian Partners (Share)"  = "top20_bar"
              ),
              selected = "asean_bar", inline = TRUE
            ),
            uiOutput("ui_ms_insight_banner"),
            plotOutput("plot_pangsa_pasar_asean", height = 350,
                       hover = hoverOpts("hover_ms", delay = 100)),
            uiOutput("ui_hover_ms_info")
          )
        ),
        fluidRow(
          column(6, box(title = textOutput("title_ms_asean"), status = "primary", width = NULL,
                        if (has_dt) DT::dataTableOutput("tabel_ms_asean_dt") else tableOutput("tabel_ms_asean_basic"))),
          column(6, box(title = textOutput("title_ms_top20"), status = "info", width = NULL,
                        if (has_dt) DT::dataTableOutput("tabel_ms_top20_dt") else tableOutput("tabel_ms_top20_basic")))
        )
      ),

      # ========================================================================
      # TAB 4: VISUALISASI & ANALISIS EMPIRIS ARTIKEL 7, 8, 9, 10
      # ========================================================================
      tabItem(
        tabName = "empirical",
        fluidRow(
          box(
            title = textOutput("title_emp_select"), status = "primary", width = 12,
            radioButtons(
              "emp_choice", NULL,
              choices = c(
                "Artikel 7: Korelasi Makro & Uji White"               = "art7",
                "Artikel 8: OLS Indonesia, VIF & Asumsi Klasik"       = "art8",
                "Artikel 9: Tren 32 Kuartal (2017-2024) & Linearitas" = "art9",
                "Artikel 10: Fixed Effect ASEAN & Gap WGI"            = "art10"
              ),
              inline = TRUE
            )
          )
        ),

        # ARTIKEL 7
        conditionalPanel(
          condition = "input.emp_choice == 'art7'",
          fluidRow(
            column(6, box(title = "Artikel 7: Heatmap Korelasi Multikolinearitas (PDB, JP, INF, Kurs)", status = "primary", width = NULL,
                          plotOutput("plot_art7_heatmap", height = 300, hover = hoverOpts("hover_art7", delay = 100)),
                          uiOutput("ui_hover_art7_info"))),
            column(6, box(title = "Artikel 7: Diagnostik Uji Heteroskedastisitas White (p-Value > 0.05)", status = "info", width = NULL,
                          plotOutput("plot_art7_hetero", height = 300),
                          p(style = "color: #15803D; font-size: 12.5px; margin-top: 8px;",
                            "100% variabel memiliki Prob. > 0,05 (0,069 s.d. 0,535), membuktikan model bebas bias heteroskedastisitas.")))
          ),
          fluidRow(
            column(6, box(title = "Artikel 7: Matriks Korelasi", status = "primary", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art7_multi") else tableOutput("tabel_art7_multi_b"))),
            column(6, box(title = "Artikel 7: Tabel Uji Heteroskedastisitas", status = "info", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art7_het") else tableOutput("tabel_art7_het_b")))
          )
        ),

        # ARTIKEL 8
        conditionalPanel(
          condition = "input.emp_choice == 'art8'",
          fluidRow(
            column(6, box(title = "Artikel 8: Kekuatan t-Statistik OLS Indonesia (WISAS, Kurs, PMDN)", status = "primary", width = NULL,
                          plotOutput("plot_art8_tstat", height = 300, hover = hoverOpts("hover_art8", delay = 100)),
                          uiOutput("ui_hover_art8_info"))),
            column(6, box(title = "Artikel 8: Evaluasi Centered VIF (Batas Aman < 10)", status = "info", width = NULL,
                          plotOutput("plot_art8_vif", height = 300),
                          p(style = "color: #1E40AF; font-size: 12.5px; margin-top: 8px;",
                            "Seluruh VIF berada di bawah batas kritis 10 (WISAS 6,40; Kurs 3,32; PMDN 2,95), menandakan estimasi stabil.")))
          ),
          fluidRow(
            column(5, box(title = "Artikel 8: Hasil Regresi Linier Berganda", status = "primary", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art8_reg") else tableOutput("tabel_art8_reg_b"))),
            column(3, box(title = "Artikel 8: Tabel VIF", status = "info", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art8_vif") else tableOutput("tabel_art8_vif_b"))),
            column(4, box(title = "Artikel 8: Uji Asumsi Klasik (Tabel 1,3-6)", status = "primary", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art8_asumsi") else tableOutput("tabel_art8_asumsi_b")))
          )
        ),

        # ARTIKEL 9
        conditionalPanel(
          condition = "input.emp_choice == 'art9'",
          fluidRow(
            box(
              title = "Artikel 9: Visualisasi Dinamika 32 Kuartal Kunjungan Wisman (2017 Q1 – 2024 Q4)",
              status = "primary", width = 12,
              radioButtons(
                "art9_viz_mode", NULL,
                choices = c(
                  "32-Quarter Trajectory & COVID-19 Shock" = "series",
                  "Quarterly Seasonality Heatmap (Q1-Q4)"  = "season"
                ),
                selected = "series", inline = TRUE
              ),
              plotOutput("plot_tren_wisman_art9", height = 320, hover = hoverOpts("hover_art9", delay = 100)),
              uiOutput("ui_hover_art9_info")
            )
          ),
          fluidRow(
            column(5, box(title = "Artikel 9: Statistik Deskriptif (N=32 Kuartal)", status = "info", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art9_desc") else tableOutput("tabel_art9_desc_b"))),
            column(4, box(title = "Artikel 9: Data Kunjungan Kuartalan", status = "primary", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art9_tren") else tableOutput("tabel_art9_tren_b"))),
            column(3, box(title = "Artikel 9: Uji Linearitas Jalur", status = "info", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art9_lin") else tableOutput("tabel_art9_lin_b")))
          )
        ),

        # ARTIKEL 10
        conditionalPanel(
          condition = "input.emp_choice == 'art10'",
          fluidRow(
            column(6, box(title = "Artikel 10: Koefisien Fixed Effect Model ASEAN (alpha 5% & 10%)", status = "primary", width = NULL,
                          plotOutput("plot_art10_fe", height = 310, hover = hoverOpts("hover_art10", delay = 100)),
                          uiOutput("ui_hover_art10_info"))),
            column(6, box(title = "Artikel 10: Kesenjangan Tata Kelola WGI ASEAN (Min – Mean – Max)", status = "info", width = NULL,
                          plotOutput("plot_art10_wgi", height = 310),
                          p(style = "color: #5B21B6; font-size: 12.5px; margin-top: 8px;",
                            "Rentang skor WGI ASEAN sangat lebar (Korupsi -1,34 s.d. +2,17; Stabilitas -1,38 s.d. +1,62), memicu ketimpangan daya tarik FDI & devisa.")))
          ),
          fluidRow(
            column(6, box(title = "Artikel 10: Hasil Uji t Fixed Effect", status = "primary", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art10_fe") else tableOutput("tabel_art10_fe_b"))),
            column(6, box(title = "Artikel 10: Statistik Deskriptif Makro & WGI", status = "info", width = NULL,
                          if (has_dt) DT::dataTableOutput("tabel_art10_desc") else tableOutput("tabel_art10_desc_b")))
          )
        )
      ),

      # ========================================================================
      # TAB 5: KALKULATOR PROYEKSI
      # ========================================================================
      tabItem(
        tabName = "calculator",
        fluidRow(
          column(
            4,
            box(
              title = textOutput("title_calc_input"), status = "primary", width = NULL,
              sliderInput("in_wisman", "Tourist Arrivals / Wisman (M):", min = 1, max = 25, value = 12, step = 0.5),
              sliderInput("in_wgi", "Institutional Quality / WGI (0–100):", min = 30, max = 95, value = 65, step = 1),
              sliderInput("in_inflasi", "Inflation Rate / Inflasi (%):", min = 0, max = 15, value = 3.5, step = 0.1),
              sliderInput("in_fdi", "FDI Inflow / Investasi (M USD):", min = 100, max = 5000, value = 1200, step = 100),
              hr(style = "border-color: #E2E8F0;"),
              actionButton("btn_reset", "Reset Default", icon = icon("rotate"), class = "btn-default btn-block")
            )
          ),
          column(
            8,
            div(class = "small-box pastel-vb-green", style = "margin-bottom: 18px;",
                div(class = "inner", h3(textOutput("box_calc_val")), p(textOutput("box_calc_sub")))),
            box(title = textOutput("title_calc_decomp"), status = "info", width = NULL,
                plotOutput("plot_kontribusi_calc", height = 310))
          )
        )
      ),

      # ========================================================================
      # TAB 6: PELUANG BISNIS INTERAKTIF & MATRIKS 10 ARTIKEL
      # ========================================================================
      tabItem(
        tabName = "business",
        fluidRow(
          box(
            title = textOutput("title_biz_header"), status = "primary", width = 12,
            p(style = "color: #64748B; font-size: 13.5px; margin-bottom: 14px;", textOutput("txt_biz_sub")),
            uiOutput("ui_interactive_biz_cards"),
            uiOutput("ui_biz_drawer")
          )
        ),
        fluidRow(
          box(
            title = textOutput("title_biz_table"), status = "info", width = 12,
            if (has_dt) DT::dataTableOutput("tabel_10_artikel_dt") else tableOutput("tabel_10_artikel_basic"),
            uiOutput("ui_selected_article_card")
          )
        )
      ),

      # ========================================================================
      # TAB 7: TEAM & METHODOLOGY
      # ========================================================================
      tabItem(
        tabName = "about",
        fluidRow(
          column(
            6,
            box(
              title = textOutput("title_about_team"), status = "primary", width = NULL,
              div(
                style = "display: flex; align-items: center; margin-bottom: 18px;",
                div(style = "width: 54px; height: 54px; border-radius: 14px; background: #EDE9FE; border: 1px solid #DDD6FE; color: #7C3AED; display: flex; align-items: center; justify-content: center; font-size: 24px; font-weight: 800; margin-right: 16px;", "9"),
                div(h4(style = "margin: 0; font-weight: 800; color: #1E293B;", "Kelompok 9"),
                    p(style = "margin: 3px 0 0 0; color: #64748B; font-size: 13.5px;", "Pemrograman Data Science (PDS)"))
              ),
              tags$ul(
                style = "line-height: 2; font-size: 13.5px; color: #334155; padding-left: 18px;",
                tags$li(strong("Peneliti / Pengembang: "), "Andi Sitti Mandiara & Tim"),
                tags$li(strong("Topik Permasalahan: "), "Kesenjangan Global dalam Penerimaan Pariwisata dan Faktor-Faktor Penentunya"),
                tags$li(strong("Komponen Dashboard: "), "KPI Summary Cards, Dynamic Sidebar Filters, Interactive Cards, Insight % Data Table")
              )
            )
          ),
          column(
            6,
            box(
              title = textOutput("title_about_scope"), status = "info", width = NULL,
              tags$ul(
                style = "line-height: 2; font-size: 13.5px; color: #334155; padding-left: 18px;",
                tags$li(strong("Model Utama: "), "Regresi Data Panel 6 Negara Asia (2010–2024, N = 90)"),
                tags$li(strong("Dataset Terintegrasi: "), "Regresi.csv, Pangsa Pasar (Art. 6), Artikel 7, Artikel 8, Artikel 9, Artikel 10, 10 Artikel.csv"),
                tags$li(strong("Sumber Primer: "), "World Bank (WDI), UN Tourism (UNWTO), WGI, BPS, Bank Indonesia, OJK")
              )
            )
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------------------------
# 6. SERVER LOGIC & MODUL INTERAKTIF
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  # Helper bahasa dinamis
  curr_lang <- reactive({
    if (is.null(input$lang) || input$lang == "") "en" else input$lang
  })
  t <- function(key) dict[[curr_lang()]][[key]]

  # Reset filter sidebar
  observeEvent(input$btn_reset_filters, {
    updateSelectInput(session, "filter_dim", selected = "all")
    updateSelectInput(session, "filter_alpha", selected = "all")
    updateSelectInput(session, "filter_tier", selected = "all")
  })

  # State kartu interaktif yang sedang diklik
  active_prob <- reactiveVal("volume")
  observeEvent(input$card_prob_volume, { active_prob("volume") })
  observeEvent(input$card_prob_wgi,    { active_prob("wgi") })
  observeEvent(input$card_prob_macro,  { active_prob("macro") })
  observeEvent(input$card_prob_fdi,    { active_prob("fdi") })

  # Sinkronkan filter dimensi sidebar dengan kartu aktif bila user memilih dimensi tertentu
  observeEvent(input$filter_dim, {
    if (input$filter_dim != "all") active_prob(input$filter_dim)
  })

  active_biz <- reactiveVal("fintech")
  observeEvent(input$card_biz_1, { active_biz("fintech") })
  observeEvent(input$card_biz_2, { active_biz("saas") })
  observeEvent(input$card_biz_3, { active_biz("risk") })
  observeEvent(input$card_biz_4, { active_biz("fdi") })

  # ----------------------------------------------------------------------------
  # A. TEKS LABEL UI DWIBAHASA
  # ----------------------------------------------------------------------------
  output$txt_header_title    <- renderText({ t("app_brand") })
  output$txt_lang_label      <- renderText({ t("lang_label") })
  output$txt_filter_header   <- renderText({ t("filter_header") })
  output$txt_filter_dim_lbl  <- renderText({ t("filter_dim_lbl") })
  output$txt_filter_alpha_lbl <- renderText({ t("filter_alpha_lbl") })
  output$txt_filter_tier_lbl <- renderText({ t("filter_tier_lbl") })
  output$txt_filter_reset    <- renderText({ t("filter_reset") })

  output$menu_overview_txt   <- renderText({ t("tab_overview") })
  output$menu_model_txt      <- renderText({ t("tab_model") })
  output$menu_ms_txt         <- renderText({ t("tab_market_share") })
  output$menu_emp_txt        <- renderText({ t("tab_empirical") })
  output$menu_calculator_txt <- renderText({ t("tab_calculator") })
  output$menu_business_txt   <- renderText({ t("tab_business") })
  output$menu_about_txt      <- renderText({ t("tab_about") })

  output$txt_problem_title   <- renderText({ t("problem_title") })
  output$txt_problem_sub     <- renderText({ t("problem_sub") })
  output$title_chart_coef    <- renderText({ t("chart_coef_title") })
  output$title_key_findings  <- renderText({ t("key_findings_title") })
  output$title_insight_tbl   <- renderText({ t("insight_tbl_title") })

  output$title_reg_formula   <- renderText({ t("reg_formula_title") })
  output$txt_reg_formula_sub <- renderText({ t("reg_formula_sub") })
  output$title_reg_chart     <- renderText({ t("reg_chart_title") })
  output$title_reg_table     <- renderText({ t("reg_table_title") })
  output$title_reg_hypo      <- renderText({ t("reg_hypo_title") })

  output$title_ms_chart      <- renderText({ t("ms_title_chart") })
  output$title_ms_asean      <- renderText({ t("ms_title_asean") })
  output$title_ms_top20      <- renderText({ t("ms_title_top20") })
  output$title_emp_select    <- renderText({ t("emp_select_lbl") })

  output$title_calc_input    <- renderText({ t("calc_input_title") })
  output$title_calc_decomp   <- renderText({ t("calc_decomp_title") })
  output$title_biz_header    <- renderText({ t("biz_header") })
  output$txt_biz_sub         <- renderText({ t("biz_sub") })
  output$title_biz_table     <- renderText({ t("biz_table_title") })
  output$title_about_team    <- renderText({ t("about_team_title") })
  output$title_about_scope   <- renderText({ t("about_scope_title") })

  # ----------------------------------------------------------------------------
  # B. DATASET TERFILTER REAKTIF (MENGIKUTI SIDEBAR DYNAMIC FILTERS)
  # ----------------------------------------------------------------------------
  reg_factors_df <- reactive({
    df <- data.frame(
      dim      = c("volume", "wgi", "macro", "fdi"),
      label_en = c("Tourist Arrivals (M)", "Governance / WGI", "Inflation Rate (%)", "Direct Invest (FDI)"),
      label_id = c("Kunjungan Wisman (Juta)", "Tata Kelola (WGI)", "Laju Inflasi (%)", "Investasi Asing (FDI)"),
      beta     = c(866.0876, 29.9538, -39.1656, 0.5768),
      se       = c(14.0677, 1.0063, 13.0283, 0.1652),
      tstat    = c(61.566, 29.767, -3.006, 3.492),
      pval     = c(0.00001, 0.00001, 0.0035, 0.0008),
      stringsAsFactors = FALSE
    )
    df$abs_t <- abs(df$tstat)
    df$pct_weight <- round((df$abs_t / sum(df$abs_t)) * 100, 1)

    if (input$filter_dim != "all") {
      df <- df[df$dim == input$filter_dim, , drop = FALSE]
    }
    if (input$filter_alpha == "p05") {
      df <- df[df$pval < 0.05, , drop = FALSE]
    } else if (input$filter_alpha == "p10") {
      df <- df[df$pval < 0.10, , drop = FALSE]
    }
    df
  })

  filtered_asean_df <- reactive({
    df <- db$market$asean
    if (is.null(df)) return(NULL)
    if (input$filter_tier != "all") {
      df <- df[df$Tier == input$filter_tier, , drop = FALSE]
    }
    df
  })

  filtered_articles_df <- reactive({
    df <- db$articles
    if (is.null(df)) return(NULL)
    if (input$filter_dim != "all") {
      df <- df[df$Dimensi == input$filter_dim, , drop = FALSE]
    }
    df
  })

  # ----------------------------------------------------------------------------
  # C. KOMPONEN 1: DYNAMIC KPI SUMMARY CARDS / METRICS
  # ----------------------------------------------------------------------------
  output$ui_kpi_cards <- renderUI({
    rf <- reg_factors_df()
    af <- filtered_asean_df()
    ar <- filtered_articles_df()

    sig_pct <- if (nrow(rf) > 0) paste0(round(mean(rf$pval < 0.05) * 100, 1), "%") else "0%"
    weight_sum <- if (nrow(rf) > 0) paste0(round(sum(rf$pct_weight), 1), "%") else "0%"

    asean_share_pct <- if (!is.null(af) && nrow(af) > 0) {
      paste0(round(sum(af$`Porsi Regional (%)`, na.rm = TRUE), 1), "%")
    } else "0%"
    asean_count <- if (!is.null(af)) nrow(af) else 0

    art_count <- if (!is.null(ar)) nrow(ar) else 0
    art_pct   <- if (!is.null(db$articles) && nrow(db$articles) > 0) {
      paste0(round((art_count / nrow(db$articles)) * 100, 0), "%")
    } else "100%"

    is_en <- curr_lang() == "en"
    fluidRow(
      div(class = "col-sm-3",
          div(class = "small-box pastel-vb-purple",
              div(class = "inner",
                  h3("99.98%"),
                  p(t("kpi_r2_lbl")),
                  div(class = "kpi-subnote", if (is_en) "F = 112.000 | N = 90 Panel" else "F = 112.000 | Panel N = 90")))),
      div(class = "col-sm-3",
          div(class = "small-box pastel-vb-green",
              div(class = "inner",
                  h3(sig_pct),
                  p(t("kpi_sig_lbl")),
                  div(class = "kpi-subnote", paste0(nrow(rf), "/4 ", if (is_en) "Determinants | Weight: " else "Faktor | Bobot: ", weight_sum))))),
      div(class = "col-sm-3",
          div(class = "small-box pastel-vb-peach",
              div(class = "inner",
                  h3(asean_share_pct),
                  p(t("kpi_gap_lbl")),
                  div(class = "kpi-subnote", paste0(asean_count, "/10 ", if (is_en) "ASEAN Nations (Art. 6)" else "Negara ASEAN (Art. 6)"))))),
      div(class = "col-sm-3",
          div(class = "small-box pastel-vb-blue",
              div(class = "inner",
                  h3(paste0(art_count, " (", art_pct, ")")),
                  p(t("kpi_art_lbl")),
                  div(class = "kpi-subnote", if (is_en) "Top Beta: +$866.09M / 1M Tourists" else "Beta Terkuat: +$866,09 Jt / 1 Jt Wisman"))))
    )
  })

  # ----------------------------------------------------------------------------
  # D. KOMPONEN 3: INTERACTIVE CARDS (PROBLEM CARDS, FINDINGS, HYPO, BUSINESS)
  # ----------------------------------------------------------------------------
  output$ui_interactive_problem_cards <- renderUI({
    sel <- active_prob()
    cards <- list(
      list(id = "card_prob_volume", key = "volume", tag = "DIMENSI 1 • 62.9%", pct = 62.9, col = "#DC2626", title = t("prob_1_title"), desc = t("prob_1_desc")),
      list(id = "card_prob_wgi",    key = "wgi",    tag = "DIMENSI 2 • 30.4%", pct = 30.4, col = "#7C3AED", title = t("prob_2_title"), desc = t("prob_2_desc")),
      list(id = "card_prob_macro",  key = "macro",  tag = "DIMENSI 3 • 3.1%",  pct = 3.1,  col = "#D97706", title = t("prob_3_title"), desc = t("prob_3_desc")),
      list(id = "card_prob_fdi",    key = "fdi",    tag = "DIMENSI 4 • 3.6%",  pct = 3.6,  col = "#059669", title = t("prob_4_title"), desc = t("prob_4_desc"))
    )
    fluidRow(
      lapply(cards, function(c) {
        cls <- if (sel == c$key) "interactive-card interactive-card-active" else "interactive-card"
        column(
          3,
          actionLink(
            inputId = c$id,
            class = cls,
            label = tagList(
              span(style = paste0("font-size: 11px; font-weight: 800; color: ", c$col, "; text-transform: uppercase;"), c$tag),
              h5(style = "font-weight: 700; margin: 5px 0 6px 0; color: #1E293B;", c$title),
              p(style = "font-size: 12px; color: #475569; margin: 0; line-height: 1.45;", c$desc),
              div(class = "mini-pct-track", div(class = "mini-pct-fill", style = paste0("width:", max(c$pct, 8), "%; background:", c$col, ";")))
            )
          )
        )
      })
    )
  })

  output$ui_problem_drawer <- renderUI({
    sel <- active_prob()
    is_en <- curr_lang() == "en"
    info <- switch(
      sel,
      "volume" = list(
        title = if (is_en) "Active Drill-Down: Volume vs. Yield Disparity (62.9% Explanatory Weight)" else "Detail Interaktif: Kesenjangan Volume vs Yield (Bobot 62,9%)",
        body  = if (is_en) "Panel Regression confirms Beta = +866.09 (t = 61.57, p < 0.0001). In Article 6, Thailand (2.012%) and Singapore (1.086%) capture 51.4% of ASEAN market share, while Indonesia holds 12.3% (0.745%). Article 9 shows Q2 2020 COVID arrivals collapsed -88.1% before recovering to 89.5% of pre-pandemic peaks in 2024."
                else "Regresi Panel membuktikan Beta = +866,09 (t = 61,57, p < 0,0001). Pada Artikel 6, Thailand (2,012%) dan Singapura (1,086%) menguasai 51,4% porsi pasar ASEAN, sedangkan Indonesia 12,3% (0,745%). Artikel 9 mencatat anjloknya kunjungan Q2 2020 sebesar -88,1% lalu pulih 89,5% di 2024.",
        art   = "Artikel 2, 6, 7, 8, 9"
      ),
      "wgi" = list(
        title = if (is_en) "Active Drill-Down: Institutional Governance Divide (30.4% Explanatory Weight)" else "Detail Interaktif: Kesenjangan Tata Kelola WGI (Bobot 30,4%)",
        body  = if (is_en) "Panel Regression confirms WGI Beta = +29.95 (t = 29.77, p < 0.0001). Article 10 reveals stark ASEAN governance dispersion: Control of Corruption ranges from -1.34 to +2.17 and Political Stability from -1.38 to +1.62, directly steering high-spending tourists toward safer destinations."
                else "Regresi Panel membuktikan WGI Beta = +29,95 (t = 29,77, p < 0,0001). Artikel 10 menunjukkan jurang tata kelola ASEAN sangat lebar: Control of Corruption (-1,34 s.d. +2,17) dan Political Stability (-1,38 s.d. +1,62) mengarahkan belanja turis ke negara yang lebih stabil.",
        art   = "Artikel 3, 4, 10"
      ),
      "macro" = list(
        title = if (is_en) "Active Drill-Down: Inflation & Exchange Rate Erosion (3.1% Explanatory Weight)" else "Detail Interaktif: Erosi Inflasi & Volatilitas Kurs (Bobot 3,1%)",
        body  = if (is_en) "Panel Regression confirms Inflation Beta = -39.17 (t = -3.01, p = 0.0035). Article 10 similarly shows ASEAN inflation negatively affects income (p = 0.0926), while Article 7 & 8 confirm exchange rate stability supports tourist purchasing power (Kurs t = 5.24 in Art. 8)."
                else "Regresi Panel membuktikan Inflasi Beta = -39,17 (t = -3,01, p = 0,0035). Artikel 10 juga mengonfirmasi efek negatif inflasi di ASEAN (p = 0,0926), sementara Artikel 7 & 8 menegaskan peran stabilitas nilai tukar terhadap daya beli wisman (t = 5,24 di Art. 8).",
        art   = "Artikel 1, 5, 7, 8, 10"
      ),
      "fdi" = list(
        title = if (is_en) "Active Drill-Down: FDI & Domestic Capital Asymmetry (3.6% Explanatory Weight)" else "Detail Interaktif: Asimetri Investasi Modal FDI & PMDN (Bobot 3,6%)",
        body  = if (is_en) "Panel Regression confirms FDI Beta = +0.58 (t = 3.49, p = 0.0008). Article 10 verifies Log(FDI) drives ASEAN growth (p = 0.0116) alongside huge regional FDI gaps, while Article 8 proves domestic investment (PMDN, t = 4.14, p = 0.0003) accelerates Indonesian tourism receipts."
                else "Regresi Panel membuktikan FDI Beta = +0,58 (t = 3,49, p = 0,0008). Artikel 10 membuktikan Log(FDI) signifikan mendorong ekonomi ASEAN (p = 0,0116), sedangkan Artikel 8 membuktikan PMDN (t = 4,14, p = 0,0003) mendongkrak devisa pariwisata Indonesia.",
        art   = "Artikel 5, 8, 10"
      )
    )
    div(
      class = "card-drawer",
      div(style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 4px;",
          strong(style = "color: #6D28D9;", icon("circle-check"), " ", info$title),
          span(class = "biz-badge-pastel", style = "background: #EDE9FE; color: #5B21B6; margin: 0;", info$art)),
      p(style = "margin: 0;", info$body)
    )
  })

  output$ui_interactive_findings_cards <- renderUI({
    rf <- reg_factors_df()
    is_en <- curr_lang() == "en"
    if (nrow(rf) == 0) {
      return(p(style = "color:#64748B;", if (is_en) "No factors match the active filter." else "Tidak ada faktor yang sesuai filter aktif."))
    }
    colors_map <- list(
      volume = c("#86EFAC", "#F0FDF4", "#166534"),
      wgi    = c("#C4B5FD", "#F5F3FF", "#5B21B6"),
      macro  = c("#FCA5A5", "#FEF2F2", "#991B1B"),
      fdi    = c("#93C5FD", "#EFF6FF", "#1E40AF")
    )
    btn_map <- c(volume = "card_prob_volume", wgi = "card_prob_wgi", macro = "card_prob_macro", fdi = "card_prob_fdi")

    tagList(
      lapply(seq_len(nrow(rf)), function(i) {
        r <- rf[i, ]
        pal <- colors_map[[r$dim]]
        lbl <- if (is_en) r$label_en else r$label_id
        is_sel <- active_prob() == r$dim
        actionLink(
          inputId = paste0("find_", r$dim),
          onclick = sprintf("Shiny.setInputValue('%s', Math.random())", btn_map[[r$dim]]),
          style = "display: block; text-decoration: none;",
          div(
            class = "highlight-item",
            style = paste0(
              "border-left-color: ", pal[1], "; background: ", pal[2], ";",
              if (is_sel) " outline: 2px solid #7C3AED;" else ""
            ),
            div(style = "display:flex; justify-content:space-between; align-items:center;",
                strong(style = paste0("color:", pal[3], "; font-size:13px;"), lbl),
                span(style = paste0("font-size:11px; font-weight:800; color:", pal[3], ";"), paste0(r$pct_weight, "% weight"))),
            p(style = paste0("margin: 3px 0 0 0; font-size: 12px; color:", pal[3], ";"),
              sprintf("Beta = %s | t = %s | p = %s", format(round(r$beta, 2), nsmall = 2), round(r$tstat, 2), ifelse(r$pval < 0.0001, "< 0.0001", r$pval)))
          )
        )
      })
    )
  })

  # ----------------------------------------------------------------------------
  # E. VISUALISASI 1: REGRESI PANEL INTERAKTIF (TAB 1 & TAB 2)
  # ----------------------------------------------------------------------------
  output$plot_koefisien <- renderPlot({
    rf <- reg_factors_df()
    validate(need(nrow(rf) > 0, "No variables match current sidebar filters."))
    is_en <- curr_lang() == "en"
    names_vec <- if (is_en) rf$label_en else rf$label_id

    metric <- input$overview_chart_metric
    vals <- switch(metric, "tstat" = rf$tstat, "beta" = rf$beta, "pct" = rf$pct_weight)
    xlab_txt <- switch(
      metric,
      "tstat" = if (is_en) "t-Statistic (Dashed Line: Critical |t| = 1.99)" else "Nilai t-Statistik (Garis Putus: Batas Kritis |t| = 1,99)",
      "beta"  = if (is_en) "Regression Coefficient (Beta)" else "Koefisien Regresi (Beta)",
      "pct"   = if (is_en) "Share of Total Explanatory Strength (%)" else "Porsi Kekuatan Penjelas (%)"
    )

    cols <- ifelse(vals >= 0, "#86EFAC", "#FCA5A5")
    bords <- ifelse(vals >= 0, "#22C55E", "#EF4444")
    rng <- range(c(0, vals))
    pad <- max(abs(rng)) * 0.22 + 2

    par(mar = c(4.5, 11.5, 1.5, 2.5), family = "sans", bg = "#FFFFFF")
    bp <- barplot(vals, names.arg = names_vec, horiz = TRUE, las = 1,
                  col = cols, border = bords, xlim = c(min(0, rng[1] - pad), max(0, rng[2] + pad)),
                  xlab = xlab_txt, cex.names = 0.95, col.lab = "#475569", col.axis = "#475569")
    grid(nx = NULL, ny = NA, col = "#F1F5F9", lty = 1)
    barplot(vals, horiz = TRUE, las = 1, col = cols, border = bords, add = TRUE, names.arg = FALSE)
    abline(v = 0, col = "#94A3B8", lwd = 1.2)
    if (metric == "tstat") abline(v = c(-1.99, 1.99), col = "#7C3AED", lty = 2, lwd = 1.3)
    lbls <- if (metric == "pct") paste0(round(vals, 1), "%") else round(vals, 2)
    text(x = vals + ifelse(vals >= 0, pad * 0.35, -pad * 0.35), y = bp, labels = lbls,
         font = 2, cex = 0.9, col = ifelse(vals >= 0, "#15803D", "#B91C1C"))
  }, res = 110)

  output$ui_hover_coef_info <- renderUI({
    rf <- reg_factors_df()
    if (nrow(rf) == 0) return(NULL)
    is_en <- curr_lang() == "en"
    hv <- input$hover_coef
    idx <- if (!is.null(hv) && !is.null(hv$y)) round((hv$y - 0.1) / 1.2 + 0.5) else NA
    if (!is.na(idx) && idx >= 1 && idx <= nrow(rf)) {
      r <- rf[idx, ]
      lbl <- if (is_en) r$label_en else r$label_id
      div(class = "hover-readout",
          strong(lbl), " — ",
          sprintf("Beta: %s | Std.Err: %s | t-Stat: %s | p-Value: %s | Share: %s%%",
                  round(r$beta, 4), round(r$se, 4), round(r$tstat, 3),
                  ifelse(r$pval < 0.0001, "< 0.0001", r$pval), r$pct_weight))
    } else {
      div(class = "hover-readout",
          icon("mouse-pointer"), " ",
          if (is_en) "Hover over any bar above to inspect exact Beta, Standard Error, t-Statistic, p-Value, and % Share."
          else "Arahkan kursor ke batang grafik untuk melihat Beta, Std. Error, t-Statistik, p-Value, dan Porsi % secara langsung.")
    }
  })

  # Plot Tab 2 (Regresi.csv)
  output$plot_regresi_tstat <- renderPlot({
    rf <- reg_factors_df()
    validate(need(nrow(rf) > 0, "No variables match active sidebar filter."))
    is_en <- curr_lang() == "en"
    names_vec <- if (is_en) rf$label_en else rf$label_id
    vals <- rf$abs_t
    cols <- c("volume" = "#C4B5FD", "wgi" = "#86EFAC", "macro" = "#FCA5A5", "fdi" = "#93C5FD")[rf$dim]
    par(mar = c(4.5, 11.5, 1.5, 3), family = "sans", bg = "#FFFFFF")
    bp <- barplot(vals, names.arg = names_vec, horiz = TRUE, las = 1, col = cols, border = "#64748B",
                  xlim = c(0, max(vals) * 1.25),
                  xlab = if (is_en) "Absolute |t-Statistic| (Critical Threshold = 1.99)" else "Nilai Mutlak |t-Statistik| (Ambang Kritis = 1,99)",
                  cex.names = 0.92, col.lab = "#475569")
    grid(nx = NULL, ny = NA, col = "#F1F5F9", lty = 1)
    barplot(vals, horiz = TRUE, las = 1, col = cols, border = "#64748B", add = TRUE, names.arg = FALSE)
    abline(v = 1.99, col = "#DC2626", lty = 2, lwd = 1.5)
    text(x = vals + max(vals) * 0.03, y = bp, pos = 4,
         labels = paste0("|t|=", round(vals, 2), " (", rf$pct_weight, "%)"),
         font = 2, cex = 0.85, col = "#1E293B")
  }, res = 110)

  output$ui_hover_reg_info <- renderUI({
    rf <- reg_factors_df()
    if (nrow(rf) == 0) return(NULL)
    is_en <- curr_lang() == "en"
    hv <- input$hover_reg
    idx <- if (!is.null(hv) && !is.null(hv$y)) round((hv$y - 0.1) / 1.2 + 0.5) else NA
    if (!is.na(idx) && idx >= 1 && idx <= nrow(rf)) {
      r <- rf[idx, ]
      div(class = "hover-readout",
          strong(if (is_en) r$label_en else r$label_id),
          sprintf(" | Beta = %s | SE = %s | p = %s | Share = %s%%",
                  r$beta, r$se, ifelse(r$pval < 0.0001, "<0.0001", r$pval), r$pct_weight))
    } else {
      div(class = "hover-readout", icon("info-circle"), " ",
          if (is_en) "All bars exceed critical |t| = 1.99 (red dashed line), proving statistical significance."
          else "Seluruh batang melampaui garis kritis |t| = 1,99 (putus-putus merah), membuktikan signifikansi statistik.")
    }
  })

  output$ui_interactive_hypo_cards <- renderUI({
    rf <- reg_factors_df()
    is_en <- curr_lang() == "en"
    hypos <- list(
      list(dim = "volume", code = "H1", bg = "#F0FDF4", bd = "#16A34A", tx = "#166534",
           txt = if (is_en) "H1 (Arrivals -> Receipts): ACCEPTED (Beta +866.09, p < 0.0001)" else "H1 (Wisman -> Devisa): DITERIMA (Beta +866,09, p < 0,0001)"),
      list(dim = "wgi", code = "H2", bg = "#F5F3FF", bd = "#7C3AED", tx = "#5B21B6",
           txt = if (is_en) "H2 (WGI Governance -> Receipts): ACCEPTED (Beta +29.95, p < 0.0001)" else "H2 (Tata Kelola WGI -> Devisa): DITERIMA (Beta +29,95, p < 0,0001)"),
      list(dim = "macro", code = "H3", bg = "#FEF2F2", bd = "#DC2626", tx = "#991B1B",
           txt = if (is_en) "H3 (Inflation -> Receipts): ACCEPTED (Beta -39.17, p = 0.0035)" else "H3 (Inflasi -> Devisa): DITERIMA (Beta -39,17, p = 0,0035)"),
      list(dim = "fdi", code = "H4", bg = "#EFF6FF", bd = "#2563EB", tx = "#1E40AF",
           txt = if (is_en) "H4 (FDI Inflow -> Receipts): ACCEPTED (Beta +0.58, p = 0.0008)" else "H4 (Investasi FDI -> Devisa): DITERIMA (Beta +0,58, p = 0,0008)")
    )
    active_dims <- rf$dim
    tagList(
      lapply(hypos, function(h) {
        opacity <- if (h$dim %in% active_dims) "1" else "0.4"
        div(style = paste0("padding: 11px 13px; background:", h$bg, "; border-radius: 9px; border-left: 4px solid ", h$bd, "; color:", h$tx, "; margin-bottom: 10px; font-size: 13px; opacity:", opacity, ";"),
            strong(h$code, ": "), sub("^H[0-9]+ ", "", h$txt))
      }),
      div(style = "padding: 10px 13px; background: #F8FAFC; border-radius: 9px; border-left: 4px solid #94A3B8; color: #475569; font-size: 12.5px;",
          if (is_en) "Intercept B0 = 6.9803 (p = 0.9502, Not Significant): Baseline receipts without tourism approach zero."
          else "Konstanta B0 = 6,9803 (p = 0,9502, Tidak Signifikan): Tanpa aktivitas wisata, devisa mendekati nol.")
    )
  })

  # ----------------------------------------------------------------------------
  # F. KOMPONEN 4: INSIGHT % & DATA TABLE (TAB 1)
  # ----------------------------------------------------------------------------
  insight_master_df <- reactive({
    is_en <- curr_lang() == "en"
    df <- data.frame(
      Dataset = c(
        "Regresi.csv", "Regresi.csv", "Regresi.csv", "Regresi.csv",
        "Pangsa Pasar (Art. 6)", "Pangsa Pasar (Art. 6)",
        "Artikel 7.csv", "Artikel 8.csv", "Artikel 9.csv", "Artikel 10.csv"
      ),
      Dimensi = c("volume", "wgi", "macro", "fdi", "volume", "volume", "macro", "fdi", "volume", "wgi"),
      Indikator = if (is_en) c(
        "Tourist Arrivals (Beta1)", "Institutional Quality WGI (Beta2)",
        "Annual Inflation (Beta3)", "Foreign Direct Investment (Beta4)",
        "Top-2 ASEAN Leaders (Thailand + Singapore)", "Indonesia ASEAN Position",
        "GDP-Arrivals Link & White Test", "Domestic Investment PMDN (OLS)",
        "COVID-19 Shock & 2024 Recovery", "ASEAN WGI Governance Dispersion"
      ) else c(
        "Kunjungan Wisman (Beta1)", "Kualitas Institusi WGI (Beta2)",
        "Laju Inflasi Tahunan (Beta3)", "Investasi Asing FDI (Beta4)",
        "Dominasi Top-2 ASEAN (Thailand + Singapura)", "Posisi Pangsa Pasar Indonesia",
        "Korelasi PDB-Wisman & Uji White", "Investasi Domestik PMDN (OLS)",
        "Guncangan COVID-19 & Pemulihan 2024", "Dispersi Tata Kelola WGI ASEAN"
      ),
      Nilai_Metrik = c(
        "+866.09 / 1M", "+29.95 / pt", "-39.17 / %", "+0.58 / M$",
        "3.098% Market", "0.745% Market", "r = 0.809", "t = 4.145", "35 -> 392", "-1.34 to +2.17"
      ),
      `Insight (%)` = c(
        "62.9% explanatory weight", "30.4% explanatory weight",
        "3.1% negative drag", "3.6% infrastructure weight",
        "51.4% of ASEAN total", "12.3% of ASEAN total",
        "100% pass White (p>0.05)", "VIF 2.95 (29.5% safe limit)",
        "-88.1% drop / 89.5% rebound", "3.51-pt WGI governance gap"
      ),
      p_num = c(0.00001, 0.00001, 0.0035, 0.0008, 0.0001, 0.0001, 0.1947, 0.0003, 0.002, 0.0603),
      Status = c(
        "Sig. *** (p<0.0001)", "Sig. *** (p<0.0001)", "Sig. ** (p=0.0035)", "Sig. *** (p=0.0008)",
        "High Concentration", "Growth Challenger", "Homoskedastic", "Sig. *** (p=0.0003)",
        "Linear Path (p=0.002)", "Sig. * (p=0.060-0.012)"
      ),
      stringsAsFactors = FALSE, check.names = FALSE
    )

    if (input$filter_dim != "all") {
      df <- df[df$Dimensi == input$filter_dim, , drop = FALSE]
    }
    if (input$filter_alpha == "p05") {
      df <- df[df$p_num < 0.05, , drop = FALSE]
    } else if (input$filter_alpha == "p10") {
      df <- df[df$p_num < 0.10, , drop = FALSE]
    }
    df[, setdiff(names(df), c("Dimensi", "p_num")), drop = FALSE]
  })

  output$ui_insight_pct_pills <- renderUI({
    is_en <- curr_lang() == "en"
    div(
      class = "insight-pill-row",
      span(class = "insight-pill", style = "background:#DCFCE7; color:#14532D;",
           if (is_en) "Model R²: 99.98%" else "R² Model: 99,98%"),
      span(class = "insight-pill", style = "background:#F3E8FF; color:#581C87;",
           if (is_en) "Arrivals + WGI Weight: 93.3%" else "Bobot Wisman + WGI: 93,3%"),
      span(class = "insight-pill", style = "background:#FFEDD5; color:#7C2D12;",
           if (is_en) "Top-2 ASEAN Concentration: 51.4%" else "Konsentrasi Top-2 ASEAN: 51,4%"),
      span(class = "insight-pill", style = "background:#E0F2FE; color:#0C4A6E;",
           if (is_en) "2024 Post-COVID Recovery: 89.5%" else "Pemulihan Pasca-COVID 2024: 89,5%")
    )
  })

  if (has_dt) {
    output$tabel_insight_dt <- DT::renderDataTable({ render_clean_dt(insight_master_df(), page_len = 10, dom_opt = "tip") })
  } else {
    output$tabel_insight_basic <- renderTable({ insight_master_df() }, striped = TRUE)
  }

  # ----------------------------------------------------------------------------
  # G. VISUALISASI 2: PANGSA PASAR SEKTOR PARIWISATA - ARTIKEL 6 (TAB 3)
  # ----------------------------------------------------------------------------
  output$ui_ms_insight_banner <- renderUI({
    af <- filtered_asean_df()
    is_en <- curr_lang() == "en"
    if (is.null(af) || nrow(af) == 0) return(NULL)
    share_sum <- round(sum(af$`Porsi Regional (%)`, na.rm = TRUE), 1)
    top_row <- af[which.max(af$Share_num), ]
    bot_row <- af[which.min(af$Share_num), ]
    div(
      class = "hover-readout", style = "margin-bottom: 14px; border-left-color: #6366F1;",
      strong(if (is_en) "ASEAN Disparity Snapshot: " else "Ringkasan Disparitas ASEAN: "),
      sprintf(
        if (is_en) "%d filtered countries represent %s%% of total ASEAN market share. Highest: %s (%s%%), Lowest: %s (%s%%)."
        else "%d negara terfilter menyumbang %s%% porsi pangsa pasar ASEAN. Tertinggi: %s (%s%%), Terendah: %s (%s%%).",
        nrow(af), share_sum, top_row$Negara, top_row$Share_num, bot_row$Negara, bot_row$Share_num
      )
    )
  })

  output$plot_pangsa_pasar_asean <- renderPlot({
    mode <- input$ms_viz_mode
    is_en <- curr_lang() == "en"

    if (mode == "asean_bar") {
      df_a <- filtered_asean_df()
      validate(need(!is.null(df_a) && nrow(df_a) > 0, "No ASEAN market share data available."))
      ord <- order(df_a$Share_num, decreasing = FALSE)
      df_a <- df_a[ord, ]
      bar_cols <- colorRampPalette(c("#E0F2FE", "#C7D2FE", "#DDD6FE", "#7C3AED"))(nrow(df_a))
      par(mar = c(4.5, 10, 1.5, 4), family = "sans", bg = "#FFFFFF")
      bp <- barplot(df_a$Share_num, names.arg = df_a$Negara, horiz = TRUE, las = 1,
                    col = bar_cols, border = "#CBD5E1", xlim = c(0, max(df_a$Share_num) * 1.25),
                    xlab = if (is_en) "Tourism Market Share (%)" else "Pangsa Pasar Pariwisata (%)",
                    cex.names = 0.95, col.lab = "#475569")
      grid(nx = NULL, ny = NA, col = "#F1F5F9", lty = 1)
      barplot(df_a$Share_num, horiz = TRUE, las = 1, col = bar_cols, border = "#CBD5E1", add = TRUE, names.arg = FALSE)
      text(x = df_a$Share_num + max(df_a$Share_num) * 0.02, y = bp, pos = 4,
           labels = paste0(df_a$Share_num, "% (", df_a$`Porsi Regional (%)`, "% ASEAN)"),
           font = 2, cex = 0.82, col = "#4338CA")
    } else if (mode == "quadrant") {
      df_a <- filtered_asean_df()
      validate(need(!is.null(df_a) && nrow(df_a) > 0, "No ASEAN data."))
      par(mar = c(4.5, 4.5, 2, 2), family = "sans", bg = "#FFFFFF")
      cols <- ifelse(df_a$Tier == "Leader", "#7C3AED", "#0EA5E9")
      plot(df_a$RSCA_num, df_a$Share_num, pch = 21, bg = adjustcolor(cols, alpha.f = 0.75), col = cols,
           cex = 2.2, xlim = c(-0.38, 0.55), ylim = c(-0.1, max(df_a$Share_num) * 1.18),
           xlab = "RSCA (Symmetric Comparative Advantage)",
           ylab = if (is_en) "Tourism Market Share (%)" else "Pangsa Pasar (%)", las = 1)
      grid(col = "#F1F5F9", lty = 1)
      abline(v = 0, col = "#94A3B8", lty = 2)
      abline(h = mean(df_a$Share_num), col = "#F59E0B", lty = 2)
      text(df_a$RSCA_num, df_a$Share_num, labels = df_a$Negara, pos = 3, cex = 0.8, font = 2, col = "#1E293B")
    } else {
      df_t <- db$market$top20
      validate(need(!is.null(df_t) && nrow(df_t) > 0, "Top 20 data unavailable."))
      df_top10 <- df_t[order(df_t$Share_num, decreasing = TRUE), ][1:min(10, nrow(df_t)), ]
      df_top10 <- df_top10[order(df_top10$Share_num, decreasing = FALSE), ]
      cols <- colorRampPalette(c("#DCFCE7", "#86EFAC", "#34D399", "#059669"))(nrow(df_top10))
      par(mar = c(4.5, 9.5, 1.5, 3), family = "sans", bg = "#FFFFFF")
      bp <- barplot(df_top10$Share_num, names.arg = df_top10$Negara, horiz = TRUE, las = 1,
                    col = cols, border = "#94A3B8", xlim = c(0, max(df_top10$Share_num) * 1.22),
                    xlab = if (is_en) "Top 10 Partner Market Share 2019–2021 (%)" else "Pangsa Pasar Top 10 Mitra Dagang (%)",
                    cex.names = 0.92, col.lab = "#475569")
      grid(nx = NULL, ny = NA, col = "#F1F5F9", lty = 1)
      barplot(df_top10$Share_num, horiz = TRUE, las = 1, col = cols, border = "#94A3B8", add = TRUE, names.arg = FALSE)
      text(x = df_top10$Share_num + 0.08, y = bp, pos = 4,
           labels = paste0(df_top10$Share_num, "% (RCA ", df_top10$RCA_num, ")"),
           font = 2, cex = 0.82, col = "#065F46")
    }
  }, res = 110)

  output$ui_hover_ms_info <- renderUI({
    hv <- input$hover_ms
    is_en <- curr_lang() == "en"
    if (input$ms_viz_mode == "quadrant" && !is.null(hv) && !is.null(hv$x)) {
      df_a <- filtered_asean_df()
      d <- sqrt((df_a$RSCA_num - hv$x)^2 + (df_a$Share_num - hv$y)^2)
      r <- df_a[which.min(d), ]
      return(div(class = "hover-readout",
                 strong(r$Negara), sprintf(" | RCA: %s | RSCA: %s | Market Share: %s%% (%s%% of ASEAN)",
                                           r$RCA_num, r$RSCA_num, r$Share_num, r$`Porsi Regional (%)`)))
    }
    div(class = "hover-readout", icon("chart-bar"), " ",
        if (is_en) "Switch views above to compare ASEAN Market Share %, Comparative Advantage Quadrants (RSCA), and Top 20 Partners."
        else "Ganti mode tampilan di atas untuk membandingkan Pangsa Pasar ASEAN %, Kuadran Keunggulan Komparatif (RSCA), dan Top 20 Mitra Dagang.")
  })

  # ----------------------------------------------------------------------------
  # H. VISUALISASI 3: ARTIKEL 7, 8, 9, 10 (TAB 4)
  # ----------------------------------------------------------------------------

  # --- ARTIKEL 7: Heatmap Korelasi & Uji Heteroskedastisitas White ---
  output$plot_art7_heatmap <- renderPlot({
    df_m <- db$art7$multi
    validate(need(!is.null(df_m) && nrow(df_m) > 0, "Artikel 7 correlation data unavailable."))
    mat <- as.matrix(sapply(df_m[, -1, drop = FALSE], parse_num_id))
    rownames(mat) <- df_m$Variabel
    n <- nrow(mat)
    pal <- colorRampPalette(c("#FCA5A5", "#F8FAFC", "#86EFAC"))(100)

    par(mar = c(4.5, 6.5, 1.5, 2), family = "sans", bg = "#FFFFFF")
    image(1:n, 1:n, t(mat[n:1, ]), col = pal, zlim = c(-1, 1), axes = FALSE, xlab = "", ylab = "")
    axis(1, at = 1:n, labels = colnames(mat), las = 1, cex.axis = 0.85, col.axis = "#334155")
    axis(2, at = 1:n, labels = rev(rownames(mat)), las = 1, cex.axis = 0.85, col.axis = "#334155")
    box(col = "#CBD5E1")
    for (i in 1:n) {
      for (j in 1:n) {
        val <- mat[n - j + 1, i]
        text(i, j, labels = sprintf("%.3f", val), font = 2, cex = 0.9,
             col = ifelse(abs(val) > 0.7, "#14532D", "#1E293B"))
      }
    }
  }, res = 110)

  output$ui_hover_art7_info <- renderUI({
    div(class = "hover-readout", icon("link"), " ",
        if (curr_lang() == "en") "Strongest correlation: LOG(PDB) vs LOG(JP) = 0.809, confirming macroeconomic growth drives inbound travel."
        else "Korelasi terkuat: LOG(PDB) vs LOG(JP) = 0,809, menegaskan pertumbuhan PDB negara asal mendorong kunjungan wisata.")
  })

  output$plot_art7_hetero <- renderPlot({
    df_h <- db$art7$hetero
    validate(need(!is.null(df_h) && nrow(df_h) > 0, "Artikel 7 heteroscedasticity data unavailable."))
    pvals <- df_h$Prob_num
    vars  <- df_h$Variable
    par(mar = c(4.5, 6.5, 1.5, 2.5), family = "sans", bg = "#FFFFFF")
    bp <- barplot(pvals, names.arg = vars, horiz = TRUE, las = 1, col = "#BAE6FD", border = "#0284C7",
                  xlim = c(0, 0.7), xlab = "White Test p-Value (Safe if > 0.05)", cex.names = 0.9)
    grid(nx = NULL, ny = NA, col = "#F1F5F9", lty = 1)
    barplot(pvals, horiz = TRUE, las = 1, col = "#BAE6FD", border = "#0284C7", add = TRUE, names.arg = FALSE)
    abline(v = 0.05, col = "#DC2626", lty = 2, lwd = 1.6)
    text(x = pvals + 0.02, y = bp, pos = 4, labels = paste0("p = ", round(pvals, 4)), font = 2, cex = 0.85, col = "#0C4A6E")
  }, res = 110)

  # --- ARTIKEL 8: OLS t-Statistik & Centered VIF ---
  output$plot_art8_tstat <- renderPlot({
    df_r <- db$art8$regresi
    validate(need(!is.null(df_r) && nrow(df_r) > 0, "Artikel 8 regression data unavailable."))
    df_sub <- df_r[df_r$Variable != "C", ]
    par(mar = c(4.5, 6, 1.5, 3), family = "sans", bg = "#FFFFFF")
    bp <- barplot(df_sub$t_num, names.arg = df_sub$Variable, horiz = TRUE, las = 1,
                  col = c("#86EFAC", "#C4B5FD", "#93C5FD"), border = "#475569",
                  xlim = c(0, max(df_sub$t_num) * 1.28), xlab = "OLS t-Statistic (p < 0.001)", cex.names = 0.95)
    grid(nx = NULL, ny = NA, col = "#F1F5F9", lty = 1)
    barplot(df_sub$t_num, horiz = TRUE, las = 1, col = c("#86EFAC", "#C4B5FD", "#93C5FD"), border = "#475569", add = TRUE, names.arg = FALSE)
    abline(v = 2.05, col = "#DC2626", lty = 2, lwd = 1.5)
    text(x = df_sub$t_num + 0.25, y = bp, pos = 4,
         labels = paste0("t=", round(df_sub$t_num, 2), " (p=", df_sub$Prob_num, ")"), font = 2, cex = 0.85)
  }, res = 110)

  output$ui_hover_art8_info <- renderUI({
    div(class = "hover-readout", icon("check-circle"), " ",
        if (curr_lang() == "en") "WISAS (t=8.24), KURS (t=5.24), and PMDN (t=4.14) are all highly significant (p <= 0.0003) for Indonesian receipts."
        else "WISAS (t=8,24), KURS (t=5,24), dan PMDN (t=4,14) semuanya sangat signifikan (p <= 0,0003) menaikkan devisa Indonesia.")
  })

  output$plot_art8_vif <- renderPlot({
    df_v <- db$art8$vif
    validate(need(!is.null(df_v) && nrow(df_v) > 0, "Artikel 8 VIF unavailable."))
    df_sub <- df_v[!is.na(df_v$VIF_num), ]
    par(mar = c(4.5, 8.5, 1.5, 2.5), family = "sans", bg = "#FFFFFF")
    bp <- barplot(df_sub$VIF_num, names.arg = df_sub$Variable, horiz = TRUE, las = 1,
                  col = "#FDE68A", border = "#D97706", xlim = c(0, 11.5),
                  xlab = "Centered VIF (Safe Threshold < 10)", cex.names = 0.9)
    grid(nx = NULL, ny = NA, col = "#F1F5F9", lty = 1)
    barplot(df_sub$VIF_num, horiz = TRUE, las = 1, col = "#FDE68A", border = "#D97706", add = TRUE, names.arg = FALSE)
    abline(v = 10, col = "#DC2626", lty = 2, lwd = 1.6)
    text(x = df_sub$VIF_num + 0.2, y = bp, pos = 4, labels = round(df_sub$VIF_num, 2), font = 2, cex = 0.88, col = "#92400E")
  }, res = 110)

  # --- ARTIKEL 9: 32-Quarter Trajectory & Seasonality Heatmap ---
  art9_long <- reactive({
    df_t <- db$art9$tren
    if (is.null(df_t)) return(NULL)
    yrs <- grep("^[0-9]{4}$", names(df_t), value = TRUE)
    rows <- list()
    for (y in yrs) {
      vals <- parse_num_id(df_t[[y]])
      for (q in seq_along(vals)) {
        rows[[length(rows) + 1]] <- data.frame(
          Year = as.numeric(y), Quarter = q, Label = paste0(y, " Q", q),
          Arrivals = vals[q], stringsAsFactors = FALSE
        )
      }
    }
    do.call(rbind, rows)
  })

  output$plot_tren_wisman_art9 <- renderPlot({
    df_l <- art9_long()
    validate(need(!is.null(df_l) && nrow(df_l) > 0, "Artikel 9 quarterly data unavailable."))
    is_en <- curr_lang() == "en"

    if (input$art9_viz_mode == "series") {
      par(mar = c(5, 4.5, 1.8, 1.5), family = "sans", bg = "#FFFFFF")
      plot(seq_len(nrow(df_l)), df_l$Arrivals, type = "n", xaxt = "n", las = 1,
           ylim = c(0, max(df_l$Arrivals) * 1.15),
           xlab = if (is_en) "Quarterly Timeline (2017 Q1 – 2024 Q4)" else "Runtun Waktu Kuartalan (2017 Q1 – 2024 Q4)",
           ylab = if (is_en) "Arrivals Index / Volume" else "Volume Kunjungan Wisman", col.lab = "#475569")
      # Highlight Zona Krisis COVID-19 (2020 Q1 - 2021 Q4)
      rect(13, 0, 20, max(df_l$Arrivals) * 1.15, col = "#FEF2F2", border = NA)
      grid(col = "#E2E8F0", lty = 1)
      lines(seq_len(nrow(df_l)), df_l$Arrivals, type = "o", pch = 19, lwd = 2.6, col = "#7C3AED")
      axis(1, at = seq(1, nrow(df_l), by = 4), labels = unique(df_l$Year), cex.axis = 0.9)
      text(16.5, max(df_l$Arrivals) * 0.92,
           labels = if (is_en) "COVID-19 Shock\n(-88.1% in Q2 2020)" else "Syok COVID-19\n(-88,1% di Q2 2020)",
           col = "#DC2626", font = 2, cex = 0.85)
    } else {
      df_t <- db$art9$tren
      yrs <- grep("^[0-9]{4}$", names(df_t), value = TRUE)
      mat <- as.matrix(sapply(df_t[, yrs, drop = FALSE], parse_num_id))
      pal <- colorRampPalette(c("#FEE2E2", "#FEF3C7", "#DCFCE7", "#6D28D9"))(100)
      par(mar = c(4.5, 6, 1.5, 2), family = "sans", bg = "#FFFFFF")
      image(1:ncol(mat), 1:nrow(mat), t(mat[nrow(mat):1, ]), col = pal, axes = FALSE, xlab = "", ylab = "")
      axis(1, at = 1:ncol(mat), labels = yrs, cex.axis = 0.95)
      axis(2, at = 1:nrow(mat), labels = rev(df_t$Tahun), las = 1, cex.axis = 0.9)
      box(col = "#CBD5E1")
      for (i in 1:ncol(mat)) {
        for (j in 1:nrow(mat)) {
          val <- mat[nrow(mat) - j + 1, i]
          text(i, j, labels = val, font = 2, cex = 0.85, col = ifelse(val > 360, "#FFFFFF", "#1E293B"))
        }
      }
    }
  }, res = 110)

  output$ui_hover_art9_info <- renderUI({
    df_l <- art9_long()
    is_en <- curr_lang() == "en"
    hv <- input$hover_art9
    if (input$art9_viz_mode == "series" && !is.null(hv) && !is.null(hv$x) && !is.null(df_l)) {
      idx <- max(1, min(nrow(df_l), round(hv$x)))
      r <- df_l[idx, ]
      return(div(class = "hover-readout",
                 strong(r$Label), sprintf(" — Arrivals: %s (%.1f%% of 2019 Q3 peak 438)", r$Arrivals, (r$Arrivals / 438) * 100)))
    }
    div(class = "hover-readout", icon("chart-line"), " ",
        if (is_en) "Hover over the trajectory line to inspect each quarter's volume and % recovery relative to 2019 Q3."
        else "Arahkan kursor pada garis tren untuk melihat angka kunjungan per kuartal dan % pemulihan terhadap puncak 2019.")
  })

  # --- ARTIKEL 10: Fixed Effect Coefficients & WGI Governance Gap ---
  output$plot_art10_fe <- renderPlot({
    df_fe <- db$art10$fixed_effect
    validate(need(!is.null(df_fe) && nrow(df_fe) > 0, "Artikel 10 Fixed Effect data unavailable."))
    if (input$filter_alpha == "p05") df_fe <- df_fe[df_fe$Prob_num < 0.05, , drop = FALSE]
    if (input$filter_alpha == "p10") df_fe <- df_fe[df_fe$Prob_num < 0.10, , drop = FALSE]
    validate(need(nrow(df_fe) > 0, "No Artikel 10 variables match current alpha filter."))

    cols <- ifelse(df_fe$Prob_num < 0.05, "#86EFAC", ifelse(df_fe$Prob_num < 0.10, "#FDE68A", "#E2E8F0"))
    bords <- ifelse(df_fe$Prob_num < 0.05, "#16A34A", ifelse(df_fe$Prob_num < 0.10, "#D97706", "#94A3B8"))
    vals <- df_fe$Coef_num
    pad <- max(abs(vals)) * 0.45

    par(mar = c(4.5, 10.5, 1.5, 2.5), family = "sans", bg = "#FFFFFF")
    bp <- barplot(vals, names.arg = df_fe$Variabel, horiz = TRUE, las = 1, col = cols, border = bords,
                  xlim = c(min(vals) - pad, max(vals) + pad),
                  xlab = "Fixed Effect Coefficient (Green p<0.05, Amber p<0.10, Gray NS)", cex.names = 0.85)
    grid(nx = NULL, ny = NA, col = "#F1F5F9", lty = 1)
    barplot(vals, horiz = TRUE, las = 1, col = cols, border = bords, add = TRUE, names.arg = FALSE)
    abline(v = 0, col = "#64748B", lwd = 1.2)
    text(x = vals + ifelse(vals >= 0, pad * 0.06, -pad * 0.06), y = bp,
         pos = ifelse(vals >= 0, 4, 2),
         labels = paste0(round(vals, 3), " (p=", df_fe$Prob_num, ")"), cex = 0.8, font = 2, col = "#1E293B")
  }, res = 110)

  output$ui_hover_art10_info <- renderUI({
    div(class = "hover-readout", icon("landmark"), " ",
        if (curr_lang() == "en") "Log(FDI) (p=0.012) & Exchange Rate (p=0.033) are significant at 5%; Inflation & Control of Corruption at 10%."
        else "Log(FDI) (p=0,012) & Kurs (p=0,033) signifikan di alpha 5%; Inflasi & Kontrol Korupsi signifikan di alpha 10%.")
  })

  output$plot_art10_wgi <- renderPlot({
    df_d <- db$art10$deskripsi
    validate(need(!is.null(df_d) && nrow(df_d) > 0, "Artikel 10 WGI stats unavailable."))
    wgi <- df_d[grepl("Political|Rule|Corruption", df_d$Indikator), ]
    validate(need(nrow(wgi) > 0, "WGI indicators missing."))

    par(mar = c(4.5, 10.5, 1.5, 2.5), family = "sans", bg = "#FFFFFF")
    y_pos <- seq_len(nrow(wgi))
    plot(wgi$Mean_num, y_pos, xlim = c(-1.7, 2.5), ylim = c(0.5, nrow(wgi) + 0.5),
         yaxt = "n", xlab = "WGI Score Range (Min -> Mean -> Max)", ylab = "", pch = 19, col = "#7C3AED", cex = 1.6)
    axis(2, at = y_pos, labels = wgi$Indikator, las = 1, cex.axis = 0.88)
    grid(col = "#F1F5F9", lty = 1)
    abline(v = 0, col = "#94A3B8", lty = 2)
    segments(wgi$Min_num, y_pos, wgi$Max_num, y_pos, col = "#C4B5FD", lwd = 4)
    points(wgi$Min_num, y_pos, pch = 19, col = "#EF4444", cex = 1.4)
    points(wgi$Max_num, y_pos, pch = 19, col = "#10B981", cex = 1.4)
    points(wgi$Mean_num, y_pos, pch = 18, col = "#7C3AED", cex = 1.9)
    text(wgi$Min_num, y_pos + 0.2, labels = wgi$Min_num, cex = 0.78, col = "#B91C1C", font = 2)
    text(wgi$Max_num, y_pos + 0.2, labels = wgi$Max_num, cex = 0.78, col = "#047857", font = 2)
    text(wgi$Mean_num, y_pos - 0.22, labels = paste("Mean:", wgi$Mean_num), cex = 0.78, col = "#5B21B6", font = 2)
  }, res = 110)

  # ----------------------------------------------------------------------------
  # I. TABEL DATA (USING STANDARDIZED HELPER)
  # ----------------------------------------------------------------------------
  if (has_dt) {
    output$tabel_regresi_dt      <- DT::renderDataTable({ render_clean_dt(db$regresi, 10, "t") })
    output$tabel_ms_asean_dt     <- DT::renderDataTable({ render_clean_dt(filtered_asean_df(), 10, "t") })
    output$tabel_ms_top20_dt     <- DT::renderDataTable({ render_clean_dt(db$market$top20, 7, "tip") })
    output$tabel_art7_multi      <- DT::renderDataTable({ render_clean_dt(db$art7$multi, 5, "t") })
    output$tabel_art7_het        <- DT::renderDataTable({ render_clean_dt(db$art7$hetero, 6, "t") })
    output$tabel_art8_reg        <- DT::renderDataTable({ render_clean_dt(db$art8$regresi, 5, "t") })
    output$tabel_art8_vif        <- DT::renderDataTable({ render_clean_dt(db$art8$vif, 5, "t") })
    output$tabel_art8_asumsi     <- DT::renderDataTable({ render_clean_dt(db$art8$asumsi, 6, "t") })
    output$tabel_art9_tren       <- DT::renderDataTable({ render_clean_dt(db$art9$tren, 5, "t") })
    output$tabel_art9_desc       <- DT::renderDataTable({ render_clean_dt(db$art9$deskripsi, 6, "t") })
    output$tabel_art9_lin        <- DT::renderDataTable({ render_clean_dt(db$art9$linearitas, 6, "t") })
    output$tabel_art10_fe        <- DT::renderDataTable({ render_clean_dt(db$art10$fixed_effect, 7, "t") })
    output$tabel_art10_desc      <- DT::renderDataTable({ render_clean_dt(db$art10$deskripsi, 7, "t") })
    output$tabel_10_artikel_dt   <- DT::renderDataTable({
      ar <- filtered_articles_df()
      cols <- intersect(c("No", "Judul Artikel", "Tahun", "Jurnal", "Kategori Topik", "Metode Ekonometrika", "Peluang Bisnis"), names(ar))
      DT::datatable(ar[, cols, drop = FALSE], selection = "single",
                    options = list(pageLength = 5, scrollX = TRUE, autoWidth = TRUE),
                    rownames = FALSE, class = "stripe hover compact")
    })
  } else {
    output$tabel_regresi_basic   <- renderTable({ db$regresi }, striped = TRUE)
    output$tabel_ms_asean_basic  <- renderTable({ filtered_asean_df() }, striped = TRUE)
    output$tabel_ms_top20_basic  <- renderTable({ head(db$market$top20, 7) }, striped = TRUE)
    output$tabel_art7_multi_b    <- renderTable({ db$art7$multi }, striped = TRUE)
    output$tabel_art7_het_b      <- renderTable({ db$art7$hetero }, striped = TRUE)
    output$tabel_art8_reg_b      <- renderTable({ db$art8$regresi }, striped = TRUE)
    output$tabel_art8_vif_b      <- renderTable({ db$art8$vif }, striped = TRUE)
    output$tabel_art8_asumsi_b   <- renderTable({ db$art8$asumsi }, striped = TRUE)
    output$tabel_art9_tren_b     <- renderTable({ db$art9$tren }, striped = TRUE)
    output$tabel_art9_desc_b     <- renderTable({ db$art9$deskripsi }, striped = TRUE)
    output$tabel_art9_lin_b      <- renderTable({ db$art9$linearitas }, striped = TRUE)
    output$tabel_art10_fe_b      <- renderTable({ db$art10$fixed_effect }, striped = TRUE)
    output$tabel_art10_desc_b    <- renderTable({ db$art10$deskripsi }, striped = TRUE)
    output$tabel_10_artikel_basic <- renderTable({ filtered_articles_df()[, 1:6] }, striped = TRUE)
  }

  # ----------------------------------------------------------------------------
  # J. TAB 6: INTERACTIVE BUSINESS CARDS & SELECTED ARTICLE CARD
  # ----------------------------------------------------------------------------
  output$ui_interactive_biz_cards <- renderUI({
    sel <- active_biz()
    is_en <- curr_lang() == "en"
    biz_list <- list(
      list(id = "card_biz_1", key = "fintech", cls = "biz-pastel-1", bg = "#DCFCE7", col = "#15803D",
           badge = "FINTECH & FX • ART 1, 8, 9",
           t = if (is_en) "Cross-Border FinTech & Multi-Currency Wallet" else "FinTech Pembayaran & Valas Lintas Negara",
           d = if (is_en) "Hedging & QRIS integration curbing FX volatility." else "Integrasi QRIS & hedging valas menekan kebocoran devisa."),
      list(id = "card_biz_2", key = "saas",    cls = "biz-pastel-2", bg = "#DBEAFE", col = "#1E40AF",
           badge = "YIELD ANALYTICS • ART 2, 6, 7",
           t = if (is_en) "High-Yield Destination Analytics SaaS" else "SaaS Analitik Wisatawan High-Yield",
           d = if (is_en) "Targeting high-spending travelers (+$866.09M / 1M multiplier)." else "Membidik segmen belanja tinggi (pengganda +$866,09 Jt / 1 Jt)."),
      list(id = "card_biz_3", key = "risk",    cls = "biz-pastel-3", bg = "#FEF3C7", col = "#B45309",
           badge = "RISK TECH & WGI • ART 3, 4, 10",
           t = if (is_en) "Travel Advisory & Institutional Risk SaaS" else "Sistem Travel Advisory & Risiko WGI",
           d = if (is_en) "Real-time WGI safety scores (+$29.95M per WGI pt)." else "Skor keamanan berbasis WGI (+$29,95 Jt per poin WGI)."),
      list(id = "card_biz_4", key = "fdi",     cls = "biz-pastel-4", bg = "#F3E8FF", col = "#7E22CE",
           badge = "FDI SYNDICATION • ART 5, 8, 10",
           t = if (is_en) "Sustainable Hospitality & FDI Syndication" else "Sindikasi FDI & Ekowisata Berkelanjutan",
           d = if (is_en) "Channeling FDI (+$0.58M/M$) & PMDN into eco-resorts." else "Menyalurkan FDI (+$0,58 Jt/M$) & PMDN ke resort hijau.")
    )
    fluidRow(
      lapply(biz_list, function(b) {
        active_ring <- if (sel == b$key) " outline: 2.5px solid #7C3AED; transform: translateY(-2px);" else ""
        column(
          6,
          actionLink(
            inputId = b$id, style = "display: block; text-decoration: none;",
            div(class = paste("interactive-card", b$cls), style = active_ring,
                span(class = "biz-badge-pastel", style = paste0("background:", b$bg, "; color:", b$col, ";"), b$badge),
                h4(style = paste0("font-weight: 700; margin: 0 0 6px 0; color:", b$col, ";"), b$t),
                p(style = "font-size: 12.5px; color: #374151; margin: 0;", b$d))
          )
        )
      })
    )
  })

  output$ui_biz_drawer <- renderUI({
    sel <- active_biz()
    is_en <- curr_lang() == "en"
    detail <- switch(
      sel,
      "fintech" = if (is_en) "Grounded in Articles 1, 8 & 9: Exchange rate stability (t = 5.24) and financial sector intermediation amplify tourist spending conversion."
                  else "Berdasarkan Artikel 1, 8 & 9: Stabilitas kurs (t = 5,24) dan peran sektor keuangan memperkuat konversi belanja wisman menjadi devisa.",
      "saas"    = if (is_en) "Grounded in Articles 2, 6 & 7: Bridges ASEAN's 51.4% Top-2 market share concentration by focusing DMOs on yield per visitor."
                  else "Berdasarkan Artikel 2, 6 & 7: Mengatasi konsentrasi 51,4% pangsa pasar Top-2 ASEAN dengan mengoptimalkan yield per kunjungan.",
      "risk"    = if (is_en) "Grounded in Articles 3, 4 & 10: Governance accounts for 30.4% of model explanatory power; transparent risk indices lower perceived travel barriers."
                  else "Berdasarkan Artikel 3, 4 & 10: Tata kelola menyumbang 30,4% daya penjelas model; indeks risiko transparan menurunkan hambatan wisata.",
      "fdi"     = if (is_en) "Grounded in Articles 5, 8 & 10: Directly closes hospitality infrastructure deficits via green FDI (p = 0.0008) & PMDN (p = 0.0003)."
                  else "Berdasarkan Artikel 5, 8 & 10: Menutup defisit infrastruktur hotel/transportasi melalui sindikasi FDI (p = 0,0008) dan PMDN (p = 0,0003)."
    )
    div(class = "card-drawer", strong(icon("lightbulb", style = "color:#7C3AED;"), " Strategic Insight: "), detail)
  })

  output$ui_selected_article_card <- renderUI({
    ar <- filtered_articles_df()
    if (is.null(ar) || nrow(ar) == 0) return(NULL)
    idx <- input$tabel_10_artikel_dt_rows_selected
    if (is.null(idx) || length(idx) == 0) {
      return(div(class = "hover-readout", icon("hand-pointer"), " ",
                 if (curr_lang() == "en") "Click any row in the 10 Articles table above to inspect full author, sample size, data source, and journal link."
                 else "Klik baris mana saja pada tabel 10 Artikel di atas untuk melihat penulis, ukuran sampel, sumber data, dan tautan jurnal."))
    }
    r <- ar[idx[1], ]
    div(
      class = "card-drawer", style = "border-left: 4px solid #7C3AED;",
      h5(style = "margin: 0 0 6px 0; font-weight: 800; color: #5B21B6;", paste0("Artikel ", r$No, ": ", r$`Judul Artikel`)),
      p(style = "margin: 0 0 4px 0;", strong("Penulis: "), r$Penulis, " (", r$Tahun, ") — ", strong("Jurnal: "), r$Jurnal),
      p(style = "margin: 0 0 4px 0;", strong("Sampel & Sumber: "), "n = ", r$`Ukuran Sampel (n)`, " | ", r$`Detail Sampel`, " | ", r$`Sumber Data`),
      p(style = "margin: 0;", strong("Peluang Bisnis: "), r$`Peluang Bisnis`, " | ",
        tags$a(href = r$`Link Jurnal`, target = "_blank", "Buka Tautan Jurnal", icon("external-link-alt")))
    )
  })

  # ----------------------------------------------------------------------------
  # K. TAB 5: KALKULATOR PROYEKSI & DEKOMPOSISI %
  # ----------------------------------------------------------------------------
  observeEvent(input$btn_reset, {
    updateSliderInput(session, "in_wisman", value = 12)
    updateSliderInput(session, "in_wgi", value = 65)
    updateSliderInput(session, "in_inflasi", value = 3.5)
    updateSliderInput(session, "in_fdi", value = 1200)
  })

  calc_result <- reactive({
    b0 <- 6.9803
    v_wism <- 866.0876 * input$in_wisman
    v_wgi  <- 29.9538 * input$in_wgi
    v_inf  <- -39.1656 * input$in_inflasi
    v_fdi  <- 0.5768 * input$in_fdi
    vals   <- c(b0, v_wism, v_wgi, v_inf, v_fdi)
    total  <- sum(vals)
    is_en  <- curr_lang() == "en"
    comp   <- if (is_en) c("Intercept", "Tourists", "Governance", "Inflation", "FDI") else c("Konstanta", "Wisman", "WGI", "Inflasi", "FDI")
    pcts   <- round((vals / sum(abs(vals))) * 100, 1)
    list(total = total, comp = comp, vals = vals, pcts = pcts)
  })

  output$box_calc_val <- renderText({ paste0("$", format(round(calc_result()$total, 2), big.mark = ","), " M") })
  output$box_calc_sub <- renderText({ t("calc_output_title") })

  output$plot_kontribusi_calc <- renderPlot({
    res <- calc_result()
    colors  <- ifelse(res$vals >= 0, "#86EFAC", "#FCA5A5")
    borders <- ifelse(res$vals >= 0, "#4ADE80", "#F87171")
    rng <- range(c(0, res$vals))
    pad <- max(abs(rng)) * 0.28

    par(mar = c(4.5, 8.5, 1.5, 2.5), family = "sans", bg = "#FFFFFF")
    bp <- barplot(res$vals, names.arg = res$comp, horiz = TRUE, las = 1,
                  col = colors, border = borders, xlim = c(min(0, rng[1] - pad), max(0, rng[2] + pad)),
                  xlab = if (curr_lang() == "en") "Factor Contribution (Million USD & %)" else "Kontribusi Faktor (Juta USD & %)",
                  cex.names = 0.95, col.lab = "#475569")
    grid(nx = NULL, ny = NA, col = "#F1F5F9", lty = 1)
    barplot(res$vals, horiz = TRUE, las = 1, col = colors, border = borders, add = TRUE, names.arg = FALSE)
    abline(v = 0, col = "#94A3B8", lwd = 1.2)
    text(x = res$vals + ifelse(res$vals >= 0, pad * 0.08, -pad * 0.08),
         y = bp, pos = ifelse(res$vals >= 0, 4, 2),
         labels = paste0(round(res$vals, 1), " M$ (", res$pcts, "%)"),
         font = 2, cex = 0.82, col = ifelse(res$vals >= 0, "#15803D", "#B91C1C"))
  }, res = 110)
}

# ------------------------------------------------------------------------------
# 7. RUN APPLICATION
# ------------------------------------------------------------------------------
shinyApp(ui, server)
