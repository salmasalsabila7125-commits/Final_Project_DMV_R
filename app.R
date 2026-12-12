# ============================================================
# FINAL PROJECT DMV - MALL CUSTOMER SEGMENTATION
# Dashboard R Shiny
# Clustering: Annual Income (k$) dan Spending Score (1-100)
# Profilisasi: Age dan Gender
# Metode: K-Means dan Agglomerative Ward.D2
# ============================================================

# Paket yang diperlukan:
# install.packages(c("shiny", "shinydashboard", "ggplot2",
#                    "dplyr", "DT", "plotly", "cluster"))

library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(DT)
library(plotly)
library(cluster)

# ------------------------------------------------------------
# 1. LOAD DATASET
# ------------------------------------------------------------
# Simpan Mall_Customers.csv dalam folder yang sama dengan app.R.
# Jika file tidak ditemukan, aplikasi akan meminta pengguna memilih file.
data_path <- "Mall_Customers.csv"

if (!file.exists(data_path)) {
  known_path <- "D:/coolyeah/SMT5/ADS/PROJECT ADS/R/Mall_Customers.csv"
  if (file.exists(known_path)) data_path <- known_path
}

if (!file.exists(data_path)) {
  stop("Mall_Customers.csv tidak ditemukan. Letakkan file CSV satu folder dengan app.R.")
}

mall_data <- read.csv(data_path, stringsAsFactors = FALSE, check.names = FALSE)

required_columns <- c(
  "CustomerID", "Gender", "Age",
  "Annual Income (k$)", "Spending Score (1-100)"
)

if (!all(required_columns %in% names(mall_data))) {
  stop("Kolom pada Mall_Customers.csv tidak sesuai dengan dataset proyek.")
}

mall_clean <- mall_data[, required_columns]
mall_clean <- na.omit(mall_clean)
mall_clean$Gender <- as.factor(mall_clean$Gender)

income_col <- "Annual Income (k$)"
spending_col <- "Spending Score (1-100)"
X <- mall_clean[, c(income_col, spending_col)]
X_scaled <- scale(X)
distance_matrix <- dist(X_scaled, method = "euclidean")
hierarchical_model <- hclust(distance_matrix, method = "ward.D2")

# ------------------------------------------------------------
# 2. FUNGSI ANALISIS
# ------------------------------------------------------------
calc_dbi <- function(data, cluster_labels) {
  data <- as.matrix(data)
  cluster_labels <- as.integer(as.factor(cluster_labels))
  cluster_ids <- sort(unique(cluster_labels))
  k <- length(cluster_ids)
  if (k < 2) return(NA_real_)

  centroids <- do.call(rbind, lapply(cluster_ids, function(id) {
    colMeans(data[cluster_labels == id, , drop = FALSE])
  }))

  scatter <- sapply(cluster_ids, function(id) {
    points <- data[cluster_labels == id, , drop = FALSE]
    center <- centroids[which(cluster_ids == id), ]
    mean(sqrt(rowSums(sweep(points, 2, center, "-")^2)))
  })

  similarity <- matrix(NA_real_, nrow = k, ncol = k)
  for (i in seq_len(k)) {
    for (j in seq_len(k)) {
      if (i != j) {
        centroid_distance <- sqrt(sum((centroids[i, ] - centroids[j, ])^2))
        similarity[i, j] <- (scatter[i] + scatter[j]) / centroid_distance
      }
    }
  }
  mean(apply(similarity, 1, max, na.rm = TRUE))
}

make_profile <- function(data, labels, cluster_name) {
  result <- data %>%
    mutate(Cluster = factor(labels)) %>%
    group_by(Cluster) %>%
    summarise(
      Jumlah_Pelanggan = n(),
      Rata_rata_Usia = mean(Age),
      Rata_rata_Income = mean(.data[[income_col]]),
      Rata_rata_Spending = mean(.data[[spending_col]]),
      .groups = "drop"
    ) %>%
    mutate(Persentase = Jumlah_Pelanggan / nrow(data) * 100)
  names(result)[names(result) == "Cluster"] <- cluster_name
  result
}

make_insights <- function(profile, data) {
  med_income <- median(data[[income_col]])
  med_spending <- median(data[[spending_col]])

  profile %>%
    mutate(
      Segmen = case_when(
        Rata_rata_Income >= med_income & Rata_rata_Spending >= med_spending ~
          "High income - High spending",
        Rata_rata_Income >= med_income & Rata_rata_Spending < med_spending ~
          "High income - Low spending",
        Rata_rata_Income < med_income & Rata_rata_Spending >= med_spending ~
          "Lower income - High spending",
        TRUE ~ "Lower income - Low spending"
      ),
      Rekomendasi = case_when(
        Segmen == "High income - High spending" ~
          "Program loyalitas, layanan eksklusif, dan penawaran premium",
        Segmen == "High income - Low spending" ~
          "Promosi personal dan rekomendasi produk",
        Segmen == "Lower income - High spending" ~
          "Bundling bernilai, promo berkala, dan program reward",
        TRUE ~ "Kampanye hemat, diskon produk pilihan, dan komunikasi relevan"
      )
    )
}

# Elbow dan evaluasi K-Means untuk beberapa nilai k
set.seed(42)
elbow_data <- data.frame(
  k = 1:10,
  WSS = sapply(1:10, function(k) {
    set.seed(42)
    kmeans(X_scaled, centers = k, nstart = 10, iter.max = 100)$tot.withinss
  })
)

kmeans_evaluation <- do.call(rbind, lapply(2:10, function(k) {
  set.seed(42)
  km <- kmeans(X_scaled, centers = k, nstart = 10, iter.max = 100)
  sil <- silhouette(km$cluster, distance_matrix)
  data.frame(k = k, Silhouette = mean(sil[, "sil_width"]))
}))

evaluation_comparison <- do.call(rbind, lapply(2:10, function(k) {
  set.seed(42)
  km <- kmeans(X_scaled, centers = k, nstart = 10, iter.max = 100)$cluster
  ag <- cutree(hierarchical_model, k = k)
  data.frame(
    k = k,
    KMeans_Silhouette = mean(silhouette(km, distance_matrix)[, "sil_width"]),
    Agglomerative_Silhouette = mean(silhouette(ag, distance_matrix)[, "sil_width"])
  )
}))

# ------------------------------------------------------------
# 3. TAMPILAN DASHBOARD
# ------------------------------------------------------------
# Palet Dubai Chewy berdasarkan referensi pengguna
dark_moss <- "#28390A"
apple_green <- "#647627"
flax <- "#B6AD65"
golden_brown <- "#774E0A"
bistre <- "#2F1704"
panel_cream <- "#F3EEDB"
grid_color <- "#DED5B5"
cluster_palette <- c("#28390A", "#647627", "#B6AD65", "#774E0A", "#2F1704")
make_cluster_palette <- function(k) {
  grDevices::colorRampPalette(cluster_palette)(k)
}

ui <- dashboardPage(
  skin = "green",
  dashboardHeader(title = "Mall Customer Insights", titleWidth = 280),
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("Data Preprocessing", tabName = "preprocessing", icon = icon("database")),
      menuItem("Exploratory Data Analysis", tabName = "eda", icon = icon("chart-bar")),
      menuItem("K-Means Clustering", tabName = "kmeans", icon = icon("project-diagram")),
      menuItem("Agglomerative Clustering", tabName = "agglo", icon = icon("sitemap")),
      menuItem("Model Comparison", tabName = "comparison", icon = icon("balance-scale")),
      menuItem("Business Insights", tabName = "insights", icon = icon("lightbulb"))
    ),
    tags$hr(),
    h4("Pengaturan Analisis", style = "padding-left: 15px; color: white;"),
    sliderInput("k", "Jumlah cluster (k)", min = 2, max = 8, value = 5, step = 1),
    helpText("Nilai k diterapkan pada kedua metode clustering.",
             style = "padding: 0 15px; color: #eeeeee;")
  ),
  dashboardBody(
    tags$head(tags$style(HTML(paste0(
      "body, .content-wrapper, .right-side {background-color:", panel_cream, "; color:", bistre, ";}",
      ".skin-green .main-header .logo, .skin-green .main-header .navbar {background-color:", dark_moss, ";}",
      ".skin-green .main-header .logo:hover {background-color:", apple_green, ";}",
      ".skin-green .main-sidebar {background-color:", dark_moss, ";}",
      ".skin-green .sidebar-menu>li.active>a {background-color:", apple_green, "; border-left-color:", flax, ";}",
      ".skin-green .sidebar-menu>li>a {color:#F3EEDB;}",
      ".skin-green .sidebar-menu>li>a:hover {background-color:", golden_brown, "; color:#FFFFFF;}",
      ".box {background-color:", panel_cream, "; border:1px solid ", flax, "; border-top:4px solid ", apple_green, "; border-radius:12px; box-shadow:0 3px 10px rgba(47,23,4,.10);}",
      ".box .box-header, .box .box-body {background-color:", panel_cream, "; color:", bistre, ";}",
      ".box .box-header {border-radius:10px 10px 0 0;}",
      ".hero-banner {min-height:205px; display:flex; align-items:center; padding:28px 34px; border-radius:12px; background-image:linear-gradient(90deg, rgba(40,57,10,.94) 0%, rgba(40,57,10,.78) 48%, rgba(40,57,10,.16) 100%), url('mall_hero.png'); background-size:cover; background-position:center 48%; color:#FFFDF4;}",
      ".hero-copy {max-width:690px;}",
      ".hero-copy h2 {color:#FFFDF4!important; font-size:30px; font-weight:700; margin:0 0 10px 0;}",
      ".hero-copy p {color:#FFFDF4; font-size:16px; margin:0 0 14px 0;}",
      ".hero-copy span {display:inline-block; color:#F3EEDB; font-size:11px; letter-spacing:2px; font-weight:700;}",
      ".small-box {border-radius:12px; box-shadow:0 3px 10px rgba(47,23,4,.12); overflow:hidden;}",
      ".small-box .inner {position:relative; z-index:2;}",
      ".small-box .icon-large {z-index:1;}",
      ".small-box.bg-purple {background-color:", dark_moss, "!important; color:#FFFFFF!important;}",
      ".small-box.bg-green {background-color:", apple_green, "!important; color:#FFFFFF!important;}",
      ".small-box.bg-blue {background-color:", golden_brown, "!important; color:#FFFFFF!important;}",
      ".small-box.bg-yellow {background-color:", flax, "!important; color:", bistre, "!important;}",
      ".small-box .inner h3, .small-box .inner p {color:inherit!important;}",
      ".small-box .icon-large {color:rgba(255,255,255,.22)!important;}",
      ".dataTables_wrapper, table.dataTable {background-color:", panel_cream, "!important; color:", bistre, "!important;}",
      "table.dataTable tbody tr {background-color:", panel_cream, "!important;}",
      "table.dataTable tbody tr:nth-child(even) {background-color:#EAE2C7!important;}",
      ".dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select {border:1px solid ", flax, "; border-radius:6px; padding:5px; background:#FFFDF4; color:", bistre, ";}",
      ".content {color:", bistre, ";}",
      "h1,h2,h3,h4,h5,.box-title {color:", bistre, ";}",
      ".control-label {color:#F3EEDB;}",
      ".irs-bar, .irs-bar-edge, .irs-single {background:", flax, "; border-color:", flax, ";}",
      ".irs-from, .irs-to {background:", golden_brown, ";}",
      ".bg-green {background-color:", apple_green, "!important;}",
      ".bg-yellow {background-color:", flax, "!important; color:", bistre, "!important;}",
      ".bg-blue {background-color:", golden_brown, "!important;}",
      ".bg-purple {background-color:", dark_moss, "!important;}"
    )))),
    tabItems(
      # OVERVIEW
      tabItem(tabName = "overview",
        fluidRow(
          box(width = 12, title = NULL, status = "success", solidHeader = FALSE,
              div(class = "hero-banner",
                  div(class = "hero-copy",
                      h2("Mall Customer Insights"),
                      p("Customer segmentation melalui K-Means dan Agglomerative Clustering"),
                      span("DATA • CLUSTERING • CUSTOMER PROFILE")
                  )
              )
          )
        ),
        fluidRow(
          valueBoxOutput("n_customers", width = 3),
          valueBoxOutput("avg_income", width = 3),
          valueBoxOutput("avg_spending", width = 3),
          valueBoxOutput("avg_age", width = 3)
        ),
        fluidRow(
          box(width = 7, title = "Gambaran Dataset", status = "success",
              p("Dashboard ini menyajikan segmentasi pelanggan mall berdasarkan Annual Income dan Spending Score."),
              p("Age dan Gender digunakan untuk membantu profilisasi hasil cluster, bukan sebagai variabel pembentuk cluster."),
              tags$ul(
                tags$li("Metode 1: K-Means clustering."),
                tags$li("Metode 2: Agglomerative Hierarchical Clustering dengan Ward.D2."),
                tags$li("Evaluasi: Elbow Method, Silhouette Score, dan Davies-Bouldin Index.")
              )),
          box(width = 5, title = "Distribusi Gender", status = "success",
              plotOutput("gender_overview", height = 260))
        ),
        fluidRow(box(width = 12, title = "Cuplikan Data", status = "success",
                     textInput("search_customer_id", "Cari berdasarkan Customer ID",
                               placeholder = "Masukkan Customer ID, contoh: 50"),
                     DTOutput("data_preview")))
      ),

      # PREPROCESSING
      tabItem(tabName = "preprocessing",
        fluidRow(
          valueBoxOutput("missing_box", width = 4),
          valueBoxOutput("duplicate_box", width = 4),
          valueBoxOutput("rows_box", width = 4)
        ),
        fluidRow(
          box(width = 6, title = "Ringkasan Pemeriksaan Data", status = "success",
              DTOutput("preprocess_table")),
          box(width = 6, title = "Variabel yang Digunakan", status = "success",
              p(strong("Variabel clustering:")),
              tags$ul(tags$li("Annual Income (k$)"), tags$li("Spending Score (1-100)")),
              p(strong("Variabel profilisasi:")),
              tags$ul(tags$li("Age"), tags$li("Gender")),
              p("CustomerID tidak digunakan dalam proses clustering.")
          )
        ),
        fluidRow(
          box(width = 6, title = "Sebelum Standardisasi", status = "success",
              plotOutput("before_scale", height = 330)),
          box(width = 6, title = "Setelah Standardisasi", status = "success",
              plotOutput("after_scale", height = 330))
        )
      ),

      # EDA
      tabItem(tabName = "eda",
        fluidRow(
          box(width = 6, title = "Distribusi Usia", status = "success",
              plotOutput("age_hist", height = 300)),
          box(width = 6, title = "Distribusi Annual Income", status = "success",
              plotOutput("income_hist", height = 300))
        ),
        fluidRow(
          box(width = 6, title = "Distribusi Spending Score", status = "success",
              plotOutput("spending_hist", height = 300)),
          box(width = 6, title = "Annual Income vs Spending Score", status = "success",
              plotOutput("income_spending", height = 300))
        ),
        fluidRow(
          box(width = 12, title = "Statistik Deskriptif", status = "success",
              DTOutput("descriptive_table"))
        )
      ),

      # KMEANS
      tabItem(tabName = "kmeans",
        fluidRow(
          box(width = 6, title = "Elbow Method", status = "success",
              plotOutput("elbow_plot", height = 330)),
          box(width = 6, title = "Silhouette Score K-Means", status = "success",
              plotOutput("km_sil_plot", height = 330))
        ),
        fluidRow(
          box(width = 7, title = "Hasil K-Means Clustering", status = "success",
              plotOutput("km_scatter", height = 430)),
          box(width = 5, title = "Profil Cluster K-Means", status = "success",
              DTOutput("km_profile"))
        ),
        fluidRow(
          box(width = 12, title = "Komposisi Gender per Cluster", status = "success",
              plotOutput("km_gender", height = 320))
        )
      ),

      # AGGLO
      tabItem(tabName = "agglo",
        fluidRow(
          box(width = 6, title = "Dendrogram Ward.D2", status = "success",
              plotOutput("dendrogram", height = 350)),
          box(width = 6, title = "Profil Cluster Agglomerative", status = "success",
              DTOutput("agg_profile"))
        ),
        fluidRow(
          box(width = 7, title = "Hasil Agglomerative Clustering", status = "success",
              plotOutput("agg_scatter", height = 430)),
          box(width = 5, title = "Komposisi Gender per Cluster", status = "success",
              plotOutput("agg_gender", height = 430))
        )
      ),

      # COMPARISON
      tabItem(tabName = "comparison",
        fluidRow(
          box(width = 12, title = "Perbandingan Silhouette Score untuk Berbagai k",
              status = "success", plotOutput("comparison_sil", height = 380))
        ),
        fluidRow(
          box(width = 6, title = "Evaluasi Model pada k Terpilih", status = "success",
              DTOutput("model_metrics")),
          box(width = 6, title = "Interpretasi Evaluasi", status = "success",
              uiOutput("metric_interpretation"))
        )
      ),

      # INSIGHTS
      tabItem(tabName = "insights",
        fluidRow(
          box(width = 12, title = "Business Insights - K-Means", status = "success",
              DTOutput("km_insights"))
        ),
        fluidRow(
          box(width = 12, title = "Business Insights - Agglomerative Ward",
              status = "success", DTOutput("agg_insights"))
        ),
        fluidRow(
          box(width = 12, title = "Catatan Interpretasi", status = "warning",
              p("Hasil clustering merupakan segmentasi eksploratif berdasarkan dua variabel yang digunakan. Rekomendasi bisnis di bawah ini merupakan interpretasi dari karakteristik rata-rata setiap cluster, bukan kesimpulan sebab-akibat.")
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------
# 4. SERVER
# ------------------------------------------------------------
server <- function(input, output, session) {

  selected_models <- reactive({
    k <- input$k
    set.seed(42)
    km <- kmeans(X_scaled, centers = k, nstart = 10, iter.max = 100)
    ag <- cutree(hierarchical_model, k = k)

    km_data <- mall_clean
    km_data$Cluster <- factor(km$cluster)
    ag_data <- mall_clean
    ag_data$Cluster <- factor(ag)

    list(
      k = k,
      km = km,
      ag = ag,
      km_data = km_data,
      ag_data = ag_data,
      km_profile = make_profile(mall_clean, km$cluster, "Cluster_KMeans"),
      ag_profile = make_profile(mall_clean, ag, "Cluster_Agglomerative"),
      km_sil = mean(silhouette(km$cluster, distance_matrix)[, "sil_width"]),
      ag_sil = mean(silhouette(ag, distance_matrix)[, "sil_width"]),
      km_dbi = calc_dbi(X_scaled, km$cluster),
      ag_dbi = calc_dbi(X_scaled, ag)
    )
  })

  output$n_customers <- renderValueBox({
    valueBox(nrow(mall_clean), "Jumlah Pelanggan", icon = icon("users"), color = "purple")
  })
  output$avg_income <- renderValueBox({
    valueBox(round(mean(mall_clean[[income_col]]), 2), "Rata-rata Annual Income (k$)",
             icon = icon("wallet"), color = "green")
  })
  output$avg_spending <- renderValueBox({
    valueBox(round(mean(mall_clean[[spending_col]]), 2), "Rata-rata Spending Score",
             icon = icon("shopping-cart"), color = "purple")
  })
  output$avg_age <- renderValueBox({
    valueBox(round(mean(mall_clean$Age), 2), "Rata-rata Usia", icon = icon("user"), color = "yellow")
  })

  output$missing_box <- renderValueBox({
    valueBox(sum(is.na(mall_data)), "Missing Values", icon = icon("exclamation-circle"),
             color = ifelse(sum(is.na(mall_data)) == 0, "green", "red"))
  })
  output$duplicate_box <- renderValueBox({
    valueBox(sum(duplicated(mall_data)), "Data Duplikat", icon = icon("copy"), color = "blue")
  })
  output$rows_box <- renderValueBox({
    valueBox(nrow(mall_clean), "Baris Data Bersih", icon = icon("table"), color = "purple")
  })

  output$gender_overview <- renderPlot({
    p <- ggplot(mall_clean, aes(x = Gender, fill = Gender)) +
      geom_bar() +
      scale_fill_manual(values = c("Female" = golden_brown, "Male" = apple_green)) +
      labs(x = NULL, y = "Jumlah pelanggan") +
      theme_minimal(base_size = 12) +
        theme(plot.background = element_rect(fill = panel_cream, color = NA),
              panel.background = element_rect(fill = panel_cream, color = NA),
              panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre)) + theme(legend.position = "none")
    p
  })

  output$data_preview <- renderDT({
    id_query <- if (is.null(input$search_customer_id)) "" else trimws(input$search_customer_id)
    preview_data <- mall_clean
    if (nzchar(id_query)) {
      preview_data <- preview_data[
        as.character(preview_data$CustomerID) == id_query,
        , drop = FALSE
      ]
    }
    datatable(preview_data, options = list(
      scrollX = TRUE, pageLength = 5, searching = FALSE,
      language = list(emptyTable = "Customer ID tidak ditemukan.")
    ), rownames = FALSE)
  })

  output$preprocess_table <- renderDT({
    tab <- data.frame(
      Pemeriksaan = c("Jumlah baris awal", "Jumlah kolom", "Missing values awal",
                      "Duplikasi awal", "Jumlah baris setelah pembersihan"),
      Hasil = c(nrow(mall_data), ncol(mall_data), sum(is.na(mall_data)),
                sum(duplicated(mall_data)), nrow(mall_clean))
    )
    datatable(tab, options = list(dom = "t"), rownames = FALSE)
  })

  output$before_scale <- renderPlot({
    p <- ggplot(mall_clean, aes(x = .data[[income_col]], y = .data[[spending_col]])) +
      geom_point(color = golden_brown, alpha = 0.75, size = 2.5) +
      labs(x = income_col, y = spending_col) + theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
    p
  })
  output$after_scale <- renderPlot({
    scaled_df <- as.data.frame(X_scaled)
    names(scaled_df) <- c("Annual Income (standardized)", "Spending Score (standardized)")
    p <- ggplot(scaled_df, aes(x = .data[[names(scaled_df)[1]]],
                               y = .data[[names(scaled_df)[2]]])) +
      geom_point(color = apple_green, alpha = 0.75, size = 2.5) +
      labs(x = "Annual Income (standardized)", y = "Spending Score (standardized)") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
    p
  })

  output$age_hist <- renderPlot({
    ggplot(mall_clean, aes(x = Age)) +
      geom_histogram(bins = 18, fill = golden_brown, color = "#F3EEDB") +
      geom_text(stat = "bin", bins = 18, aes(label = after_stat(count)),
                vjust = -0.45, size = 3.5, color = bistre) +
      labs(x = "Usia (tahun)", y = "Jumlah pelanggan") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
      theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(),
            panel.grid.major = element_line(color = grid_color, linewidth = 0.35),
            text = element_text(color = bistre))
  })
  output$income_hist <- renderPlot({
    ggplot(mall_clean, aes(x = .data[[income_col]])) +
      geom_histogram(bins = 18, fill = apple_green, color = "#F3EEDB") +
      geom_text(stat = "bin", bins = 18, aes(label = after_stat(count)),
                vjust = -0.45, size = 3.5, color = bistre) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
      labs(x = income_col, y = "Jumlah pelanggan") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(),
            panel.grid.major = element_line(color = grid_color, linewidth = 0.35),
            text = element_text(color = bistre))
  })
  output$spending_hist <- renderPlot({
    ggplot(mall_clean, aes(x = .data[[spending_col]])) +
      geom_histogram(bins = 18, fill = golden_brown, color = "#F3EEDB") +
      geom_text(stat = "bin", bins = 18, aes(label = after_stat(count)),
                vjust = -0.45, size = 3.5, color = bistre) +
      labs(x = "Spending Score (1-100)", y = "Jumlah pelanggan") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
      theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(),
            panel.grid.major = element_line(color = grid_color, linewidth = 0.35),
            text = element_text(color = bistre))
  })
  output$income_spending <- renderPlot({
    ggplot(mall_clean, aes(x = .data[[income_col]], y = .data[[spending_col]])) +
      geom_point(color = apple_green, alpha = 0.8, size = 2.5) +
      labs(x = income_col, y = spending_col) + theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
  })

  output$descriptive_table <- renderDT({
    vars <- c("Age", income_col, spending_col)
    desc <- data.frame(
      Variabel = vars,
      Mean = sapply(mall_clean[vars], mean),
      Median = sapply(mall_clean[vars], median),
      SD = sapply(mall_clean[vars], sd),
      Minimum = sapply(mall_clean[vars], min),
      Maximum = sapply(mall_clean[vars], max),
      row.names = NULL
    )
    datatable(desc, options = list(dom = "t", scrollX = TRUE), rownames = FALSE) %>%
      formatRound(columns = 2:6, digits = 2)
  })

  output$elbow_plot <- renderPlot({
    p <- ggplot(elbow_data, aes(x = k, y = WSS)) +
      geom_line(color = apple_green, linewidth = 1) +
      geom_point(color = golden_brown, size = 2.5) +
      scale_x_continuous(breaks = 1:10) +
      labs(x = "Jumlah Cluster (k)", y = "Total Within-Cluster Sum of Squares") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
    p
  })
  output$km_sil_plot <- renderPlot({
    p <- ggplot(kmeans_evaluation, aes(x = k, y = Silhouette)) +
      geom_line(color = golden_brown, linewidth = 1) +
      geom_point(color = apple_green, size = 2.5) +
      scale_x_continuous(breaks = 2:10) +
      labs(x = "Jumlah Cluster (k)", y = "Silhouette Score") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
    p
  })

  output$km_scatter <- renderPlot({
    d <- selected_models()$km_data
    p <- ggplot(d, aes(x = .data[[income_col]], y = .data[[spending_col]],
                       color = Cluster, text = paste("Customer ID:", CustomerID,
                       "<br>Gender:", Gender, "<br>Age:", Age))) +
      geom_point(size = 2.8, alpha = 0.85) +
      scale_color_manual(values = make_cluster_palette(nlevels(d$Cluster))) +
      labs(x = income_col, y = spending_col, color = "Cluster") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
    p
  })
  output$km_profile <- renderDT({
    datatable(selected_models()$km_profile, options = list(pageLength = 5, scrollX = TRUE),
              rownames = FALSE) %>% formatRound(columns = 3:6, digits = 2)
  })
  output$km_gender <- renderPlot({
    d <- selected_models()$km_data %>% count(Cluster, Gender)
    p <- ggplot(d, aes(x = Cluster, y = n, fill = Gender)) +
      geom_col(position = "dodge") +
      scale_fill_manual(values = c("Female" = golden_brown, "Male" = apple_green)) +
      labs(x = "Cluster", y = "Jumlah pelanggan", fill = "Gender") + theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
    p
  })

  output$dendrogram <- renderPlot({
    plot(hierarchical_model, labels = FALSE, hang = -1,
         main = "Dendrogram - Agglomerative Ward.D2",
         xlab = "Pelanggan", ylab = "Jarak", cex = 0.6)
    abline(h = 12, col = golden_brown, lty = 2)
  })
  output$agg_profile <- renderDT({
    datatable(selected_models()$ag_profile, options = list(pageLength = 5, scrollX = TRUE),
              rownames = FALSE) %>% formatRound(columns = 3:6, digits = 2)
  })
  output$agg_scatter <- renderPlot({
    d <- selected_models()$ag_data
    p <- ggplot(d, aes(x = .data[[income_col]], y = .data[[spending_col]],
                       color = Cluster, text = paste("Customer ID:", CustomerID,
                       "<br>Gender:", Gender, "<br>Age:", Age))) +
      geom_point(size = 2.8, alpha = 0.85) +
      scale_color_manual(values = make_cluster_palette(nlevels(d$Cluster))) +
      labs(x = income_col, y = spending_col, color = "Cluster") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
    p
  })
  output$agg_gender <- renderPlot({
    d <- selected_models()$ag_data %>% count(Cluster, Gender)
    p <- ggplot(d, aes(x = Cluster, y = n, fill = Gender)) +
      geom_col(position = "dodge") +
      scale_fill_manual(values = c("Female" = golden_brown, "Male" = apple_green)) +
      labs(x = "Cluster", y = "Jumlah pelanggan", fill = "Gender") + theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
    p
  })

  output$comparison_sil <- renderPlot({
    d <- evaluation_comparison %>%
      select(k, KMeans_Silhouette, Agglomerative_Silhouette) %>%
      tidyr::pivot_longer(cols = -k, names_to = "Metode", values_to = "Silhouette")
    p <- ggplot(d, aes(x = k, y = Silhouette, color = Metode)) +
      geom_line(linewidth = 1) + geom_point(size = 2.5) +
      scale_color_manual(values = c("KMeans_Silhouette" = golden_brown,
                                    "Agglomerative_Silhouette" = apple_green),
                         labels = c("KMeans_Silhouette" = "K-Means",
                                    "Agglomerative_Silhouette" = "Agglomerative Ward")) +
      scale_x_continuous(breaks = 2:10) +
      labs(x = "Jumlah Cluster (k)", y = "Silhouette Score", color = "Metode") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = panel_cream, color = NA),
            panel.background = element_rect(fill = panel_cream, color = NA),
            panel.grid.minor = element_blank(), panel.grid.major = element_line(color = grid_color, linewidth = 0.35), text = element_text(color = bistre))
    p
  })
  output$model_metrics <- renderDT({
    m <- selected_models()
    tab <- data.frame(
      Metode = c("K-Means", "Agglomerative Ward"),
      Silhouette_Score = c(m$km_sil, m$ag_sil),
      Davies_Bouldin_Index = c(m$km_dbi, m$ag_dbi)
    )
    datatable(tab, options = list(dom = "t"), rownames = FALSE) %>%
      formatRound(columns = 2:3, digits = 4)
  })
  output$metric_interpretation <- renderUI({
    m <- selected_models()
    better_sil <- if (m$km_sil >= m$ag_sil) "K-Means" else "Agglomerative Ward"
    better_dbi <- if (m$km_dbi <= m$ag_dbi) "K-Means" else "Agglomerative Ward"
    tagList(
      p(strong("Silhouette Score: "), "semakin tinggi nilainya, semakin baik pemisahan cluster. Pada k terpilih, nilai lebih tinggi diperoleh oleh ", better_sil, "."),
      p(strong("Davies-Bouldin Index: "), "semakin rendah nilainya, semakin baik kekompakan dan pemisahan cluster. Pada k terpilih, nilai lebih rendah diperoleh oleh ", better_dbi, "."),
      p("Perbedaan kecil antarmetode perlu dibaca sebagai performa yang relatif mirip, bukan perbedaan yang mutlak.")
    )
  })

  output$km_insights <- renderDT({
    tab <- make_insights(selected_models()$km_profile, mall_clean)
    datatable(tab, options = list(pageLength = 5, scrollX = TRUE), rownames = FALSE)
  })
  output$agg_insights <- renderDT({
    tab <- make_insights(selected_models()$ag_profile, mall_clean)
    datatable(tab, options = list(pageLength = 5, scrollX = TRUE), rownames = FALSE)
  })
}

shinyApp(ui = ui, server = server)
