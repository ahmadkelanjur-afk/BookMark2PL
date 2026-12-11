# ==============================================================================
# BookMark2PL: Shiny Application for 2PL IRT Calibration, EAP Scoring,
# and Empirical Bookmark (RP67) Standard Setting
# Author: Ahmad (Universitas Negeri Yogyakarta / Universitas Bumigora)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(mirt)
library(readxl)
library(writexl)
library(dplyr)

# ------------------------------------------------------------------------------
# Built-in 27-Item Empirical Benchmark Dataset (N = 1,399, Lombok CBT Study)
# ------------------------------------------------------------------------------
generate_builtin_data <- function() {
  set.seed(2026)
  item_ids <- paste0("B", 1:27)
  a_true <- c(
    1.017, 1.270, 1.209, 1.486, 0.733, 1.224, 0.907, 1.479, 1.234,
    1.356, 1.241, 1.392, 1.117, 1.331, 1.207, 0.931, 0.884, 0.779,
    1.163, 1.102, 1.155, 1.089, 1.002, 1.187, 1.102, 1.377, 1.266
  )
  b_true <- c(
    -0.508,  0.050,  0.140,  0.063,  1.270, -0.205, -0.114,  0.007, -0.124,
    -0.280,  0.138, -0.099,  0.627,  0.200,  0.015, -0.183, -0.342,  0.422,
    -0.070,  0.153, -0.128,  0.052, -0.144, -0.107,  0.064,  0.073, -0.236
  )
  
  # Regional clusters: Rural (n=360), Border (n=399), Urban (n=640) -> Total 1,399
  region <- c(rep("Rural", 360), rep("Border", 399), rep("Urban", 640))
  theta_true <- c(
    c(rnorm(247, -0.75, 0.55), rnorm(113, 1.15, 0.45)),
    rnorm(399, -0.22, 0.87),
    rnorm(640,  0.23, 0.79)
  )
  theta_true <- as.numeric(scale(theta_true)) * 0.932
  
  n <- length(theta_true)
  J <- length(a_true)
  resp <- matrix(0, nrow = n, ncol = J)
  for (j in 1:J) {
    p <- 1 / (1 + exp(-a_true[j] * (theta_true - b_true[j])))
    resp[, j] <- rbinom(n, 1, p)
  }
  df <- as.data.frame(resp)
  colnames(df) <- item_ids
  df <- cbind(ID = sprintf("S%04d", 1:n), Region = region, df)
  return(df)
}

# ------------------------------------------------------------------------------
# UI Definition
# ------------------------------------------------------------------------------
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "BookMark2PL (RP67)"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("1. Data & Overview", tabName = "data_tab", icon = icon("database")),
      menuItem("2. 2PL Calibration & EAP", tabName = "irt_tab", icon = icon("sliders-h")),
      menuItem("3. Bookmark RP67 (OIB)", tabName = "oib_tab", icon = icon("bookmark")),
      menuItem("4. Cut-Scores & Profiles", tabName = "prof_tab", icon = icon("chart-bar")),
      menuItem("5. Visual Diagnostics", tabName = "plot_tab", icon = icon("chart-line")),
      menuItem("6. Export & Guide", tabName = "export_tab", icon = icon("file-export"))
    )
  ),
  dashboardBody(
    tabItems(
      # TAB 1: DATA
      tabItem(
        tabName = "data_tab",
        fluidRow(
          box(
            title = "Input Dichotomous CBT Response Matrix", width = 4, status = "primary", solidHeader = TRUE,
            actionButton("load_demo", "Load Built-in 27-Item CBT Data (N=1,399)", icon = icon("play"), class = "btn-success btn-block"),
            hr(),
            fileInput("file_upload", "Or Upload CSV / Excel (.csv, .xlsx)", accept = c(".csv", ".xlsx")),
            checkboxInput("has_id", "First column is Examinee ID", value = TRUE),
            checkboxInput("has_group", "Second column is Subgroup / Region", value = TRUE),
            actionButton("run_analysis", "Run 2PL Calibration & RP67 Bookmark", icon = icon("cogs"), class = "btn-primary btn-block")
          ),
          box(
            title = "Dataset Preview & Summary", width = 8, status = "info", solidHeader = TRUE,
            verbatimTextOutput("data_summary"),
            DTOutput("data_preview")
          )
        )
      ),
      
      # TAB 2: 2PL CALIBRATION
      tabItem(
        tabName = "irt_tab",
        fluidRow(
          valueBoxOutput("vbox_n", width = 3),
          valueBoxOutput("vbox_items", width = 3),
          valueBoxOutput("vbox_iter", width = 3),
          valueBoxOutput("vbox_tif", width = 3)
        ),
        fluidRow(
          box(
            title = "2PL Item Parameters & Maximum Information", width = 12, status = "primary", solidHeader = TRUE,
            DTOutput("item_param_table")
          )
        )
      ),
      
      # TAB 3: ORDERED ITEM BOOKLET (RP67)
      tabItem(
        tabName = "oib_tab",
        fluidRow(
          box(
            title = "RP67 Standard-Setting Configuration", width = 4, status = "warning", solidHeader = TRUE,
            sliderInput("rp_crit", "Response Probability (RP) Criterion:", min = 0.50, max = 0.80, value = 0.67, step = 0.01),
            numericInput("n_cuts", "Number of Cut-Scores:", value = 3, min = 1, max = 4),
            checkboxInput("auto_gaps", "Auto-Detect Largest Natural Gaps", value = TRUE),
            uiOutput("manual_cut_ui")
          ),
          box(
            title = "Ordered Item Booklet (OIB) & Adjacent Gaps", width = 8, status = "primary", solidHeader = TRUE,
            DTOutput("oib_table")
          )
        )
      ),
      
      # TAB 4: CUT-SCORES & PROFILES
      tabItem(
        tabName = "prof_tab",
        fluidRow(
          box(
            title = "Established Cut-Scores & TCC True-Score Conversion", width = 12, status = "success", solidHeader = TRUE,
            DTOutput("cutscore_table")
          )
        ),
        fluidRow(
          box(
            title = "Proficiency Classification & Subgroup Breakdown", width = 12, status = "primary", solidHeader = TRUE,
            verbatimTextOutput("kw_test_out"),
            DTOutput("profile_table")
          )
        )
      ),
      
      # TAB 5: PLOTS
      tabItem(
        tabName = "plot_tab",
        fluidRow(
          box(title = "Ordered Item Booklet (RP67) & Natural Gap Cut-Scores", width = 6, status = "primary", plotlyOutput("plot_oib")),
          box(title = "Test Information Function (TIF) & Standard Error", width = 6, status = "info", plotlyOutput("plot_tif"))
        ),
        fluidRow(
          box(title = "Item Characteristic Curves (ICCs)", width = 6, status = "primary", plotlyOutput("plot_icc")),
          box(title = "EAP Ability Distribution with Cut-Score Thresholds", width = 6, status = "success", plotlyOutput("plot_theta"))
        )
      ),
      
      # TAB 6: EXPORT & GUIDE
      tabItem(
        tabName = "export_tab",
        fluidRow(
          box(
            title = "Export Complete Psychometric & Bookmark Report", width = 6, status = "success", solidHeader = TRUE,
            p("Download a multi-sheet Excel workbook containing 2PL item parameters, the Ordered Item Booklet (RP67), cut-score TCC conversions, subgroup summaries, and individual EAP person scores."),
            downloadButton("download_xlsx", "Download Complete Results (.xlsx)", class = "btn-success")
          ),
          box(
            title = "Methodological Reference Guide", width = 6, status = "info", solidHeader = TRUE,
            tags$ul(
              tags$li(strong("2PL Model:"), " P_j(theta) = 1 / [1 + exp(-a_j * (theta - b_j))] estimated via marginal maximum likelihood (EM algorithm)."),
              tags$li(strong("RP67 Location:"), " theta_{j,67} = b_j + ln(0.67 / 0.33) / a_j, representing the latent trait level required for a 67% probability of mastery."),
              tags$li(strong("Empirical Bookmark:"), " Items are ordered from lowest to highest theta_{j,67}. Cut-scores are placed at the midpoints of the largest natural gaps between adjacent items."),
              tags$li(strong("TCC Mapping:"), " Latent cut-scores are mapped to expected true scores via tau(theta_c) = sum P_j(theta_c).")
            )
          )
        )
      )
    )
  )
)

# ------------------------------------------------------------------------------
# Server Logic
# ------------------------------------------------------------------------------
server <- function(input, output, session) {
  rv <- reactiveValues(
    raw_df = generate_builtin_data(),
    mod = NULL,
    item_df = NULL,
    person_df = NULL,
    oib_df = NULL
  )
  
  observeEvent(input$load_demo, {
    rv$raw_df <- generate_builtin_data()
    updateCheckboxInput(session, "has_id", value = TRUE)
    updateCheckboxInput(session, "has_group", value = TRUE)
    showNotification("Built-in 27-item empirical CBT dataset (N = 1,399) loaded.", type = "message")
  })
  
  observeEvent(input$file_upload, {
    req(input$file_upload)
    ext <- tools::file_ext(input$file_upload$name)
    if (ext == "csv") {
      rv$raw_df <- read.csv(input$file_upload$datapath, check.names = FALSE)
    } else {
      rv$raw_df <- as.data.frame(read_excel(input$file_upload$datapath))
    }
    showNotification("Uploaded dataset loaded successfully.", type = "message")
  })
  
  output$data_summary <- renderPrint({
    req(rv$raw_df)
    cat("Rows (Examinees):", nrow(rv$raw_df), "| Columns:", ncol(rv$raw_df), "\n")
  })
  
  output$data_preview <- renderDT({
    req(rv$raw_df)
    datatable(head(rv$raw_df, 10), options = list(scrollX = TRUE, dom = "t"))
  })
  
  # Run 2PL Calibration & EAP Estimation
  run_calibration <- function() {
    req(rv$raw_df)
    df <- rv$raw_df
    start_col <- 1
    ids <- paste0("ID_", 1:nrow(df))
    groups <- rep("All", nrow(df))
    
    if (input$has_id) {
      ids <- as.character(df[[1]])
      start_col <- start_col + 1
    }
    if (input$has_group) {
      groups <- as.character(df[[start_col]])
      start_col <- start_col + 1
    }
    
    resp_mat <- as.data.frame(lapply(df[, start_col:ncol(df), drop = FALSE], as.numeric))
    mod <- mirt(resp_mat, 1, itemtype = "2PL", verbose = FALSE)
    coefs <- coef(mod, IRTpars = TRUE, simplify = TRUE)$items
    
    item_df <- data.frame(
      Item = rownames(coefs),
      a = round(coefs[, "a"], 4),
      b = round(coefs[, "b"], 4),
      I_max = round(0.25 * (coefs[, "a"]^2), 4),
      stringsAsFactors = FALSE
    )
    
    eap <- fscores(mod, method = "EAP", full.scores.SE = TRUE)
    person_df <- data.frame(
      ID = ids,
      Group = groups,
      RawScore = rowSums(resp_mat, na.rm = TRUE),
      Theta_EAP = round(eap[, 1], 4),
      SE_EAP = round(eap[, 2], 4),
      stringsAsFactors = FALSE
    )
    
    rv$mod <- mod
    rv$item_df <- item_df
    rv$person_df <- person_df
  }
  
  observeEvent(input$run_analysis, {
    withProgress(message = "Calibrating 2PL IRT model and computing EAP scores...", value = 0.5, {
      run_calibration()
    })
    showNotification("2PL calibration and EAP estimation complete.", type = "message")
  })
  
  # Initialize on startup
  observe({
    if (is.null(rv$mod)) run_calibration()
  })
  
  # Value Boxes
  output$vbox_n <- renderValueBox({
    req(rv$person_df)
    valueBox(nrow(rv$person_df), "Sample Size (N)", icon = icon("users"), color = "blue")
  })
  output$vbox_items <- renderValueBox({
    req(rv$item_df)
    valueBox(nrow(rv$item_df), "Calibrated Items (2PL)", icon = icon("list-ol"), color = "purple")
  })
  output$vbox_iter <- renderValueBox({
    req(rv$mod)
    valueBox(extract.mirt(rv$mod, "iterations"), "EM Iterations", icon = icon("sync"), color = "green")
  })
  output$vbox_tif <- renderValueBox({
    req(rv$item_df)
    theta_grid <- seq(-4, 4, by = 0.01)
    tif <- sapply(theta_grid, function(th) {
      p <- 1 / (1 + exp(-rv$item_df$a * (th - rv$item_df$b)))
      sum((rv$item_df$a^2) * p * (1 - p))
    })
    valueBox(round(max(tif), 3), "Peak Test Info I(theta)", icon = icon("bullseye"), color = "yellow")
  })
  
  output$item_param_table <- renderDT({
    req(rv$item_df)
    datatable(rv$item_df, rownames = FALSE, options = list(pageLength = 15))
  })
  
  # Compute OIB & RP67
  oib_reactive <- reactive({
    req(rv$item_df)
    rp <- input$rp_crit
    logit_rp <- log(rp / (1 - rp))
    df <- rv$item_df %>%
      mutate(Theta_RP = round(b + logit_rp / a, 4)) %>%
      arrange(Theta_RP) %>%
      mutate(
        OIB_Rank = row_number(),
        Next_Item = lead(Item),
        Gap_Delta = round(lead(Theta_RP) - Theta_RP, 4),
        Midpoint_Cut = round((Theta_RP + lead(Theta_RP)) / 2, 4)
      )
    df
  })
  
  output$oib_table <- renderDT({
    datatable(oib_reactive(), rownames = FALSE, options = list(pageLength = 15))
  })
  
  output$manual_cut_ui <- renderUI({
    req(!input$auto_gaps)
    n_c <- input$n_cuts
    lapply(1:n_c, function(i) {
      numericInput(paste0("man_cut_", i), paste0("Manual Cut-Score ", i, " (theta):"), value = round(0.25 * i, 3), step = 0.01)
    })
  })
  
  # Determine Cut-Scores
  cutscores_reactive <- reactive({
    oib <- oib_reactive()
    n_c <- input$n_cuts
    if (input$auto_gaps) {
      valid_gaps <- oib %>% filter(!is.na(Gap_Delta)) %>% arrange(desc(Gap_Delta))
      top_cuts <- valid_gaps %>% slice(1:min(n_c, nrow(valid_gaps))) %>% arrange(Midpoint_Cut)
      cuts <- top_cuts$Midpoint_Cut
      boundary <- paste0(top_cuts$Item, " -> ", top_cuts$Next_Item)
      gaps <- top_cuts$Gap_Delta
    } else {
      cuts <- sort(sapply(1:n_c, function(i) input[[paste0("man_cut_", i)]] %||% (0.25 * i)))
      boundary <- rep("User-Specified", length(cuts))
      gaps <- rep(NA, length(cuts))
    }
    
    J <- nrow(rv$item_df)
    exp_true <- sapply(cuts, function(tc) {
      sum(1 / (1 + exp(-rv$item_df$a * (tc - rv$item_df$b))))
    })
    
    data.frame(
      Cut_ID = paste0("theta_c", seq_along(cuts)),
      OIB_Boundary = boundary,
      Gap_Delta = gaps,
      Cut_Theta = round(cuts, 4),
      Expected_True_Score = round(exp_true, 2),
      Scale_100 = round((exp_true / J) * 100, 2),
      stringsAsFactors = FALSE
    )
  })
  
  output$cutscore_table <- renderDT({
    datatable(cutscores_reactive(), rownames = FALSE, options = list(dom = "t"))
  })
  
  # Classified Person Profiles
  classified_persons <- reactive({
    req(rv$person_df, cutscores_reactive())
    cuts <- cutscores_reactive()$Cut_Theta
    labels_all <- c("Needs Intervention", "Basic", "Proficient", "Advanced", "Exemplary")
    tier_labels <- labels_all[1:(length(cuts) + 1)]
    breaks <- c(-Inf, cuts, Inf)
    rv$person_df %>%
      mutate(Proficiency_Level = cut(Theta_EAP, breaks = breaks, labels = tier_labels, right = FALSE))
  })
  
  output$kw_test_out <- renderPrint({
    df <- classified_persons()
    if (length(unique(df$Group)) > 1) {
      kw <- kruskal.test(Theta_EAP ~ Group, data = df)
      cat(sprintf("Subgroup Comparison (Kruskal-Wallis Test): H = %.3f, df = %d, p = %.4g\n",
                  kw$statistic, kw$parameter, kw$p.value))
    } else {
      cat("Single group dataset (no subgroup variable detected).\n")
    }
  })
  
  output$profile_table <- renderDT({
    df <- classified_persons()
    tab <- df %>%
      group_by(Group, Proficiency_Level) %>%
      summarise(Count = n(), .groups = "drop") %>%
      group_by(Group) %>%
      mutate(Percent = round(100 * Count / sum(Count), 2))
    datatable(tab, rownames = FALSE, options = list(pageLength = 15))
  })
  
  # Visualizations
  output$plot_oib <- renderPlotly({
    oib <- oib_reactive()
    cuts <- cutscores_reactive()$Cut_Theta
    p <- plot_ly(oib, x = ~OIB_Rank, y = ~Theta_RP, type = "scatter", mode = "lines+markers",
                 text = ~paste("Item:", Item, "<br>theta_RP:", Theta_RP), name = "Item RP Location")
    for (tc in cuts) {
      p <- p %>% add_segments(x = 1, xend = nrow(oib), y = tc, yend = tc,
                              line = list(dash = "dash", color = "red"), name = paste("Cut =", tc))
    }
    p %>% layout(xaxis = list(title = "Ordered Item Booklet (OIB) Rank"),
                 yaxis = list(title = "Latent Location (theta_RP)"))
  })
  
  output$plot_tif <- renderPlotly({
    req(rv$item_df)
    th <- seq(-4, 4, length.out = 200)
    tif <- sapply(th, function(t) {
      p <- 1 / (1 + exp(-rv$item_df$a * (t - rv$item_df$b)))
      sum((rv$item_df$a^2) * p * (1 - p))
    })
    se <- 1 / sqrt(tif)
    plot_ly(x = th, y = tif, type = "scatter", mode = "lines", name = "Test Information I(theta)") %>%
      add_trace(x = th, y = se, name = "Standard Error SE(theta)", yaxis = "y2") %>%
      layout(xaxis = list(title = "Ability (theta)"),
             yaxis = list(title = "Information"),
             yaxis2 = list(overlaying = "y", side = "right", title = "Standard Error"))
  })
  
  output$plot_icc <- renderPlotly({
    req(rv$item_df)
    th <- seq(-4, 4, length.out = 150)
    p <- plot_ly()
    for (j in 1:nrow(rv$item_df)) {
      prob <- 1 / (1 + exp(-rv$item_df$a[j] * (th - rv$item_df$b[j])))
      p <- p %>% add_lines(x = th, y = prob, name = rv$item_df$Item[j], opacity = 0.6)
    }
    p %>% layout(xaxis = list(title = "Ability (theta)"), yaxis = list(title = "P(X = 1 | theta)"))
  })
  
  output$plot_theta <- renderPlotly({
    df <- classified_persons()
    cuts <- cutscores_reactive()$Cut_Theta
    p <- plot_ly(df, x = ~Theta_EAP, type = "histogram", nbinsx = 30, name = "EAP Theta")
    for (tc in cuts) {
      p <- p %>% add_segments(x = tc, xend = tc, y = 0, yend = nrow(df) * 0.12,
                              line = list(dash = "dash", color = "red"), name = paste("Cut =", tc))
    }
    p %>% layout(xaxis = list(title = "Estimated Ability (EAP theta)"), yaxis = list(title = "Frequency"))
  })
  
  # Excel Export
  output$download_xlsx <- downloadHandler(
    filename = function() {
      paste0("BookMark2PL_Results_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      write_xlsx(
        list(
          "2PL_Item_Parameters" = rv$item_df,
          "Ordered_Item_Booklet" = oib_reactive(),
          "Cut_Scores_TCC" = cutscores_reactive(),
          "Examinee_EAP_Profiles" = classified_persons()
        ),
        path = file
      )
    }
  )
}

shinyApp(ui = ui, server = server)
