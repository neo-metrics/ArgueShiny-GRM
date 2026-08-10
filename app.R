library(shiny)
library(bslib)
library(mirt)
library(DT)
library(readxl)

# --- UI (User Interface) ---
ui <- page_sidebar(
  title = "ArgueShiny: GRM Assessment for Argumentation Skills",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  
  sidebar = sidebar(
    title = "Data Management",
    fileInput("file_data", "Upload Data File (CSV / XLSX)",
              accept = c(".csv", ".xlsx", ".xls",
                         "text/csv", 
                         "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
                         "application/vnd.ms-excel")),
    helpText("Data Format: Rows = Respondents/Students, Columns = Argumentation Assessment Items (Scored 1-5)."),
    hr(),
    actionButton("btn_analisis", "Run GRM Estimation", class = "btn-primary w-100"),
    hr(),
    div(class = "text-muted small text-center",
        p("Developed by:", style = "margin-bottom: 2px; font-weight: bold;"),
        p("Febrian Solikhin", style = "margin-bottom: 0;"),
        p("Antuni Wiyarsi", style = "margin-bottom: 0;"),
        p("Ali Muhson", style = "margin-bottom: 0;")
    )
  ),
  
  navset_card_tab(
    nav_panel(
      title = "Argumentation Rubric Guide",
      div(class = "p-3",
          p("Reference rubric for polytomous argumentation scoring based on Claim, Evidence, Reasoning, and Rebuttal (CER+R) framework:"),
          DTOutput("tabel_rubrik")
      )
    ),
    nav_panel(
      title = "Item Fit Analysis",
      div(class = "p-3",
          div(class = "d-flex justify-content-between align-items-center mb-3",
              p(class = "mb-0", "Orlando & Thissen (2000) S-X2 Item Fit statistic. Items with p < 0.05 are flagged as misfitting and automatically excluded."),
              downloadButton("dl_item_fit", "Download Item Fit (CSV)", class = "btn-success btn-sm")
          ),
          DTOutput("tabel_fit")
      )
    ),
    nav_panel(
      title = "Item Parameters & Reliability",
      div(class = "p-3",
          uiOutput("card_reliability"),
          br(),
          div(class = "d-flex justify-content-between align-items-center mb-3",
              p(class = "mb-0", "Table of estimated item parameters for retained (fit) items: Discrimination (a) and Thresholds (b1-b4)."),
              downloadButton("dl_item_params", "Download Item Parameters (CSV)", class = "btn-success btn-sm")
          ),
          DTOutput("tabel_parameter")
      )
    ),
    nav_panel(
      title = "Category Characteristic Curves (CCC)",
      div(class = "p-3",
          div(class = "d-flex justify-content-between align-items-center mb-3",
              uiOutput("select_item_ui"),
              downloadButton("dl_ccc_plot", "Download CCC Plot (PNG)", class = "btn-success btn-sm")
          ),
          plotOutput("plot_ccc", height = "450px")
      )
    ),
    nav_panel(
      title = "Test Information Function (TIF)",
      div(class = "p-3",
          div(class = "d-flex justify-content-between align-items-center mb-3",
              p(class = "mb-0", "The Test Information Function (TIF) and Standard Error (SE) curves calculated from retained fit items."),
              downloadButton("dl_tif_plot", "Download TIF Plot (PNG)", class = "btn-success btn-sm")
          ),
          plotOutput("plot_tif", height = "450px")
      )
    ),
    nav_panel(
      title = "Theta Distribution",
      div(class = "p-3",
          div(class = "d-flex justify-content-between align-items-center mb-3",
              p(class = "mb-0", "Histogram and density plot representing the distribution of estimated argumentation ability (\u03b8) across all respondents."),
              downloadButton("dl_theta_dist_plot", "Download Density Plot (PNG)", class = "btn-success btn-sm")
          ),
          plotOutput("plot_theta_dist", height = "450px")
      )
    ),
    nav_panel(
      title = "Individual Theta Scores",
      div(class = "p-3",
          div(class = "d-flex justify-content-between align-items-center mb-3",
              p(class = "mb-0", "Estimated latent argumentation ability (\u03b8 / Theta) calculated from retained fit items."),
              downloadButton("dl_theta_scores", "Download Theta Scores (CSV)", class = "btn-success btn-sm")
          ),
          DTOutput("tabel_theta")
      )
    ),
    nav_panel(
      title = "About & Citation",
      div(class = "p-4",
          h4("ArgueShiny Application"),
          p("An interactive R Shiny application for polytomous argumentation assessment using the Graded Response Model (GRM)."),
          hr(),
          h5("Developers:"),
          tags$ul(
            tags$li(tags$b("Febrian Solikhin"), " - Lead Developer & Doctoral Researcher"),
            tags$li(tags$b("Antuni Wiyarsi"), " - Academic Advisor / Contributor"),
            tags$li(tags$b("Ali Muhson"), " - Academic Advisor / Contributor")
          ),
          br(),
          h5("How to Cite:"),
          div(class = "p-3 bg-light border rounded",
              p(style = "font-family: monospace; margin-bottom: 0;",
                "Solikhin, F., Wiyarsi, A., & Muhson, A. (2026). ArgueShiny: A Graded Response Model-Based Interactive Application for Assessing Polytomous Argumentation Skills [Computer software]."
              )
          )
      )
    )
  )
)

# --- SERVER ---
server <- function(input, output, session) {
  
  # Tab 1: Static Argumentation Rubric Table
  output$tabel_rubrik <- renderDT({
    rubric_data <- data.frame(
      Score = 1:5,
      Component = c(
        "Claim Only",
        "Claim + Evidence",
        "Claim + Evidence + Weak Reasoning",
        "Claim + Evidence + Strong Reasoning",
        "Claim + Evidence + Strong Reasoning + Rebuttal"
      ),
      Operational_Description = c(
        "Presents a claim or statement without supporting evidence or reasoning.",
        "Presents a claim supported by empirical evidence/data, but lacks explanatory reasoning.",
        "Presents a claim, evidence, and reasoning, but the reasoning is overly general, vague, or weak.",
        "Presents a valid claim, solid empirical evidence, and clear, specific, and scientifically sound reasoning.",
        "Presents a valid claim, solid evidence, strong reasoning, and addresses a counter-argument/rebuttal."
      )
    )
    datatable(rubric_data, options = list(pageLength = 5, dom = 't'), rownames = FALSE)
  })
  
  # Reactive Data: Reads uploaded CSV or XLSX file and cleans missing values (NA)
  data_respon <- reactive({
    if (is.null(input$file_data)) {
      set.seed(123)
      data.frame(
        Item_1 = sample(1:5, 100, replace = TRUE, prob = c(0.1, 0.2, 0.4, 0.2, 0.1)),
        Item_2 = sample(1:5, 100, replace = TRUE, prob = c(0.15, 0.25, 0.3, 0.2, 0.1)),
        Item_3 = sample(1:5, 100, replace = TRUE, prob = c(0.05, 0.15, 0.35, 0.3, 0.15)),
        Item_4 = sample(1:5, 100, replace = TRUE, prob = c(0.2, 0.3, 0.3, 0.15, 0.05)),
        Item_5 = sample(1:5, 100, replace = TRUE, prob = c(0.1, 0.2, 0.3, 0.25, 0.15))
      )
    } else {
      ext <- tools::file_ext(input$file_data$name)
      df <- if (ext %in% c("xlsx", "xls")) {
        readxl::read_excel(input$file_data$datapath)
      } else if (ext == "csv") {
        read.csv(input$file_data$datapath, check.names = FALSE)
      } else {
        stop("Unsupported file format. Please upload a .csv or .xlsx file.")
      }
      
      df_clean <- na.omit(df)
      if (nrow(df_clean) < nrow(df)) {
        showNotification(
          paste("Removed", nrow(df) - nrow(df_clean), "rows containing missing values (NA)."),
          type = "warning", duration = 5
        )
      }
      df_clean
    }
  })
  
  # Step 1: Initial Model Estimation
  initial_model <- eventReactive(input$btn_analisis, {
    df <- as.data.frame(data_respon())
    mirt(df, model = 1, itemtype = 'graded', verbose = FALSE)
  }, ignoreNULL = FALSE)
  
  # Step 2: Calculate Item Fit Statistics (S-X2)
  item_fit_df <- reactive({
    fit_init <- initial_model()
    fit_stats <- itemfit(fit_init, method = 'S_X2', verbose = FALSE)
    fit_stats$Status <- ifelse(!is.na(fit_stats$p.S_X2) & fit_stats$p.S_X2 < 0.05, 
                               "Misfit (Excluded)", "Fit (Retained)")
    fit_stats$S_X2 <- round(fit_stats$S_X2, 3)
    fit_stats$p.S_X2 <- round(fit_stats$p.S_X2, 4)
    fit_stats
  })
  
  output$tabel_fit <- renderDT({
    datatable(item_fit_df(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$dl_item_fit <- downloadHandler(
    filename = function() { paste0("Item_Fit_Analysis_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(item_fit_df(), file, row.names = FALSE) }
  )
  
  # Step 3: Filter Dataset (Fit Items Only)
  clean_data <- reactive({
    df <- as.data.frame(data_respon())
    fit_res <- item_fit_df()
    retained_items <- fit_res$item[fit_res$Status == "Fit (Retained)"]
    if (length(retained_items) == 0) {
      showNotification("Warning: All items were flagged as misfitting. Retaining all items.", type = "warning")
      return(df)
    }
    df[, retained_items, drop = FALSE]
  })
  
  # Step 4: Refit Final Model
  final_model <- reactive({
    df_clean <- clean_data()
    mirt(df_clean, model = 1, itemtype = 'graded', verbose = FALSE)
  })
  
  # Output: Marginal Reliability Badge/Card
  output$card_reliability <- renderUI({
    fit <- final_model()
    rel_val <- round(as.numeric(marginal_rxx(fit)), 3)
    
    div(class = "alert alert-info d-flex align-items-center justify-content-between mb-0",
        div(
          h5(class = "mb-1", paste("Marginal Reliability (\u0153):", rel_val)),
          p(class = "mb-0 text-muted", "Empirical reliability coefficient based on Item Response Theory.")
        ),
        span(class = ifelse(rel_val >= 0.7, "badge bg-success fs-6", "badge bg-warning fs-6"),
             ifelse(rel_val >= 0.7, "High Reliability", "Moderate/Low Reliability"))
    )
  })
  
  # Final Item Parameters
  item_params_df <- reactive({
    fit <- final_model()
    coef_matrix <- coef(fit, IRTpars = TRUE, simplify = TRUE)$items
    as.data.frame(round(coef_matrix, 3))
  })
  
  output$tabel_parameter <- renderDT({
    datatable(item_params_df(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$dl_item_params <- downloadHandler(
    filename = function() { paste0("GRM_Fit_Item_Parameters_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(item_params_df(), file, row.names = TRUE) }
  )
  
  # CCC Plot Dropdown
  output$select_item_ui <- renderUI({
    df_clean <- clean_data()
    selectInput("selected_item", "Select Assessment Item (Fit Items Only):", choices = colnames(df_clean))
  })
  
  # CCC Plot Helper (Diperbaiki dengan print() untuk grafik Lattice)
  draw_ccc_plot <- function() {
    req(input$selected_item)
    fit <- final_model()
    item_idx <- match(input$selected_item, colnames(clean_data()))
    
    p <- itemplot(fit, item = item_idx, type = 'trace', 
                  main = paste("Category Characteristic Curves -", input$selected_item))
    print(p) # Wajib menggunakan print() agar grafik Lattice tercetak ke file PNG
  }
  
  output$plot_ccc <- renderPlot({ draw_ccc_plot() })
  
  # Download Handler: CCC Plot (300 DPI PNG)
  output$dl_ccc_plot <- downloadHandler(
    filename = function() { 
      clean_item_name <- gsub("[^A-Za-z0-9_]", "_", input$selected_item)
      paste0("CCC_Plot_", clean_item_name, "_", Sys.Date(), ".png") 
    },
    content = function(file) {
      png(file, width = 2400, height = 1600, res = 300)
      draw_ccc_plot()
      dev.off()
    }
  )
  
  # TIF Plot Helper & Render
  draw_tif_plot <- function() {
    fit <- final_model()
    Theta <- matrix(seq(-8, 8, length.out = 1000))
    info <- testinfo(fit, Theta)
    se <- 1 / sqrt(info)
    
    diff_val <- info - se
    sign_changes <- which(diff(sign(diff_val)) != 0)
    
    intersect_theta <- numeric(length(sign_changes))
    intersect_val <- numeric(length(sign_changes))
    
    for (i in seq_along(sign_changes)) {
      idx <- sign_changes[i]
      t1 <- Theta[idx]; t2 <- Theta[idx + 1]
      d1 <- diff_val[idx]; d2 <- diff_val[idx + 1]
      intersect_theta[i] <- t1 - d1 * (t2 - t1) / (d2 - d1)
      intersect_val[i] <- 1 / sqrt(testinfo(fit, matrix(intersect_theta[i])))
    }
    
    plot(Theta, info, type = "l", col = "darkgreen", lwd = 2,
         ylim = c(0, max(c(info, se[se < 5]), na.rm = TRUE)),
         main = "Test Information Function (TIF) and Standard Error (SE) [Fit Items Only]",
         xlab = expression(paste("Argumentation Ability (", theta, ")")),
         ylab = "Information / Standard Error")
    lines(Theta, se, col = "red", lwd = 2, lty = 2)
    abline(h = 1, col = "gray60", lty = 3)
    
    if (length(intersect_theta) > 0) {
      points(intersect_theta, intersect_val, col = "blue", pch = 19, cex = 1.5)
      abline(v = intersect_theta, col = "blue", lty = 3)
      text(intersect_theta, intersect_val, 
           labels = paste0("  \u03b8 = ", round(intersect_theta, 2)), 
           pos = 3, col = "blue", font = 2)
    }
    
    legend("topright", 
           legend = c("Test Information", "Standard Error (SE)", "Cutoff Threshold (I=1)", "Intersection"),
           col = c("darkgreen", "red", "gray60", "blue"), 
           lty = c(1, 2, 3, NA), pch = c(NA, NA, NA, 19), lwd = c(2, 2, 1, NA))
  }
  
  output$plot_tif <- renderPlot({ draw_tif_plot() })
  
  output$dl_tif_plot <- downloadHandler(
    filename = function() { paste0("TIF_Plot_Fit_Items_", Sys.Date(), ".png") },
    content = function(file) {
      png(file, width = 2400, height = 1600, res = 300)
      draw_tif_plot()
      dev.off()
    }
  )
  
  # Theta Distribution Plot Helper
  draw_theta_dist_plot <- function() {
    fit <- final_model()
    scores <- fscores(fit)
    
    hist(scores[, "F1"], probability = TRUE,
         main = "Density Distribution of Latent Argumentation Ability (\u03b8)",
         xlab = expression(paste("Argumentation Ability (", theta, ")")),
         col = "#d0e1fd", border = "#2c3e50", breaks = 15)
    lines(density(scores[, "F1"]), col = "#1a5276", lwd = 3)
    abline(v = mean(scores[, "F1"]), col = "red", lty = 2, lwd = 2)
    legend("topright", legend = c("Density Curve", paste("Mean \u03b8 =", round(mean(scores[, "F1"]), 3))),
           col = c("#1a5276", "red"), lty = c(1, 2), lwd = c(3, 2))
  }
  
  output$plot_theta_dist <- renderPlot({ draw_theta_dist_plot() })
  
  output$dl_theta_dist_plot <- downloadHandler(
    filename = function() { paste0("Theta_Distribution_", Sys.Date(), ".png") },
    content = function(file) {
      png(file, width = 2400, height = 1600, res = 300)
      draw_theta_dist_plot()
      dev.off()
    }
  )
  
  # Individual Theta Scores
  theta_scores_df <- reactive({
    fit <- final_model()
    df_clean <- clean_data()
    scores <- fscores(fit, full.scores.SE = TRUE)
    
    data.frame(
      Respondent_ID = paste0("Respondent_", 1:nrow(df_clean)),
      Theta_Ability = round(scores[, "F1"], 3),
      SE_Theta = round(scores[, "SE_F1"], 3)
    )
  })
  
  output$tabel_theta <- renderDT({
    datatable(theta_scores_df(), options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$dl_theta_scores <- downloadHandler(
    filename = function() { paste0("Individual_Theta_Scores_", Sys.Date(), ".csv") },
    content = function(file) { write.csv(theta_scores_df(), file, row.names = FALSE) }
  )
}

# --- RUN APPLICATION ---
shinyApp(ui = ui, server = server)