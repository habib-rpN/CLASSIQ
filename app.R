# ==============================================================================
# CLASSIQ v1.1: Classical Test Theory, Attenuation Correction & Test Equating
# ==============================================================================

library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(ggplot2)
library(readxl)
library(writexl)

source("R/ctt_engine.R")

# Custom inline SVG Logo for Header & Home Banner
app_logo_svg <- HTML('
  <svg width="26" height="26" viewBox="0 0 32 32" style="vertical-align: middle; margin-right: 8px;">
    <circle cx="16" cy="16" r="14" fill="#ffffff" fill-opacity="0.18" stroke="#ffffff" stroke-width="2"/>
    <path d="M8 22 C12 22, 14 10, 24 9" stroke="#2ecc71" stroke-width="3" fill="none" stroke-linecap="round"/>
    <circle cx="16" cy="15.5" r="2.8" fill="#ffffff"/>
  </svg>
')

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    title = tagList(app_logo_svg, span("CLASSIQ", style = "font-weight: 700; letter-spacing: 0.5px;"), tags$small(" v1.0", style = "font-size: 12px; opacity: 0.85;")),
    titleWidth = 260
  ),
  dashboardSidebar(
    width = 260,
    sidebarMenu(
      id = "tabs",
      menuItem("Home & User Guide", tabName = "tab_home", icon = icon("home")),
      menuItem("1. Classical Calibration", tabName = "tab_calib", icon = icon("check-square")),
      menuItem("2. Reliability & Attenuation", tabName = "tab_rel", icon = icon("sliders-h")),
      menuItem("3. Test Equating Comparison", tabName = "tab_eq", icon = icon("balance-scale")),
      menuItem("4. Diagnostic Interpretation", tabName = "tab_diag", icon = icon("stethoscope")),
      menuItem("5. Score Reports & Export", tabName = "tab_rep", icon = icon("file-export"))
    ),
    hr(),
    div(style = "padding: 0 15px;",
        h5(strong("Primary Dataset (Form X)")),
        fileInput("upload_xlsx", "Upload Excel (.xlsx)", accept = ".xlsx"),
        helpText("Required sheets: 'Respon' (A-E or 0/1) & 'Kunci' (answer key row)."),
        actionButton("load_demo", "Load Built-in Demo (N = 151)", icon = icon("database"),
                     class = "btn-primary btn-block"),
        br(),
        div(style = "background: rgba(255,255,255,0.08); padding: 8px 10px; border-radius: 4px; font-size: 12px; color: #ecf0f1;",
            strong("Active Data: "), textOutput("sidebar_data_status", inline = TRUE))
    )
  ),
  dashboardBody(
    tags$head(tags$style(HTML("
      .callout-note {
        background-color: #f8f9fa;
        border-left: 4px solid #3c8dbc;
        padding: 10px 12px;
        margin-top: 10px;
        font-size: 12.5px;
        color: #444;
        border-radius: 3px;
      }
      .workflow-card {
        background: #f4f6f9;
        border: 1px solid #dce1e7;
        border-radius: 6px;
        padding: 12px;
        text-align: center;
      }
    "))),
    tabItems(
      # ------------------------------------------------------------------------
      # TAB 0: HOME, METHODOLOGY & SYSTEM ENVIRONMENT (BALANCED 2-COLUMN LAYOUT)
      # ------------------------------------------------------------------------
      tabItem(tabName = "tab_home",
              fluidRow(
                # Left Column (Width 7): Architecture, Data Schema & Analytical Workflow
                column(width = 7,
                       box(title = "Psychometric Architecture & Core Formulations", width = NULL, status = "primary", solidHeader = TRUE,
                           p(style = "font-size: 14px; color: #34495e;",
                             strong("CLASSIQ"), " (Classical Item, Attenuation, and Score-Equating Interactive Suite) provides an integrated, reproducible R Shiny environment for dichotomous Classical Test Theory (CTT) calibration, measurement error modeling, and multi-method test equating."),
                           tags$table(class = "table table-striped table-condensed", style = "font-size: 13px;",
                                      tags$thead(tags$tr(tags$th("Module"), tags$th("Implemented Estimator / Method"), tags$th("Key Output"))),
                                      tags$tbody(
                                        tags$tr(tags$td(strong("1. Calibration")), tags$td("Item difficulty (p), pBis, biserial, & distractor trace"), tags$td("Automated revision flags")),
                                        tags$tr(tags$td(strong("2. Precision")), tags$td("Cronbach's α, McDonald's ω, Lord's CSEM, & r_xy / √(r_xx·r_yy)"), tags$td("Disattenuated r & SB curve")),
                                        tags$tr(tags$td(strong("3. Equating")), tags$td("Identity, Mean, Linear, & Log-Linear Equipercentile"), tags$td("EG & Chained NEAT SEE/RMSD")),
                                        tags$tr(tags$td(strong("4. Reporting")), tags$td("True-score 95% CI bands (X ± 1.96·SEM)"), tags$td("5-sheet Excel & score cards"))
                                      ))
                       ),
                       box(title = "Input Workbook Specification (.xlsx)", width = NULL, status = "info", solidHeader = TRUE,
                           p("Upload an Excel file containing two sheets: ", code("Respon"), " (examinee responses A–E or binary 0/1) and ", code("Kunci"), " (single row of answer keys)."),
                           tags$table(class = "table table-bordered table-condensed", style = "font-size: 12.5px;",
                                      tags$thead(tags$tr(tags$th("Sheet Name"), tags$th("Row Description"), tags$th("B1"), tags$th("B2"), tags$th("B3"), tags$th("..."), tags$th("B30"))),
                                      tags$tbody(
                                        tags$tr(tags$td(code("Respon")), tags$td("Examinee 1"), tags$td("A"), tags$td("C"), tags$td("B"), tags$td("..."), tags$td("D")),
                                        tags$tr(tags$td(code("Respon")), tags$td("Examinee 2"), tags$td("B"), tags$td("C"), tags$td("A"), tags$td("..."), tags$td("D")),
                                        tags$tr(tags$td(code("Kunci")), tags$td("Answer Key (Row 1)"), tags$td("A"), tags$td("D"), tags$td("B"), tags$td("..."), tags$td("D"))
                                      )),
                           div(class = "callout-note",
                               strong("Built-in Empirical Benchmark: "), "The default demo dataset (N = 151 examinees, 30 items) loads automatically at startup for immediate verification.")
                       ),
                       box(title = "Recommended Analytical Sequence", width = NULL, status = "success", solidHeader = TRUE,
                           tags$ol(style = "padding-left: 18px; line-height: 1.65; font-size: 13px; margin-bottom: 0;",
                                   tags$li(strong("Inspect Items (Tab 1):"), " Adjust difficulty (p) and discrimination thresholds and inspect empirical ICC trace lines."),
                                   tags$li(strong("Evaluate Precision (Tab 2):"), " Check α, ω, Lord's CSEM, Spearman-Brown length, and attenuation correction."),
                                   tags$li(strong("Compare Equating (Tab 3):"), " Contrast Mean, Linear, and Equipercentile conversions under EG or NEAT."),
                                   tags$li(strong("Review Diagnostics & Export (Tabs 4–5):"), " Obtain automated item disposition and download multi-sheet reports.")
                           )
                       )
                ),
                # Right Column (Width 5): Full-Height Computational Environment
                column(width = 5,
                       box(title = "Computational Environment (R Session Info)", width = NULL, status = "primary", solidHeader = TRUE,
                           p(style = "font-size: 12.5px; color: #555; margin-bottom: 8px;",
                             "Exact runtime and package versions for publication reproducibility:"),
                           div(style = "height: 672px; overflow-y: auto; font-size: 11px; background: #f8f9fa; border: 1px solid #e1e4e8; border-radius: 4px;",
                               verbatimTextOutput("session_info_box"))
                       )
                )
              )
      ),
      
      # ------------------------------------------------------------------------
      # TAB 1: CLASSICAL ITEM & DISTRACTOR CALIBRATION
      # ------------------------------------------------------------------------
      tabItem(tabName = "tab_calib",
              fluidRow(
                box(title = "Psychometric Threshold Controls", width = 4, status = "primary", solidHeader = TRUE,
                    sliderInput("p_range", "Acceptable Difficulty (p) Range:", min = 0, max = 1, value = c(0.20, 0.80), step = 0.05),
                    sliderInput("disc_min", "Minimum Discrimination Threshold:", min = 0.05, max = 0.50, value = 0.20, step = 0.05),
                    selectInput("disc_type", "Discrimination Index:", choices = c("Point-Biserial (pBis)" = "pBis", "Biserial (bis)" = "bis")),
                    sliderInput("dist_prop", "Min Distractor Selection Proportion:", min = 0.01, max = 0.15, value = 0.05, step = 0.01),
                    div(class = "callout-note",
                        strong("Methodological Note: "), "Point-biserial (pBis) treats item responses as strictly binary, whereas biserial (bis) estimates correlation assuming an underlying normal latent trait. Distractors chosen by < 5% of examinees or showing positive biserial correlations are flagged for revision."),
                    hr(),
                    uiOutput("item_selector_ui")
                ),
                box(title = "Empirical Item Characteristic Curve (CTT-ICC)", width = 8, status = "info", solidHeader = TRUE,
                    plotlyOutput("plot_icc", height = "380px")
                )
              ),
              fluidRow(
                box(title = "Item Calibration & Automated Decision Table", width = 12, status = "primary", solidHeader = TRUE,
                    DTOutput("tbl_items")
                )
              )
      ),
      
      # ------------------------------------------------------------------------
      # TAB 2: RELIABILITY, CSEM & ATTENUATION CORRECTION
      # ------------------------------------------------------------------------
      tabItem(tabName = "tab_rel",
              fluidRow(
                valueBoxOutput("vbox_alpha", width = 3),
                valueBoxOutput("vbox_omega", width = 3),
                valueBoxOutput("vbox_sem", width = 3),
                valueBoxOutput("vbox_ci", width = 3)
              ),
              fluidRow(
                box(title = "Correction for Attenuation Calculator", width = 6, status = "primary", solidHeader = TRUE,
                    p("Estimate the true-score correlation between Test X and Criterion/Test Y after removing measurement error attenuation:"),
                    sliderInput("r_xy", "Observed Correlation (r_xy):", min = -0.95, max = 0.95, value = 0.55, step = 0.01),
                    sliderInput("r_yy", "Criterion/Test Y Reliability (r_yy'):", min = 0.10, max = 0.99, value = 0.80, step = 0.01),
                    checkboxInput("override_rxx", "Manually override Test X reliability (r_xx')", value = FALSE),
                    conditionalPanel(
                      condition = "input.override_rxx == true",
                      sliderInput("r_xx_manual", "Manual r_xx':", min = 0.10, max = 0.99, value = 0.82, step = 0.01)
                    ),
                    div(style = "overflow-x: auto;", tableOutput("tbl_attenuation")),
                    div(class = "callout-note",
                        strong("Interpretation: "), "Disattenuated r represents the theoretical correlation if both instruments were measured without random error.")
                ),
                box(title = "Spearman-Brown Test Length Prophecy", width = 6, status = "info", solidHeader = TRUE,
                    sliderInput("sb_max_items", "Simulate Test Length Up To (Items):", min = 20, max = 120, value = 60, step = 5),
                    plotlyOutput("plot_sb", height = "270px")
                )
              ),
              fluidRow(
                box(title = "Conditional Standard Error of Measurement (Lord's CSEM Profile)", width = 12, status = "primary",
                    plotlyOutput("plot_csem", height = "260px")
                )
              )
      ),
      
      # ------------------------------------------------------------------------
      # TAB 3: TEST EQUATING & METHOD COMPARISON
      # ------------------------------------------------------------------------
      tabItem(tabName = "tab_eq",
              fluidRow(
                box(title = "Equating Design & Form Y Source", width = 4, status = "primary", solidHeader = TRUE,
                    selectInput("eq_design", "Equating Data Collection Design:",
                                choices = c("Equivalent Groups (EG)" = "EG",
                                            "Non-Equivalent Anchor Test (NEAT - Chained)" = "NEAT")),
                    radioButtons("form_y_mode", "Form Y (Target Scale) Source:",
                                 choices = c("Built-in Empirical Simulation (Seeded)" = "sim",
                                             "Upload Custom Form Y (.xlsx)" = "upload")),
                    conditionalPanel(
                      condition = "input.form_y_mode == 'sim'",
                      numericInput("eq_seed", "Demo Form Y Random Seed:", value = 2026, min = 1, max = 99999)
                    ),
                    conditionalPanel(
                      condition = "input.form_y_mode == 'upload'",
                      fileInput("upload_form_y", "Upload Form Y Excel (.xlsx)", accept = ".xlsx")
                    ),
                    div(class = "callout-note",
                        strong("Design Guidance: "), "Use EG when forms are randomly spiraled to equivalent examinee samples. Use NEAT when groups differ in ability and share common anchor items (default: first 10 items).")
                ),
                box(title = "Equating Method Comparison Summary (SEE & RMSD)", width = 8, status = "info", solidHeader = TRUE,
                    DTOutput("tbl_eq_summary")
                )
              ),
              fluidRow(
                box(title = "Score Conversion Functions (Form X to Form Y Scale)", width = 7, status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_eq_conv", height = "330px")
                ),
                box(title = "Standard Error of Equating (SEE) Profile", width = 5, status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_eq_see", height = "330px")
                )
              )
      ),
      
      # ------------------------------------------------------------------------
      # TAB 4: AUTOMATED DIAGNOSTIC INTERPRETATION
      # ------------------------------------------------------------------------
      tabItem(tabName = "tab_diag",
              fluidRow(
                box(title = "Automated Psychometric Quality Assessment", width = 12, status = "success", solidHeader = TRUE,
                    h4(strong("1. Internal Consistency & Measurement Precision")),
                    textOutput("diag_rel_text"),
                    hr(),
                    h4(strong("2. Item Bank Disposition Summary")),
                    tableOutput("tbl_diag_counts"),
                    hr(),
                    h4(strong("3. Flagged Items Requiring Immediate Revision or Removal")),
                    verbatimTextOutput("diag_flagged_items")
                )
              )
      ),
      
      # ------------------------------------------------------------------------
      # TAB 5: INSTITUTIONAL & INDIVIDUAL REPORTING
      # ------------------------------------------------------------------------
      tabItem(tabName = "tab_rep",
              fluidRow(
                box(title = "Export Complete Institutional & Individual Reports", width = 12, status = "primary", solidHeader = TRUE,
                    fluidRow(
                      column(8,
                             p("Download a multi-sheet Excel workbook containing ", strong("Reliability Summary"), ", ", strong("Item Calibration Decisions"), ", ", strong("Equating Comparison & Concordance"), ", and ", strong("Individual Examinee Score Cards"), " (with 95% True-Score Confidence Intervals)."),
                             div(class = "callout-note", style = "margin-top: 0;",
                                 strong("Reporting Scope: "), "Designed for both institutional test-bank quality assurance and individual examinee feedback.")
                      ),
                      column(4, style = "display: flex; align-items: center; justify-content: flex-end; padding-top: 12px;",
                             downloadButton("download_excel", "Download Complete Excel Report (.xlsx)", class = "btn-success btn-lg"))
                    )
                )
              ),
              fluidRow(
                box(title = "Individual Examinee Score Cards (with 95% SEM Confidence Bands)", width = 12, status = "info", solidHeader = TRUE,
                    DTOutput("tbl_individual")
                )
              )
      )
    )
  )
)

server <- function(input, output, session) {
  
  raw_data_reactive <- reactiveVal(NULL)
  
  observe({
    if (is.null(raw_data_reactive()) && file.exists("data/demo_ctt.xlsx")) {
      resp <- read_excel("data/demo_ctt.xlsx", sheet = "Respon")
      kunci <- read_excel("data/demo_ctt.xlsx", sheet = "Kunci")
      raw_data_reactive(list(resp = resp, kunci = kunci, label = "Demo (N = 151, k = 30)"))
    }
  })
  
  observeEvent(input$load_demo, {
    req(file.exists("data/demo_ctt.xlsx"))
    resp <- read_excel("data/demo_ctt.xlsx", sheet = "Respon")
    kunci <- read_excel("data/demo_ctt.xlsx", sheet = "Kunci")
    raw_data_reactive(list(resp = resp, kunci = kunci, label = "Demo (N = 151, k = 30)"))
    showNotification("Built-in Demo Dataset (N = 151, 30 items) loaded.", type = "message")
  })
  
  observeEvent(input$upload_xlsx, {
    req(input$upload_xlsx)
    tryCatch({
      resp <- read_excel(input$upload_xlsx$datapath, sheet = "Respon")
      kunci <- read_excel(input$upload_xlsx$datapath, sheet = "Kunci")
      raw_data_reactive(list(resp = resp, kunci = kunci, label = paste0(input$upload_xlsx$name, " (N = ", nrow(resp), ")")))
      showNotification("Custom Excel dataset successfully loaded.", type = "message")
    }, error = function(e) {
      showNotification(paste("Error reading file:", e$message), type = "error")
    })
  })
  
  output$sidebar_data_status <- renderText({
    req(raw_data_reactive())
    raw_data_reactive()$label
  })
  
  scored_reactive <- reactive({
    req(raw_data_reactive())
    score_dichotomous(raw_data_reactive()$resp, raw_data_reactive()$kunci)
  })
  
  calib_reactive <- reactive({
    req(scored_reactive())
    run_ctt_calibration(
      scored_reactive(),
      p_min = input$p_range[1],
      p_max = input$p_range[2],
      disc_min = input$disc_min,
      disc_type = input$disc_type,
      dist_prop_min = input$dist_prop
    )
  })
  
  rel_reactive <- reactive({
    req(scored_reactive())
    compute_reliability_suite(scored_reactive())
  })
  
  eq_reactive <- reactive({
    req(scored_reactive())
    if (input$form_y_mode == "upload" && !is.null(input$upload_form_y)) {
      resp_y <- read_excel(input$upload_form_y$datapath, sheet = "Respon")
      kunci_y <- read_excel(input$upload_form_y$datapath, sheet = "Kunci")
      scored_y <- score_dichotomous(resp_y, kunci_y)
      k_common <- min(ncol(scored_reactive()$scored), ncol(scored_y$scored))
      compare_equating_methods(
        scored_reactive()$scored,
        scored_y$scored,
        design = input$eq_design,
        anchor_cols = 1:min(10, floor(k_common / 3))
      )
    } else {
      demo_forms <- generate_equating_demo(scored_reactive(), seed = input$eq_seed)
      compare_equating_methods(
        demo_forms$form_x,
        demo_forms$form_y,
        design = input$eq_design,
        anchor_cols = demo_forms$anchor_cols
      )
    }
  })
  
  # --- Tab 1 Outputs ---
  output$item_selector_ui <- renderUI({
    req(scored_reactive())
    selectInput("selected_item", "Select Item for Empirical ICC:", choices = colnames(scored_reactive()$scored))
  })
  
  output$plot_icc <- renderPlotly({
    req(scored_reactive(), input$selected_item)
    sc <- scored_reactive()$scores
    iv <- scored_reactive()$scored[[input$selected_item]]
    
    bins <- cut(sc, breaks = unique(quantile(sc, probs = seq(0, 1, 0.2))), include.lowest = TRUE)
    df_icc <- data.frame(Score = sc, Correct = iv, Bin = bins) %>%
      group_by(Bin) %>%
      summarise(Mean_Score = round(mean(Score), 2),
                Prop_Correct = round(mean(Correct), 3),
                N = n(), .groups = "drop")
    
    plot_ly(df_icc, x = ~Mean_Score, y = ~Prop_Correct, type = "scatter", mode = "lines+markers",
            line = list(color = "#2c3e50", width = 2.5),
            marker = list(color = "#e74c3c", size = ~N * 0.4 + 6),
            text = ~paste("Group Mean Score:", Mean_Score, "<br>Prop Correct:", Prop_Correct, "<br>n:", N),
            hoverinfo = "text") %>%
      layout(
        title = paste("Empirical Item Trace Line:", input$selected_item),
        xaxis = list(title = "Mean Total Score Group"),
        yaxis = list(title = "Proportion Correct P(X = 1)", range = c(0, 1.05))
      )
  })
  
  output$tbl_items <- renderDT({
    req(calib_reactive())
    datatable(calib_reactive()$item_table, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) %>%
      formatStyle("Decision",
                  backgroundColor = styleEqual(
                    c("Accept", "Accept with Distractor Revision", "Revise Difficulty", "Reject / Major Revision"),
                    c("#d4edda", "#fff3cd", "#ffeeba", "#f8d7da")
                  ))
  })
  
  # --- Tab 2 Outputs ---
  output$vbox_alpha <- renderValueBox({
    req(rel_reactive())
    valueBox(rel_reactive()$cronbach_alpha, "Cronbach's Alpha", icon = icon("check-circle"), color = "blue")
  })
  output$vbox_omega <- renderValueBox({
    req(rel_reactive())
    val <- ifelse(is.na(rel_reactive()$mcdonald_omega), "N/A", rel_reactive()$mcdonald_omega)
    valueBox(val, "McDonald's Omega", icon = icon("project-diagram"), color = "purple")
  })
  output$vbox_sem <- renderValueBox({
    req(rel_reactive())
    valueBox(rel_reactive()$sem_global, "Global SEM (Raw Points)", icon = icon("ruler"), color = "yellow")
  })
  output$vbox_ci <- renderValueBox({
    req(rel_reactive())
    valueBox(paste0("± ", rel_reactive()$ci95_margin), "95% True-Score Margin", icon = icon("arrows-alt-h"), color = "green")
  })
  
  output$tbl_attenuation <- renderTable({
    req(rel_reactive())
    r_xx <- if (input$override_rxx) input$r_xx_manual else rel_reactive()$cronbach_alpha
    compute_attenuation_correction(input$r_xy, r_xx, input$r_yy, rel_reactive()$n_examinees)
  })
  
  output$plot_sb <- renderPlotly({
    req(rel_reactive())
    seq_k <- seq(5, input$sb_max_items, by = 5)
    sb_df <- simulate_spearman_brown(rel_reactive()$cronbach_alpha, rel_reactive()$n_items, seq_k)
    
    plot_ly(sb_df, x = ~Target_Items, y = ~Predicted_Alpha, type = "scatter", mode = "lines+markers",
            name = "Predicted Alpha",
            line = list(color = "#2980b9", width = 2.5),
            marker = list(color = "#1abc9c", size = 7)) %>%
      layout(
        xaxis = list(title = "Simulated Number of Items"),
        yaxis = list(title = "Predicted Reliability (Alpha)", range = c(0, 1.05)),
        shapes = list(list(type = "line", x0 = min(seq_k), x1 = max(seq_k), y0 = 0.80, y1 = 0.80,
                           line = list(color = "red", dash = "dash", width = 1.5)))
      )
  })
  
  output$plot_csem <- renderPlotly({
    req(rel_reactive())
    csem_df <- rel_reactive()$csem_table
    g_sem <- rel_reactive()$sem_global
    
    plot_ly(csem_df, x = ~Raw_Score, y = ~Conditional_SEM, type = "scatter", mode = "lines",
            name = "Conditional SEM",
            line = list(color = "#8e44ad", width = 3)) %>%
      layout(
        title = list(text = "Lord's CSEM vs. Global SEM (Dashed Line)", font = list(size = 13)),
        xaxis = list(title = "Observed Raw Score"),
        yaxis = list(title = "Conditional SEM"),
        shapes = list(list(type = "line", x0 = min(csem_df$Raw_Score), x1 = max(csem_df$Raw_Score),
                           y0 = g_sem, y1 = g_sem,
                           line = list(color = "#e67e22", dash = "dash", width = 2)))
      )
  })
  
  # --- Tab 3 Outputs ---
  output$tbl_eq_summary <- renderDT({
    req(eq_reactive())
    datatable(eq_reactive()$comparison, options = list(dom = "t"), rownames = FALSE)
  })
  
  output$plot_eq_conv <- renderPlotly({
    req(eq_reactive())
    conv <- eq_reactive()$concordance
    
    plot_ly(conv, x = ~Form_X_Raw) %>%
      add_lines(y = ~Identity, name = "Identity", line = list(dash = "dot", color = "#7f8c8d")) %>%
      add_lines(y = ~Mean_Equated, name = "Mean Equating", line = list(color = "#e67e22", width = 2)) %>%
      add_lines(y = ~Linear_Equated, name = "Linear Equating", line = list(color = "#2980b9", width = 2)) %>%
      add_lines(y = ~Equipercentile_Equated, name = "Equipercentile (Log-Linear)", line = list(color = "#27ae60", width = 2.5)) %>%
      layout(
        xaxis = list(title = "Form X Raw Score"),
        yaxis = list(title = "Form Y Equivalent Score"),
        legend = list(orientation = "h", y = -0.2)
      )
  })
  
  output$plot_eq_see <- renderPlotly({
    req(eq_reactive())
    conv <- eq_reactive()$concordance
    
    plot_ly(conv, x = ~Form_X_Raw) %>%
      add_lines(y = ~SEE_Mean, name = "SEE Mean", line = list(color = "#e67e22", width = 2)) %>%
      add_lines(y = ~SEE_Linear, name = "SEE Linear", line = list(color = "#2980b9", width = 2)) %>%
      add_lines(y = ~SEE_Equipercentile, name = "SEE Equipercentile", line = list(color = "#27ae60", width = 2.5)) %>%
      layout(
        xaxis = list(title = "Form X Raw Score"),
        yaxis = list(title = "Standard Error of Equating (SEE)"),
        legend = list(orientation = "h", y = -0.2)
      )
  })
  
  # --- Tab 4 Outputs ---
  diag_reactive <- reactive({
    req(calib_reactive(), rel_reactive())
    generate_diagnostic_narrative(calib_reactive(), rel_reactive())
  })
  
  output$diag_rel_text <- renderText({ diag_reactive()$reliability_statement })
  output$tbl_diag_counts <- renderTable({ diag_reactive()$summary_counts })
  output$diag_flagged_items <- renderText({ diag_reactive()$flagged_items_text })
  
  # --- Tab 5 Outputs ---
  output$session_info_box <- renderPrint({ sessionInfo() })
  
  indiv_reactive <- reactive({
    req(scored_reactive(), rel_reactive(), eq_reactive())
    generate_individual_reports(scored_reactive(), rel_reactive(), eq_reactive()$concordance)
  })
  
  output$tbl_individual <- renderDT({
    req(indiv_reactive())
    datatable(indiv_reactive(), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$download_excel <- downloadHandler(
    filename = function() {
      paste0("CLASSIQ_Report_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      rel_df <- data.frame(
        Metric = c("Examinees (N)", "Items (k)", "Mean Score", "SD Score", "Cronbach Alpha", "McDonald Omega", "Global SEM", "95% CI Margin"),
        Value = c(rel_reactive()$n_examinees, rel_reactive()$n_items, rel_reactive()$mean_score,
                  rel_reactive()$sd_score, rel_reactive()$cronbach_alpha, rel_reactive()$mcdonald_omega,
                  rel_reactive()$sem_global, rel_reactive()$ci95_margin)
      )
      writexl::write_xlsx(
        list(
          Reliability_Summary = rel_df,
          Item_Calibration = calib_reactive()$item_table,
          Equating_Comparison = eq_reactive()$comparison,
          Equating_Concordance = eq_reactive()$concordance,
          Individual_Score_Cards = indiv_reactive()
        ),
        path = file
      )
    }
  )
}

shinyApp(ui = ui, server = server)