# ============================================================
# MM961 - Data Dashboards with RShiny
# Final project: Residue Explorer - ThinTin Toy Traders
# Complete application (candidate version for local testing)
# ============================================================

# 1. Librarys and CLIENT FUNCTIONS ---------------------------

# ============================================================
# MM961 - Data Dashboards with RShiny
# Final Project: Residue Explorer
# Client: ThinTin Toy Traders
# ============================================================


# 1. PACKAGES AND CLIENT FUNCTIONS ---------------------------

# Shiny provides the application structure, user interface
# components and reactive programming functionality.
library(shiny)

# ggplot2 is used to create statistical plots and
# export them as PNG files.
library(ggplot2)

# dplyr is used for data manipulation, filtering
# and combining investigation decisions.
library(dplyr)

# ggiraph provides interactive plots and allows analysts
# to select individual observations.
# Course reference: Week 5 - Interactive plots.
library(ggiraph)

# nortest provides the Anderson-Darling normality test.
library(nortest)

# scales provides axis formatting and date breaks.
library(scales)


# The two client functions must remain unchanged.
source("functions.R")

# 2. USER INTERFACE ------------------------------------------
# Course references: UI layouts, inputs/outputs, Week 4 CSS
# and accessibility, Week 5 interactive plots.
# Keep the original teal header. Lighter background shades
# allow the original teal text to meet normal-text contrast.
# Darker Sunshine allows white text on the primary buttons.
ui <- fluidPage(
  title = "Residue Explorer - ThinTin Toy Traders",
  tags$html(lang = "en"),
  tags$head(
    tags$style(HTML(" 
      body {background:#FFFAF5; color:#2F7F7B;
            font-family:Nunito, Arial, sans-serif; font-size:16px;}
      h1,h2,h3,h4 {color:#2F7F7B; font-weight:700;}
      h1 {font-size:32px; margin:0 0 5px;}
      h2 {font-size:23px; margin-top:0;}
      h3 {font-size:19px;}
      .brand-header {background:#2F7F7B; color:#FFFFFF;
                     padding:22px 24px; margin:0 -15px 20px;}
      .brand-header h1 {color:#FFFFFF;}
      .brand-header p {margin:0;}
      .well {background:#FFF9FB; border:1px solid #2F7F7B;
             border-radius:8px; box-shadow:none;}
      .section {background:#FFFFFF; border:1px solid #2F7F7B;
                border-radius:8px; padding:16px; margin-bottom:16px;}
      .metric {background:#FFFFFF; border:1px solid #2F7F7B;
               border-radius:8px; padding:12px; margin-bottom:12px;}
      .metric-label {font-weight:600;}
      .metric-value {font-size:28px; font-weight:700;}
      .form-control, .input-group-addon {color:#2F7F7B;
               background:#FFFFFF; border-color:#2F7F7B;}
      .form-control[readonly], .form-control[disabled] {
               background:#FFFFFF; color:#2F7F7B; opacity:1;}
      .form-control::placeholder {color:#2F7F7B; opacity:1;}
      .btn, .btn-default, .btn-primary {
        background:#876000; color:#FFFFFF; border:1px solid #876000;
        white-space:normal; min-height:36px; margin:3px 4px 3px 0;}
      .btn:hover,.btn:focus,.btn:active,.btn-default:hover,
      .btn-default:focus,.btn-primary:hover,.btn-primary:focus {
        background:#6D4D00; color:#FFFFFF; border-color:#6D4D00;}
      a {color:#2F7F7B; text-decoration:underline;}
      a:focus,button:focus,input:focus,select:focus,summary:focus,
      .btn:focus,.form-control:focus {
        outline:3px solid #2F7F7B; outline-offset:3px;}
      .shiny-output-error, .shiny-output-error-validation {color:#2F7F7B;}
      .progress-bar {background:#2F7F7B; color:#FFFFFF;}
      .table-striped > tbody > tr:nth-of-type(odd) {background:#FFFFFF;}
      .table-hover > tbody > tr:hover {background:#FFF9FB;}
      .table > thead > tr > th {border-bottom:2px solid #2F7F7B;}
      .table > tbody > tr > td {border-top:1px solid #D4E2E0;}
      .table-wrap {overflow-x:auto;}
      summary {cursor:pointer; font-weight:700; padding:8px 0;}
      .plot-note {font-size:15px;}
      .datepicker {background:#FFFFFF; color:#2F7F7B;}
      .datepicker table tr td.active.active,
      .datepicker table tr td.active:hover.active {background:#2F7F7B; color:white;}
      .datepicker table tr td.day:hover {background:#FFF9FB; color:#2F7F7B;}
    "))
  ),
  
  tags$header(class = "brand-header",
              tags$h1("Residue Explorer"),
              tags$p("ThinTin Toy Traders | Lubricant residue analysis")
  ),
  
  sidebarLayout(
    sidebarPanel(width = 3,
                 tags$h2("Analysis settings"),
                 fileInput("data_file", "Upload a CSV dataset", accept = ".csv"),
                 uiOutput("product_input"),
                 uiOutput("date_input"),
                 tags$hr(),
                 tags$h3("Specification limits"),
                 numericInput("run_threshold", "Run threshold (µg per part)", 70, min = 0, step = 1),
                 numericInput("single_threshold", "Single result threshold (µg per part)", 140, min = 0, step = 1),
                 numericInput("run_length", "Minimum consecutive results", 3, min = 1, step = 1),
                 tags$p("Only results strictly above the limits trigger the corresponding rule.")
    ),
    
    mainPanel(width = 9,
              tags$section(class = "section",
                           tags$h2("Dataset overview"),
                           tags$div(role = "status", textOutput("dataset_info")),
                           textOutput("product_info")
              ),
              
              # Hide analysis sections until the server confirms valid inputs.
              conditionalPanel(condition = "output.analysis_ready === true",
                               tags$section(class = "section",
                                            tags$h2("Analysis summary"),
                                            tags$div(role = "status", `aria-live` = "polite",
                                                     fluidRow(
                                                       column(3, tags$div(class = "metric", tags$div(class = "metric-label", "Included observations"), tags$div(class = "metric-value", textOutput("included_count")))),
                                                       column(3, tags$div(class = "metric", tags$div(class = "metric-label", "Excluded observations"), tags$div(class = "metric-value", textOutput("excluded_count")))),
                                                       column(3, tags$div(class = "metric", tags$div(class = "metric-label", "Zero residues"), tags$div(class = "metric-value", textOutput("zero_count")))),
                                                       column(3, tags$div(class = "metric", tags$div(class = "metric-label", "Positive residues"), tags$div(class = "metric-value", textOutput("positive_count"))))
                                                     ),
                                                     textOutput("flagged_count"),
                                                     textOutput("decision_summary")
                                            )
                               ),
                               tags$section(class = "section",
                                            tags$h2("Residue over time"),
                                            tags$p(class = "plot-note", "Green circles: normal. Filled red triangles: pending. Open red triangles: kept. Red crosses: excluded. Excluded points remain visible for review."),
                                            textOutput("plot_description"),
                                            girafeOutput("residue_plot", width = "100%", height = "460px"),
                                            uiOutput("time_download_ui"),
                                            tags$hr(),
                                            tags$h3("Selected observation"),
                                            tags$p("Click a point or use the list. The list provides a keyboard-accessible alternative."),
                                            uiOutput("observation_input"),
                                            tags$div(class = "table-wrap", tableOutput("selected_observation")),
                                            conditionalPanel(condition = "output.can_review === true",
                                                             actionButton("keep_observation", "Keep observation"),
                                                             actionButton("exclude_observation", "Exclude observation"),
                                                             actionButton("reset_decision", "Reset decision")
                                            ),
                                            textOutput("review_message"),
                                            tags$div(role = "status", `aria-live` = "polite", textOutput("decision_message"))
                               ),
                               tags$section(class = "section",
                                            tags$h2("Statistical analysis"),
                                            tags$p("Density and normality testing use included positive measurements only."),
                                            fluidRow(
                                              column(8,
                                                     tags$h3("Density of positive residues"),
                                                     textOutput("density_description"),
                                                     plotOutput("density_plot", height = "340px"),
                                                     uiOutput("density_download_ui")
                                              ),
                                              column(4, wellPanel(
                                                tags$h3("Anderson-Darling test"),
                                                tags$p("Positive sample size:"),
                                                tags$div(class = "metric-value", textOutput("ad_sample_size")),
                                                tags$p("P-value:"),
                                                tags$div(class = "metric-value", textOutput("ad_p_value")),
                                                textOutput("ad_interpretation"),
                                                tags$p("Significance level: 0.05")
                                              ))
                                            )
                               ),
                               tags$section(class = "section",
                                            tags$h2("Investigation records"),
                                            tags$p("Current flags and recorded decisions for the selected period."),
                                            tags$div(class = "table-wrap", tableOutput("investigation_table")),
                                            tags$details(
                                              tags$summary("View all observations (text alternative to the plot)"),
                                              tags$div(class = "table-wrap", tableOutput("data_table"))
                                            )
                               )
              ),
              # A visible message explains why analysis is unavailable.
              conditionalPanel(condition = "output.analysis_ready !== true",
                               tags$div(role = "status", textOutput("analysis_message"))
              )
    )
  )
)

# 3. SERVER --------------------------------------------------
server <- function(input, output, session) {
  
  # 3.1 Read and validate the CSV once per upload.
  # Read as character first to avoid silently accepting logical
  # values or converting malformed measurement strings to NA.
  uploaded_data <- reactive({
    req(input$data_file)
    data <- tryCatch(
      read.csv(input$data_file$datapath, colClasses = "character",
               na.strings = c("", "NA"), check.names = FALSE,
               row.names = NULL, fill = FALSE),
      error = function(e) NULL
    )
    validate(need(!is.null(data), "The CSV file could not be read."))
    validate(
      need(nrow(data) > 0, "The file contains no observations."),
      need(ncol(data) >= 2 && "date" %in% names(data),
           "The file must contain a date column and at least one product column."),
      need(!anyDuplicated(names(data)) && all(nzchar(trimws(names(data)))),
           "Column names must be unique and non-empty.")
    )
    # The example files use ISO dates (YYYY-MM-DD).
    raw_dates <- trimws(data$date)
    parsed_dates <- as.Date(raw_dates, format = "%Y-%m-%d")
    validate(need(!anyNA(parsed_dates) &&
                    all(format(parsed_dates, "%Y-%m-%d") == raw_dates),
                  "Dates must be valid and use YYYY-MM-DD format."))
    data$date <- parsed_dates
    for (product in setdiff(names(data), "date")) {
      raw <- trimws(data[[product]])
      missing <- is.na(raw) | raw == ""
      values <- suppressWarnings(as.numeric(raw))
      valid <- missing | (!is.na(values) & is.finite(values) &
                            values >= 0 & values == floor(values))
      validate(need(all(valid), paste("Product", product,
                                      "must contain non-negative whole numbers or empty cells.")))
      values[missing] <- NA_real_
      data[[product]] <- values
    }
    data
  })
  
  # 3.2 Dynamic UI: choices and dates come from the uploaded file.
  output$product_input <- renderUI({
    data <- uploaded_data()
    selectInput("product", "Select a product",
                choices = c("Choose a product" = "", setdiff(names(data), "date")),
                selected = "", selectize = FALSE)
  })
  output$date_input <- renderUI({
    limits <- range(uploaded_data()$date)
    dateRangeInput("date_range", "Reporting period", start = limits[1],
                   end = limits[2], min = limits[1], max = limits[2],
                   format = "dd/mm/yyyy", separator = " to ")
  })
  
  # 3.3 Record original data row numbers before filtering.
  # The header is not counted. NA means no production; zero is
  # a valid measurement. Sort chronologically for run detection.
  filtered_data <- reactive({
    data <- uploaded_data()
    validate(need(isTruthy(input$product) &&
                    input$product %in% setdiff(names(data), "date"),
                  "Select a product to begin the analysis."))
    dates <- input$date_range
    validate(need(length(dates) == 2 && !anyNA(dates), "Select a valid reporting period."))
    validate(need(dates[1] <= dates[2], "The start date must not be after the end date."))
    validate(need(dates[1] >= min(data$date) && dates[2] <= max(data$date),
                  "Select dates within the uploaded dataset."))
    result <- data.frame(date = data$date, original_row = seq_len(nrow(data)),
                         residue = data[[input$product]]) %>%
      filter(!is.na(residue), date >= dates[1], date <= dates[2]) %>%
      arrange(date, original_row)
    validate(need(nrow(result) > 0, "No measurements are available for this product and period."))
    result
  })
  
  # 3.4 Validate the specification before calling the client function.
  specification <- reactive({
    lower <- input$run_threshold
    upper <- input$single_threshold
    run <- input$run_length
    validate(
      need(length(lower) == 1 && is.finite(lower) && lower >= 0,
           "Enter a non-negative run threshold."),
      need(length(upper) == 1 && is.finite(upper) && upper >= 0,
           "Enter a non-negative single-result threshold."),
      need(length(run) == 1 && is.finite(run) && run >= 1 && run == floor(run),
           "Enter a positive whole number for the run length.")
    )
    validate(need(lower <= upper, "The single-result threshold must not be below the run threshold."))
    list(lower = lower, upper = upper, run = run)
  })
  
  # 3.5 Apply the original flag_points() function to the selected
  # period, before exclusions, to preserve the investigation evidence.
  flagged_data <- reactive({
    data <- filtered_data()
    limits <- specification()
    data$flagged <- flag_points(values = data$residue,
                                run_threshold = limits$lower, run_length = limits$run,
                                single_threshold = limits$upper)
    data$status <- ifelse(data$flagged, "Investigate", "Normal")
    data
  })
  
  # Availability is exposed to conditionalPanel. Keep this output
  # running even though it has no visible output container.
  analysis_available <- reactive({
    tryCatch({ flagged_data(); TRUE }, error = function(e) FALSE)
  })
  output$analysis_ready <- reactive(analysis_available())
  outputOptions(output, "analysis_ready", suspendWhenHidden = FALSE)
  output$analysis_message <- renderText({
    if (is.null(input$data_file)) return("Upload a CSV dataset to begin.")
    flagged_data() # Propagate any validation message to the user.
    ""
  })
  
  # 3.6 Session-specific investigation state. Product + original row
  # uniquely identifies a measurement within one uploaded file.
  empty_decisions <- function() {
    data.frame(product = character(), original_row = integer(),
               decision = character(), stringsAsFactors = FALSE)
  }
  decisions <- reactiveVal(empty_decisions())
  decision_message <- reactiveVal("")
  selected_row <- reactiveVal(NULL)
  
  # Reset all decisions when a new file is uploaded. Preserve them
  # when the reporting period, thresholds or product are changed.
  observeEvent(input$data_file, {
    decisions(empty_decisions())
    selected_row(NULL)
    decision_message("")
  }, priority = 100)
  observeEvent(list(input$product, input$date_range, input$run_threshold,
                    input$single_threshold, input$run_length), {
                      selected_row(NULL)
                      decision_message("")
                    }, ignoreInit = TRUE, priority = 90)
  
  # 3.7 Join recorded decisions to the flagged dataset. A left join
  # retains measurements that do not yet have a recorded decision.
  reviewed_data <- reactive({
    data <- flagged_data()
    records <- decisions() %>% filter(product == input$product) %>%
      select(original_row, decision)
    data <- left_join(data, records, by = "original_row")
    data$decision <- ifelse(is.na(data$decision),
                            ifelse(data$flagged, "Pending", "Not required"), data$decision)
    data$included <- data$decision != "Excluded"
    data$plot_status <- factor(case_when(
      data$decision == "Excluded" ~ "Excluded",
      data$flagged & data$decision == "Kept" ~ "Investigate - Kept",
      data$flagged ~ "Investigate - Pending",
      TRUE ~ "Normal"
    ), levels = c("Normal", "Investigate - Pending", "Investigate - Kept", "Excluded"))
    data
  })
  
  # Pending and explicitly kept results remain included. Exclusions
  # affect the statistical dataset, not the original uploaded file.
  analysis_data <- reactive({ reviewed_data() %>% filter(included) })
  positive_data <- reactive({ analysis_data() %>% filter(residue > 0) })
  
  # 3.8 Text outputs and reactive summary indicators.
  output$dataset_info <- renderText({
    validate(need(!is.null(input$data_file), "Please upload a CSV dataset."))
    data <- uploaded_data()
    paste("File:", input$data_file$name, "| Data rows:", nrow(data),
          "| Products:", ncol(data) - 1)
  })
  output$product_info <- renderText({
    data <- filtered_data()
    paste("Product:", input$product, "| Available observations:", nrow(data))
  })
  output$flagged_count <- renderText({
    data <- flagged_data()
    paste("Currently flagged:", sum(data$flagged), "| Not flagged:", sum(!data$flagged))
  })
  output$decision_summary <- renderText({
    data <- reviewed_data()
    paste("Pending:", sum(data$decision == "Pending"), "| Kept:", sum(data$decision == "Kept"),
          "| Excluded:", sum(data$decision == "Excluded"))
  })
  output$included_count <- renderText(nrow(analysis_data()))
  output$excluded_count <- renderText(sum(!reviewed_data()$included))
  output$zero_count <- renderText(sum(analysis_data()$residue == 0))
  output$positive_count <- renderText(nrow(positive_data()))
  
  # 3.9 A shared plot theme and a reusable time-series base plot.
  # The same scales, labels and data are used for display and PNG.
  plot_theme <- theme_minimal(base_size = 15) + theme(
    text = element_text(colour = "#2F7F7B"),
    axis.text = element_text(colour = "#2F7F7B"),
    plot.title = element_text(face = "bold"),
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA),
    legend.position = "bottom"
  )
  time_graph <- reactive({
    data <- reviewed_data()
    limits <- specification()
    p <- ggplot(data, aes(date, residue))
    if (nrow(data) >= 2) {
      p <- p + geom_line(aes(group = 1), colour = "#666666", linewidth = 0.5)
    }
    p + geom_hline(yintercept = limits$lower, linetype = "dashed", colour = "#666666") +
      geom_hline(yintercept = limits$upper, linetype = "dotted", colour = "#B12B35") +
      scale_colour_manual(name = "Status", values = c(
        "Normal" = "#287653", "Investigate - Pending" = "#B12B35",
        "Investigate - Kept" = "#B12B35", "Excluded" = "#B12B35"), drop = FALSE) +
      scale_shape_manual(name = "Status", values = c(
        "Normal" = 16, "Investigate - Pending" = 17,
        "Investigate - Kept" = 2, "Excluded" = 4), drop = FALSE) +
      scale_x_date(date_labels = "%d %b", breaks = scales::breaks_pretty(n = 6)) +
      labs(title = paste("Lubricant residue -", input$product),
           subtitle = paste(format(input$date_range[1], "%d/%m/%Y"), "to", format(input$date_range[2], "%d/%m/%Y")),
           x = "Production date", y = "Residue (µg per part)",
           caption = paste0("Run threshold: ", limits$lower, " (dashed); single threshold: ", limits$upper,
                            " (dotted).\nMinimum consecutive results: ", limits$run, ". Crosses are excluded.")) +
      plot_theme + theme(axis.text.x = element_text(angle = 35, hjust = 1)) +
      guides(colour = guide_legend(nrow = 2), shape = guide_legend(nrow = 2))
  })
  
  # Week 5: interactive geometries, data_id, tooltip and selection.
  # Shapes supplement colour for users with colour vision deficiency.
  output$residue_plot <- renderGirafe({
    data <- reviewed_data()
    current <- selected_row()
    if (is.null(current) || !current %in% data$original_row) current <- character(0)
    p <- time_graph() + geom_point_interactive(aes(
      colour = plot_status, shape = plot_status,
      data_id = as.character(original_row),
      tooltip = paste0("Date: ", format(date, "%d/%m/%Y"),
                       "\nOriginal row: ", original_row, "\nResidue: ", residue,
                       " µg per part\nStatus: ", status, "\nDecision: ", decision)),
      size = 3.5, stroke = 1.2, show.legend = TRUE)
    # Give the SVG an accessible name and a data-specific description.
    # The toolbar is redundant because a separate PNG button is provided.
    girafe(ggobj = p, width_svg = 10, height_svg = 5.5,
           title = paste("Lubricant residue over time -", input$product),
           desc = paste(nrow(data), "measurements;", sum(data$flagged),
                        "flagged;", sum(!data$included), "excluded.",
                        "Use the observation selector or table for individual values."),
           options = list(
             opts_toolbar(hidden = c("selection", "zoom", "misc")),
             opts_selection(type = "single", selected = as.character(current),
                            css = "stroke: #2F7F7B; stroke-width: 3px;"),
             opts_hover(css = "stroke: #2F7F7B; stroke-width: 2px; cursor: pointer;")
           ))
  })
  output$plot_description <- renderText({
    data <- reviewed_data()
    paste(nrow(data), "measurements;", sum(data$flagged), "currently flagged;",
          sum(!data$included), "excluded. Minimum:", min(data$residue),
          "| Maximum:", max(data$residue), "µg per part.")
  })
  
  # 3.10 Provide a standard selector for every observation, including
  # normal points. The selector depends on flags, not decisions, so
  # recording a decision does not recreate the input unnecessarily.
  output$observation_input <- renderUI({
    data <- flagged_data()
    labels <- paste(format(data$date, "%d/%m/%Y"), "- Row", data$original_row,
                    "-", data$residue, "µg per part -", data$status)
    current <- isolate(selected_row())
    if (is.null(current) || !current %in% data$original_row) current <- ""
    selectInput("observation_row", "Select an observation",
                choices = c("Choose an observation" = "", setNames(as.character(data$original_row), labels)),
                selected = as.character(current), selectize = FALSE)
  })
  observeEvent(input$residue_plot_selected, {
    ids <- input$residue_plot_selected
    if (length(ids) == 1) {
      row <- suppressWarnings(as.integer(ids[1]))
      if (row %in% flagged_data()$original_row) {
        if (!identical(selected_row(), row)) {
          selected_row(row)
          decision_message("")
        }
        updateSelectInput(session, "observation_row", selected = as.character(row))
      }
    }
  }, ignoreNULL = TRUE)
  observeEvent(input$observation_row, {
    if (!isTruthy(input$observation_row)) {
      selected_row(NULL)
      decision_message("")
    } else {
      row <- as.integer(input$observation_row)
      if (row %in% flagged_data()$original_row && !identical(selected_row(), row)) {
        selected_row(row)
        decision_message("")
      }
    }
  }, ignoreInit = TRUE)
  
  # Selected row is shared by the details table and decision actions.
  current_observation <- reactive({
    data <- reviewed_data()
    validate(need(!is.null(selected_row()), "Select an observation to view its details."))
    result <- data %>% filter(original_row == selected_row())
    validate(need(nrow(result) == 1, "The selected observation is no longer available."))
    result
  })
  
  # Reuse the same presentation columns in the three tables.
  format_observations <- function(data) {
    data %>% transmute(Date = format(date, "%d/%m/%Y"),
                       `Original row` = original_row, `Residue (µg per part)` = residue,
                       Status = status, Decision = decision,
                       `Included in analysis` = ifelse(included, "Yes", "No"))
  }
  output$selected_observation <- renderTable({
    format_observations(current_observation())
  }, striped = TRUE, digits = 0, rownames = FALSE)
  
  # 3.11 Only show decision controls for flagged or previously reviewed
  # observations. The server also validates the action independently.
  review_available <- reactive({
    observation <- tryCatch(current_observation(), error = function(e) NULL)
    !is.null(observation) && (observation$flagged ||
                                observation$decision %in% c("Kept", "Excluded"))
  })
  output$can_review <- reactive(review_available())
  outputOptions(output, "can_review", suspendWhenHidden = FALSE)
  output$review_message <- renderText({
    if (is.null(selected_row()) || review_available()) return("")
    "This observation does not require investigation."
  })
  record_decision <- function(new_decision) {
    observation <- tryCatch(current_observation(), error = function(e) NULL)
    if (is.null(observation)) {
      decision_message("Select a valid observation first.")
      return(invisible(NULL))
    }
    if (!observation$flagged && !observation$decision %in% c("Kept", "Excluded")) {
      decision_message("This observation does not require investigation.")
      return(invisible(NULL))
    }
    row <- observation$original_row
    records <- decisions() %>% filter(!(product == input$product & original_row == row))
    # Reset removes the recorded decision, rather than deleting data.
    if (new_decision != "Reset") {
      records <- bind_rows(records, data.frame(product = input$product,
                                               original_row = row, decision = new_decision))
    }
    decisions(records)
    decision_message(paste("Decision updated for row", row, "-", new_decision))
  }
  observeEvent(input$keep_observation, record_decision("Kept"), ignoreInit = TRUE)
  observeEvent(input$exclude_observation, record_decision("Excluded"), ignoreInit = TRUE)
  observeEvent(input$reset_decision, record_decision("Reset"), ignoreInit = TRUE)
  output$decision_message <- renderText(decision_message())
  
  output$investigation_table <- renderTable({
    data <- reviewed_data() %>% filter(flagged | decision %in% c("Kept", "Excluded"))
    validate(need(nrow(data) > 0, "No investigation records for the selected period."))
    format_observations(data)
  }, striped = TRUE, digits = 0, rownames = FALSE)
  output$data_table <- renderTable({
    format_observations(reviewed_data())
  }, striped = TRUE, digits = 0, rownames = FALSE)
  
  # 3.12 Density plot: only included positive measurements.
  # At least two distinct measurements are required by this app.
  # A non-negative boundary avoids displaying impossible residues.
  density_graph <- reactive({
    data <- positive_data()
    validate(need(nrow(data) >= 2, "At least two positive observations are required for density estimation."))
    validate(need(length(unique(data$residue)) > 1, "All positive measurements are identical; density plot not displayed."))
    ggplot(data, aes(residue)) +
      geom_density(fill = "#2F7F7B", colour = "#2F7F7B", alpha = 0.25,
                   linewidth = 1, bounds = c(0, Inf)) +
      geom_rug(colour = "#2F7F7B", alpha = 0.8) +
      labs(title = paste("Positive residues -", input$product),
           subtitle = paste0(format(input$date_range[1], "%d/%m/%Y"), " to ",
                             format(input$date_range[2], "%d/%m/%Y"), "\nIncluded positive observations: ", nrow(data)),
           x = "Residue (µg per part)", y = "Density") + plot_theme
  })
  density_description <- reactive({
    data <- positive_data()
    if (nrow(data) == 0) return("No positive measurements available.")
    paste("Density plot of", nrow(data), "included positive measurements for", input$product,
          "with median", median(data$residue), "and range", min(data$residue), "to", max(data$residue), "µg per part.")
  })
  output$density_description <- renderText(density_description())
  output$density_plot <- renderPlot({ density_graph() }, alt = reactive(density_description()))
  
  # 3.13 Anderson-Darling normality test. Validate the sample before
  # calling the unmodified client function; handle unexpected errors.
  ad_result <- reactive({
    values <- positive_data()$residue
    if (length(values) < 8) return(list(p = NA_real_, message =
                                          "The Anderson-Darling test requires at least eight positive observations."))
    if (length(unique(values)) == 1) return(list(p = NA_real_, message =
                                                   "The test cannot be performed because all positive measurements are identical."))
    p <- tryCatch(ad_pvalue(values), error = function(e) NA_real_)
    if (length(p) != 1 || !is.finite(p) || p < 0 || p > 1) {
      return(list(p = NA_real_, message = "The normality test could not be calculated for these measurements."))
    }
    message <- if (p < 0.05) "Reject the null hypothesis of normality at the 5% significance level." else
      "Insufficient evidence to reject the null hypothesis of normality at the 5% significance level."
    list(p = p, message = message)
  })
  output$ad_sample_size <- renderText(nrow(positive_data()))
  output$ad_p_value <- renderText({
    p <- ad_result()$p
    if (is.na(p)) "Not available" else format(p, digits = 4, scientific = p < 0.0001)
  })
  output$ad_interpretation <- renderText(ad_result()$message)
  
  # 3.14 PNG downloads. The same base plot is reused, but standard
  # geom_point() replaces the interactive layer in the static export.
  # Buttons are generated only when the corresponding plot is valid.
  output$time_download_ui <- renderUI({
    req(analysis_available())
    # The text label is sufficient; omit the decorative icon.
    downloadButton("download_time_plot", "Download time-series plot (PNG)", icon = NULL)
  })
  output$density_download_ui <- renderUI({
    available <- tryCatch({ density_graph(); TRUE }, error = function(e) FALSE)
    req(available)
    # Avoid conflicting ARIA attributes on the default icon.
    downloadButton("download_density_plot", "Download density plot (PNG)", icon = NULL)
  })
  plot_filename <- function(type) {
    product <- gsub("[^A-Za-z0-9_-]", "_", input$product)
    paste0(type, "_", product, "_", format(input$date_range[1], "%Y-%m-%d"),
           "_to_", format(input$date_range[2], "%Y-%m-%d"), ".png")
  }
  output$download_time_plot <- downloadHandler(
    filename = function() plot_filename("Residue_over_time"),
    content = function(file) {
      p <- time_graph() + geom_point(aes(colour = plot_status, shape = plot_status),
                                     size = 3.5, stroke = 1.2, show.legend = TRUE)
      ggsave(file, plot = p, device = "png", width = 10, height = 5.5,
             units = "in", dpi = 300, bg = "white")
    }, contentType = "image/png"
  )
  output$download_density_plot <- downloadHandler(
    filename = function() plot_filename("Positive_residue_density"),
    content = function(file) {
      ggsave(file, plot = density_graph(), device = "png", width = 8, height = 5,
             units = "in", dpi = 300, bg = "white")
    }, contentType = "image/png"
  )
}

# 4. RUN THE APPLICATION -------------------------------------
shinyApp(ui = ui, server = server)
