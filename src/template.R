# ==============================================================================
# app.R  -  Shiny wrapper template
#
# Tabs:  Data Digestion | Data Exploration | Data Quality Control
# Every tab uses a sidebar layout, and nothing is computed until that tab's
# "Refresh" button is clicked.
#
# Anything marked  ##>>> REPLACE  is a placeholder for contingent code.
#
# ==============================================================================

library(shiny)
library(bslib)
library(shinyWidgets)  
library(shinyFiles)     
library(readxl)
library(dplyr)
library(DT)
library(ggplot2)
library(patchwork)

###########
# CONFIG

ID_COL <- "Sample_ID2"

# folders the directory picker is allowed to browse. Mount hosted data
# folder into the container, e.g.  docker run -v /path/on/host:/data ...
# folders that don't exist inside the container are dropped automatically.
VOLUMES <- Filter(dir.exists, c(Data = "/data", Home = path.expand("~"), Root = "/"))

##>>> REPLACE: where aggregated output lives (checked by metric 3)
AGGREGATED_PATH <- "/data/aggregated/aggregated_data.rds"

# plot types for the Exploration tab. Names are the labels under each button;
# values are the IDs used in the server code; icons live in www/icons/.
PLOT_TYPES <- list(
  scatter      = list(label = "Scatter",      icon = "scatter.svg"),
  distribution = list(label = "Distribution", icon = "distribution.svg"),
  boxplot      = list(label = "Boxplot",      icon = "boxplot.svg"),
  heatmap      = list(label = "Heatmap",      icon = "heatmap.svg")
)

##############
# Import functions  

##>>> ADD / MODIFY file type

import_metadata <- function(xlsx_path) {
  readxl::read_excel(xlsx_path)
}

import_csv_directory <- function(dir_path) {
  files <- list.files(dir_path, pattern = "\\.csv$", full.names = TRUE,
                      ignore.case = TRUE)
  if (length(files) == 0) return(NULL)
  
  ##>>> REPLACE: grouping / aggregation logic.
  ##placeholder: read every CSV and stack them, keeping the source file name.
  names(files) <- basename(files)
  dplyr::bind_rows(lapply(files, read.csv, check.names = FALSE),
                   .id = "source_file")
}

# Metric import functions  ##>>> REPLACE with contingent checks 
# Each returns list(pass = TRUE/FALSE, text = "...").
# pass = TRUE shows green, pass = FALSE shows red.

metric_metadata <- function(metadata) {
  if (is.null(metadata)) {
    return(list(pass = FALSE, text = "Metadata: no .xlsx file loaded"))
  }
  has_id <- ID_COL %in% names(metadata)
  list(
    pass = has_id,
    text = if (has_id) {
      sprintf("Metadata: %d samples loaded", nrow(metadata))
    } else {
      sprintf("Metadata: column %s not found", ID_COL)
    }
  )
}

metric_csv_data <- function(csv_data) {
  if (is.null(csv_data)) {
    return(list(pass = FALSE, text = "CSV data: no CSV files found"))
  }
  n_files <- if ("source_file" %in% names(csv_data)) {
    length(unique(csv_data$source_file))
  } else {
    NA
  }
  list(pass = TRUE,
       text = sprintf("CSV data: %s files, %d rows loaded", n_files, nrow(csv_data)))
}

metric_aggregated <- function(path = AGGREGATED_PATH) {
  found <- file.exists(path)
  list(pass = found,
       text = if (found) "Aggregated data: found" else "Aggregated data: not found")
}


## Plot functions  ##>>> REPLACE 
# Must return a ggplot or patchwork object
make_exploration_plot <- function(plot_type, params, data = NULL) {

  plots <- switch(
    plot_type,
    scatter = plot_scatter(data, params),
    distribution =  plot_dist(data, params),
    boxplot =  plot_box(data, params),
    heatmap =  plot_heatmap(data, params)
  )
  
  stop("Unknown plot type: ", plot_type)
}

plot_scatter <- function(data, params){return(params)}
plot_dist <- function(data, params){return(params)}
plot_box <- function(data, params){return(params)}
plot_heatmap <- function(data, params){return(params)}


## QC table functions  ##>>> REPLACE

qc_table_metadata <- function(metadata, ids) {
  metadata[metadata[[ID_COL]] %in% ids, , drop = FALSE]
}

qc_table_data <- function(csv_data, ids) {
  csv_data[csv_data[[ID_COL]] %in% ids, , drop = FALSE]
}

##########
## UI helpers

# Builds the HTML label for one icon button: custom icon image + caption
plot_button_label <- function(icon_file, label) {
  as.character(tags$span(
    class = "plot-btn",
    tags$img(src = file.path("icons", icon_file), alt = "", height = "32"),
    tags$span(class = "plot-btn-label", label)
  ))
}

# One line of large colored text describing metrics
metric_line <- function(m) {
  div(
    class = paste("metric-line", if (isTRUE(m$pass)) "metric-pass" else "metric-fail"),
    icon(if (isTRUE(m$pass)) "circle-check" else "circle-xmark"),
    span(m$text)
  )
}

# Refresh button pinned to the bottom of each sidebar
refresh_button <- function(id) {
  div(class = "sidebar-refresh",
      actionButton(id, "Refresh", icon = icon("rotate"),
                   class = "btn-primary w-100"))
}

# Scrollable DT table
scroll_table <- function(df) {
  DT::datatable(
    df,
    rownames = FALSE,
    filter = "top",
    options = list(scrollY = "320px", scrollX = TRUE, paging = FALSE,
                   dom = "ift")
  )
}

####facet functions
facet_choices <- function(df, vars) {
  
  if (is.null(df)) return(list())
  if (length(unname(unlist(vars))) == 0) return(list())
  
  res <- list("x"="","y"="")
  
  print("facet_choices vars")
  print(vars)
  
  if (!is.null(names(vars$x))){
    cleanvals <- names(vars$x)
    finalvals <- unique(df[[cleanvals]])
    res[["x"]] <- setNames(list(finalvals),names(vars$x))
  } 
  if (!is.null(names(vars$y))){
    cleanvals <- names(vars$y)
    finalvals <- unique(df[[cleanvals]])
    res[["y"]] <- setNames(list(finalvals),names(vars$y))
  } 
  print("final facet_choices")
  print(res)
  res
}


###Style
app_css <- "
  .metric-line { font-size: 1.75rem; font-weight: 600; margin: 0 0 1rem;
                 display: flex; gap: .6rem; align-items: center; }
  .metric-pass { color: var(--bs-success); }
  .metric-fail { color: var(--bs-danger); }
  .metric-empty { font-size: 1.1rem; color: var(--bs-secondary-color); }

  .plot-btn { display: flex; flex-direction: column; align-items: center; gap: .25rem; }
  .plot-btn-label { font-size: .75rem; }
  #plot_type .btn { padding: .5rem .25rem; }

  /* sidebar content stacks top-down, refresh button sits at the bottom */
  .bslib-sidebar-layout > .sidebar > .sidebar-content { display: flex;
                 flex-direction: column; min-height: 100%; }
  .sidebar-refresh { margin-top: auto; padding-top: 1rem;
                 border-top: 1px solid var(--bs-border-color); }
"

######################
## UI 

ui <- page_navbar(
  title  = "TEMPLATE",
  theme  = bs_theme(version = 5, preset = "vapor"),   
  header = tags$head(tags$style(HTML(app_css))),
  
  ####Tab 1: Digestion 
  nav_panel(
    "Digestion",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        fileInput("meta_file", "Metadata (.xlsx)", accept = ".xlsx"),
        tags$label("CSV directory", class = "form-label"),
        shinyDirButton("csv_dir", "Choose folder", "Select the folder of CSV files",
                       icon = icon("folder-open"), class = "w-100"),
        tags$small(class = "text-muted d-block mt-2", textOutput("csv_dir_label")),
        refresh_button("refresh_digest")
      ),
      card(
        card_header("Import status"),
        uiOutput("digest_metrics")
      )
    )
  ),
  
  ## Tab 2: Exploration
  nav_panel(
    "Exploration",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        radioGroupButtons(
          inputId   = "plot_type",
          label     = "Plot type",
          choices   = setNames(
            names(PLOT_TYPES),
            vapply(PLOT_TYPES, function(p) plot_button_label(p$icon, p$label), "")
          ),
          selected  = names(PLOT_TYPES)[1],
          justified = TRUE,
          status    = "outline-primary"
        ),
        
        # Parameters shown depend on the selected plot type.
        # Hidden inputs keep their values when the user switches back.
        conditionalPanel(
          "input.plot_type == 'scatter'",
          sliderInput("scatter_point_size", "Point size", 0.5, 5, 2, step = 0.5),
          checkboxInput("scatter_log", "Log-scale y axis", FALSE)
        ),
        conditionalPanel(
          "input.plot_type == 'distribution'",
          sliderInput("dist_bins", "Bins", 5, 60, 20)
        ),
        conditionalPanel(
          "input.plot_type == 'boxplot'",
          checkboxInput("box_points", "Show individual points", TRUE)
        ),
        conditionalPanel(
          "input.plot_type == 'heatmap'",
          checkboxInput("heat_values", "Show values in cells", FALSE)
        ),
        
        refresh_button("refresh_explore")
      ),
      card(
        full_screen = TRUE,
        card_header("Plot"),
        plotOutput("explore_plot", height = "650px")
      )
    )
  ),
  
  ## Tab 3: Quality Control 
  nav_panel(
    "Quality Control",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        pickerInput(
          "qc_ids", paste0("Samples (", ID_COL, ")"),
          choices  = NULL,
          multiple = TRUE,
          options  = pickerOptions(actionsBox = TRUE, liveSearch = TRUE,
                                   selectedTextFormat = "count > 3",
                                   noneSelectedText = "Load data in Digestion tab first")
        ),
        refresh_button("refresh_qc")
      ),
      card(card_header("Metadata"),   DTOutput("qc_table_meta")),
      card(card_header("Sample data"), DTOutput("qc_table_data"))
    )
  )
)

##############
## Server 

server <- function(input, output, session) {
  
  ## Tab 1: Digestion 
  
  shinyDirChoose(input, "csv_dir", roots = VOLUMES, allowDirCreate = FALSE)
  
  csv_dir_path <- reactive({
    if (!is.list(input$csv_dir)) return(character(0))
    parseDirPath(VOLUMES, input$csv_dir)
  })
  
  output$csv_dir_label <- renderText({
    p <- csv_dir_path()
    if (length(p)) p else "No folder selected"
  })
  
  # All importing happens here, only when Refresh is clicked
  digested <- eventReactive(input$refresh_digest, {
    withProgress(message = "Importing data", value = 0, {
      metadata <- NULL
      csv_data <- NULL
      
      if (!is.null(input$meta_file)) {
        incProgress(0.3, detail = "Metadata")
        metadata <- tryCatch(
          import_metadata(input$meta_file$datapath),
          error = function(e) {
            showNotification(paste("Metadata import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }
      
      dir <- csv_dir_path()
      if (length(dir)) {
        incProgress(0.4, detail = "CSV files")
        csv_data <- tryCatch(
          import_csv_directory(dir),
          error = function(e) {
            showNotification(paste("CSV import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }
      
      incProgress(0.3, detail = "Done")
      list(metadata = metadata, csv_data = csv_data, csv_dir = dir)
    })
  })
  
  output$digest_metrics <- renderUI({
    if (input$refresh_digest == 0) {
      return(div(class = "metric-empty",
                 "Choose the metadata file and CSV folder, then click Refresh."))
    }
    d <- digested()
    tagList(
      metric_line(metric_metadata(d$metadata)),
      metric_line(metric_csv_data(d$csv_data)),
      metric_line(metric_aggregated())
    )
  })
  
  # Fill the QC ID picker whenever new data is digested
  observeEvent(digested(), {
    meta <- digested()$metadata
    ids <- if (!is.null(meta) && ID_COL %in% names(meta)) {
      sort(unique(as.character(meta[[ID_COL]])))
    } else {
      character(0)
    }
    updatePickerInput(session, "qc_ids", choices = ids, selected = character(0))
  })
  
  ## Tab 2: Exploration 
  
  explore_plot <- eventReactive(input$refresh_explore, {
    validate(need(input$refresh_explore > 0,
                  "Choose a plot type and settings, then click Refresh."))
    
    params <- list(
      point_size  = input$scatter_point_size,
      log_scale   = input$scatter_log,
      bins        = input$dist_bins,
      show_points = input$box_points,
      show_values = input$heat_values
    )
    
    # Pass digested data once plot has used it:
    # data <- if (input$refresh_digest > 0) digested()$csv_data else NULL
    make_exploration_plot(input$plot_type, params, data = NULL)
  }, ignoreNULL = FALSE)
  
  output$explore_plot <- renderPlot(explore_plot(), res = 96)
  
  ## Tab 3: Quality Control
  
  qc <- eventReactive(input$refresh_qc, {
    validate(need(input$refresh_qc > 0, "Select samples, then click Refresh."))
    validate(need(input$refresh_digest > 0, "Load data in Digestion tab first."))
    validate(need(length(input$qc_ids) > 0, "Select at least one sample."))
    list(ids = input$qc_ids, data = digested())
  }, ignoreNULL = FALSE)
  
  output$qc_table_meta <- renderDT({
    q <- qc()
    validate(need(!is.null(q$data$metadata), "No metadata loaded."))
    scroll_table(qc_table_metadata(q$data$metadata, q$ids))
  })
  
  output$qc_table_data <- renderDT({
    q <- qc()
    csv <- q$data$csv_data
    validate(need(!is.null(csv), "No CSV data loaded."))
    validate(need(ID_COL %in% names(csv),
                  paste("The CSV data has no", ID_COL, "column.")))
    scroll_table(qc_table_data(csv, q$ids))
  })
}

#run the app
shinyApp(ui, server)