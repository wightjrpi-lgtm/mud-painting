# app.R
#
# Simplified Mud Painting live display.
# Purpose: one stacked time-course view with shared x-axis/time and separate y-axis scales.
#
# Deployment structure:
#   app.R
#   sensor_metadata.xlsx
#   www/  # optional images/CSS later

library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)
library(stringr)
library(jsonlite)
library(tibble)
library(scales)
library(ggrepel)
library(httr2)

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

sensor_metadata <- suppressMessages(
  readxl::read_excel(
    "sensor_metadata.xlsx",
    sheet = "sensor_metadata",
    na = c("", "NA")
  )
) %>%
  select(-matches("^\\.\\.\\.")) %>%
  mutate(
    stream_id = as.character(stream_id),
    
    across(
      c(line_width, point_size),
      ~ suppressWarnings(
        as.numeric(str_replace(as.character(.x), ",", "."))
      )
    ),
    
    point_shape = suppressWarnings(as.integer(point_shape)),
    display_order = suppressWarnings(as.integer(display_order)),
    depth_order = suppressWarnings(as.numeric(depth_order)),
  )

process_sensor_data <- function(raw) {
  
  tibble(
    Time = as.POSIXct(
      as.numeric(raw$time) / 1000,
      origin = "1970-01-01",
      tz = "America/New_York"
    ),
    stream_id = as.character(raw$streamId),
    value = suppressWarnings(as.numeric(raw$data))
  ) %>%
    left_join(sensor_metadata, by = "stream_id") %>%
    mutate(
      sensor = coalesce(
        sensor_key,
        paste0("unknown.", stream_id)
      ),
      public_label = coalesce(public_label, sensor),
      display_variable = coalesce(
        display_variable,
        variable,
        "Unknown"
      ),
      units = coalesce(units, ""),
      side = coalesce(side, "unknown"),
      plot_color = coalesce(plot_color, "#666666"),
      line_style = coalesce(line_style, "solid"),
      line_width = coalesce(line_width, 0.6),
      point_shape = coalesce(point_shape, 16L),
      point_fill = coalesce(point_fill, plot_color),
      point_size = coalesce(point_size, 2.5),
      display_order = coalesce(display_order, 999L)
    ) %>%
    arrange(Time, display_order, sensor)
}

read_sensor_json <- function(path) {
  
  path <- as.character(path)[1]
  
  if (is.na(path) || !nzchar(path) || !file.exists(path)) {
    stop(paste("JSON file does not exist:", path))
  }
  
  raw <- jsonlite::fromJSON(
    path,
    simplifyDataFrame = TRUE
  )
  
  process_sensor_data(raw)
}

make_stacked_timecourse_plot <- function(df,
                                         title = "Mud Painting Live Sensor Time Course") {

  panel_order <- c("CO2", "Dissolved O2", "Temperature", "pH", "Eh")

  plot_df <- df %>%
    filter(!is.na(value), display_variable %in% panel_order) %>%
    mutate(
      variable_panel = factor(display_variable, levels = panel_order),
      sensor_label = case_when(
        display_variable %in% c("pH", "Eh") & side %in% c("left", "right") ~
          paste0(layer_label, " ", display_variable, " ", str_to_title(side)),
        TRUE ~ public_label
      )
    )

  shiny::validate(
    shiny::need(nrow(plot_df) > 0, "No data available for plotting.")
  )
  
  end_labels <- plot_df %>%
  group_by(variable_panel, sensor_key) %>%
  slice_max(
    order_by = Time,
    n = 1,
    with_ties = FALSE
  ) %>%
  ungroup()

  color_vals <- plot_df %>%
    distinct(sensor_key, plot_color) %>%
    tibble::deframe()
  
  fill_vals <- plot_df %>%
    distinct(sensor_key, point_fill) %>%
    tibble::deframe()
  
  shape_vals <- plot_df %>%
    distinct(sensor_key, point_shape) %>%
    tibble::deframe()
  
  label_vals <- plot_df %>%
    distinct(sensor_key, sensor_label) %>%
    tibble::deframe()
  
  linetype_vals <- plot_df %>%
    distinct(sensor_key, line_style) %>%
    tibble::deframe()
  
  linewidth_vals <- plot_df %>%
    distinct(sensor_key, line_width) %>%
    tibble::deframe()
  
  size_vals <- plot_df %>%
    distinct(sensor_key, point_size) %>%
    tibble::deframe()

  ggplot(
    plot_df,
    aes(
      x = Time,
      y = value,
      group = sensor_key,
      color = sensor_key,
      fill = sensor_key,
      shape = sensor_key,
      linetype = sensor_key,
      linewidth = sensor_key
    )
  ) +
    geom_line(
      alpha = 0.78,
      lineend = "round"
    ) +
    geom_point(
      aes(size = sensor_key),
      stroke = 1.1,
      alpha = 0.9
    ) +
    ggrepel::geom_text_repel(
      data = end_labels,
      aes(
        x = Time,
        y = value,
        label = sensor_label,
        color = sensor_key
      ),
      inherit.aes = FALSE,
      direction = "y",
      hjust = 0,
      nudge_x = 3600,
      box.padding = 0.35,
      point.padding = 0.2,
      min.segment.length = 0,
      segment.color = "grey65",
      segment.size = 0.3,
      size = 3.2,
      fontface = "bold",
      seed = 123,
      show.legend = FALSE
    ) +
    facet_grid(variable_panel ~ ., scales = "free_y", switch = "y") +
    scale_color_manual(values = color_vals, labels = label_vals) +
    scale_fill_manual(values = fill_vals, labels = label_vals) +
    scale_shape_manual(values = shape_vals, labels = label_vals) +
    scale_linetype_manual(
      values = linetype_vals,
      labels = label_vals
    ) +
    geom_hline(
      yintercept = -Inf,
      color = "grey25",
      linewidth = 0.9,
      inherit.aes = FALSE
    ) +
    scale_linewidth_manual(
      values = linewidth_vals,
      guide = "none"
    ) +
    scale_size_manual(
      values = size_vals,
      guide = "none"
    ) +
    scale_x_datetime(
      date_labels = "%b %d\n%H:%M",
      expand = expansion(mult = c(0.01, 0.22))
    ) +
    labs(
      title = title,
      subtitle = "Shared time axis; each row uses its own y-axis scale.",
      x = NULL,
      y = NULL,
      color = NULL,
      fill = NULL,
      shape = NULL,
      linetype = NULL
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold", size = 22),
      plot.subtitle = element_text(size = 13, color = "grey35"),
      strip.placement = "outside",
      strip.text.y.left = element_text(angle = 0, face = "bold", size = 12),
      panel.spacing.y = grid::unit(0.25, "lines"),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(color = "grey88", linewidth = 0.35),
      panel.grid.major.y = element_line(color = "grey90", linewidth = 0.35),
      legend.position = "none",
      legend.box = "vertical",
      legend.text = element_text(size = 9),
      axis.text.x = element_text(size = 10),
      axis.text.y = element_text(size = 10),
      plot.margin = margin(10, 20, 10, 10)
    ) 
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML(
      "body {background: #fbfaf7; color: #222;}\n",
      ".app-header {padding: 18px 22px; margin: 14px 0 12px 0; border-radius: 14px; background: #f5f2ec; border: 1px solid #ddd4c8;}\n",
      ".app-header h2 {margin-top: 0; margin-bottom: 6px; font-weight: 700;}\n",
      ".app-header p {margin-bottom: 0; font-size: 15px; color: #555;}\n",
      ".status-box {padding: 10px 14px; border-radius: 8px; margin: 8px 0 14px 0; border: 1px solid transparent; font-size: 13px;}\n",
      ".status-fresh {background: #edf7ed; border-color: #b7dfb9; color: #1f5f2c;}\n",
      ".status-stale {background: #fff6e5; border-color: #f0cf88; color: #7a5300;}\n",
      ".status-missing {background: #fdeeee; border-color: #efb0b0; color: #8a1f1f;}\n",
      ".status-unknown {background: #f4f4f4; border-color: #d3d3d3; color: #444;}\n"
    ))
  ),

  div(
    class = "app-header",
    h2("Mud Painting Live Sensor Display"),
    p("Real-time environmental readings from the mud painting installation, shown on a shared 24 hour time course (EST).")
  ),

  uiOutput("data_status_ui"),

  fluidRow(
    column(width = 12, plotOutput("stacked_timecourse", height = "950px"))
  ),

  tags$hr(),

  fluidRow(
    column(width = 4, actionButton("refresh_now", "Refresh now")),
    column(width = 8, fileInput("file", "Optional JSON upload for testing", accept = ".json"))
  )
)

fetch_grovestreams_data <- function(hours = 24) {
  
  api_key <- Sys.getenv("GROVESTREAMS_API_KEY")
  
  if (!nzchar(api_key)) {
    stop(
      paste(
        "The GROVESTREAMS_API_KEY environment variable is missing.",
        "Set it before running the app."
      )
    )
  }
  
  component_id <- "sensors"
  
  end_time <- Sys.time()
  start_time <- end_time - as.difftime(hours, units = "hours")
  
  # Convert times to Unix epoch milliseconds
  end_ms <- floor(as.numeric(end_time) * 1000)
  start_ms <- floor(as.numeric(start_time) * 1000)
  
  request <- httr2::request(
    paste0(
      "https://grovestreams.com/api/comp/",
      utils::URLencode(component_id, reserved = TRUE),
      "/feed"
    )
  ) %>%
    httr2::req_url_query(
      sd = start_ms,
      ed = end_ms,
      retStreamId = ""
    ) %>%
    
    # GroveStreams allows the API key as the Basic Auth username
    httr2::req_auth_basic(
      username = api_key,
      password = ""
    ) %>%
    httr2::req_timeout(30) %>%
    httr2::req_retry(
      max_tries = 3,
      backoff = ~ 2^.x
    )
  
  response <- httr2::req_perform(request)
  
  raw <- httr2::resp_body_json(
    response,
    simplifyVector = TRUE
  )
  
  if (!is.data.frame(raw)) {
    stop("GroveStreams did not return a data frame.")
  }
  
  required_fields <- c("streamId", "time", "data")
  missing_fields <- setdiff(required_fields, names(raw))
  
  if (length(missing_fields) > 0) {
    stop(
      paste(
        "GroveStreams response is missing:",
        paste(missing_fields, collapse = ", ")
      )
    )
  }
  
  raw
}


server <- function(input, output, session) {
  live_result <- reactiveVal(list(
    ok = FALSE,
    error = "Connecting to GroveStreams...",
    data = NULL,
    fetched_at = as.POSIXct(NA),
    refresh_failed = FALSE
  ))

  refresh_live_data <- function() {
    previous <- isolate(live_result())

    tryCatch(
      {
        raw <- fetch_grovestreams_data(hours = 24)
        df <- process_sensor_data(raw)

        if (nrow(df) == 0) {
          stop("GroveStreams returned no observations.")
        }

        live_result(list(
          ok = TRUE,
          error = NULL,
          data = df,
          fetched_at = Sys.time(),
          refresh_failed = FALSE
        ))
      },
      error = function(e) {
        error_message <- conditionMessage(e)

        if (!is.null(previous$data) && nrow(previous$data) > 0) {
          live_result(list(
            ok = TRUE,
            error = error_message,
            data = previous$data,
            fetched_at = previous$fetched_at,
            refresh_failed = TRUE
          ))
        } else {
          live_result(list(
            ok = FALSE,
            error = error_message,
            data = NULL,
            fetched_at = as.POSIXct(NA),
            refresh_failed = TRUE
          ))
        }
      }
    )
  }

  # Runs immediately when a session opens, then once per hour while active.
  observe({
    invalidateLater(60 * 60 * 1000, session)
    refresh_live_data()
  })

  observeEvent(input$refresh_now, {
    refresh_live_data()
  }, ignoreInit = TRUE)

  uploaded_data_result <- reactive({
    req(input$file$datapath)

    tryCatch(
      {
        df <- read_sensor_json(input$file$datapath)
        list(
          ok = TRUE,
          error = NULL,
          data = df,
          fetched_at = Sys.time(),
          refresh_failed = FALSE
        )
      },
      error = function(e) {
        list(
          ok = FALSE,
          error = conditionMessage(e),
          data = NULL,
          fetched_at = Sys.time(),
          refresh_failed = TRUE
        )
      }
    )
  })

  loaded_data_result <- reactive({
    if (!is.null(input$file$datapath)) {
      uploaded_data_result()
    } else {
      live_result()
    }
  })

  loaded_data <- reactive({
    res <- loaded_data_result()
    shiny::validate(
      shiny::need(res$ok, as.character(res$error %||% "Unknown data-loading error"))
    )
    res$data
  })

  output$data_status_ui <- renderUI({
    result <- loaded_data_result()
    uploaded <- !is.null(input$file$datapath)

    if (!result$ok || is.null(result$data)) {
      state <- "missing"
      title <- if (uploaded) "Uploaded JSON could not be read" else "GroveStreams data unavailable"
      detail <- as.character(result$error %||% "Unknown data-loading error")
    } else {
      latest_time <- suppressWarnings(max(result$data$Time, na.rm = TRUE))
      age_minutes <- as.numeric(difftime(Sys.time(), latest_time, units = "mins"))

      if (isTRUE(result$refresh_failed)) {
        state <- "stale"
        title <- "Showing the last successful GroveStreams result"
      } else if (is.finite(age_minutes) && age_minutes <= 90) {
        state <- "fresh"
        title <- if (uploaded) "Uploaded JSON loaded" else "Live GroveStreams data look current"
      } else {
        state <- "stale"
        title <- "Data feed may be stale"
      }

      source_label <- if (uploaded) "Uploaded JSON" else "GroveStreams API"
      fetched_label <- if (!is.na(result$fetched_at)) {
        format(result$fetched_at, "%Y-%m-%d %I:%M:%S %p %Z")
      } else {
        "Unavailable"
      }
      latest_label <- if (is.finite(age_minutes)) {
        format(latest_time, "%Y-%m-%d %I:%M:%S %p %Z")
      } else {
        "Unavailable"
      }

      detail <- paste(
        paste("Source:", source_label),
        paste("Retrieved:", fetched_label),
        paste("Latest observation:", latest_label),
        paste("Observation age:", if (is.finite(age_minutes)) sprintf("%.1f minutes", age_minutes) else "Unavailable"),
        if (isTRUE(result$refresh_failed)) paste("Refresh error:", result$error) else NULL,
        sep = " | "
      )
    }

    div(
      class = paste("status-box", paste0("status-", state)),
      strong(title),
      br(),
      span(detail)
    )
  })

  output$stacked_timecourse <- renderPlot({
    df <- loaded_data()
    req(nrow(df) > 0)

    make_stacked_timecourse_plot(df)
  })
}

shinyApp(ui = ui, server = server)
