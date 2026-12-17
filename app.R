Sys.setenv(
  UV_CACHE_DIR = "/tmp/uv-cache",
  RETICULATE_VIRTUALENV_ROOT = "/tmp/reticulate-envs",
  RETICULATE_USE_MANAGED_VENV = "yes"
)

library(shiny)
library(ggplot2)
library(maps)
library(reticulate)

# Declare required Python packages before Python initializes
py_require(
  packages = c("copernicusmarine", "xarray", "netCDF4", "numpy", "requests"),
  python_version = ">=3.10"
)

py_init_error <- NULL
cm <- tryCatch(
  import("copernicusmarine", convert = FALSE),
  error = function(e) {
    py_init_error <<- conditionMessage(e)
    NULL
  }
)

py_req <- tryCatch(
  import("requests", convert = FALSE),
  error = function(e) NULL
)

is_py_none <- function(x) {
  is.null(x) || inherits(x, "python.builtin.NoneType") ||
    (inherits(x, "externalptr") && isTRUE(tryCatch(py_is_null_xptr(x), error = function(e) FALSE)))
}

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || !nzchar(as.character(a)[1])) b else a
}

# Read Copernicus credentials from environment or EDITO Vault on the server
load_cmems_credentials <- function() {
  env_user <- trimws(Sys.getenv("COPERNICUSMARINE_SERVICE_USERNAME", unset = ""))
  env_pwd <- trimws(Sys.getenv("COPERNICUSMARINE_SERVICE_PASSWORD", unset = ""))
  
  if (nzchar(env_user) && nzchar(env_pwd)) {
    return(list(
      username = env_user,
      password = env_pwd,
      source = "environment",
      detail = "Loaded from COPERNICUSMARINE_SERVICE_USERNAME / PASSWORD"
    ))
  }
  
  vault_url <- Sys.getenv("VAULT_ADDR", unset = "https://vault.dive.edito.eu")
  vault_token <- trimws(Sys.getenv("VAULT_TOKEN", unset = Sys.getenv("EDITO_VAULT_TOKEN", unset = "")))
  secret_path <- trimws(Sys.getenv("CMEMS_VAULT_SECRET_PATH", unset = ""))
  
  if (!nzchar(vault_token) || !nzchar(secret_path) || is_py_none(py_req)) {
    return(list(
      username = if (nzchar(env_user)) env_user else "",
      password = if (nzchar(env_pwd)) env_pwd else "",
      source = "missing",
      detail = "Provide COPERNICUSMARINE_SERVICE_USERNAME/PASSWORD or VAULT_TOKEN + CMEMS_VAULT_SECRET_PATH in the container environment."
    ))
  }
  
  base_url <- sub("/+$", "", trimws(vault_url))
  clean_path <- sub("^/+", "", secret_path)
  
  candidate_urls <- unique(c(
    if (grepl("^data/", clean_path)) paste0(base_url, "/v1/secret-kv/", clean_path) else NULL,
    if (grepl("^secret-kv/data/", clean_path)) paste0(base_url, "/v1/", clean_path) else NULL,
    if (grepl("^secret-kv/", clean_path) && !grepl("^secret-kv/data/", clean_path)) {
      paste0(base_url, "/v1/secret-kv/data/", sub("^secret-kv/", "", clean_path))
    } else {
      NULL
    },
    paste0(base_url, "/v1/", clean_path)
  ))
  
  for (url in candidate_urls) {
    res <- tryCatch({
      resp <- py_req$get(
        url,
        headers = py_dict(c("X-Vault-Token"), c(vault_token)),
        timeout = 10
      )
      if (as.integer(py_to_r(resp$status_code)) == 200L) {
        py_to_r(resp$json())
      } else {
        NULL
      }
    }, error = function(e) NULL)
    
    if (!is.null(res)) {
      kv_data <- if (!is.null(res$data$data) && is.list(res$data$data)) {
        res$data$data
      } else if (!is.null(res$data) && is.list(res$data)) {
        res$data
      } else {
        list()
      }
      
      u <- trimws(as.character(
        kv_data[["COPERNICUSMARINE_SERVICE_USERNAME"]] %||%
          kv_data[["$COPERNICUSMARINE_SERVICE_USERNAME"]] %||%
          kv_data[["username"]] %||%
          kv_data[["$USERNAME"]] %||% ""
      ))
      p <- trimws(as.character(
        kv_data[["COPERNICUSMARINE_SERVICE_PASSWORD"]] %||%
          kv_data[["$COPERNICUSMARINE_SERVICE_PASSWORD"]] %||%
          kv_data[["password"]] %||%
          kv_data[["$PASSWORD"]] %||% ""
      ))
      
      if (nzchar(u) && nzchar(p)) {
        return(list(
          username = u,
          password = p,
          source = "EDITO Vault",
          detail = paste("Loaded from", url)
        ))
      }
    }
  }
  
  list(
    username = env_user,
    password = env_pwd,
    source = "vault_error",
    detail = "Could not read Copernicus credentials from EDITO Vault."
  )
}

ui <- fluidPage(
  titlePanel("Copernicus IBI Daily Salinity Explorer (R Shiny)"),
  sidebarLayout(
    sidebarPanel(
      textInput(
        "dataset_id",
        "Copernicus Dataset ID",
        value = Sys.getenv(
          "CMEMS_IBI_SALINITY_DATASET",
          "cmems_mod_ibi_phy-sal_my_0.027deg_P1D-m"
        )
      ),
      helpText("Verify the exact daily IBI salinity dataset ID in Copernicus Marine if needed (e.g., cmems_mod_ibi_phy-sal_my_0.027deg_P1D-m or versioned ID)."),
      dateRangeInput(
        "date_range",
        "Daily Date Range",
        start = as.Date("2026-06-01"),
        end = as.Date("2026-06-14")
      ),
      numericInput("lat_min", "Min Latitude (°N)", value = 36.0, min = 26, max = 56, step = 0.25),
      numericInput("lat_max", "Max Latitude (°N)", value = 45.0, min = 26, max = 56, step = 0.25),
      numericInput("lon_min", "Min Longitude (°E)", value = -12.0, min = -20, max = 6, step = 0.25),
      numericInput("lon_max", "Max Longitude (°E)", value = -2.0, min = -20, max = 6, step = 0.25),
      numericInput("depth_idx", "Depth Index (0 = surface)", value = 0L, min = 0L, max = 49L, step = 1L),
      numericInput("pt_lat", "Time-Series Lat (°N)", value = 40.15, min = 26, max = 56, step = 0.1),
      numericInput("pt_lon", "Time-Series Lon (°E)", value = -9.10, min = -20, max = 6, step = 0.1),
      actionButton("load_btn", "Load Salinity Data", class = "btn-primary"),
      hr(),
      tags$strong("Status / Diagnostics"),
      verbatimTextOutput("status_msg")
    ),
    mainPanel(
      h4("Mean Salinity Map (PSU)"),
      plotOutput("salinity_map", height = "400px"),
      hr(),
      h4("Daily Salinity Time Series (PSU)"),
      plotOutput("salinity_series", height = "400px")
    )
  )
)

server <- function(input, output, session) {
  cred_status <- load_cmems_credentials()
  
  initial_msg <- if (!is_py_none(cm) && is.null(py_init_error)) {
    paste0(
      "Python and copernicusmarine ready.\n",
      "Auth source: ", cred_status$source, " (", cred_status$detail, ")\n",
      "Username ready: ", nzchar(cred_status$username),
      " | Password ready: ", nzchar(cred_status$password)
    )
  } else {
    paste0(
      "Python import error:\n", if (is.null(py_init_error)) "copernicusmarine returned None" else py_init_error, "\n\n",
      "reticulate::py_config():\n",
      paste(capture.output(try(py_config(), silent = TRUE)), collapse = "\n")
    )
  }
  
  status_text <- reactiveVal(initial_msg)
  
  salinity_da <- eventReactive(input$load_btn, {
    validate(
      need(!is_py_none(cm), paste("copernicusmarine is not available:", py_init_error)),
      need(nzchar(trimws(input$dataset_id)), "Please enter a valid Copernicus Dataset ID."),
      need(!is.na(input$date_range[1]) && !is.na(input$date_range[2]), "Please select valid start and end dates."),
      need(input$date_range[1] <= input$date_range[2], "Start date must be on or before end date."),
      need(input$lat_min < input$lat_max, "Min Latitude must be less than Max Latitude."),
      need(input$lon_min < input$lon_max, "Min Longitude must be less than Max Longitude.")
    )
    
    status_text("Connecting to Copernicus Marine...")
    
    creds <- load_cmems_credentials()
    has_user <- nzchar(creds$username)
    has_pwd <- nzchar(creds$password)
    
    ds <- tryCatch(
      cm$open_dataset(
        dataset_id = trimws(input$dataset_id),
        variables = list("so"),
        minimum_longitude = as.numeric(input$lon_min),
        maximum_longitude = as.numeric(input$lon_max),
        minimum_latitude = as.numeric(input$lat_min),
        maximum_latitude = as.numeric(input$lat_max),
        start_datetime = paste0(as.character(input$date_range[1]), "T00:00:00"),
        end_datetime = paste0(as.character(input$date_range[2]), "T23:59:59"),
        username = if (has_user) creds$username else NULL,
        password = if (has_pwd) creds$password else NULL
      ),
      error = function(e) {
        msg <- paste("Data load error:", conditionMessage(e))
        status_text(msg)
        validate(need(FALSE, msg))
      }
    )
    
    validate(
      need(
        !is_py_none(ds),
        paste0(
          "open_dataset() returned None for dataset '", trimws(input$dataset_id),
          "' and dates ", as.character(input$date_range[1]), " to ", as.character(input$date_range[2]),
          ". Check Copernicus credentials (source: ", creds$source, "), dataset ID, and date range."
        )
      )
    )
    
    da <- tryCatch(ds[["so"]], error = function(e) NULL)
    validate(
      need(!is_py_none(da), "Variable 'so' was not found in the returned dataset (None).")
    )
    
    dims_r <- py_to_r(da$dims)
    sizes_r <- py_to_r(da$sizes)
    
    if ("depth" %in% dims_r && !is.null(sizes_r[["depth"]])) {
      n_depth <- as.integer(sizes_r[["depth"]])
      validate(need(n_depth > 0L, "Depth dimension has size 0."))
      idx <- min(max(as.integer(input$depth_idx), 0L), n_depth - 1L)
      da <- da$isel(depth = idx)
    }
    
    n_time <- if ("time" %in% dims_r && !is.null(sizes_r[["time"]])) {
      as.integer(sizes_r[["time"]])
    } else {
      0L
    }
    
    validate(need(n_time > 0L, "No daily time steps returned for the selected date range."))
    
    time_vals <- tryCatch(py_to_r(da$coords[["time"]]$values), error = function(e) NULL)
    time_info <- if (!is.null(time_vals) && length(time_vals) > 0) {
      t_range <- range(as.Date(as.character(time_vals)), na.rm = TRUE)
      paste0(" (", t_range[1], " to ", t_range[2], ")")
    } else {
      ""
    }
    
    status_text(paste0("Loaded ", n_time, " daily time steps", time_info, " for variable 'so' via ", creds$source))
    da
  })
  
  output$status_msg <- renderText({
    status_text()
  })
  
  output$salinity_map <- renderPlot({
    da <- salinity_da()
    validate(need(!is_py_none(da), "Salinity dataset is unavailable."))
    
    mean_da <- tryCatch(da$mean(dim = "time", skipna = TRUE), error = function(e) NULL)
    validate(need(!is_py_none(mean_da), "Could not compute time mean (returned None)."))
    
    mean_df <- tryCatch(
      py_to_r(mean_da$to_dataframe(name = "so_mean")$reset_index()),
      error = function(e) NULL
    )
    validate(
      need(!is.null(mean_df) && nrow(mean_df) > 0, "No spatial grid points returned for the selected bounding box.")
    )
    
    ggplot(mean_df, aes(x = longitude, y = latitude, fill = so_mean)) +
      geom_tile() +
      geom_point(
        data = data.frame(lon = input$pt_lon, lat = input$pt_lat),
        aes(x = lon, y = lat),
        inherit.aes = FALSE,
        color = "red",
        size = 2.5
      ) +
      coord_quickmap() +
      scale_fill_viridis_c(name = "Salinity (PSU)", na.value = "grey90") +
      labs(
        title = "Mean Sea Water Salinity",
        x = "Longitude (°E)",
        y = "Latitude (°N)"
      ) +
      theme_minimal()
  })
  
  output$salinity_series <- renderPlot({
    da <- salinity_da()
    validate(need(!is_py_none(da), "Salinity dataset is unavailable."))
    
    pt_da <- tryCatch(
      da$sel(
        latitude = as.numeric(input$pt_lat),
        longitude = as.numeric(input$pt_lon),
        method = "nearest"
      ),
      error = function(e) NULL
    )
    validate(need(!is_py_none(pt_da), "Could not extract point time series (returned None)."))
    
    pt_df <- tryCatch(
      py_to_r(pt_da$to_dataframe(name = "so_daily")$reset_index()),
      error = function(e) NULL
    )
    validate(
      need(!is.null(pt_df) && nrow(pt_df) > 0, "No time-series values found for the selected point.")
    )
    
    pt_df$time <- as.Date(pt_df$time)
    
    ggplot(pt_df, aes(x = time, y = so_daily)) +
      geom_line(linewidth = 0.8) +
      geom_point(size = 2) +
      labs(
        title = "Daily Salinity at Nearest Grid Point",
        x = "Date",
        y = "Salinity (PSU)"
      ) +
      theme_minimal()
  })
}

shinyApp(ui, server)
