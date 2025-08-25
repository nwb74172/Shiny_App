# app.R
# Rio Grande Wild Turkey: Brownie/Barker interactive app + .Rmd runner
# Author: Nicholas Bakner
# Packages ----
suppressPackageStartupMessages({
  library(shiny)
  library(shinyWidgets)
  library(bslib)
  library(DT)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(yaml)
  library(rmarkdown)
})

# ---------- Helpers ----------

# Lincoln estimator with optional uncertainty
# harvest_df: data.frame with columns year, sex, harvest, se_h (optional), lcl (optional), ucl (optional)
# f: harvest rate (scalar) or vector aligned with rows
# se_f: optional scalar/vector SE for f
lincoln_estimates <- function(harvest_df, f, se_f = NA) {
  df <- harvest_df %>%
    mutate(f = f,
           Nhat = harvest / f)
  # SE via delta method if we have either se_h or (lcl/ucl) and se_f
  if (!all(is.na(df$se_h)) | (!all(is.na(df$lcl)) & !all(is.na(df$ucl))) | !all(is.na(se_f))) {
    # If only CI is provided, approximate SE(H) from CI width assuming normality
    if (all(is.na(df$se_h)) & (!all(is.na(df$lcl)) & !all(is.na(df$ucl)))) {
      # approximate SE from 95% CI -> 1.96
      df <- df %>%
        mutate(se_h = (ucl - lcl) / (2 * 1.96))
    }
    # If se_f is scalar, recycle
    if (length(se_f) == 1) se_f <- rep(se_f, nrow(df))
    df$se_f <- se_f
    # delta: Var(N) ≈ (∂N/∂H)^2 Var(H) + (∂N/∂f)^2 Var(f) = (1/f)^2 Var(H) + ( -H/f^2 )^2 Var(f)
    df <- df %>%
      mutate(var_N = (ifelse(is.na(se_h), 0, (se_h^2)) / (f^2)) +
                      ((harvest^2) * (ifelse(is.na(se_f), 0, (se_f^2))) / (f^4)),
             se_N = sqrt(var_N))
  }
  df
}

# Combine age-specific f using an age composition (prop_juv, prop_adult) that sums to 1
combine_f_age <- function(f_adult, f_juv, p_adult = 0.5, p_juv = 0.5) {
  p <- pmax(pmin(p_adult, 1), 0)
  q <- pmax(pmin(p_juv, 1), 0)
  if (abs(p + q - 1) > 1e-6) {
    # renormalize if user entries don't sum to 1
    s <- p + q
    p <- p / s; q <- q / s
  }
  p * f_adult + q * f_juv
}

# Build a generic ggplot theme
theme_app <- function() {
  theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold")
    )
}

# Attempt to read params from .Rmd YAML header
read_rmd_params <- function(path) {
  x <- readLines(path, warn = FALSE)
  if (length(x) < 2) return(NULL)
  if (!grepl("^---\\s*$", x[1])) return(NULL)
  # find closing '---'
  close_idx <- which(grepl("^---\\s*$", x[-1]))
  if (length(close_idx) == 0) return(NULL)
  yaml_text <- paste(x[2:(1 + close_idx[1]-1)], collapse = "\n")
  y <- tryCatch(yaml::yaml.load(yaml_text), error = function(e) NULL)
  if (is.null(y) || is.null(y$params)) return(NULL)
  y$params
}

# UI elements for params list
param_input_for <- function(id, name, value) {
  inputId <- paste0(id, "_", name)
  # Choose input type by R class
  if (is.logical(value)) {
    checkboxInput(inputId, label = name, value = value)
  } else if (is.numeric(value) && length(value) == 1) {
    numericInput(inputId, label = name, value = value)
  } else if (is.character(value) && length(value) == 1) {
    textInput(inputId, label = name, value = value)
  } else if (is.list(value)) {
    # For lists, convert to JSON text
    textAreaInput(inputId, label = paste0(name, " (JSON)"),
                  value = jsonlite::toJSON(value, auto_unbox = TRUE, pretty = TRUE), rows = 4)
  } else {
    textInput(inputId, label = name, value = as.character(value))
  }
}

collect_param_values <- function(input, id, params) {
  out <- list()
  for (nm in names(params)) {
    inputId <- paste0(id, "_", nm)
    val <- input[[inputId]]
    # Try to parse JSON for list fields
    if (is.character(val) && grepl("^\\s*\\{", val)) {
      val <- tryCatch(jsonlite::fromJSON(val), error = function(e) val)
    }
    out[[nm]] <- val
  }
  out
}

# Default TPWD-like harvest table (from Table 4 of Buckley et al. 2022)
default_harvest <- tibble::tribble(
  ~year, ~sex, ~harvest, ~lcl, ~ucl,
  2016, "Male",   42664, 13334, 74786,
  2017, "Male",   37603,  9816, 67818,
  2018, "Male",   26606,  2559, 56122,
  2019, "Male",   24017,  2204, 48221,
  2020, "Male",   17771,   647, 40486,
  2016, "Female",  8060,   460, 17978,
  2017, "Female",  5100,    51, 14073,
  2018, "Female",  4618,    42, 13748,
  2019, "Female",  3804,    39, 11212,
  2020, "Female",  3689,   600,  7197
) %>% mutate(se_h = NA_real_)

# ---------- UI ----------

ui <- page_navbar(
  title = "Buckley et al. (2022) – Brownie/Barker Interactive",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = NULL,
  nav("Upload & Defaults",
      layout_column_wrap(
        width = 1/2,
        card(
          card_header("Harvest data"),
          p("Use the default Texas harvest table (2016–2020) or upload your own CSV with columns: ",
            code("year, sex, harvest"), " and optionally ", code("se_h"), ", ", code("lcl"), ", ", code("ucl"), "."),
          prettySwitch("use_default_h", "Use default harvest table", value = TRUE),
          fileInput("harvest_csv", "Upload CSV (optional)", accept = c(".csv")),
          DTOutput("harvest_tbl"),
          br(),
          downloadButton("dl_harvest", "Download current harvest table")
        ),
        card(
          card_header("Append next year's data (live updates)"),
          fluidRow(
            column(6,
                   pickerInput("add_sex", "Sex", choices = c("Male","Female"), selected = "Male"),
                   numericInput("add_year", "Year", value = NA, min = 1900, max = 2100, step = 1),
                   actionButton("guess_year", "Auto-fill next year")
            ),
            column(6,
                   numericInput("add_harvest", "Harvest", value = NA, min = 0, step = 1),
                   numericInput("add_se_h", "SE(H) (optional)", value = NA),
                   numericInput("add_lcl", "LCL (optional)", value = NA),
                   numericInput("add_ucl", "UCL (optional)", value = NA)
            )
          ),
          div(
            actionButton("add_row", "Add row to table", class = "btn-primary"),
            actionButton("undo_add", "Undo last add"),
            actionButton("reset_table", "Reset to defaults")
          ),
          br(),
          helpText("Tip: If you provide LCL/UCL but not SE(H), the app approximates SE(H) from the CI width. Plots/tables update automatically.")
        ),
        card(
          card_header("Notes & defaults from Buckley et al. (2022)"),
          tags$ul(
            tags$li("Male (Brownie) defaults: S_adult ≈ 0.49, S_juv ≈ 0.96; f_adult ≈ 0.095; f_juv ≈ 0.036; combined f_male ≈ 0.13"),
            tags$li("Female (Barker) defaults: S_adult ≈ 0.68, S_juv ≈ 0.98; r_spring ≈ 0.013; r_fall ≈ 0.017; detection p_banded ≈ 0.006; p_tel_recapture ≈ 0.54; p_tel_resight ≈ 0.98"),
            tags$li("Index harvest rate under Barker: f = r × (1 − S)"),
            tags$li("Lincoln abundance: N̂ = Ĥ / f")
          ),
          p("Source: Buckley et al. 2022, ",
            a("JWM 86:e22312", href="https://doi.org/10.1002/jwmg.22312", target = "_blank"),
            ". Use these as starting points and adjust as needed for your analyses.")
        )
      )
  ),
  nav("Male (Brownie)",
      layout_sidebar(
        sidebar = sidebar(
          h5("Parameters"),
          prettySwitch("male_age_specific", "Use age-specific f", value = FALSE),
          conditionalPanel(
            "input.male_age_specific == true",
            numericInput("f_adult", "Adult recovery f_adult", value = 0.095, min = 0, max = 1, step = 0.001),
            numericInput("f_juv", "Juvenile recovery f_juv", value = 0.036, min = 0, max = 1, step = 0.001),
            sliderInput("p_adult", "Proportion adult in harvest (for combining f)", min = 0, max = 1, value = 0.7),
            p("Combined f = p_adult * f_adult + (1−p_adult) * f_juv")
          ),
          conditionalPanel(
            "input.male_age_specific == false",
            numericInput("f_male", "Combined male harvest rate f", value = 0.13, min = 0, max = 1, step = 0.001)
          ),
          hr(),
          h6("Optional: Survival (for reference)"),
          numericInput("S_m_adult", "S_adult", value = 0.49, min = 0, max = 1, step = 0.001),
          numericInput("S_m_juv", "S_juv", value = 0.96, min = 0, max = 1, step = 0.001),
          hr(),
          h6("Uncertainty (optional)"),
          numericInput("se_f_male", "SE(f) (scalar, optional)", value = NA)
        ),
        card(
          card_header("Male abundance from Lincoln estimator"),
          plotOutput("male_plot", height = 350),
          DTOutput("male_table"),
          br(),
          downloadButton("dl_male", "Download male results")
        )
      )
  ),
  nav("Female (Barker)",
      layout_sidebar(
        sidebar = sidebar(
          h5("Parameters"),
          radioButtons("fem_mode", "Compute f by:", choices = c("Season-specific r & age-specific S"="season",
                                                                "Single combined values"="combined"),
                       inline = FALSE),
          conditionalPanel(
            "input.fem_mode == 'season'",
            h6("Reporting rate r"),
            numericInput("r_spring", "r_spring", value = 0.013, min = 0, max = 1, step = 0.0005),
            numericInput("r_fall",   "r_fall",   value = 0.017, min = 0, max = 1, step = 0.0005),
            h6("Survival S (age-specific; used to derive 1-S)"),
            numericInput("S_f_adult", "S_adult", value = 0.68, min = 0, max = 1, step = 0.001),
            numericInput("S_f_juv",   "S_juv",   value = 0.98, min = 0, max = 1, step = 0.001),
            sliderInput("p_adult_f", "Proportion adult in harvest (to combine across ages)", min = 0, max = 1, value = 0.8),
            pickerInput("season_mix", "Seasons to include (weights will be equal if both picked)",
                        choices = c("Spring","Fall"), selected = c("Spring","Fall"), multiple = TRUE)
          ),
          conditionalPanel(
            "input.fem_mode == 'combined'",
            numericInput("f_female", "Combined female harvest index f", value = 0.009, min = 0, max = 1, step = 0.0005)
          ),
          hr(),
          h6("Detection (from telemetry/bands; reference)"),
          numericInput("p_banded", "p_banded (band-only detection)", value = 0.006, min = 0, max = 1, step = 0.0005),
          numericInput("p_tel_rec", "p_tel_recapture", value = 0.54, min = 0, max = 1, step = 0.001),
          numericInput("p_tel_res", "p_tel_resight", value = 0.98, min = 0, max = 1, step = 0.001),
          hr(),
          h6("Uncertainty (optional)"),
          numericInput("se_f_female", "SE(f) (scalar, optional)", value = NA)
        ),
        card(
          card_header("Female abundance from Lincoln estimator"),
          plotOutput("female_plot", height = 350),
          DTOutput("female_table"),
          br(),
          downloadButton("dl_female", "Download female results")
        )
      )
  ),
  nav("Run .Rmd model",
      layout_sidebar(
        sidebar = sidebar(
          fileInput("rmd_file", "Upload a parameterized .Rmd", accept = c(".Rmd")),
          uiOutput("rmd_params_ui"),
          textInput("rmd_outname", "Output filename (HTML/PDF/Word)", value = "model_output.html"),
          selectInput("rmd_format", "Output format", choices = c("html_document", "pdf_document", "word_document")),
          actionButton("render_rmd", "Render .Rmd", class = "btn-success")
        ),
        card(
          card_header("Rendered model output"),
          uiOutput("rmd_viewer"),
          br(),
          uiOutput("rmd_download_ui")
        )
      )
  )
)

# ---------- SERVER ----------

server <- function(input, output, session) {

  # --- Harvest data reactive + history for undo ---
  harvest_react <- reactiveVal(default_harvest)
  harvest_history <- reactiveVal(list(default_harvest)) # stack of tables

  observeEvent(input$use_default_h, {
    if (isTRUE(input$use_default_h)) {
      harvest_react(default_harvest)
      harvest_history(list(default_harvest))
    }
  }, ignoreInit = TRUE)

  observeEvent(input$harvest_csv, {
    req(input$harvest_csv$datapath)
    df <- readr::read_csv(input$harvest_csv$datapath, show_col_types = FALSE)
    req(all(c("year","sex","harvest") %in% names(df)))
    # ensure required columns exist
    for (nm in c("se_h","lcl","ucl")) if (!nm %in% names(df)) df[[nm]] <- NA_real_
    df <- df %>% mutate(sex = as.character(sex))
    harvest_react(df)
    harvest_history(list(df))
  }, ignoreInit = TRUE)

  # Auto-fill next year
  observeEvent(input$guess_year, {
    cur <- harvest_react()
    next_y <- suppressWarnings(max(cur$year, na.rm = TRUE) + 1)
    if (is.finite(next_y)) {
      updateNumericInput(session, "add_year", value = next_y)
    }
  })

  
  # Add row to table
  observeEvent(input$add_row, {
    req(input$add_sex)
    # Guard numeric inputs; req() cancels the observer if any condition is FALSE/NA
    req(!is.null(input$add_year), !is.na(input$add_year), is.finite(input$add_year))
    req(!is.null(input$add_harvest), !is.na(input$add_harvest), is.finite(input$add_harvest))
    if (input$add_harvest < 0) {
      showNotification("Harvest must be a non-negative number", type = "error", duration = 3)
      return(invisible(NULL))
    }
    new_row <- tibble::tibble(
      year = as.integer(input$add_year),
      sex = as.character(input$add_sex),
      harvest = as.numeric(input$add_harvest),
      lcl = ifelse(is.na(input$add_lcl), NA_real_, as.numeric(input$add_lcl)),
      ucl = ifelse(is.na(input$add_ucl), NA_real_, as.numeric(input$add_ucl)),
      se_h = ifelse(is.na(input$add_se_h), NA_real_, as.numeric(input$add_se_h))
    )
    cur <- harvest_react()
    new_df <- dplyr::bind_rows(cur, new_row) %>% arrange(year, sex)
    # push to history
    harvest_history(append(harvest_history(), list(new_df)))
    harvest_react(new_df)
    showNotification("Added 1 row to harvest table.", type = "message", duration = 2)
  })

  # Undo last add (revert to previous snapshot if available)
  observeEvent(input$undo_add, {
    hist <- harvest_history()
    if (length(hist) > 1) {
      hist <- hist[-length(hist)]
      harvest_history(hist)
      harvest_react(hist[[length(hist)]])
      showNotification("Reverted to previous table.", type = "warning", duration = 2)
    } else {
      showNotification("Nothing to undo.", type = "error", duration = 2)
    }
  })

  # Reset to defaults
  observeEvent(input$reset_table, {
    harvest_react(default_harvest)
    harvest_history(list(default_harvest))
    showNotification("Table reset to defaults.", type = "warning", duration = 2)
  })

  output$harvest_tbl <- renderDT({
    datatable(harvest_react(), rownames = FALSE, options = list(pageLength = 10))
  })

  output$dl_harvest <- downloadHandler(
    filename = function() "harvest_table.csv",
    content = function(file) readr::write_csv(harvest_react(), file)
  )

  # --- Male (Brownie) calculations (auto-updating) ---
  male_calc <- reactive({
    dfm <- harvest_react() %>% filter(tolower(sex) == "male")
    req(nrow(dfm) > 0)
    if (isTRUE(input$male_age_specific)) {
      f_c <- combine_f_age(input$f_adult, input$f_juv, p_adult = input$p_adult, p_juv = 1-input$p_adult)
    } else {
      f_c <- input$f_male
    }
    res <- lincoln_estimates(dfm, f = f_c, se_f = input$se_f_male)
    res
  })

  output$male_table <- renderDT({
    req(male_calc())
    datatable(male_calc() %>%
                transmute(year, harvest, f, Nhat = round(Nhat,0), se_N = ifelse(is.na(se_N), NA, round(se_N,0))),
              rownames = FALSE, options = list(dom = 't'))
  })

  output$male_plot <- renderPlot({
    req(male_calc())
    ggplot(male_calc(), aes(x = year, y = Nhat)) +
      geom_line() + geom_point() +
      geom_errorbar(aes(ymin = ifelse(is.na(se_N), Nhat, Nhat - 1.96*se_N),
                        ymax = ifelse(is.na(se_N), Nhat, Nhat + 1.96*se_N)),
                    width = 0.2) +
      labs(title = "Male abundance (Lincoln)", x = "Year", y = "N̂") +
      theme_app()
  })

  output$dl_male <- downloadHandler(
    filename = function() "male_lincoln_results.csv",
    content = function(file) readr::write_csv(male_calc(), file)
  )

  # --- Female (Barker) calculations (auto-updating) ---
  female_calc <- reactive({
    dff <- harvest_react() %>% filter(tolower(sex) == "female")
    req(nrow(dff) > 0)
    if (identical(input$fem_mode, "combined")) {
      f_c <- input$f_female
    } else {
      # Age-combined S
      S_c <- input$p_adult_f * input$S_f_adult + (1 - input$p_adult_f) * input$S_f_juv
      # season mixture: equal weights for selected seasons
      seas <- input$season_mix
      req(length(seas) > 0)
      rs <- c(Spring = input$r_spring, Fall = input$r_fall)[seas]
      f_vec <- rs * (1 - S_c)
      f_c <- mean(f_vec) # equal weights
    }
    res <- lincoln_estimates(dff, f = f_c, se_f = input$se_f_female)
    res
  })

  output$female_table <- renderDT({
    req(female_calc())
    datatable(female_calc() %>%
                transmute(year, harvest, f, Nhat = round(Nhat,0), se_N = ifelse(is.na(se_N), NA, round(se_N,0))),
              rownames = FALSE, options = list(dom = 't'))
  })

  output$female_plot <- renderPlot({
    req(female_calc())
    ggplot(female_calc(), aes(x = year, y = Nhat)) +
      geom_line() + geom_point() +
      geom_errorbar(aes(ymin = ifelse(is.na(se_N), Nhat, Nhat - 1.96*se_N),
                        ymax = ifelse(is.na(se_N), Nhat, Nhat + 1.96*se_N)),
                    width = 0.2) +
      labs(title = "Female abundance (Lincoln)", x = "Year", y = "N̂") +
      theme_app()
  })

  output$dl_female <- downloadHandler(
    filename = function() "female_lincoln_results.csv",
    content = function(file) readr::write_csv(female_calc(), file)
  )

  # --- Rmd runner ---
  rmd_params <- reactiveVal(NULL)
  rmd_path <- reactiveVal(NULL)

  observeEvent(input$rmd_file, {
    req(input$rmd_file$datapath)
    rmd_path(input$rmd_file$datapath)
    params <- read_rmd_params(input$rmd_file$datapath)
    rmd_params(params)
  })

  output$rmd_params_ui <- renderUI({
    params <- rmd_params()
    if (is.null(params)) {
      tagList(
        helpText("Upload a parameterized .Rmd. If the YAML includes a 'params:' section, controls will appear here.")
      )
    } else {
      id <- "rmdp"
      tagList(
        h5("Rmd parameters"),
        lapply(names(params), function(nm) param_input_for(id, nm, params[[nm]]))
      )
    }
  })

  rendered_path <- reactiveVal(NULL)

  observeEvent(input$render_rmd, {
    req(rmd_path())
    params <- rmd_params()
    param_vals <- if (is.null(params)) list() else collect_param_values(input, "rmdp", params)
    outdir <- tempfile("rmd_out_"); dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
    outfile <- file.path(outdir, input$rmd_outname)
    fmt <- switch(input$rmd_format,
                  html_document = html_document(),
                  pdf_document = pdf_document(),
                  word_document = word_document())
    withProgress(message = "Rendering…", value = 0.1, {
      incProgress(0.4)
      rmarkdown::render(input = rmd_path(),
                        output_format = fmt,
                        output_file = outfile,
                        params = param_vals,
                        envir = new.env(parent = globalenv()),
                        quiet = TRUE)
      incProgress(0.5)
    })
    rendered_path(outfile)
  })

  output$rmd_viewer <- renderUI({
    req(rendered_path())
    ext <- tools::file_ext(rendered_path())
    if (ext == "html") {
      tags$iframe(src = paste0("file:///", rendered_path()), style = "width:100%; height:600px; border:1px solid #ddd;")
    } else {
      tagList(
        p("Rendered file ready:"),
        code(basename(rendered_path()))
      )
    }
  })

  output$rmd_download_ui <- renderUI({
    req(rendered_path())
    downloadLink("dl_rmd", "Download rendered file")
  })

  output$dl_rmd <- downloadHandler(
    filename = function() basename(rendered_path()),
    content = function(file) {
      file.copy(rendered_path(), file, overwrite = TRUE)
    }
  )
}

shinyApp(ui, server)
