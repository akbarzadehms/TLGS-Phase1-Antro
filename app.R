
# app.R  (self-contained with bundled data)
# By default, the app loads data from ./data/anthro1_v2_20Jun2020.csv (bundled with the repo).
# You can untick "Use bundled data" to upload a new CSV at runtime.
suppressPackageStartupMessages({
  library(shiny); library(readr); library(dplyr); library(tidyr)
  library(purrr); library(stringr); library(tibble); library(DT); library(ggplot2)
})

BUNDLED_PATH <- "data/anthro1_v2_20Jun2020.csv"

is_categorical <- function(x) is.factor(x) || is.character(x) || is.logical(x)
safe_quantile <- function(x) stats::quantile(x, probs = c(0, .25, .5, .75, 1), na.rm = TRUE, names = FALSE)

describe_numeric <- function(x) {
  x_num <- suppressWarnings(as.numeric(x))
  n_total <- length(x_num); n_missing <- sum(is.na(x_num)); n_nonmiss <- n_total - n_missing
  if (n_nonmiss == 0) return(tibble(Statistic = c("N","Missing"), Value = c(n_total, n_missing)))
  qs <- safe_quantile(x_num); mean_x <- mean(x_num, na.rm = TRUE); sd_x <- stats::sd(x_num, na.rm = TRUE)
  iqr_x <- qs[4] - qs[2]; cv_x <- if (isTRUE(mean_x != 0)) sd_x/mean_x else NA_real_
  tibble(Statistic = c("N","Missing","Mean","SD","Min","Q1 (25%)","Median","Q3 (75%)","Max","IQR","CV (SD/Mean)"),
         Value = c(n_total, n_missing, mean_x, sd_x, qs[1], qs[2], qs[3], qs[4], qs[5], iqr_x, cv_x))
}

describe_numeric_row <- function(x, name) {
  x_num <- suppressWarnings(as.numeric(x))
  n_total <- length(x_num); n_missing <- sum(is.na(x_num)); n_nonmiss <- n_total - n_missing
  if (n_nonmiss == 0) return(tibble(variable = name, N = n_total, Missing = n_missing,
                                    Mean = NA_real_, SD = NA_real_, Min = NA_real_, Q1 = NA_real_,
                                    Median = NA_real_, Q3 = NA_real_, Max = NA_real_, IQR = NA_real_, CV = NA_real_))
  qs <- safe_quantile(x_num); mean_x <- mean(x_num, na.rm = TRUE); sd_x <- stats::sd(x_num, na.rm = TRUE)
  iqr_x <- qs[4] - qs[2]; cv_x <- if (isTRUE(mean_x != 0)) sd_x/mean_x else NA_real_
  tibble(variable = name, N = n_total, Missing = n_missing, Mean = mean_x, SD = sd_x,
         Min = qs[1], Q1 = qs[2], Median = qs[3], Q3 = qs[4], Max = qs[5], IQR = iqr_x, CV = cv_x)
}

describe_categorical <- function(x) {
  x_chr <- as.character(x); n_total <- length(x_chr); n_missing <- sum(is.na(x_chr) | x_chr == "")
  tbl <- as.data.frame(table(x_chr, useNA = "no"), stringsAsFactors = FALSE) %>%
    arrange(desc(Freq)) %>% mutate(Percent = 100 * Freq / n_total)
  if (nrow(tbl) > 20) tbl <- head(tbl, 20)
  names(tbl) <- c("Level","Count","Percent")
  list(head = tibble(Statistic = c("N","Missing","Distinct Levels"),
                     Value = c(n_total, n_missing, dplyr::n_distinct(x_chr))),
       body = tbl)
}

infer_type <- function(x) {
  if (is.logical(x)) return("logical")
  if (is.factor(x)) return("factor")
  if (is.character(x)) return("character")
  if (inherits(x, "Date")) return("Date")
  if (inherits(x, "POSIXct") || inherits(x, "POSIXt")) return("POSIXct")
  if (is.numeric(x)) return("numeric")
  class(x)[1]
}

peek_values <- function(x, n = 3) { vals <- x[!is.na(x)]; head(unique(vals), n = n) }

build_variable_catalog <- function(df) {
  tibble(
    name = names(df),
    type = purrr::map_chr(df, infer_type),
    n_missing = purrr::map_int(df, ~sum(is.na(.x))),
    n_non_missing = purrr::map_int(df, ~sum(!is.na(.x))),
    distinct = purrr::map_int(df, ~dplyr::n_distinct(.x, na.rm = TRUE)),
    examples = purrr::map_chr(df, ~{ ex <- peek_values(.x, 3); paste(utils::head(as.character(ex), 3), collapse = ", ") })
  ) %>% arrange(name)
}

ui <- fluidPage(
  titlePanel("Variable Catalog & Descriptive Stats (TLGS)"),
  sidebarLayout(
    sidebarPanel(
      checkboxInput("use_bundle", "Use bundled data", TRUE),
      conditionalPanel("!input.use_bundle",
        fileInput("file", "Upload a CSV file", accept = c(".csv", "text/csv")),
        checkboxInput("header", "First row as header", TRUE),
        radioButtons("sep", "Delimiter", choices = c(Comma = ",", Semicolon = ";", Tab = "\t"), selected = ","),
        radioButtons("quote", "Quote", choices = c(None = "", "Double Quote" = '"', "Single Quote" = "'"), selected = '"')
      ),
      tags$hr(),
      tags$h4("Pick or type a variable"),
      selectizeInput("var", "Variable", choices = NULL, options = list(placeholder = "Type a variable name...")),
      tags$small("Tip: start typing to filter the variable list."),
      tags$hr(),
      tags$h4("Numeric (pick up to 5)"),
      selectizeInput("vars5", "Numeric variables (max 5)", choices = NULL, multiple = TRUE,
                     options = list(placeholder = "Select up to 5 numeric variables", maxItems = 5)),
      actionButton("go5", "Analyze selected")
    ),
    mainPanel(
      tabsetPanel(
        id = "tabs",
        tabPanel("Variables", tags$br(), DTOutput("catalog")),
        tabPanel("Describe", tags$br(), uiOutput("desc_header"), DTOutput("desc_table"), tags$br(), DTOutput("desc_cat_levels")),
        tabPanel("Data Peek", tags$br(), DTOutput("head_table")),
        tabPanel("Numeric Explorer", tags$br(),
                 uiOutput("summary5_header"),
                 DTOutput("summary5_table"),
                 tags$hr(),
                 uiOutput("plots5"))
      )
    )
  )
)

server <- function(input, output, session) {

  data_source <- reactive({
    if (isTRUE(input$use_bundle)) {
      validate(need(file.exists(BUNDLED_PATH), sprintf("Bundled file not found at %s", BUNDLED_PATH)))
      list(type = "bundled", path = BUNDLED_PATH, sep = ",", quote = '"', header = TRUE)
    } else {
      req(input$file)
      list(type = "uploaded", path = input$file$datapath, sep = input$sep, quote = input$quote, header = input$header)
    }
  })

  raw_data <- reactive({
    src <- data_source()
    readr::read_delim(file = src$path, delim = src$sep,
                      col_names = src$header, quote = src$quote,
                      show_col_types = FALSE, progress = FALSE)
  })

  catalog_df <- reactive({ df <- raw_data(); build_variable_catalog(df) })

  observeEvent(list(raw_data(), input$use_bundle), {
    df <- raw_data(); nm <- names(df)
    updateSelectizeInput(session, "var", choices = nm, server = TRUE, selected = if (length(nm)>0) nm[1] else NULL)
    num_candidates <- nm[purrr::map_lgl(df, ~is.numeric(.x) || all(suppressWarnings(!is.na(as.numeric(head(.x, 100))))))]
    updateSelectizeInput(session, "vars5", choices = nm, selected = head(num_candidates, 5), server = TRUE)
    if (length(nm) > 0) {
      updateTabsetPanel(session, "tabs", selected = "Describe")
      showNotification(sprintf("Loaded %s rows × %s columns from %s", nrow(df), ncol(df),
                               if (isTRUE(input$use_bundle)) "bundled data" else "upload"), type = "message", duration = 5)
    }
  }, ignoreInit = TRUE)

  output$catalog <- renderDT({ req(catalog_df()); datatable(catalog_df(), options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) })
  output$head_table <- renderDT({ req(raw_data()); datatable(head(raw_data(), 20), options = list(pageLength = 20, scrollX = TRUE)) })

  output$desc_header <- renderUI({ req(input$var, raw_data()); df <- raw_data(); nm <- input$var; vt <- infer_type(df[[nm]])
    tags$div(tags$h4(sprintf("Descriptive statistics: %s", nm)), tags$p(sprintf("Detected type: %s", vt))) })
  output$desc_table <- renderDT({
    req(input$var, raw_data()); df <- raw_data(); x <- df[[input$var]]
    if (!is_categorical(x) && is.numeric(x)) {
      dt <- describe_numeric(x); datatable(dt, options = list(dom = 't', ordering = FALSE), rownames = FALSE)
    } else { cat_desc <- describe_categorical(x); datatable(cat_desc$head, options = list(dom = 't', ordering = FALSE), rownames = FALSE) }
  })
  output$desc_cat_levels <- renderDT({
    req(input$var, raw_data()); df <- raw_data(); x <- df[[input$var]]
    if (is_categorical(x) || !is.numeric(x)) { cat_desc <- describe_categorical(x)
      datatable(cat_desc$body, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE) }
  })

  selected_numeric_summary <- eventReactive(input$go5, {
    req(raw_data(), input$vars5); df <- raw_data(); vars <- input$vars5
    dplyr::bind_rows(lapply(vars, function(v) describe_numeric_row(df[[v]], v)))
  }, ignoreInit = FALSE)

  output$summary5_header <- renderUI({ req(input$vars5); tags$h4(sprintf("Numeric summary for %s variable(s)", length(input$vars5))) })
  output$summary5_table <- renderDT({ req(selected_numeric_summary()); datatable(selected_numeric_summary(), options = list(pageLength = 5, scrollX = TRUE)) })

  output$plots5 <- renderUI({
    req(raw_data(), input$vars5); df <- raw_data(); vars <- input$vars5
    if (length(vars) == 0) return(NULL)
    plot_ui <- lapply(vars, function(v) {
      fluidRow(
        column(6, tags$h5(sprintf("%s: Mean split (<= mean vs > mean)", v)), plotOutput(outputId = paste0("bar_", v), height = 280)),
        column(6, tags$h5(sprintf("%s: Histogram", v)), plotOutput(outputId = paste0("hist_", v), height = 280))
      )
    })
    do.call(tagList, plot_ui)
  })

  observeEvent(list(raw_data(), input$vars5, input$go5), {
    req(raw_data(), input$vars5); df <- raw_data()
    for (v in input$vars5) {
      local({
        varname <- v; x_num <- suppressWarnings(as.numeric(df[[varname]]))
        output[[paste0("bar_", varname)]] <- renderPlot({
          req(x_num); m <- mean(x_num, na.rm = TRUE)
          grp <- ifelse(is.na(x_num), NA, ifelse(x_num <= m, paste0("≤ mean (", round(m, 2), ")"), paste0("> mean (", round(m, 2), ")")))
          plot_df <- tibble(group = grp) %>% filter(!is.na(group)) %>% count(group)
          ggplot(plot_df, aes(x = group, y = n)) + geom_col() + labs(x = NULL, y = "Count")
        })
        output[[paste0("hist_", varname)]] <- renderPlot({
          req(x_num); m <- mean(x_num, na.rm = TRUE); med <- median(x_num, na.rm = TRUE)
          ggplot(tibble(x = x_num), aes(x = x)) + geom_histogram(bins = 30) +
            geom_vline(xintercept = m, linetype = "dashed", linewidth = .8) +
            geom_vline(xintercept = med, linetype = "dotted", linewidth = .8) +
            labs(x = varname, y = "Count")
        })
      })
    }
  }, ignoreInit = TRUE)
}

shinyApp(ui, server)
