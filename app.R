# app.R
# GCE Cumulative Funnel — Interactive Tables (Program + Major)
# - App Starts and App Submits as separate stages
# - Robust date parsing; handles ISO, POSIXct, Excel serials, m/d/Y vs Y-m-d
# - Unassigned/placeholder majors excluded by default (toggleable)
# - Okabe-Ito palette; compact gt styling
# - Correct FY windowing: previous FY frozen at same month/day one year earlier

# ---- Packages ----
library(shiny)
library(tidyverse)
library(lubridate)
library(stringr)
library(gt)
library(webshot2)


# ---- Config ----
default_data_path <- "C:/Users/Todd/Dropbox/Daily Export/totalfunnelexport.csv"

# ---- Style ----
okabe_ito <- c("#E69F00","#56B4E9","#009E73","#F0E442",
               "#0072B2","#D55E00","#CC79A7","#000000")
col_pos <- "#009E73"  # bluish green
col_neg <- "#D55E00"  # vermillion

# ---- Helpers ----
term_to_fy <- function(term_chr) {
  yr <- str_extract(term_chr %||% "", "\\b\\d{4}\\b")
  suppressWarnings(as.integer(yr))
}

# Flag blanks/placeholders that shouldn't map into a program bucket
is_unassigned_major <- function(major) {
  m <- tolower(trimws(ifelse(is.na(major), "", as.character(major))))
  m == "" |
    m %in% c("blank","(blank)","na","null","none") |
    str_detect(m, "^muhlenberg\\.major\\.")   # e.g., "muhlenberg.major.114940"
}

# Vectorized mapper: Major -> Program; unassigned -> NA
program_group_major <- function(major) {
  m_raw <- as.character(major)
  unassigned <- is_unassigned_major(m_raw)
  m <- tolower(trimws(replace(m_raw, unassigned | is.na(m_raw), "")))
  
  noncredit_titles <- c("Essential Grant Writing",
                        "Project Management Certificate",
                        "DEIB Professional Certificate")
  
  is_grad          <- str_detect(m, "master") | str_detect(m, "graduate certificate")
  is_accel         <- str_detect(m, "accelerated")
  is_non_degree    <- str_detect(m, "\\bnon\\s*-?degree\\b")
  is_noncredit_any <- Reduce(`|`, lapply(noncredit_titles, function(t)
    str_detect(m, fixed(t, ignore_case = TRUE))), init = FALSE)
  
  is_pm_standalone <- str_detect(m, "project management") &
    !str_detect(m, "accelerated") &
    !str_detect(m, "bachelor") &
    !str_detect(m, "certificate")
  
  out <- dplyr::case_when(
    is_grad ~ "Graduate programs (all)",
    is_accel ~ "Accelerated Degree Completion (all concentrations)",
    is_non_degree | is_noncredit_any | is_pm_standalone ~ "Non-credit",
    m != "" ~ "Continuing Studies",
    TRUE ~ NA_character_
  )
  out[unassigned] <- NA_character_
  out
}

# Robust parser for multiple date formats
parse_any_date <- function(x) {
  if (inherits(x, "Date"))                 return(x)
  if (inherits(x, c("POSIXct","POSIXt"))) return(as.Date(x))
  if (is.numeric(x))                       return(as.Date(as.numeric(x), origin = "1899-12-30"))
  x_chr <- trimws(as.character(x))
  x_chr[x_chr == ""] <- NA_character_
  d <- suppressWarnings(coalesce(
    readr::parse_datetime(x_chr, locale = readr::locale(tz = "UTC")),
    ymd_hms(x_chr, quiet = TRUE, tz = "UTC"),
    ymd(x_chr),
    mdy(x_chr)
  ))
  as.Date(d)
}

# Accept exact or first "starts-with" match (handles dup suffixes like "...7")
pick_date_col <- function(df, base) {
  if (base %in% names(df)) return(base)
  cands <- names(df)[str_detect(names(df), paste0("^", fixed(base)))]
  if (length(cands)) return(cands[1])
  stop("Missing expected column starting with '", base, "'.")
}

# Program totals table builder (stage-agnostic)
mk_program_table <- function(wide, curr_fy, prev_fy, stages_vec) {
  getv <- function(stage, fy) wide[[paste0(stage, "_", fy)]]
  out <- tibble(Program = wide$Program)
  for (stg in stages_vec) {
    cur <- getv(stg, curr_fy); prv <- getv(stg, prev_fy)
    out[[paste0(stg, " FY", curr_fy)]] <- cur
    out[[paste0(stg, " FY", prev_fy)]] <- prv
    out[[paste0(stg, " Δ(FY", curr_fy, "-FY", prev_fy, ")")]] <- cur - prv
    out[[paste0(stg, " %Δ")]] <- ifelse(prv == 0, NA_real_, (cur - prv) / prv)
  }
  
  prefer_levels <- c("Non-credit","Continuing Studies",
                     "Accelerated Degree Completion (all concentrations)",
                     "Graduate programs (all)")
  out <- out %>%
    arrange(factor(
      Program,
      levels = c(prefer_levels, setdiff(sort(unique(Program)), prefer_levels)),
      ordered = TRUE
    ))
  
  tot <- out %>%
    summarise(across(where(is.numeric), sum, na.rm = TRUE)) %>%
    mutate(Program = "TOTAL", .before = 1)
  
  for (stg in stages_vec) {
    cur_total <- tot[[paste0(stg, " FY", curr_fy)]]
    prv_total <- tot[[paste0(stg, " FY", prev_fy)]]
    tot[[paste0(stg, " %Δ")]] <- if (prv_total == 0) NA_real_ else (cur_total - prv_total) / prv_total
  }
  
  bind_rows(out, tot)
}

# Reusable gt styling
style_gt_table <- function(tbl, title, subtitle) {
  tbl %>%
    gt() %>%
    tab_header(
      title = gt::md(paste0("**", title, "**")),
      subtitle = gt::md(subtitle)
    ) %>%
    fmt_number(columns = where(is.numeric) & !matches("%Δ$"),
               decimals = 0, sep_mark = ",") %>%
    data_color(
      columns = matches("^.* Δ\\(FY\\d+-FY\\d+\\)$|%Δ$"),
      colors  = scales::col_bin(
        palette = c(col_neg, "#f0f0f0", col_pos),
        domain  = c(-1, 0, 1),
        bins    = c(-Inf, -1e-9, 1e-9, Inf)
      )
    ) %>%
    fmt_percent(columns = matches("%Δ$"), decimals = 1) %>%
    tab_options(table.width = pct(100))
}

# ---- UI ----
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      .gt_table { width: auto !important; max-width: none !important; }
    "))
  ),
  titlePanel("GCE Cumulative Funnel — Interactive Tables"),
  sidebarLayout(
    sidebarPanel(
      helpText("Point to your daily export and set the comparison window."),
      textInput("data_path", "CSV path", value = default_data_path, width = "100%"),
      numericInput("curr_fy", "Current FY", value = 2026, min = 2000, max = 2100, step = 1),
      numericInput("prev_fy", "Previous FY", value = 2025, min = 2000, max = 2100, step = 1),
      dateInput("cutoff", "Cutoff date (today for curr FY; calendar-aligned for prev FY)",
                value = Sys.Date(), format = "yyyy-mm-dd"),
      uiOutput("major_picker"),
      checkboxInput("exclude_unassigned", "Exclude unassigned majors", value = TRUE),
      actionButton("reload", "Reload data"),
      tags$hr(),
      downloadButton("download_prog_csv", "Download Program Table (CSV)"),
      downloadButton("download_major_csv", "Download Major Table (CSV)"),
      downloadButton("download_prog_png",  "Download Program Table (PNG)"),
      downloadButton("download_major_png", "Download Major Table (PNG)"),
      # in sidebarPanel(...)
      radioButtons("count_mode", "Counting Mode",
                   choices = c("FY cumulative (YoY freeze)" = "fy",
                               "Entry term snapshot (CRM-like)" = "entry"),
                   selected = "fy")
      
      
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Program totals", div(style="overflow-x:auto;", gt_output("prog_gt"))),
        tabPanel("Major breakdown", div(style="overflow-x:auto;", gt_output("major_gt")))
      )
    )
  )
)

# ---- Server ----
server <- function(input, output, session) {
  
  # Keep prev FY = curr FY - 1
  observeEvent(input$curr_fy, {
    if (!is.null(input$curr_fy)) {
      updateNumericInput(session, "prev_fy", value = input$curr_fy - 1)
    }
  })
  
  raw_data <- reactiveVal(NULL)
  
  # Load on click
  observeEvent(input$reload, {
    req(input$data_path)
    path <- normalizePath(input$data_path, winslash = "/", mustWork = FALSE)
    validate(need(file.exists(path), paste0("File not found at: ", path)))
    raw <- readr::read_csv(path, show_col_types = FALSE)
    raw_data(raw)
  }, priority = 10)
  
  # Initial load if path exists
  observeEvent(TRUE, {
    path <- normalizePath(input$data_path, winslash = "/", mustWork = FALSE)
    if (file.exists(path)) {
      raw <- readr::read_csv(path, show_col_types = FALSE)
      raw_data(raw)
    }
  }, once = TRUE)
  
  # Major picker
  output$major_picker <- renderUI({
    df <- raw_data()
    if (is.null(df)) return(NULL)
    major_col <- if ("Active Major - Calculated" %in% names(df)) "Active Major - Calculated" else "Active.Major...Calculated"
    majors <- df %>% pull(all_of(major_col)) %>% as.character()
    majors <- majors[!is_unassigned_major(majors)]
    majors <- sort(unique(majors), na.last = TRUE)
    selectizeInput("majors", "Filter: Active Major – Calculated (optional)",
                   choices = majors, selected = NULL, multiple = TRUE,
                   options = list(placeholder = "Type to filter; leave empty for all"))
  })
  
  # ---------- Core computation (both modes) ----------
  computed <- reactive({
    req(raw_data(), input$curr_fy, input$prev_fy, input$cutoff)
    raw <- raw_data()
    curr_fy <- input$curr_fy
    prev_fy <- input$prev_fy
    cutoff_date <- input$cutoff
    cut_prev <- cutoff_date %m-% years(1)
    
    term_col  <- if ("Active Term - Calculated" %in% names(raw)) "Active Term - Calculated" else "Active.Term...Calculated"
    major_col <- if ("Active Major - Calculated" %in% names(raw)) "Active Major - Calculated" else "Active.Major...Calculated"
    
    # Resolve stage columns
    suspect_col  <- pick_date_col(raw, "Record Created Date")
    prospect_col <- pick_date_col(raw, "Date of Inquiry")
    appstart_col <- pick_date_col(raw, "Application Start Date")
    submit_col   <- pick_date_col(raw, "Application Submit Date")
    admit_col    <- pick_date_col(raw, "Admitted Date")
    deposit_col  <- pick_date_col(raw, "Deposited Date")
    
    # Normalize columns to character for parse_any_date
    for (cc in c(suspect_col, prospect_col, appstart_col, submit_col, admit_col, deposit_col)) {
      v <- raw[[cc]]
      if (inherits(v, c("POSIXct","POSIXt"))) v <- format(v, "%Y-%m-%dT%H:%M:%S%z")
      if (inherits(v, "Date"))                v <- format(v, "%Y-%m-%d")
      raw[[cc]] <- as.character(v)
    }
    
    stages_vec <- c("Suspects","Prospects","App Starts","App Submits","Admits","Deposits")
    stage_map <- tibble::tribble(
      ~Stage,       ~col,
      "Suspects",    suspect_col,
      "Prospects",   prospect_col,
      "App Starts",  appstart_col,
      "App Submits", submit_col,
      "Admits",      admit_col,
      "Deposits",    deposit_col
    )
    
    mode <- input$count_mode
    
    # ---------- ENTRY TERM SNAPSHOT (CRM-like) ----------
    if (identical(mode, "entry")) {
      df_entry <- raw %>%
        mutate(
          FY_term = as.integer(term_to_fy(.data[[term_col]])),
          Program = program_group_major(.data[[major_col]]),
          Major   = as.character(.data[[major_col]])
        ) %>%
        filter(!is.na(FY_term), FY_term %in% c(prev_fy, curr_fy))
      
      # Apply UI filters in entry mode (optional)
      if (!is.null(input$majors) && length(input$majors) > 0) {
        df_entry <- df_entry %>% dplyr::filter(.data[[major_col]] %in% input$majors)
      }
      if (isTRUE(input$exclude_unassigned)) {
        df_entry <- df_entry %>% dplyr::filter(!is_unassigned_major(.data[[major_col]]))
      }
      
      # Program counts (no cutoff)
      counts_prog <- lapply(seq_len(nrow(stage_map)), function(i) {
        stg <- stage_map$Stage[i]; col <- stage_map$col[i]
        df_entry %>%
          mutate(StageDate = parse_any_date(.data[[col]])) %>%
          filter(!is.na(StageDate)) %>%
          count(Program, FY = FY_term, name = "n") %>%
          mutate(Stage = stg)
      }) %>% bind_rows()
      
      wide_prog <- counts_prog %>%
        complete(Program, FY = c(prev_fy, curr_fy), Stage = stages_vec, fill = list(n = 0)) %>%
        pivot_wider(names_from = c(Stage, FY), values_from = n, values_fill = 0)
      
      final_program_tbl <- mk_program_table(wide_prog, curr_fy, prev_fy, stages_vec)
      
      # Major counts (no cutoff)
      counts_major <- lapply(seq_len(nrow(stage_map)), function(i) {
        stg <- stage_map$Stage[i]; col <- stage_map$col[i]
        df_entry %>%
          mutate(StageDate = parse_any_date(.data[[col]])) %>%
          filter(!is.na(StageDate)) %>%
          count(Major, FY = FY_term, name = "n") %>%
          mutate(Stage = stg)
      }) %>% bind_rows()
      
      wide_major <- counts_major %>%
        complete(Major, FY = c(prev_fy, curr_fy), Stage = stages_vec, fill = list(n = 0)) %>%
        pivot_wider(names_from = c(Stage, FY), values_from = n, values_fill = 0)
      
      mk_major_table <- function(wide_major) {
        getv <- function(stage, fy) wide_major[[paste0(stage, "_", fy)]]
        out <- tibble(Major = wide_major$Major)
        for (stg in stages_vec) {
          cur <- getv(stg, curr_fy); prv <- getv(stg, prev_fy)
          out[[paste0(stg, " FY", curr_fy)]] <- cur
          out[[paste0(stg, " FY", prev_fy)]] <- prv
          out[[paste0(stg, " Δ(FY", curr_fy, "-FY", prev_fy, ")")]] <- cur - prv
          out[[paste0(stg, " %Δ")]] <- ifelse(prv == 0, NA_real_, (cur - prv) / prv)
        }
        out %>% arrange(coalesce(Major, ""))
      }
      
      final_major_tbl <- mk_major_table(wide_major)
      
      return(list(program_tbl = final_program_tbl,
                  major_tbl   = final_major_tbl))
    }
    
    # ---------- FY CUMULATIVE (YoY freeze) ----------
    # Apply UI filters in FY mode
    if (!is.null(input$majors) && length(input$majors) > 0) {
      raw <- raw %>% dplyr::filter(.data[[major_col]] %in% input$majors)
    }
    if (isTRUE(input$exclude_unassigned)) {
      raw <- raw %>% dplyr::filter(!is_unassigned_major(.data[[major_col]]))
    }
    
    df_base <- raw %>%
      mutate(
        FY      = as.integer(term_to_fy(.data[[term_col]])),
        Program = program_group_major(.data[[major_col]])
      ) %>%
      filter(!is.na(FY), FY %in% c(prev_fy, curr_fy), !is.na(Program))
    
    # All stages except Suspects (cutoff logic)
    non_sus_counts <- lapply(seq_len(nrow(stage_map)), function(i) {
      stg <- stage_map$Stage[i]; col <- stage_map$col[i]
      if (stg == "Suspects") return(NULL)
      df_base %>%
        mutate(StageDate = parse_any_date(.data[[col]])) %>%
        filter(!is.na(StageDate)) %>%
        filter(
          (FY == curr_fy & StageDate <= cutoff_date) |
            (FY == prev_fy & StageDate <= cut_prev)
        ) %>%
        count(Program, FY, name = "n") %>%
        mutate(Stage = stg)
    }) %>% bind_rows()
    
    # Suspects with hybrid FY assignment
    df_sus <- raw %>%
      mutate(
        FY_term     = term_to_fy(.data[[term_col]]),
        CreatedDate = parse_any_date(.data[[suspect_col]]),
        FY_hybrid   = coalesce(
          FY_term,
          case_when(
            !is.na(CreatedDate) & CreatedDate <= cutoff_date & year(CreatedDate) == year(cutoff_date) ~ curr_fy,
            !is.na(CreatedDate) & CreatedDate <= cut_prev    & year(CreatedDate) == year(cut_prev)    ~ prev_fy,
            TRUE ~ NA_integer_
          )
        ),
        Program = program_group_major(.data[[major_col]])
      ) %>%
      filter(!is.na(Program)) %>%
      filter(!is.na(FY_hybrid), FY_hybrid %in% c(prev_fy, curr_fy)) %>%
      filter(!is.na(CreatedDate) &
               ((FY_hybrid == curr_fy & CreatedDate <= cutoff_date) |
                  (FY_hybrid == prev_fy & CreatedDate <= cut_prev))) %>%
      count(Program, FY = FY_hybrid, name = "n") %>%
      mutate(Stage = "Suspects")
    
    all_counts <- bind_rows(non_sus_counts, df_sus)
    
    wide <- all_counts %>%
      complete(Program, FY = c(prev_fy, curr_fy), Stage = stages_vec, fill = list(n = 0)) %>%
      pivot_wider(names_from = c(Stage, FY), values_from = n, values_fill = 0)
    
    final_program_tbl <- mk_program_table(wide, curr_fy, prev_fy, stages_vec)
    
    # Major level (FY mode)
    df_base_major <- raw %>%
      mutate(
        FY    = as.integer(term_to_fy(.data[[term_col]])),
        Major = as.character(.data[[major_col]])
      ) %>%
      filter(!is.na(FY), FY %in% c(prev_fy, curr_fy)) %>%
      filter(!is_unassigned_major(Major))
    
    non_sus_major <- lapply(seq_len(nrow(stage_map)), function(i) {
      stg <- stage_map$Stage[i]; col <- stage_map$col[i]
      if (stg == "Suspects") return(NULL)
      df_base_major %>%
        mutate(StageDate = parse_any_date(.data[[col]])) %>%
        filter(!is.na(StageDate)) %>%
        filter(
          (FY == curr_fy & StageDate <= cutoff_date) |
            (FY == prev_fy & StageDate <= cut_prev)
        ) %>%
        count(Major, FY, name = "n") %>%
        mutate(Stage = stg)
    }) %>% bind_rows()
    
    df_sus_major <- raw %>%
      mutate(
        FY_term     = term_to_fy(.data[[term_col]]),
        CreatedDate = parse_any_date(.data[[suspect_col]]),
        FY_hybrid   = coalesce(
          FY_term,
          case_when(
            !is.na(CreatedDate) & CreatedDate <= cutoff_date & year(CreatedDate) == year(cutoff_date) ~ curr_fy,
            !is.na(CreatedDate) & CreatedDate <= cut_prev    & year(CreatedDate) == year(cut_prev)    ~ prev_fy,
            TRUE ~ NA_integer_
          )
        ),
        Major = as.character(.data[[major_col]])
      ) %>%
      filter(!is_unassigned_major(Major)) %>%
      filter(!is.na(FY_hybrid), FY_hybrid %in% c(prev_fy, curr_fy)) %>%
      filter(!is.na(CreatedDate) &
               ((FY_hybrid == curr_fy & CreatedDate <= cutoff_date) |
                  (FY_hybrid == prev_fy & CreatedDate <= cut_prev))) %>%
      count(Major, FY = FY_hybrid, name = "n") %>%
      mutate(Stage = "Suspects")
    
    all_major <- bind_rows(non_sus_major, df_sus_major)
    
    wide_major <- all_major %>%
      complete(Major, FY = c(prev_fy, curr_fy), Stage = stages_vec, fill = list(n = 0)) %>%
      pivot_wider(names_from = c(Stage, FY), values_from = n, values_fill = 0)
    
    mk_major_table <- function(wide_major) {
      getv <- function(stage, fy) wide_major[[paste0(stage, "_", fy)]]
      out <- tibble(Major = wide_major$Major)
      for (stg in stages_vec) {
        cur <- getv(stg, curr_fy); prv <- getv(stg, prev_fy)
        out[[paste0(stg, " FY", curr_fy)]] <- cur
        out[[paste0(stg, " FY", prev_fy)]] <- prv
        out[[paste0(stg, " Δ(FY", curr_fy, "-FY", prev_fy, ")")]] <- cur - prv
        out[[paste0(stg, " %Δ")]] <- ifelse(prv == 0, NA_real_, (cur - prv) / prv)
      }
      out %>% arrange(coalesce(Major, ""))
    }
    
    final_major_tbl <- mk_major_table(wide_major)
    
    list(program_tbl = final_program_tbl,
         major_tbl   = final_major_tbl)
  })
  
  # ---- Table builders with mode badge ----
  build_prog_gt <- function(tbl, curr_fy, prev_fy, cutoff) {
    mode_label <- if (isolate(input$count_mode) == "entry") " — Entry term snapshot" else " — FY cumulative"
    style_gt_table(
      tbl,
      title = paste0("Program Breakdown — Cumulative Counts & Deltas", mode_label),
      subtitle = sprintf("FY%d vs FY%d (through %s)", curr_fy, prev_fy, format(cutoff, "%b %d"))
    ) %>%
      tab_style(style = cell_text(weight = "bold"),
                locations = cells_body(rows = Program == "TOTAL"))
  }
  build_major_gt <- function(tbl, curr_fy, prev_fy, cutoff) {
    mode_label <- if (isolate(input$count_mode) == "entry") " — Entry term snapshot" else " — FY cumulative"
    style_gt_table(
      tbl,
      title = paste0("Major Breakdown — Cumulative Counts & Deltas", mode_label),
      subtitle = sprintf("FY%d vs FY%d (through %s)", curr_fy, prev_fy, format(cutoff, "%b %d"))
    )
  }
  
  # ---- Outputs ----
  output$prog_gt <- render_gt({
    tbl <- computed()$program_tbl %>% mutate(across(ends_with("%Δ"), as.numeric))
    build_prog_gt(tbl, input$curr_fy, input$prev_fy, input$cutoff)
  })
  
  output$major_gt <- render_gt({
    tbl <- computed()$major_tbl %>% mutate(across(ends_with("%Δ"), as.numeric))
    build_major_gt(tbl, input$curr_fy, input$prev_fy, input$cutoff)
  })
  
  # ---- Downloads ----
  output$download_prog_csv <- downloadHandler(
    filename = function() sprintf("program_totals_FY%d_vs_FY%d_%s.csv",
                                  input$curr_fy, input$prev_fy, format(input$cutoff, "%Y%m%d")),
    content = function(file) {
      readr::write_csv(computed()$program_tbl, file, na = "")
    }
  )
  output$download_major_csv <- downloadHandler(
    filename = function() sprintf("major_breakdown_FY%d_vs_FY%d_%s.csv",
                                  input$curr_fy, input$prev_fy, format(input$cutoff, "%Y%m%d")),
    content = function(file) {
      readr::write_csv(computed()$major_tbl, file, na = "")
    }
  )
  output$download_prog_png <- downloadHandler(
    filename = function() sprintf("program_totals_FY%d_vs_FY%d_%s.png",
                                  input$curr_fy, input$prev_fy, format(input$cutoff, "%Y%m%d")),
    content = function(file) {
      tbl <- computed()$program_tbl %>% mutate(across(ends_with("%Δ"), as.numeric))
      gt_obj <- build_prog_gt(tbl, input$curr_fy, input$prev_fy, input$cutoff)
      tmp_png <- tempfile(fileext = ".png")
      gt::gtsave(data = gt_obj, filename = tmp_png, vwidth = 1600, expand = 5, zoom = 1.0)
      file.copy(tmp_png, file, overwrite = TRUE)
    }
  )
  output$download_major_png <- downloadHandler(
    filename = function() sprintf("major_breakdown_FY%d_vs_FY%d_%s.png",
                                  input$curr_fy, input$prev_fy, format(input$cutoff, "%Y%m%d")),
    content = function(file) {
      tbl <- computed()$major_tbl %>% mutate(across(ends_with("%Δ"), as.numeric))
      gt_obj <- build_major_gt(tbl, input$curr_fy, input$prev_fy, input$cutoff)
      tmp_png <- tempfile(fileext = ".png")
      gt::gtsave(data = gt_obj, filename = tmp_png, vwidth = 1600, expand = 5, zoom = 1.0)
      file.copy(tmp_png, file, overwrite = TRUE)
    }
  )
}

shinyApp(ui, server)

