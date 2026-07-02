DEFAULT_OLD_FILE <- "/home/grasset/Downloads/testancient/global_catch_firms_level0_harmonized2023_reduced.csv"
DEFAULT_NEW_FILE <- "/home/grasset/Downloads/newfinal/global_catch_firms_level0_harmonized2024_reduced.csv"
run_extent_report <- function(
    old_path,
    new_path,
    output_dir = ".",
    threshold_pct = 10
) {
  log_msg("Début rapport")
  
  old_data <- read_input_file(old_path) %>%
    normalise_names() %>%
    prepare_year()
  
  new_data <- read_input_file(new_path) %>%
    normalise_names() %>%
    prepare_year()
  
  res <- run_all_checks(
    old_data,
    new_data,
    threshold_pct = threshold_pct
  )
  
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  
  summary_path <- file.path(output_dir, "extent_summary.csv")
  details_path <- file.path(output_dir, "extent_details.csv")
  value_path <- file.path(output_dir, "value_differences.csv")
  
  data.table::fwrite(res$summary, summary_path)
  data.table::fwrite(res$details, details_path)
  data.table::fwrite(res$value_diffs, value_path)
  
  log_msg("Rapport écrit dans : ", normalizePath(output_dir))
  
  invisible(list(
    summary = summary_path,
    details = details_path,
    value_differences = value_path
  ))
}
is_explained_by_lower_level <- function(row, lower_rows) {
  if (nrow(lower_rows) == 0) return(FALSE)
  
  row_dims <- strsplit(row$dimensions, " \\+ ")[[1]]
  
  for (i in seq_len(nrow(lower_rows))) {
    lower_dims <- strsplit(lower_rows$dimensions[i], " \\+ ")[[1]]
    
    if (!all(lower_dims %in% row_dims)) next
    if (!all(lower_dims %in% names(row))) next
    if (!all(lower_dims %in% names(lower_rows))) next
    
    same_values <- all(vapply(lower_dims, function(col) {
      row_val <- row[[col]]
      lower_val <- lower_rows[[col]][i]
      
      if (length(row_val) == 0 || length(lower_val) == 0) {
        return(FALSE)
      }
      
      as.character(row_val) == as.character(lower_val)
    }, logical(1)))
    
    if (same_values) return(TRUE)
  }
  
  FALSE
}

remove_hierarchical_duplicates <- function(df) {
  if (nrow(df) == 0) return(df)
  if (!"n_dimensions" %in% names(df)) return(df)
  
  df <- df %>% arrange(n_dimensions)
  
  keep <- rep(TRUE, nrow(df))
  
  for (i in seq_len(nrow(df))) {
    row <- df[i, ]
    
    lower_rows <- df[
      keep &
        df$n_dimensions < row$n_dimensions &
        df$status == row$status,
    ]
    
    if (is_explained_by_lower_level(row, lower_rows)) {
      keep[i] <- FALSE
    }
  }
  
  df[keep, ]
}
run_extent_report <- function(
    old_path,
    new_path,
    output_dir = ".",
    threshold_pct = 10,
    deduplicate_hierarchy = TRUE
) {
  log_msg("Début rapport")
  
  old_data <- read_input_file(old_path) %>%
    normalise_names() %>%
    prepare_year()
  
  new_data <- read_input_file(new_path) %>%
    normalise_names() %>%
    prepare_year()
  
  res <- run_all_checks(
    old_data,
    new_data,
    threshold_pct = threshold_pct
  )
  
  if (deduplicate_hierarchy) {
    res$details_deduplicated <- remove_hierarchical_duplicates(res$details)
    res$value_diffs_deduplicated <- remove_hierarchical_duplicates(res$value_diffs)
  } else {
    res$details_deduplicated <- res$details
    res$value_diffs_deduplicated <- res$value_diffs
  }
  
  compact <- make_compact_summary(res)
  
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  
  paths <- list(
    summary = file.path(output_dir, "extent_summary.csv"),
    details_full = file.path(output_dir, "extent_details_full.csv"),
    details_deduplicated = file.path(output_dir, "extent_details_deduplicated.csv"),
    value_full = file.path(output_dir, "value_differences_full.csv"),
    value_deduplicated = file.path(output_dir, "value_differences_deduplicated.csv"),
    compact_extent = file.path(output_dir, "compact_extent_summary.csv"),
    compact_values = file.path(output_dir, "compact_value_summary.csv")
  )
  
  data.table::fwrite(res$summary, paths$summary)
  data.table::fwrite(res$details, paths$details_full)
  data.table::fwrite(res$details_deduplicated, paths$details_deduplicated)
  data.table::fwrite(res$value_diffs, paths$value_full)
  data.table::fwrite(res$value_diffs_deduplicated, paths$value_deduplicated)
  data.table::fwrite(compact$extent_summary, paths$compact_extent)
  data.table::fwrite(compact$value_summary, paths$compact_values)
  
  log_msg("Rapport écrit dans : ", normalizePath(output_dir))
  
  invisible(paths)
}
log_msg <- function(...) {
  message("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", paste0(..., collapse = ""))
}
# app.R
options(shiny.maxRequestSize = 10 * 1024^3)
library(tidyr)
library(shiny)
library(dplyr)
library(readr)
library(DT)
library(purrr)
library(stringr)
library(data.table)

read_input_file <- function(path) {
  log_msg("Lecture du fichier : ", path)
  
  ext <- tolower(tools::file_ext(path))
  
  if (ext == "csv") {
    df <- data.table::fread(path)
  } else if (ext == "rds") {
    df <- readRDS(path)
  } else {
    stop("Format non supporté. Utiliser .csv ou .rds")
  }
  
  log_msg("Fichier chargé : ", nrow(df), " lignes, ", ncol(df), " colonnes")
  log_msg("Colonnes : ", paste(names(df), collapse = ", "))
  
  df
}

guess_year_col <- function(df) {
  candidates <- c("year", "Year", "annee", "time_year")
  found <- intersect(candidates, names(df))
  
  if (length(found) > 0) return(found[1])
  if ("time_start" %in% names(df)) return("time_start")
  
  NA_character_
}

prepare_year <- function(df) {
  year_col <- guess_year_col(df)
  
  if (is.na(year_col)) {
    stop("Impossible de trouver une colonne year ou time_start.")
  }
  
  if (year_col == "time_start") {
    df <- df %>%
      dplyr::mutate(year = as.integer(substr(as.character(time_start), 1, 4)))
  } else if (year_col != "year") {
    df <- df %>%
      rename(year = all_of(year_col))
  }
  
  df
}

normalise_names <- function(df) {
  rename_map <- c(
    RFMO = "source_authority",
    rfmo = "source_authority",
    tRFMO = "source_authority",
    Source = "source_authority",
    resolution = "gridtype",
    spatial_resolution = "gridtype",
    sp_resolution = "gridtype",
    ocean = "Ocean",
    gear = "gear_type",
    species_code = "species",
    fleet = "fishing_fleet",
    flag = "fishing_fleet",
    unit = "measurement_unit",
    value = "measurement_value",
    catch = "measurement_value"
  )
  
  for (old in names(rename_map)) {
    new <- rename_map[[old]]
    if (old %in% names(df) && !new %in% names(df)) {
      df <- df %>% rename(!!new := all_of(old))
    }
  }
  if (!"gridtype" %in% names(df) && "geographic_identifier" %in% names(df)) {
    df <- df %>%
      dplyr::mutate(
        gridtype = substr(as.character(geographic_identifier), 1, 1)
      )
  }
  
  df
}
check_value_diff <- function(old_data, new_data, dims, level_name, threshold_pct = 10) {
  value_cols <- c(dims, "measurement_unit", "measurement_value")
  missing_cols <- setdiff(value_cols, intersect(names(old_data), names(new_data)))
  
  if (length(missing_cols) > 0) {
    return(tibble(
      level = level_name,
      status = "missing_column_value_check",
      problem = paste("Colonnes manquantes:", paste(missing_cols, collapse = ", "))
    ))
  }
  
  group_cols <- c(dims, "measurement_unit")
  
  old_dt <- as.data.table(old_data)
  new_dt <- as.data.table(new_data)
  
  old_val <- old_dt[, .(
    old_value = sum(as.numeric(measurement_value), na.rm = TRUE)
  ), by = group_cols]
  
  new_val <- new_dt[, .(
    new_value = sum(as.numeric(measurement_value), na.rm = TRUE)
  ), by = group_cols]
  
  out <- merge(old_val, new_val, by = group_cols, all = TRUE)
  
  out[is.na(old_value), old_value := 0]
  out[is.na(new_value), new_value := 0]
  
  out[, diff_value := new_value - old_value]
  out[, pct_diff := fifelse(
    old_value == 0 & new_value == 0, 0,
    fifelse(old_value == 0 & new_value != 0, Inf, 100 * diff_value / abs(old_value))
  )]
  out[, abs_pct_diff := abs(pct_diff)]
  
  out <- out[abs_pct_diff > threshold_pct]
  
  if (nrow(out) == 0) {
    return(tibble(
      level = character(),
      status = character(),
      problem = character(),
      abs_pct_diff = numeric()
    ))
  }
  
  out[, `:=`(
    level = level_name,
    status = "value_diff_gt_threshold",
    problem = paste0(
      "Différence > ", threshold_pct, "% : old=", round(old_value, 2),
      ", new=", round(new_value, 2),
      ", diff=", round(diff_value, 2),
      ", pct=", round(pct_diff, 2), "%"
    )
  )]
  
  as_tibble(out)
}
get_input_path <- function(file_input, default_path, label) {
  if (!is.null(file_input)) {
    return(file_input$datapath)
  }
  
  if (!is.null(default_path) && file.exists(default_path)) {
    return(default_path)
  }
  
  stop(
    paste0(
      "Aucun fichier fourni pour ", label,
      " et le fichier par défaut n'existe pas : ",
      default_path
    )
  )
}

make_problem_sentence <- function(df, dims, status) {
  readable_status <- case_when(
    status == "missing_in_new" ~ "Il manque",
    status == "new_in_new" ~ "Nouveau dans la nouvelle version",
    TRUE ~ status
  )
  
  if (length(dims) == 2) {
    paste0(
      readable_status, " le couple ",
      df[[dims[1]]], " / ", df[[dims[2]]],
      " pour ", dims[2]
    )
  } else if (length(dims) == 3) {
    paste0(
      readable_status, " le triplet ",
      df[[dims[1]]], " / ", df[[dims[2]]], " / ", df[[dims[3]]],
      " pour ", dims[2], " + ", dims[3]
    )
  } else if (length(dims) == 4) {
    paste0(
      readable_status, " le quadruplet ",
      df[[dims[1]]], " / ", df[[dims[2]]], " / ", df[[dims[3]]], " / ", df[[dims[4]]],
      " pour ", dims[2], " + ", dims[3], " + ", dims[4]
    )
  } else {
    paste0(
      readable_status, " la combinaison ",
      apply(df[, dims, drop = FALSE], 1, paste, collapse = " / ")
    )
  }
}
apply_value_exclusions <- function(df, input) {
  if ("source_authority" %in% names(df) && length(input$exclude_rfmo) > 0) {
    df <- df %>% filter(!source_authority %in% input$exclude_rfmo)
  }
  
  if ("year" %in% names(df) && length(input$exclude_year) > 0) {
    df <- df %>% filter(!as.character(year) %in% input$exclude_year)
  }
  
  if ("fishing_fleet" %in% names(df) && length(input$exclude_fleet) > 0) {
    df <- df %>% filter(!fishing_fleet %in% input$exclude_fleet)
  }
  
  if ("species" %in% names(df) && length(input$exclude_species) > 0) {
    df <- df %>% filter(!species %in% input$exclude_species)
  }
  
  if ("gear_type" %in% names(df) && length(input$exclude_gear) > 0) {
    df <- df %>% filter(!gear_type %in% input$exclude_gear)
  }
  
  if ("gridtype" %in% names(df) && length(input$exclude_gridtype) > 0) {
    df <- df %>% filter(!gridtype %in% input$exclude_gridtype)
  }
  
  df
}
check_extent <- function(old_data, new_data, dims, level_name) {
  missing_cols <- setdiff(dims, intersect(names(old_data), names(new_data)))
  
  if (length(missing_cols) > 0) {
    return(tibble(
      level = level_name,
      status = "missing_column",
      problem = paste("Colonnes manquantes:", paste(missing_cols, collapse = ", ")),
      detail = paste(missing_cols, collapse = ", ")
    ))
  }
  
  old_ext <- unique(as.data.table(old_data)[, ..dims])
  new_ext <- unique(as.data.table(new_data)[, ..dims])
  
  old_ext[, (dims) := lapply(.SD, as.character), .SDcols = dims]
  new_ext[, (dims) := lapply(.SD, as.character), .SDcols = dims]
  
  missing_in_new <- fsetdiff(old_ext, new_ext)
  new_in_new <- fsetdiff(new_ext, old_ext)
  
  if (nrow(missing_in_new) > 0) {
    missing_in_new[, `:=`(
      level = level_name,
      status = "missing_in_new",
      problem = make_problem_sentence(.SD, dims, "missing_in_new")
    )]
  }
  
  if (nrow(new_in_new) > 0) {
    new_in_new[, `:=`(
      level = level_name,
      status = "new_in_new",
      problem = make_problem_sentence(.SD, dims, "new_in_new")
    )]
  }
  out <- rbindlist(list(missing_in_new, new_in_new), fill = TRUE)
  
  if (nrow(out) == 0) {
    return(tibble(
      level = character(),
      status = character(),
      problem = character()
    ))
  }
  
  as_tibble(out)
}

summarise_extent <- function(old_data, new_data, dims, level_name) {
  missing_cols <- setdiff(dims, intersect(names(old_data), names(new_data)))
  
  if (length(missing_cols) > 0) {
    return(tibble(
      level = level_name,
      dimensions = paste(dims, collapse = " + "),
      n_old_rows = NA_integer_,
      n_new_rows = NA_integer_,
      n_missing_in_new = NA_integer_,
      n_new_in_new = NA_integer_,
      issue = paste("Colonnes manquantes:", paste(missing_cols, collapse = ", "))
    ))
  }
  
  old_ext <- unique(as.data.table(old_data)[, ..dims])
  new_ext <- unique(as.data.table(new_data)[, ..dims])
  
  old_ext[, (dims) := lapply(.SD, as.character), .SDcols = dims]
  new_ext[, (dims) := lapply(.SD, as.character), .SDcols = dims]
  
  n_missing <- nrow(fsetdiff(old_ext, new_ext))
  n_new <- nrow(fsetdiff(new_ext, old_ext))
  
  tibble(
    level = level_name,
    dimensions = paste(dims, collapse = " + "),
    n_old_rows = nrow(old_ext),
    n_new_rows = nrow(new_ext),
    n_missing_in_new = n_missing,
    n_new_in_new = n_new,
    issue = case_when(
      n_missing > 0 ~ "⚠️ disparition",
      n_new > 0 ~ "nouveautés seulement",
      TRUE ~ "OK"
    )
  )
}

run_all_checks <- function(old_data, new_data, threshold_pct = 10) {
  checks <- list(
    "RFMO" = c("source_authority"),
    "RFMO + year" = c("source_authority", "year"),
    "RFMO + resolution" = c("source_authority", "gridtype"),
    "RFMO + gear" = c("source_authority", "gear_type"),
    "RFMO + species" = c("source_authority", "species"),
    "RFMO + fishing_fleet" = c("source_authority", "fishing_fleet"),
    "RFMO + year + resolution" = c("source_authority", "year", "gridtype"),
    "RFMO + year + gear" = c("source_authority", "year", "gear_type"),
    "RFMO + year + species" = c("source_authority", "year", "species"),
    "RFMO + year + fishing_fleet" = c("source_authority", "year", "fishing_fleet"),
    "fishing_fleet + RFMO + species" = c("fishing_fleet", "source_authority", "species"),
    "fishing_fleet + RFMO + species + year" = c("fishing_fleet", "source_authority", "species", "year")
  )
  
  check_meta <- tibble(
    level = names(checks),
    dimensions = purrr::map_chr(checks, paste, collapse = " + "),
    n_dimensions = purrr::map_int(checks, length)
  )
  
  summary <- imap_dfr(checks, function(dims, level) {
    summarise_extent(old_data, new_data, dims, level)
  }) %>%
    left_join(check_meta, by = c("level", "dimensions"))
  
  details <- imap_dfr(checks, function(dims, level) {
    check_extent(old_data, new_data, dims, level)
  }) %>%
    left_join(check_meta, by = "level")
  
  value_diffs <- imap_dfr(checks, function(dims, level) {
    check_value_diff(old_data, new_data, dims, level, threshold_pct)
  }) %>%
    left_join(check_meta, by = "level")
  
  list(
    summary = summary,
    details = details,
    value_diffs = value_diffs,
    check_meta = check_meta
  )
}

ui <- fluidPage(
  titlePanel("Comparaison d'extent entre deux versions"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("old_file", "Ancienne version (.csv ou .rds)", accept = c(".csv", ".rds")),
      fileInput("new_file", "Nouvelle version (.csv ou .rds)", accept = c(".csv", ".rds")),
      numericInput(
        "threshold_pct",
        "Seuil différence valeur (%)",
        value = 10,
        min = 0,
        max = 1000,
        step = 1
      ),
      actionButton(
        "run_checks",
        "Lancer la comparaison",
        class = "btn-primary"
      ),
      
      hr(),
      
      selectInput(
        "status_filter",
        "Filtrer les détails",
        choices = c("Tous", "missing_in_new", "new_in_new", "missing_column"),
        selected = "missing_in_new"
      ),
      
      selectInput(
        "level_filter",
        "Filtrer par niveau",
        choices = "Tous",
        selected = "Tous"
      ),
      checkboxGroupInput(
        "dimension_count_filter",
        "Nombre de dimensions",
        choices = c("1" = 1, "2" = 2, "3" = 3, "4" = 4),
        selected = c(1,2),
        inline = TRUE
      ),
      selectizeInput(
        "exclude_rfmo",
        "Exclure tRFMO",
        choices = NULL,
        multiple = TRUE
      ),
      
      selectizeInput(
        "exclude_year",
        "Exclure années",
        choices = NULL,
        multiple = TRUE
      ),
      
      selectizeInput(
        "exclude_fleet",
        "Exclure flottilles",
        choices = NULL,
        multiple = TRUE
      ),
      
      selectizeInput(
        "exclude_species",
        "Exclure espèces",
        choices = NULL,
        multiple = TRUE
      ),
      
      selectizeInput(
        "exclude_gear",
        "Exclure gears",
        choices = NULL,
        multiple = TRUE
      ),
      
      selectizeInput(
        "exclude_gridtype",
        "Exclure gridtype",
        choices = NULL,
        multiple = TRUE
      )
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Résumé",
          DTOutput("summary_table")
        ),
        
        tabPanel(
          "Extent",
          DTOutput("details_table")
        ),
        
        tabPanel(
          "Différences valeurs > seuil",
          DTOutput("value_diff_table")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  datasets <- reactive({
    old_path <- get_input_path(
      input$old_file,
      DEFAULT_OLD_FILE,
      "l'ancienne version"
    )
    
    new_path <- get_input_path(
      input$new_file,
      DEFAULT_NEW_FILE,
      "la nouvelle version"
    )
    
    log_msg("Début chargement ancienne version")
    old_data <- read_input_file(old_path) %>%
      normalise_names() %>%
      prepare_year() %>%
      dplyr::mutate(gridtype = as.character(gridtype)) %>% 
      as.data.table()
    
    log_msg("Ancienne version prête : ", nrow(old_data), " lignes")
    
    log_msg("Début chargement nouvelle version")
    new_data <- read_input_file(new_path) %>%
      normalise_names() %>%
      prepare_year() %>%
      dplyr::mutate(gridtype = as.character(gridtype)) %>% 
      as.data.table()
    
    log_msg("Nouvelle version prête : ", nrow(new_data), " lignes")
    
    list(old = old_data, new = new_data)
  })
  checks <- eventReactive(input$run_checks, {
    log_msg("Début des comparaisons")
    
    data <- datasets()
    
    old_filtered <- apply_value_exclusions(data$old, input)
    new_filtered <- apply_value_exclusions(data$new, input)
    
    log_msg("Ancienne version après exclusions : ", nrow(old_filtered), " lignes")
    log_msg("Nouvelle version après exclusions : ", nrow(new_filtered), " lignes")
    
    res <- run_all_checks(
      old_filtered,
      new_filtered,
      threshold_pct = input$threshold_pct
    )
    
    log_msg("Comparaisons terminées")
    
    res
  }, ignoreInit = TRUE)
  
  filtered_details <- reactive({
    res <- checks()
    details <- res$details
    
    if (!is.null(input$status_filter) && input$status_filter != "Tous") {
      details <- details %>% filter(status == input$status_filter)
    }
    
    if (!is.null(input$level_filter) && input$level_filter != "Tous") {
      details <- details %>% dplyr::filter(level == input$level_filter)
    }
    
    if (!is.null(input$dimension_count_filter) && length(input$dimension_count_filter) > 0) {
      details <- details %>%
        filter(n_dimensions %in% as.integer(input$dimension_count_filter))
    }
    
    details
  })
  filtered_value_diffs <- reactive({
    res <- checks()
    value_diffs <- res$value_diffs
    
    if (!is.null(input$level_filter) && input$level_filter != "Tous") {
      value_diffs <- value_diffs %>% filter(level == input$level_filter)
    }
    
    if (!is.null(input$dimension_count_filter) && length(input$dimension_count_filter) > 0) {
      value_diffs <- value_diffs %>%
        filter(n_dimensions %in% as.integer(input$dimension_count_filter))
    }
    
    value_diffs
  })
  observe({
    data <- datasets()
    
    updateSelectizeInput(
      session,
      "exclude_rfmo",
      choices = sort(unique(c(data$old$source_authority, data$new$source_authority))),
      server = TRUE
    )
    
    updateSelectizeInput(
      session,
      "exclude_year",
      choices = sort(unique(as.character(c(data$old$year, data$new$year)))),
      server = TRUE
    )
    
    updateSelectizeInput(
      session,
      "exclude_fleet",
      choices = sort(unique(c(data$old$fishing_fleet, data$new$fishing_fleet))),
      server = TRUE
    )
    
    updateSelectizeInput(
      session,
      "exclude_species",
      choices = sort(unique(c(data$old$species, data$new$species))),
      server = TRUE
    )
    
    updateSelectizeInput(
      session,
      "exclude_gear",
      choices = sort(unique(c(data$old$gear_type, data$new$gear_type))),
      server = TRUE
    )
    
    updateSelectizeInput(
      session,
      "exclude_gridtype",
      choices = sort(unique(c(data$old$gridtype, data$new$gridtype))),
      server = TRUE
    )
  })
  observe({
    res <- checks()
    
    levels <- sort(unique(res$details$level))
    
    updateSelectInput(
      session,
      "level_filter",
      choices = c("Tous", levels),
      selected = "Tous"
    )
  })
  
  output$summary_table <- renderDT({
    res <- checks()
    req(res)
    
    summary <- res$summary
    
    if (!is.null(input$dimension_count_filter) && length(input$dimension_count_filter) > 0) {
      summary <- summary %>%
        filter(n_dimensions %in% as.integer(input$dimension_count_filter))
    }
    
    
    datatable(
      summary,
      filter = "top",
      options = list(pageLength = 20, scrollX = TRUE)
    )
  })
  output$value_diff_table <- renderDT({
    datatable(
      filtered_value_diffs(),
      filter = "top",
      options = list(pageLength = 50, scrollX = TRUE)
    )
  })
  
  output$details_table <- renderDT({
    datatable(
      filtered_details(),
      filter = "top",
      options = list(pageLength = 50, scrollX = TRUE)
    )
  })
}

shinyApp(ui, server)

