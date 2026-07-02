run_extent_report_dirs <- function(
    old_dir,
    new_dir,
    output_dir = ".",
    threshold_pct = 10,
    extensions = c("csv", "rds", "qs"),
    exclude_pattern = "effort"
) {
  old_files <- list.files(
    old_dir,
    pattern = paste0("\\.(", paste(extensions, collapse = "|"), ")$"),
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  new_files <- list.files(
    new_dir,
    pattern = paste0("\\.(", paste(extensions, collapse = "|"), ")$"),
    full.names = TRUE,
    ignore.case = TRUE
  )
  
  if (!is.null(exclude_pattern)) {
    old_files <- old_files[!grepl(exclude_pattern, basename(old_files), ignore.case = TRUE)]
    new_files <- new_files[!grepl(exclude_pattern, basename(new_files), ignore.case = TRUE)]
  }
  
  old_names <- basename(old_files)
  new_names <- basename(new_files)
  
  common_names <- intersect(old_names, new_names)
  missing_in_new <- setdiff(old_names, new_names)
  new_in_new <- setdiff(new_names, old_names)
  
  file_presence <- tibble(
    file = c(common_names, missing_in_new, new_in_new),
    status = c(
      rep("present_in_both", length(common_names)),
      rep("missing_in_new", length(missing_in_new)),
      rep("new_in_new", length(new_in_new))
    )
  )
  
  file_presence_path <- file.path(output_dir, "file_presence_summary.csv")
  data.table::fwrite(file_presence, file_presence_path)
  
  log_msg("Résumé présence fichiers écrit : ", file_presence_path)
  
  if (length(common_names) == 0) {
    stop("Aucun fichier commun trouvé après exclusions.")
  }
  
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  
  index <- purrr::map_dfr(common_names, function(filename) {
    log_msg("Analyse fichier : ", filename)
    
    old_path <- old_files[old_names == filename][1]
    new_path <- new_files[new_names == filename][1]
    
    file_output_dir <- file.path(
      output_dir,
      tools::file_path_sans_ext(filename)
    )
    
    paths <- run_extent_report(
      old_path = old_path,
      new_path = new_path,
      output_dir = file_output_dir,
      threshold_pct = threshold_pct,
      deduplicate_hierarchy = TRUE
    )
    
    compact_extent <- data.table::fread(paths$compact_extent)
    compact_values <- data.table::fread(paths$compact_values)
    
    tibble(
      file = filename,
      old_path = old_path,
      new_path = new_path,
      report_dir = file_output_dir,
      n_extent_problems = sum(compact_extent$n_problems, na.rm = TRUE),
      n_value_diffs = sum(compact_values$n_value_diffs, na.rm = TRUE),
      max_abs_pct_diff = suppressWarnings(max(compact_values$max_abs_pct_diff, na.rm = TRUE)),
      details_deduplicated = paths$details_deduplicated,
      value_deduplicated = paths$value_deduplicated, 
      file_presence_summary = file_presence_path
    )
  })
  
  index_path <- file.path(output_dir, "comparison_index.csv")
  data.table::fwrite(index, index_path)
  
  log_msg("Index global écrit : ", index_path)
  
  invisible(index)
}

make_compact_summary <- function(res) {
  extent_summary <- res$details_deduplicated %>%
    count(status, n_dimensions, name = "n_problems")
  
  value_diffs <- res$value_diffs_deduplicated
  
  if (nrow(value_diffs) == 0 || !"abs_pct_diff" %in% names(value_diffs)) {
    value_summary <- tibble(
      n_value_diffs = 0,
      max_abs_pct_diff = NA_real_,
      mean_abs_pct_diff = NA_real_
    )
  } else {
    value_summary <- value_diffs %>%
      summarise(
        n_value_diffs = n(),
        max_abs_pct_diff = max(abs_pct_diff, na.rm = TRUE),
        mean_abs_pct_diff = mean(abs_pct_diff, na.rm = TRUE)
      )
  }
  
  list(
    extent_summary = extent_summary,
    value_summary = value_summary
  )
}
