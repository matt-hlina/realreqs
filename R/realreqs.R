##################################################################
# Data Request Function
##################################################################

##################################################################
# Data Request Function
##################################################################

#' Data request function
#'
#' @param data 'data.frame' of Sentencing Guidelines public data set.
#' @param ... represents any variable within the data set. When a variable is used
#' as an argument, the definition of the argument will be used to filter the data.
#' Four arguments that are derivatives of variables exist: variablename_min,
#' variablename_max, reason, and preason. variablename_min and _max are used for
#' selecting a range of data, (i.e., sentyear) and reason and preason are used for
#' selecting departure reasons and plea reasons. Finally an argument called any_of
#' can be used to select cases where the presence of one OR more conditions exist
#' (i.e,. subsex == 1 OR newsexmod == 1).
#' @param file_name name of the files to be created.
#' @param case_list_path pathway where the case list will be saved.
#' @param report_path pathway where the report output will be saved.
#' @param template_qmd .qmd file to use for rendering.
#' @param reference_doc reference .docx file for the qmd file.
#' @param groups variables to group the data by.
#' @param offense_name the name of the offense for autopopulating in rendered .qmd.
#' @param offense_abbreviation abbreviation of the offense for the table title.
#' @param table_font_pt the font for the gt() rendered table.
#' @param overwrite whether files with the same names as provided can be overwritten.
#' @param open whether to open files automatically after running the function.
#'
#' @import dplyr
#' @import gt
#' @import haven
#' @import knitr
#' @import quarto
#' @import rlang
#' @import scales
#' @import stringr
#' @import tidyr
#' @import tidyselect
#' @import writexl
#' @importFrom magrittr %>%
#' @importFrom stats setNames na.omit
#' @export
#'
#' @name data_request

data_request <- function(data,
                         ...,
                         file_name,
                         case_list_path,
                         report_path,
                         template_qmd  = system.file("template", "data-request-report.qmd",
                                                     package = "realreqs"),
                         reference_doc = system.file("template", "reference.docx",
                                                     package = "realreqs"),
                         groups = "history",
                         offense_name = "XXXXXXXX",
                         offense_abbreviation = "XXXXXXXXXXXXXXXXXXXXX",
                         table_font_pt = 10,
                         overwrite = FALSE,
                         open = TRUE) {
  
  # convert filters to a list 
  filters <- list(...)
  
  # ---- 1. Fail early, before any work is done ------------------------------
  # create case_list_file
  case_list_name <- paste0(file_name, "-case-list-", stringr::str_remove_all(Sys.Date(), "-"), ".xlsx")
  case_list_file <- file.path(case_list_path, case_list_name)
  
  # create report_file
  labels_lookup <- c(history = "CHS", county = "County", district = "District",
                     severity = "Severity", jlname = "Judge Last Name",
                     jfname = "Judge First Name")
  group_labs <- unname(labels_lookup[groups])
  group_text       <- knitr::combine_words(group_labs, sep = "-and-", and = "")
  group_text_lower <- knitr::combine_words(lower_keep_abbrev(group_labs))
  group_text_lower_for_file <- stringr::str_to_lower(group_text)
  
  report_name <- paste0(file_name, "-report-by-", group_text_lower_for_file, "-", stringr::str_remove_all(Sys.Date(), "-"), ".docx")
  
  report_file    <- file.path(report_path, report_name)
  
  # check to see if either files already exist
  existing <- c(case_list_file, report_file)[file.exists(c(case_list_file, report_file))]
  if (length(existing) > 0 && !overwrite) {
    stop("File already exists, nothing was written:\n  ",
         paste(existing, collapse = "\n  "), call. = FALSE)
  }
  if (!all(file.exists(template_qmd, reference_doc))) {
    stop("template_qmd or reference_doc not found.", call. = FALSE)
  }
  if (is.null(filters$sentyear_min) || is.null(filters$sentyear_max)) {
    stop("Supply both sentyear_min and sentyear_max.", call. = FALSE)
  }
  
  # ---- 2. Filter -----------------------------------------------------------
  # create new variables necessary for analysis
  data <- data  %>% 
    dplyr::mutate(pres_stay = if_else(presumpt == 1, 1, 0),
                  pres_pris = if_else(presumpt == 2, 1, 0),
                  none_disp_dep = if_else(!dispdep %in% c(1, 2), 1, 0),
                  agg_disp_dep = if_else(presumpt == 1 & dispdep == 1, 1, 0),
                  mit_disp_dep = if_else(presumpt == 2 & dispdep == 2, 1, 0),
                  none_dur_dep = if_else(prison == 100 & durdep == 0, 1, 0),
                  agg_dur_dep = if_else(prison == 100 & durdep == 1, 1, 0),
                  mit_dur_dep = if_else(prison == 100 & durdep == 2, 1, 0),
                  mis_dem_dep = if_else(durdep == 3, 1, 0),
                  commits = if_else(prison == 100, 1, 0),
                  history = if_else(history == 6, "6+", as.character(history)))
  
  df1 <- filter_data(data, filters)          # your function
  
  message("Filters applied: ", paste(names(filters), collapse = ", "))
  message(nrow(data), " rows before filtering -> ", nrow(df1), " rows after filtering")
  if (nrow(df1) == 0) stop("No cases remain after filtering.", call. = FALSE)
  
  # ---- 3. Report table -----------------------------------------------------
  stopifnot(all(groups %in% names(labels_lookup)))
  
  res <- df1 %>%
    dplyr::mutate(dplyr::across(dplyr::all_of(groups), haven::as_factor)) %>%
    build_table(groups = groups, group_labels = labels_lookup[groups])
  
  # ---- 4. Text objects -----------------------------------------------------
  dates_text <- paste0(filters$sentyear_min, "-", filters$sentyear_max)
  
  # Original data (not df1) so the SPSS labels are still attached
  loc <- build_location_text(data, filters$county, filters$district)
  
  a_c_text <- make_attempt_conspir_text(filters$attempt, filters$conspir)
  
  disp_reasons      <- dep_reasons(df1, dep_type = "mit_disp")
  disp_plea_reasons <- dep_plea_reasons(df1, dep_type = "mit_disp")
  dur_reasons       <- dep_reasons(df1, dep_type = "mit_dur")
  dur_plea_reasons  <- dep_plea_reasons(df1, dep_type = "mit_dur")
  
  bullets <- c(paste("Sentenced", loc$lower, "from", dates_text),
               paste("Sentencing data by", group_text_lower),
               a_c_text)
  bullets <- bullets[nzchar(bullets)]
  
  table_first <- identical(groups, "history")
  
  caption_md <- paste0(
    '::: {custom-style="Table Label"}\n',
    '**Table 1.** ***', offense_abbreviation, ', by ', stringr::str_replace_all(group_text, "-", " "), ', Sentenced ',
    loc$title, ' from ', dates_text, '***\n:::\n\n')
  
  bundle <- list(
    offense_name = offense_name,
    offense_abbreviation = offense_abbreviation, 
    bullets = bullets,
    location_lower = loc$lower,
    start_year = filters$sentyear_min, end_year = filters$sentyear_max,
    total_text = num_words(get_val(res, "total")),
    disp_dep_text = make_disp_dep_text(res),
    dur_dep_text  = make_dur_dep_text(res),
    avg_dur_text  = make_avg_dur_text(res),
    mis_dem_text  = make_mis_dem_text(res),
    disp_reason_text = reason_sentence(disp_reasons, "mitigated dispositional",
                                       n_dep = get_val(res, "mit_disp"), n_show = 3),
    disp_plea_text   = plea_sentence(disp_plea_reasons, "mitigated dispositional"),
    dur_reason_text  = reason_sentence(dur_reasons, "mitigated durational",
                                       n_dep = get_val(res, "mit_dur"), n_show = 2),
    dur_plea_text    = plea_sentence(dur_plea_reasons, "mitigated durational"),
    table_first = table_first, caption_md = caption_md, gt = res$gt)
  
  # ---- 5. Render in a scratch folder ---------------------------------------
  work <- file.path(tempdir(), paste0("request_", format(Sys.time(), "%Y%m%d%H%M%S")))
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  
  file.copy(template_qmd,   file.path(work, "report.qmd"))
  file.copy(reference_doc,  file.path(work, "reference.docx"))
  saveRDS(bundle,           file.path(work, "bundle.rds"))
  
  quarto::quarto_render(
    input = file.path(work, "report.qmd"),
    output_format = "docx",
    output_file = report_name,
    execute_params = list(bundle = "bundle.rds"),
    quiet = FALSE)
  
  built <- file.path(work, report_name)
  if (!file.exists(built)) stop("Quarto did not produce the Word file.", call. = FALSE)
  
  # fix_gt_docx(built, pt_size = table_font_pt)
  
  # ---- 6. Write outputs only after the render succeeded --------------------
  data_set <- case_list(df1)
  
  create_excel(data_set, case_list_name, case_list_path)   # your version
  
  if (!file.copy(built, report_file, overwrite = overwrite)) {
    stop("Could not write ", report_file, ". Is it open in Word?", call. = FALSE)
  }
  
  if (open) { utils::browseURL(normalizePath(case_list_file)); utils::browseURL(normalizePath(report_file)) }
  
  invisible(list(case_list = case_list_file, report = report_file))
}

#----------------------------------------------------------------------------------
#' Case list only function
#'
#' @param data 'data.frame' of Sentencing Guidelines public data set.
#' @param ... represents any variable within the data set. When a variable is used
#' as an argument, the definition of the argument will be used to filter the data.
#' Four arguments that are derivatives of variables exist: variablename_min,
#' variablename_max, reason, and preason. variablename_min and _max are used for
#' selecting a range of data, (i.e., sentyear) and reason and preason are used for
#' selecting departure reasons and plea reasons. Finally an argument called any_of
#' can be used to select cases where the presence of one OR more conditions exist
#' (i.e,. subsex == 1 OR newsexmod == 1).
#' @param file_name name of the case list file.
#' @param case_list_path pathway where the case list will be saved.
#' @param overwrite whether files with the same names as provided can be overwritten.
#' @param open whether to open files automatically after running the function.
#'
#' @import dplyr
#' @import haven
#' @import stringr
#' @import writexl
#' @importFrom magrittr %>%
#' @importFrom rlang .data
#' @export
#'
#' @name case_list_only

case_list_only <- function(data,
                           ...,
                           file_name, 
                           case_list_path,
                           overwrite = FALSE,
                           open = TRUE) {
  
  # convert filters to a list 
  filters <- list(...)
  
  # ---- 1. Fail early, before any work is done ------------------------------
  # create case_list_file
  case_list_name <- paste0(file_name, "-case-list-", stringr::str_remove_all(Sys.Date(), "-"), ".xlsx")
  case_list_file <- file.path(case_list_path, case_list_name)
  
  # check if case_list_file already exists
  existing <- c(case_list_file)[file.exists(c(case_list_file))]
  if (length(existing) > 0 && !overwrite) {
    stop("File already exists, nothing was written:\n  ",
         paste(existing, collapse = "\n  "), call. = FALSE)
  }
  if (is.null(filters$sentyear_min) || is.null(filters$sentyear_max)) {
    stop("Supply both sentyear_min and sentyear_max.", call. = FALSE)
  }
  
  # ---- 2. Filter -----------------------------------------------------------
  df1 <- filter_data(data, filters)          # your function
  
  message("Filters applied: ", paste(names(filters), collapse = ", "))
  message(nrow(data), " rows before filtering -> ", nrow(df1), " rows after filtering")
  if (nrow(df1) == 0) stop("No cases remain after filtering.", call. = FALSE)
  
  # ---- 3. Write outputs ----------------------------------------------------
  data_set <- case_list(df1)
  create_excel(data_set, case_list_name, case_list_path)   # your version
  
  if (open) { utils::browseURL(normalizePath(case_list_file)) }
  
  invisible(list(case_list = case_list_file))
}

#----------------------------------------------------------------------------------
#' Report only function
#'
#' @param data 'data.frame' of Sentencing Guidelines public data set.
#' @param ... represents any variable within the data set. When a variable is used
#' as an argument, the definition of the argument will be used to filter the data.
#' Four arguments that are derivatives of variables exist: variablename_min,
#' variablename_max, reason, and preason. variablename_min and _max are used for
#' selecting a range of data, (i.e., sentyear) and reason and preason are used for
#' selecting departure reasons and plea reasons. Finally an argument called any_of
#' can be used to select cases where the presence of one OR more conditions exist
#' (i.e,. subsex == 1 OR newsexmod == 1).
#' @param file_name name of the report output file.
#' @param report_path pathway where the report output will be saved.
#' @param template_qmd .qmd file to use for rendering.
#' @param reference_doc reference .docx file for the qmd file.
#' @param groups variables to group the data by.
#' @param offense_name the name of the offense for autopopulating in rendered .qmd.
#' @param offense_abbreviation abbreviation of the offense for the table title.
#' @param table_font_pt the font for the gt() rendered table.
#' @param overwrite whether files with the same names as provided can be overwritten.
#' @param open whether to open files automatically after running the function.
#'
#' @import dplyr
#' @import gt
#' @import haven
#' @import knitr
#' @import quarto
#' @import rlang
#' @import scales
#' @import stringr
#' @import tidyr
#' @import tidyselect
#' @importFrom magrittr %>%
#' @importFrom stats setNames na.omit
#' @export
#'
#' @name report_only

report_only <- function(data,
                        ...,
                        file_name, 
                        report_path,
                        template_qmd  = system.file("template", "data-request-report.qmd",
                                                    package = "realreqs"),
                        reference_doc = system.file("template", "reference.docx",
                                                    package = "realreqs"),
                        groups = "history",
                        offense_name = "XXXXXXXX",
                        offense_abbreviation = "XXXXXXXXXXXXXXXXXXXXX",
                        table_font_pt = 10,
                        overwrite = FALSE,
                        open = TRUE) {
  
  # convert filters to a list 
  filters <- list(...)
  
  # ---- 1. Fail early, before any work is done ------------------------------
  # create report_file
  labels_lookup <- c(history = "CHS", county = "County", district = "District",
                     severity = "Severity", jlname = "Judge Last Name",
                     jfname = "Judge First Name")
  group_labs <- unname(labels_lookup[groups])
  group_text       <- knitr::combine_words(group_labs, sep = "-and-", and = "")
  group_text_lower <- knitr::combine_words(lower_keep_abbrev(group_labs))
  group_text_lower_for_file <- stringr::str_to_lower(group_text)
  
  report_name <- paste0(file_name, "-report-by-", group_text_lower_for_file, "-", stringr::str_remove_all(Sys.Date(), "-"), ".docx")
  
  report_file    <- file.path(report_path, report_name)
  
  # check if report_file already exists
  existing <- c(report_file)[file.exists(c(report_file))]
  if (length(existing) > 0 && !overwrite) {
    stop("File already exists, nothing was written:\n  ",
         paste(existing, collapse = "\n  "), call. = FALSE)
  }
  if (!all(file.exists(template_qmd, reference_doc))) {
    stop("template_qmd or reference_doc not found.", call. = FALSE)
  }
  if (is.null(filters$sentyear_min) || is.null(filters$sentyear_max)) {
    stop("Supply both sentyear_min and sentyear_max.", call. = FALSE)
  }
  
  # ---- 2. Filter -----------------------------------------------------------
  # create new variables necessary for analysis
  data <- data  %>% 
    dplyr::mutate(pres_stay = if_else(presumpt == 1, 1, 0),
                  pres_pris = if_else(presumpt == 2, 1, 0),
                  none_disp_dep = if_else(!dispdep %in% c(1, 2), 1, 0),
                  agg_disp_dep = if_else(presumpt == 1 & dispdep == 1, 1, 0),
                  mit_disp_dep = if_else(presumpt == 2 & dispdep == 2, 1, 0),
                  none_dur_dep = if_else(prison == 100 & durdep == 0, 1, 0),
                  agg_dur_dep = if_else(prison == 100 & durdep == 1, 1, 0),
                  mit_dur_dep = if_else(prison == 100 & durdep == 2, 1, 0),
                  mis_dem_dep = if_else(durdep == 3, 1, 0),
                  commits = if_else(prison == 100, 1, 0),
                  history = if_else(history == 6, "6+", as.character(history)))
  
  df1 <- filter_data(data, filters)          # your function
  
  message("Filters applied: ", paste(names(filters), collapse = ", "))
  message(nrow(data), " rows before filtering -> ", nrow(df1), " rows after filtering")
  if (nrow(df1) == 0) stop("No cases remain after filtering.", call. = FALSE)
  
  # ---- 3. Report table -----------------------------------------------------
  labels_lookup <- c(history = "CHS", county = "County", district = "District",
                     severity = "Severity", jlname = "Judge Last Name",
                     jfname = "Judge First Name")
  stopifnot(all(groups %in% names(labels_lookup)))
  
  res <- df1 %>%
    dplyr::mutate(dplyr::across(dplyr::all_of(groups), haven::as_factor)) %>%
    build_table(groups = groups, group_labels = labels_lookup[groups])
  
  # ---- 4. Text objects -----------------------------------------------------
  dates_text <- paste0(filters$sentyear_min, "-", filters$sentyear_max)
  
  # Original data (not df1) so the SPSS labels are still attached
  loc <- build_location_text(data, filters$county, filters$district)
  
  a_c_text <- make_attempt_conspir_text(filters$attempt, filters$conspir)
  
  disp_reasons      <- dep_reasons(df1, dep_type = "mit_disp")
  disp_plea_reasons <- dep_plea_reasons(df1, dep_type = "mit_disp")
  dur_reasons       <- dep_reasons(df1, dep_type = "mit_dur")
  dur_plea_reasons  <- dep_plea_reasons(df1, dep_type = "mit_dur")
  
  bullets <- c(paste("Sentenced", loc$lower, "from", dates_text),
               paste("Sentencing data by", group_text_lower),
               a_c_text)
  bullets <- bullets[nzchar(bullets)]
  
  table_first <- identical(groups, "history")
  
  caption_md <- paste0(
    '::: {custom-style="Table Label"}\n',
    '**Table 1.** ***', offense_abbreviation, ', by ', stringr::str_replace_all(group_text, "-", " "), ', Sentenced ',
    loc$title, ' from ', dates_text, '***\n:::\n\n')
  
  bundle <- list(
    offense_name = offense_name,
    offense_abbreviation = offense_abbreviation, 
    bullets = bullets,
    location_lower = loc$lower,
    start_year = filters$sentyear_min, end_year = filters$sentyear_max,
    total_text = num_words(get_val(res, "total")),
    disp_dep_text = make_disp_dep_text(res),
    dur_dep_text  = make_dur_dep_text(res),
    avg_dur_text  = make_avg_dur_text(res),
    mis_dem_text  = make_mis_dem_text(res),
    disp_reason_text = reason_sentence(disp_reasons, "mitigated dispositional",
                                       n_dep = get_val(res, "mit_disp"), n_show = 3),
    disp_plea_text   = plea_sentence(disp_plea_reasons, "mitigated dispositional"),
    dur_reason_text  = reason_sentence(dur_reasons, "mitigated durational",
                                       n_dep = get_val(res, "mit_dur"), n_show = 2),
    dur_plea_text    = plea_sentence(dur_plea_reasons, "mitigated durational"),
    table_first = table_first, caption_md = caption_md, gt = res$gt)
  
  # ---- 5. Render in a scratch folder ---------------------------------------
  work <- file.path(tempdir(), paste0("request_", format(Sys.time(), "%Y%m%d%H%M%S")))
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  
  file.copy(template_qmd,   file.path(work, "report.qmd"))
  file.copy(reference_doc,  file.path(work, "reference.docx"))
  saveRDS(bundle,           file.path(work, "bundle.rds"))
  
  quarto::quarto_render(
    input = file.path(work, "report.qmd"),
    output_format = "docx",
    output_file = report_name,
    execute_params = list(bundle = "bundle.rds"),
    quiet = FALSE)
  
  built <- file.path(work, report_name)
  if (!file.exists(built)) stop("Quarto did not produce the Word file.", call. = FALSE)
  
  # fix_gt_docx(built, pt_size = table_font_pt)
  
  # ---- 6. Write outputs only after the render succeeded --------------------
  if (!file.copy(built, report_file, overwrite = overwrite)) {
    stop("Could not write ", report_file, ". Is it open in Word?", call. = FALSE)
  }
  
  if (open) {  utils::browseURL(normalizePath(report_file)) }
  
  invisible(list(report = report_file))
}




