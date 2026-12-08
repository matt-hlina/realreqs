########################################################
# Creating case list functions
########################################################

#' Case list functions
#'
#' @param data a data frame (filtered MSGC sentencing data).
#'
#' @return a data frame with the preferred columns and amended column names for 
#' a data request case list.
#' 
#' @keywords internal
#' @name case_list_functions

case_list <- function(data) {
  
  # remove non-public cases (non-public > 0) and report how many
  n_before <- nrow(data)
  data <- data %>%
    dplyr::filter(!(not_public > 0) | is.na(not_public))
  n_removed <- n_before - nrow(data)
  
  message(n_removed, " non-public case(s) removed from the case list (",
          nrow(data), " of ", n_before, " cases remain).")
  
  data_set <- data %>%
    dplyr::mutate(dplyr::across(
      c(
        county, Agecat, sex, race, severity, typecust, presumpt, plea,
        inctype, stayexec, impose, condconf, consec, dispdep, durdep,
        cnsdep, reason1, reason2, reason3, reason4, typeprob,
        preason1, preason2, preason3, Offense, offtype, prison
      ),
      as_factor
    ),
    severity = dplyr::case_when(
      severity == "51" ~ "D1",
      severity == "52" ~ "D2",
      severity == "53" ~ "D3",
      severity == "54" ~ "D4",
      severity == "55" ~ "D5",
      severity == "56" ~ "D6",
      severity == "57" ~ "D7",
      severity == "58" ~ "D8",
      severity == "59" ~ "D9",
      TRUE ~ severity),
    ) %>%
    dplyr::arrange(district, county, jlname, sentyear) %>%
    dplyr::select(
      "Statute Chapter" = schap,
      "Statute Section" = ssection,
      "Statute Subdivision" = ssubd,
      "Offense" = Offense,
      "Type of Offense" = offtype,
      "Offense Date" = doff,
      "Type of Custody Offender on at Time of Offense" = typecust,
      "Year Sentenced" = sentyear,
      "District" = district,
      "County" = county,
      "Case Number" = dcnum,
      "Count Number" = count,
      "Attempt" = attempt,
      "Conspiracy" = conspir,
      "Age Category" = Agecat,
      "Sex" = sex,
      "Race" = race,
      "Severity Level" = severity,
      "Total Criminal History Points" = histall,
      "Criminal History Score" = history,
      "Presumptive Disposition" = presumpt,
      "Presumptive Duration (months)" = time,
      "Lower Range" = Mintime,
      "Upper Range" = Maxtime,
      "Executed Prison Sentence?" = prison,
      "Pronounced Confinement (months)" = confine,
      "Total Aggregated Sentence (months)" = aggsentc,
      "Statutory Maximum" = statmax,
      "Plea" = plea,
      "Stay of Execution" = stayexec,
      "Stay of Imposition" = impose,
      "Length of Stay" = staylnth,
      "Type of Probation" = typeprob,
      "Conditional Confinement (days)" = condconf,
      "Received Consecutive Sentence" = consec,
      "Pronounced Incarceration Type" = inctype,
      "Dispositional Departure" = dispdep,
      "Durational Departure" = durdep,
      "Consecutive Departure" = cnsdep,
      "Departure Reason 1" = reason1,
      "Departure Reason 2" = reason2,
      "Departure Reason 3" = reason3,
      "Departure Reason 4" = reason4,
      "Plea Reason 1" = preason1,
      "Plea Reason 2" = preason2,
      "Plea Reason 3" = preason3,
      "Judge Last Name" = jlname,
      "Judge First Name" = jfname,
    )
}

#' @param data_set a data frame (set-up case list from case_list()).
#' @param name name of the file.
#' @param path pathway to save the file.
#'
#' @return a data frame with the preferred columns and amended column names for 
#' a data request case list.
#' 
#' @keywords internal
#' @name case_list_functions

create_excel <- function(data_set, name, path) {
  excel_file <- file.path(path, name)
  
  # Stop before writing if the file already exists
  if (file.exists(excel_file)) {
    stop("File already exists, nothing was written: ", excel_file, call. = FALSE)
  }
  
  writexl::write_xlsx(data_set, path = excel_file, col_names = TRUE)
  
  # # Open in Excel (Windows)
  # shell.exec(normalizePath(excel_file))
  
  invisible(excel_file)
}
