########################################################
# Departure reasons functions
########################################################

#' Departure reasons functions
#'
#' @param x the variable (reason) for which cleaning the text is desired.
#'
#' @return cleaned text values for the variable specified, needed for writing the 
#' report narrative.
#' 
#' @keywords internal
#' @name departure_reasons_functions

clean_reason <- function(x) {
  x <- as.character(x)
  x <- stringr::str_remove(x, "^[0-9]+\\s*")   # drop leading number + space
  
  vapply(x, function(str) {
    words <- stringr::str_split(str, " ")[[1]]
    
    words <- vapply(words, function(word) {
      # split this word further on "/", keeping track of the "/" separators
      tokens <- stringr::str_split(word, "/")[[1]]
      tokens <- ifelse(
        stringr::str_detect(tokens, "^[A-Z][A-Z]"),  # token starts with 2+ capitals?
        tokens,                                      # keep acronym as-is
        stringr::str_to_lower(tokens)                # otherwise lowercase it
      )
      paste(tokens, collapse = "/")
    }, character(1), USE.NAMES = FALSE)
    
    paste(words, collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

#' @param x the variable (reason) for which replacing the text is desired.
#'
#' @return modified departure reason text for a better fit to the report narrative.
#' 
#' @keywords internal
#' @name departure_reasons_functions

recode_reasons <- function(x) {
  
  # "old value" = "new value"
  reason_map <- c(
    "c dep treat/ non-residential or dont know" = "chemical dependency treatment",
    "less onerous/weapon type less serious/gun not loaded" = "crime less onerous/weapon type less serious/gun not loaded",
    "other type of treatment program" = "amenable to a non-drug or sex-related treatment program",
    "vic recommendation/acquiescence/vic family" = "recommendation or agreement of victim/victim\u2019s family",
    "mit or excuse culpability,not amount to defense" = "mitigate or excuse culpability, but does not amount to a defense",
    "imposed rest. or other financial penalty/ensure paid" = "wanted to impose restitution/imposed restitution/ensure restitution - other financial penalties paid",
    "CD treat per 152.152" = "current drug conviction; accepted into treatment under Minn. Stat. \u00a7 152.152",
    "has gotten or is getting c dep under control" = "has gotten or is getting chemical dependency under control/already in or completed treatment",
    "psych-emot problems/impaired capacity for judgment" = "psychological or emotional causes impaired capacity for judgment",
    "reasons not requested--no worksheet completed" = "no worksheet completed; reasons not requested",
    "persistent mental illness per 609.1055" = "persistent mental illness per Minn. Stat. \u00a7 609.1055",
    "virtually all parties/vict/family agreed on sentence" = "virtually all parties/victim/family agreed on sentence",
    "make eligible for ICS/work release/CI" = "make eligible for intensive supervision/work release/challenge incarceration",
    "report/transcrip received-reasons unclear/case on appeal" = "report/transcript received-reasons unclear/case on appeal"
  )
  
  norm <- function(s) stringr::str_squish(stringr::str_to_lower(s))
  
  x   <- as.character(x)
  idx <- match(norm(x), norm(names(reason_map)))
  ifelse(is.na(idx), x, unname(reason_map[idx]))
}

#' @param data_frame a data frame (filtered MSGC sentencing data).
#'
#' @return departure reasons combined into one variable with counts and percents.
#' 
#' @keywords internal
#' @name departure_reasons_functions

summarize_dep_reasons <- function(data_frame) {
  
  # Number of departure cases
  dep_cases <- data_frame %>%
    dplyr::summarize(N = n())
  
  # Determine data filters and convert dep reason1-4 to long format
  dep_reasons_long <- data_frame %>%
    dplyr::select(reason1,
                  reason2,
                  reason3,
                  reason4) %>%
    dplyr::mutate(dplyr::across(
      c(
        reason1, reason2, reason3, reason4
      ), as_factor
    )) %>%
    tidyr::pivot_longer(
      cols = starts_with("reason"),
      names_to = "reason_number",
      values_to = "reason"
    ) %>%
    dplyr::filter(!is.na(reason), # to remove any NA values and remove reasons2-4 where reason1 == 0
                  !(reason_number == "reason2" & reason == 0),
                  !(reason_number == "reason3" & reason == 0),
                  !(reason_number == "reason4" & reason == 0)) %>%
    dplyr::mutate(reason = clean_reason(reason)) %>%
    dplyr::mutate(reason = recode_reasons(reason))
  
  # Determine the number of each reason and percent composition
  dep_reasons <- dep_reasons_long %>%
    dplyr::group_by(reason) %>%
    dplyr::summarize(N = n()) %>%
    dplyr::mutate(percent = as.factor(paste0(format(round(N / dep_cases$N * 100, 1), nsmall = 1), "%")),
                  dplyr::across(c(percent), ~ trimws(.))) %>%
    dplyr::filter(reason != "0") %>%
    dplyr::arrange(desc(N))
  
  return(dep_reasons)
}

#' @param data_frame a data frame (filtered MSGC sentencing data).
#' @param dep_type the type of departure to get reasons for.
#'
#' @return departure reasons combined into one variable with counts and percents
#' for a specific departure type (e.g., mitigated dispositional departure).
#' 
#' @keywords internal
#' @name departure_reasons_functions

dep_reasons <- function(data_frame,
                        dep_type = NULL) {
  
  if(dep_type == "mit_disp") {
    data_frame <- data_frame %>% dplyr::filter(data_frame$dispdep == 2)
    return(summarize_dep_reasons(data_frame))
  }
  
  else if(dep_type == "mit_dur") {
    data_frame <- data_frame %>% dplyr::filter(data_frame$durdep == 2,
                                               data_frame$prison == 100)
    return(summarize_dep_reasons(data_frame))
  }
  
  else if(dep_type == "agg_disp") {
    data_frame <- data_frame %>% dplyr::filter(data_frame$dispdep == 1)
    return(summarize_dep_reasons(data_frame))
  }
  
  else if(dep_type == "agg_dur") {
    data_frame <- data_frame %>% dplyr::filter(data_frame$durdep == 1,
                                               data_frame$prison == 100)
    return(summarize_dep_reasons(data_frame))
  }
  
}

#' @param data_frame a data frame (filtered MSGC sentencing data).
#'
#' @return departure plea reasons combined into one variable with counts and percents.
#' 
#' @keywords internal
#' @name departure_reasons_functions

summarize_plea_reasons <- function(data_frame) {
  
  # Number of departure cases
  dep_cases <- data_frame %>%
    dplyr::summarize(N = n())
  
  disp_plea_df <- data_frame %>%
    dplyr::mutate(unknown = dplyr::if_else(preason1 == 0 | preason2 == 0 | preason3 == 0,
                                           1, 0),
                  accepts = dplyr::if_else(preason1 == 440 | preason2 == 440 | preason3 == 440,
                                           1, 0),
                  pros_objects = dplyr::if_else(preason1 == 441 | preason2 == 441 | preason3 == 441,
                                                1, 0),
                  pros_not_object = dplyr::if_else(preason1 == 442 | preason2 == 442 | preason3 == 442,
                                                   1, 0),
                  plea_deal = dplyr::if_else(preason1 == 470 | preason2 == 470 | preason3 == 470,
                                             1, 0),
                  pros_motion = dplyr::if_else(preason1 == 599 | preason2 == 599 | preason3 == 599,
                                               1, 0),
                  pr_accepts = dplyr::if_else(accepts == 1 | pros_not_object == 1 | plea_deal == 1 |
                                                pros_motion == 1, 1, 0),
                  pr_objects = dplyr::if_else(pros_objects == 1, 1, 0),
                  pr_unknown = dplyr::if_else(unknown == 1 & accepts == 0 & pros_objects == 0 &
                                                pros_not_object == 0 & plea_deal == 0 & pros_motion == 0, 1, 0),
                  plea_reasons_grp = dplyr::case_when(
                    pr_accepts == 1 ~ "agreed to/recommended/did not object",
                    pr_objects == 1 ~ "objected",
                    pr_unknown == 1 ~ "unknown",
                    TRUE ~ "-99999999999999999999"),
                  plea_reasons_grp = factor(
                    plea_reasons_grp,
                    levels = c(
                      "agreed to/recommended/did not object",
                      "objected",
                      "unknown",
                      "-99999999999999999999"))
    ) %>%
    dplyr::group_by(plea_reasons_grp) %>%
    dplyr::summarize(N = n()) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(percent = as.factor(paste0(format(round(N / dep_cases$N * 100, 1), nsmall = 1), "%")),
                  dplyr::across(c(percent), ~ trimws(.))) %>%
    dplyr::arrange(plea_reasons_grp)
  
  return(disp_plea_df)
}

#' @param data_frame a data frame (filtered MSGC sentencing data).
#' @param dep_type the type of departure to get plea reasons for.
#'
#' @return plea departure reasons combined into one variable with counts and percents
#' for a specific departure type (e.g., mitigated dispositional departure).
#' 
#' @keywords internal
#' @name departure_reasons_functions

dep_plea_reasons <- function(data_frame,
                             dep_type = NULL) {
  
  if(dep_type == "mit_disp") {
    data_frame <- data_frame %>% dplyr::filter(data_frame$dispdep == 2)
    return(summarize_plea_reasons(data_frame))
  }
  
  else if(dep_type == "mit_dur") {
    data_frame <- data_frame %>% dplyr::filter(data_frame$durdep == 2,
                                               data_frame$prison == 100)
    return(summarize_plea_reasons(data_frame))
  }
  
  else if(dep_type == "agg_disp") {
    data_frame <- data_frame %>% dplyr::filter(data_frame$dispdep == 1)
    return(summarize_plea_reasons(data_frame))
  }
  
  else if(dep_type == "agg_dur") {
    data_frame <- data_frame %>% dplyr::filter(data_frame$durdep == 1,
                                               data_frame$prison == 100)
    return(summarize_plea_reasons(data_frame))
  }
  
}




