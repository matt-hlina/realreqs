##########################################################
# Narrative helper functions
##########################################################


#' Narrative helper functions
#'
#' @param x the number from the object specified.
#'
#' @return writes text form of number for numbers 0 through 9.
#' 
#' @keywords internal
#' @name narrative_helper_functions

num_words <- function(x, cap = FALSE) {
  words <- c("zero", "one", "two", "three", "four",
             "five", "six", "seven", "eight", "nine")
  
  out <- vapply(x, function(v) {
    if (is.na(v)) return(NA_character_)
    if (v >= 0 && v < 10 && v == round(v)) words[v + 1] else scales::comma(v)
  }, character(1), USE.NAMES = FALSE)
  
  if (cap) out <- paste0(toupper(substr(out, 1, 1)), substring(out, 2))
  out
}

#' @param n the number from the object specified.
#' @param cap indicated whether the first letter of the number should be capitalized.
#'
#' @return substitutes both in for all when there are only two cases and capitalizes
#' the first letter of the number when it is the first word in the sentence.
#' 
#' @keywords internal
#' @name narrative_helper_functions

all_n <- function(n, cap = FALSE) {
  out <- if (isTRUE(n == 2)) "both" else paste0("all ", num_words(n))
  if (cap) out <- paste0(toupper(substr(out, 1, 1)), substring(out, 2))
  out
}

#' @param x a string.
#'
#' @return writes the string in lowercase.
#' 
#' @keywords internal
#' @name narrative_helper_functions

lower_keep_abbrev <- function(x) {
  ifelse(stringr::str_detect(x, "^[A-Z]{2,}"), x, stringr::str_to_lower(x))
}

#' @param data a data frame (MSGC data).
#' @param var variable name.
#' @param codes value assigned to object that corresponds to var.
#'
#' @return converts a variable to its spss label.
#' 
#' @keywords internal
#' @name narrative_helper_functions

code_to_label <- function(data, var, codes) {
  labs <- attr(data[[var]], "labels")
  if (is.null(labs)) return(as.character(codes))   # no labels stored: use the codes
  out <- names(labs)[match(codes, labs)]
  ifelse(is.na(out), as.character(codes), out)
}

#--------------------Dispositional departures narrative-----------------------------
#' @param res the results from the build_table() function.
#' @param x the number from the variable specified.
#' @param cap indicated whether the first letter of the number should be capitalized.
#'
#' @return formats the number depending on if it's <= 9 and whether it 
#' is at the beginning of a sentence.
#' 
#' @keywords internal
#' @name narrative_helper_functions

fmt_n   <- function(res, x, cap = FALSE) num_words(get_val(res, x), cap = cap)

#' @param res the results from the build_table() function.
#' @param x the percent from the variable specified.
#'
#' @return formats the percent from a specific variable to the nearest tenth.
#' 
#' @keywords internal
#' @name narrative_helper_functions

fmt_pct <- function(res, x) scales::percent(get_val(res, x), accuracy = 0.1)

#' @param res the results from the build_table() function.
#' @param type type of disposition.
#' @param total_key column name for the total values.
#' @param pct_key column name for the percent values.
#' @param total_n the number of cases of that type.
#' @param dep_n the number of departures of that type.
#' @param dep_key the column name for the departure count.
#' @param dep_pct_key the column name for the departure percent.
#' @param dep_word the departure description and article ("a mitigated").
#'
#' @return a sentence describing the presumptive disposition for the cases.
#' 
#' @keywords internal
#' @name narrative_helper_functions

only_type_text <- function(res, type, total_key, pct_key, total_n, dep_n,
                           dep_key, dep_pct_key, dep_word) {
  if (isTRUE(total_n == 1)) {
    paste0(
      "The one case had a presumptive disposition of ", type,
      if (isTRUE(dep_n == 1)) {
        paste0(" and received ", dep_word, " dispositional departure.")
      } else {
        " and did not receive a dispositional departure."
      }
    )
  } else {
    paste0(
      all_n(total_n, cap = TRUE), " (", fmt_pct(res, pct_key), ") had a presumptive disposition of ",
      type, " and ", fmt_n(res, dep_key), " (", fmt_pct(res, dep_pct_key), ") received ",
      dep_word, " dispositional departure."
    )
  }
}

#' @param data a data frame (MSGC sentencing data).
#' @param county_sel the county filtered on.
#' @param district_sel the district filtered on.
#'
#' @return a sentence describing the presumptive disposition for the cases.
#' 
#' @keywords internal
#' @name narrative_helper_functions

build_location_text <- function(data, county_sel, district_sel) {
  parts <- c(
    if (!is.null(county_sel))
      paste(knitr::combine_words(code_to_label(data, "county", county_sel)),
            if (length(county_sel) == 1) "County" else "Counties"),
    if (!is.null(district_sel))
      paste(if (length(district_sel) == 1) "District" else "Districts",
            knitr::combine_words(code_to_label(data, "district", district_sel))))
  if (length(parts) == 0) {
    list(title = "Statewide", lower = "statewide")
  } else {
    txt <- paste("in", knitr::combine_words(parts))
    list(title = txt, lower = txt)
  }
}

#' @param attempt_sel object containing 1 or 0 for attemtps (T/F).
#' @param conspir_sel object containing 1 or 0 for conspiracies (T/F).
#'
#' @return a sentence for the analysis bullet point on attempts and conspiracies.
#' 
#' @keywords internal
#' @name narrative_helper_functions

make_attempt_conspir_text <- function(attempt_sel, conspir_sel) {
  excl <- function(sel) !is.null(sel) && isTRUE(all(sel == 0))
  
  parts <- c(
    if (excl(attempt_sel)) "attempts under Minn. Stat. \u00a7 609.17",
    if (excl(conspir_sel)) "conspiracies under Minn. Stat. \u00a7 609.175"
  )
  
  if (length(parts) == 0) return("")
  paste("Excludes", paste(parts, collapse = " and "))
}

#' @param res the results from the build_table() function.
#'
#' @return a sentence describing the presumptive disposition for the cases and the 
#' dispositional departures associated with the presumptive dispositions.
#' 
#' @keywords internal
#' @name narrative_helper_functions

make_disp_dep_text <- function(res) {
  stay_n   <- get_val(res, "stay")
  commit_n <- get_val(res, "commit")
  agg_n    <- get_val(res, "agg_disp")
  mit_n    <- get_val(res, "mit_disp")
  
  if (isTRUE(stay_n == 0) && isTRUE(commit_n == 0)) {
    "There were no cases with a presumptive disposition of stay or commit."
    
  } else if (isTRUE(stay_n == 0)) {
    only_type_text(res, "commit", "commit", "commit_pct", commit_n, mit_n,
                   "mit_disp", "mit_disp_pct", "a mitigated")
    
  } else if (isTRUE(commit_n == 0)) {
    only_type_text(res, "stay", "stay", "stay_pct", stay_n, agg_n,
                   "agg_disp", "agg_disp_pct", "an aggravated")
    
  } else {
    paste0(
      fmt_n(res, "stay", cap = TRUE), " (", fmt_pct(res, "stay_pct"), ") had a presumptive disposition of stay and ",
      fmt_n(res, "commit"), " (", fmt_pct(res, "commit_pct"), ") had a presumptive disposition of commit. ",
      "Among presumptive stay cases, ", fmt_n(res, "agg_disp"), " (", fmt_pct(res, "agg_disp_pct"), ") ",
      "received an aggravated dispositional departure. ",
      "Among presumptive commit cases, ", fmt_n(res, "mit_disp"), " (", fmt_pct(res, "mit_disp_pct"), ") ",
      "received a mitigated dispositional departure."
    )
  }
}

# --------------------Durational Departure on Prison Sentences Narrative---------
#' @param res the results from the build_table() function.
#'
#' @return a sentence describing the durational departures.
#' 
#' @keywords internal
#' @name narrative_helper_functions

make_dur_dep_text <- function(res) {
  committed_n <- get_val(res, "committed")
  if (!isTRUE(committed_n > 1)) return("")
  
  fmt_pct1 <- function(x) scales::percent(get_val(res, x), accuracy = 0.1)
  
  paste0(
    "Of the ", num_words(committed_n), " cases with an executed prison sentence, ",
    num_words(get_val(res, "agg_dur")), " (", fmt_pct1("agg_dur_pct"),
    ") received an aggravated durational departure and ",
    num_words(get_val(res, "mit_dur")), " (", fmt_pct1("mit_dur_pct"),
    ") received a mitigated durational departure."
  )
}

# --------------------Average Prison Sentence Narrative---------------------
#' @param res the results from the build_table() function.
#'
#' @return a sentence describing the average prison sentence.
#' 
#' @keywords internal
#' @name narrative_helper_functions

make_avg_dur_text <- function(res) {
  committed_n <- get_val(res, "committed")
  avg_dur     <- get_val(res, "ave_prison_duration")
  if (!isTRUE(committed_n > 1) || !isTRUE(is.finite(avg_dur))) return("")
  
  paste0(
    "The average pronounced prison duration for cases sentenced to prison was ",
    num_words(avg_dur), " months."
  )
}

# --------------------Misdemeanor Sentence Narrative---------------------
#' @param res the results from the build_table() function.
#'
#' @return a sentence describing the misdemeanor length sentences.
#' 
#' @keywords internal
#' @name narrative_helper_functions

make_mis_dem_text <- function(res) {
  mis_dem_n <- get_val(res, "mis_dem")
  total_n   <- get_val(res, "total")
  if (!isTRUE(mis_dem_n > 0)) return("")
  
  paste0(
    num_words(mis_dem_n, cap = TRUE), " (",
    scales::percent(mis_dem_n / total_n, accuracy = 0.1), ") ",
    if (mis_dem_n == 1) "case was" else "cases were",
    " sentenced to a gross misdemeanor length sentence."
  )
}

# --------------------Departure reasons narrative function---------------------
#' @param reasons_df the data frame of departure reasons.
#' @param dep_label the departure description used in the sentence.
#' @param n_dep the number of departures for a specific type of departure.
#' @param n_show the most reasons to show.
#' @param gap_ratio what counts as a clear break between reasons (set to 100% 
#' greater than right now).
#' @param min_count clear breaks can only happen if the number is greater than min_count 
#' (greater than three right now).
#' @param max_all the largest number of reasons to list when every reason is tied 
#' (infinite right now).
#' @param tie_slack the number of additional reasons to include beyond n_show when
#' a tie exists.
#'
#' @return a sentence describing the departure reasons.
#' 
#' @keywords internal
#' @name narrative_helper_functions

reason_sentence <- function(reasons_df, dep_label, n_dep = NULL, n_show = 3,
                            gap_ratio = 2, min_count = 3,
                            max_all = Inf, tie_slack = 2) {
  
  d <- reasons_df[!is.na(reasons_df$reason) & nzchar(trimws(reasons_df$reason)), ]
  d <- d[order(-d$N), ]
  r <- as.character(d$reason)
  n <- d$N
  n_avail <- length(r)
  
  if (n_avail == 0) return("")
  
  # Only one departure of this type?
  single <- isTRUE(n_dep == 1) || (is.null(n_dep) && n_avail == 1 && n[1] == 1)
  
  dep_pl <- if (single) {
    paste0("the single ", dep_label, " departure")
  } else {
    paste0(dep_label, " departures")
  }
  
  # One departure: list every reason it had, no "most common" wording
  if (single) {
    return(paste0(
      if (n_avail == 1) "The reason cited for " else "The reasons cited for ",
      dep_pl,
      if (n_avail == 1) " was " else " were ",
      knitr::combine_words(r), "."
    ))
  }
  
  # Only one reason exists (several departures)
  if (n_avail == 1) {
    return(paste0("The only reason cited for ", dep_pl, " was ", r, "."))
  }
  
  # Every reason has the same count -> list them all
  if (length(unique(n)) == 1) {
    if (n_avail <= max_all) {
      return(paste0("The reasons cited for ", dep_pl, " were ",
                    knitr::combine_words(r), "."))
    } else {
      return(paste0("A variety of reasons were cited for ", dep_pl,
                    ", each in ", num_words(n[1]), if (n[1] == 1) " case." else " cases."))
    }
  }
  
  # Natural break after reason k (k <= n_show)
  cand <- seq_len(min(n_show, n_avail - 1))
  ok   <- cand[n[cand] >= gap_ratio * n[cand + 1] & n[cand] > min_count]
  
  if (length(ok) > 0) {
    k <- max(ok)
  } else {
    k <- min(n_show, n_avail)
    if (k < n_avail && n[k + 1] == n[k]) {
      cutoff <- n[k]
      above  <- sum(n > cutoff)
      tied   <- sum(n == cutoff)
      k <- if (above + tied <= n_show + tie_slack) above + tied else above
    }
    if (k == 0) {
      return(paste0("A variety of reasons were cited for ", dep_pl,
                    ", with no single reason predominating."))
    }
  }
  
  shown <- knitr::combine_words(r[seq_len(k)])
  
  if (k == n_avail) {
    paste0("The reasons cited for ", dep_pl, " were ", shown, ".")
  } else if (k == 1) {
    paste0("The most common reason cited for ", dep_pl, " was ", shown, ".")
  } else {
    paste0("The most common reasons cited for ", dep_pl, " were ", shown, ".")
  }
}


#----------------Departure plea reasons narrative function------------------------
#' @param plea_df the data frame of departure plea reasons.
#' @param dep_label the departure description used in the sentence.
#' @param label_col the label to select plea reasons from.
#'
#' @return a sentence describing the departure plea reasons.
#' 
#' @keywords internal
#' @name narrative_helper_functions

plea_sentence <- function(plea_df, dep_label, label_col = "plea_reasons_grp") {
  
  if (is.null(plea_df) || nrow(plea_df) == 0) return("")   # no departures: drop the paragraph
  
  lab <- tolower(as.character(plea_df[[label_col]]))
  
  cat_type <- dplyr::case_when(
    stringr::str_detect(lab, "unknown")                    ~ "unknown",
    stringr::str_detect(lab, "agree|recommend|not object") ~ "agree",
    stringr::str_detect(lab, "object")                     ~ "object",
    TRUE                                                   ~ NA_character_
  )
  
  # "eight cases (72.7%)" / "one case (9.1%)"
  count_txt <- function(type) {
    i <- which(cat_type == type)
    if (length(i) == 0) return(NULL)
    n_i <- sum(plea_df$N[i])
    paste0(num_words(n_i), " ",
           if (n_i == 1) "case" else "cases",
           " (", plea_df$percent[i[1]], ")")
  }
  
  agree_n   <- count_txt("agree")
  object_n  <- count_txt("object")
  unknown_n <- count_txt("unknown")
  
  # ---- Only one of the three options is present --------------------------
  present <- unique(stats::na.omit(cat_type))
  
  if (length(present) == 1) {
    total_n <- sum(plea_df$N[cat_type %in% present])
    
    # "all five mitigated dispositional departures" / "the single ... departure"
    scope <- if (total_n == 1) {
      paste0("the single ", dep_label, " departure")
    } else {
      paste0(all_n(total_n), " ", dep_label, " departures")
    }
    
    return(switch(
      present,
      agree   = paste0("The prosecutor agreed to/recommended/did not object to the departure for ", scope, "."),
      object  = paste0("The prosecutor objected to the departure for ", scope, "."),
      unknown = paste0("The position of the prosecutor was unknown for ", scope, ".")
    ))
  }
  
  # ---- Two or three options present --------------------------------------
  clauses <- c(
    if (!is.null(agree_n))  paste0("agreed to/recommended/did not object to the departure in ", agree_n),
    if (!is.null(object_n)) paste0("objected to the departure in ", object_n)
  )
  
  if (length(clauses) == 0) return("")
  
  if (!is.null(unknown_n)) {
    clauses <- c(clauses, paste0("in ", unknown_n, " the position of the prosecutor was unknown"))
  }
  
  paste0("The prosecutor ", knitr::combine_words(clauses), ".")
}







