#########################################################
# Table functions
#########################################################

#' Table functions
#'
#' @param data 'data.frame' of Sentencing Guidelines public data set.
#' @param groups variables to group data by for analysis.
#'
#' @return counts and percentages for each row of the table by the grouping variables.
#' @keywords internal
#' @name table_functions
 
make_table <- function(data, groups) {
  
  expand_vars <- intersect(groups, c("history", "severity"))
  other_vars  <- setdiff(groups, expand_vars)
  count_cols  <- c("total", "stay", "commit", "none_disp", "agg_disp", "mit_disp",
                   "none_dur", "agg_dur", "mit_dur", "mis_dem")
  history_levels <- c("0", "1", "2", "3", "4", "5", "6+")
  
  summarize_stats <- function(d) {
    d %>% 
      summarize(total = n(),
                stay = sum(pres_stay),
                commit = sum(pres_pris),
                none_disp = sum(none_disp_dep),
                agg_disp = sum(agg_disp_dep),
                mit_disp = sum(mit_disp_dep),
                none_dur = sum(none_dur_dep),
                agg_dur = sum(agg_dur_dep),
                mit_dur = sum(mit_dur_dep),
                mis_dem = sum(mis_dem_dep),
                ave_prison_duration = round(mean(confine[prison == 100], na.rm = TRUE)),
                committed = sum(commits),
                .groups = "drop")
  }
  
  add_pcts <- function(d) {
    d %>% 
      mutate(
        total_pct = total / sum(total),
        stay_pct = stay / (stay + commit),
        commit_pct = commit / (stay + commit),
        none_disp_pct = none_disp / (none_disp + agg_disp + mit_disp),
        agg_disp_pct = agg_disp / stay,
        mit_disp_pct = mit_disp / commit,
        none_dur_pct = none_dur / (none_dur + agg_dur + mit_dur),
        agg_dur_pct = agg_dur / (none_dur + agg_dur + mit_dur),
        mit_dur_pct = mit_dur / (none_dur + agg_dur + mit_dur),
        mis_dem_pct = mis_dem / sum(mis_dem)
      )
  }
  
  # Total row: every grouping column labeled "Total"
  total_table <- data %>% 
    summarize_stats() %>% 
    add_pcts() %>% 
    mutate(!!!setNames(rep(list("Total"), length(groups)), groups))
  
  # Observed combinations of all groups
  observed <- data %>% 
    group_by(across(all_of(groups))) %>% 
    summarize_stats()
  
  # Expand to all levels only for history / severity
  if (length(expand_vars) > 0) {
    
    # Full set of levels for each expand variable
    full_levels <- list(
      history = history_levels
    )
    
    level_list <- lapply(expand_vars, function(v) {
      if (v %in% names(full_levels)) full_levels[[v]]
      else sort(unique(data[[v]]))
    })
    names(level_list) <- expand_vars
    
    all_levels <- tidyr::expand_grid(!!!level_list)
    
    observed  <- observed %>% mutate(across(all_of(expand_vars), as.character))
    all_levels <- all_levels %>% mutate(across(all_of(expand_vars), as.character))
    
    grid <- if (length(other_vars) > 0) {
      tidyr::crossing(all_levels,
                      distinct(data, across(all_of(other_vars))))
    } else {
      all_levels
    }
    
    grouped <- grid %>% 
      left_join(observed, by = groups) %>% 
      mutate(across(all_of(count_cols), ~ tidyr::replace_na(.x, 0)))
    
  } else {
    grouped <- observed
  }
  
  grouped %>% 
    mutate(across(all_of(other_vars), ~ factor(
      as.character(.x),
      levels = stringr::str_sort(unique(na.omit(as.character(.x))), numeric = TRUE)
    ))) %>% 
    mutate(across(any_of("history"), ~ factor(as.character(.x), levels = history_levels))) %>% 
    arrange(across(all_of(groups))) %>% 
    mutate(across(all_of(groups), as.character)) %>% 
    add_pcts() %>% 
    bind_rows(total_table)
}


#' @param count counts from the summarized data created in make_table().
#' @param pct percentages from the summarized data created in make_table().
#'
#' @return combines counts and percentages into one object to fit into one gt() cell.
#' @keywords internal
#' @name table_functions

make_cell <- function(count, pct) {
  pct_txt <- if_else(is.na(pct), "\u2013", paste0("(", scales::percent(pct, accuracy = 0.1), ")"))
  paste0(scales::comma(count), "<br>", pct_txt)
}


#' @param table_data the summarized data created in make_table().
#' @param groups the variables used to group the data.
#'
#' @return a data frame of combined counts and percentages, replaceing average prison 
#' durations Na values with "-".
#' 
#' @keywords internal
#' @name table_functions

format_table <- function(table_data, groups) {
  table_data %>%
    mutate(
      ave_prison_duration = if_else(is.na(ave_prison_duration), "-",
                                    as.character(ave_prison_duration)),
      total_c     = make_cell(total, total_pct),
      stay_c      = make_cell(stay, stay_pct),
      commit_c    = make_cell(commit, commit_pct),
      none_disp_c = make_cell(none_disp, none_disp_pct),
      agg_disp_c  = make_cell(agg_disp, agg_disp_pct),
      mit_disp_c  = make_cell(mit_disp, mit_disp_pct),
      none_dur_c  = make_cell(none_dur, none_dur_pct),
      agg_dur_c   = make_cell(agg_dur, agg_dur_pct),
      mit_dur_c   = make_cell(mit_dur, mit_dur_pct),
      mis_dem_c   = make_cell(mis_dem, mis_dem_pct)
    ) %>%
    select(all_of(groups), total_c, stay_c, commit_c, none_disp_c, agg_disp_c,
           mit_disp_c, none_dur_c, agg_dur_c, mit_dur_c, ave_prison_duration,
           mis_dem_c)
}

#' @param final_tbl data frame of combined counts and percentages from format_table().
#' @param groups the variables used to group the data.
#' @param group_labels labels for each variable used to group the data.
#'
#' @return a gt() renderd table ready for a data report.
#' 
#' @keywords internal
#' @name table_functions

render_gt <- function(final_tbl, groups, group_labels = NULL) {
  
  # Grouping column labels default to the column names
  grp_labs <- setNames(as.list(groups), groups)
  if (!is.null(group_labels)) grp_labs[names(group_labels)] <- as.list(group_labels)
  
  # Bold the grouping labels
  grp_labs <- lapply(grp_labs, function(x) md(paste0("**", x, "**")))
  
  labels <- c(
    grp_labs,
    list(
      total_c = md("**Total**<br>**Cases**"), 
      stay_c = md("**Stay**"), 
      commit_c = md("**Commit**"),
      none_disp_c = md("**None**"),
      agg_disp_c = md("**Aggravated**<br>**(Pres. Stays)**"),
      mit_disp_c = md("**Mitigated**<br>**(Pres. Commits)**"),
      none_dur_c = md("**None**"), agg_dur_c = md("**Aggravated**"),
      mit_dur_c = md("**Mitigated**"),
      ave_prison_duration = md("**Average**<br>**Prison**<br>**Duration**<br>**(Mos.)**"),
      mis_dem_c = md("**Misdem.**<br>**Length**<br>**Sentences**")
    )
  )
  
  # one id per grouping column
  group_ids <- paste0("sp_group", seq_along(groups))
  
  # build the first part, then add one blank spanner per group in a loop
  gt_tbl <- final_tbl %>%
    gt() %>%
    fmt_markdown(columns = ends_with("_c")) %>%
    cols_label(.list = labels)
  
  for (i in seq_along(groups)) {
    gt_tbl <- tab_spanner(
      gt_tbl,
      label   = strrep("\u00A0", i + 2),   # distinct label per group so spanners don't merge
      id      = group_ids[i],
      columns = all_of(groups[i])
    )
  }
  
  gt_tbl %>%
    tab_spanner(label = "\u00A0\u00A0", id = "sp_total",
                columns = total_c) %>% 
    tab_spanner(label = md("**Presumptive Disposition**"), id = "sp_pres",
                columns = c(stay_c, commit_c)) %>%
    tab_spanner(label = md("**Dispositional Departures**"), id = "sp_disp",
                columns = c(none_disp_c, agg_disp_c, mit_disp_c)) %>%
    tab_spanner(label = md("**Durational Departures**<br>**(Prison Only)**"), id = "sp_dur",
                columns = c(none_dur_c, agg_dur_c, mit_dur_c)) %>%
    tab_spanner(label = "\u00A0", id = "sp_right",
                columns = ave_prison_duration) %>%
    tab_spanner(label = "\u00A0\u00A0", id = "sp_misdem",
                columns = mis_dem_c) %>%
    
    cols_align(align = "center", columns = everything()) %>%
    tab_style(
      style = cell_text(v_align = "middle", weight = "bold"),
      locations = cells_body(columns = c(all_of(groups)))
    ) %>%
    tab_style(
      style = cell_text(v_align = "middle"),
      locations = cells_body(columns = c(ave_prison_duration))
    ) %>%
    tab_style(
      style = list(cell_text(weight = "bold"), cell_fill(color = "#b3bcc4")),
      locations = cells_body(columns = everything(), rows = nrow(final_tbl))
    ) %>%
    tab_style(
      style = list(
        cell_text(color = "white", weight = "bold",
                  align = "center", v_align = "middle"),
        cell_fill(color = "#00355f")
      ),
      locations = list(
        cells_column_labels(everything()),
        cells_column_spanners(spanners = everything())
      )
    ) %>% 
    # Blue seam: no visible line between the two rows for the unspanned columns
    # CHANGED: group_ids replaces "sp_group"
    tab_style(
      style = cell_borders(sides = "bottom", color = "#00355f", weight = px(3)),
      locations = cells_column_spanners(spanners = c(group_ids, "sp_total", "sp_right",
                                                     "sp_misdem"))
    ) %>%
    tab_style(
      style = cell_borders(sides = "top", color = "#00355f", weight = px(3)),
      locations = cells_column_labels(columns = c(all_of(groups), total_c, ave_prison_duration,
                                                  mis_dem_c))
    ) %>%
    # White divider under the three real spanners only
    tab_style(
      style = cell_borders(sides = "bottom", color = "white", weight = px(1)),
      locations = cells_column_spanners(spanners = c("sp_pres", "sp_disp", "sp_dur"))
    ) %>%
    tab_style(
      style = cell_borders(sides = "top", color = "white", weight = px(1)),
      locations = cells_column_labels(columns = c(stay_c, commit_c, none_disp_c, agg_disp_c,
                                                  mit_disp_c, none_dur_c, agg_dur_c, mit_dur_c))
    ) %>%
    tab_style(
      style = cell_borders(sides = "top", color = "#00355f", weight = px(3)),
      locations = cells_column_spanners(spanners = everything())
    ) %>%
    # Bottom edge: match the gray of the last (total) row
    tab_style(
      style = cell_borders(sides = "bottom", color = "#b3bcc4", weight = px(3)),
      locations = cells_body(columns = everything(), rows = nrow(final_tbl))
    ) %>%
    # CHANGED: right border on every group spanner (divider between groups and before Total)
    tab_style(
      style = cell_borders(sides = "right", color = "#00355f", weight = px(1)),
      locations = cells_column_spanners(spanners = group_ids)
    ) %>%
    tab_style(
      style = cell_borders(sides = "left", color = "#00355f", weight = px(1)),
      locations = cells_column_spanners(spanners = "sp_total")
    ) %>%
    tab_style(
      style = cell_text(size = 10),
      locations = list(
        cells_column_labels(everything()),
        cells_column_spanners(spanners = everything()),
        cells_body(columns = everything())
      )
    ) %>%
    
    tab_options(
      table.font.size = 10,
      column_labels.background.color = "#00355f",
      column_labels.font.weight = "bold",
      column_labels.padding = px(1),
      table.border.top.style = "hidden",
      table.border.bottom.style = "hidden"
    )
}

#' @param data imported data (MSGC sentencing data).
#' @param groups the variables used to group the data.
#' @param group_labels labels for each variable used to group the data.
#'
#' @return a gt() renderd table ready for a data report.
#' 
#' @keywords internal
#' @name table_functions

build_table <- function(data, groups, group_labels = NULL) {
  groups <- names(tidyselect::eval_select(rlang::enquo(groups), data))
  
  numeric_tbl <- make_table(data, groups)             # all raw counts, pcts, avg duration
  display_tbl <- format_table(numeric_tbl, groups)    # formatted strings
  gt_tbl      <- render_gt(display_tbl, groups, group_labels)
  
  list(
    numeric = numeric_tbl,
    display = display_tbl,
    gt      = gt_tbl,
    groups  = groups
  )
}
