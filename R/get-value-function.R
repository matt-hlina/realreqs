########################################################
# Get value from object function
########################################################

#' Get value function
#'
#' @param tbl the table where to grab the values from.
#' @param col column name for where to get the value from.
#' @param ... any variable within the data set.
#'
#' @return a value from the data table (used for narrative of data report).
#' @keywords internal
#' @name get_value_function

get_val <- function(tbl, col, ...) {
  conds <- list(...)
  num <- tbl$numeric
  
  if (length(conds) == 0) {
    # No conditions: return the Total row
    row <- num[num[[tbl$groups[1]]] == "Total", ]
  } else {
    keep <- rep(TRUE, nrow(num))
    for (nm in names(conds)) keep <- keep & num[[nm]] == as.character(conds[[nm]])
    row <- num[keep, ]
  }
  
  stopifnot(nrow(row) == 1)
  row[[col]]
}