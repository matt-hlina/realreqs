#########################################################
# Fix gt() docx function for font size
#########################################################

#' Table functions
#'
#' @param docx the .docx file intended to be fixed.
#' @param pt_size the intended font size for the table.
#'
#' @return fixes the font size of the rendered gt() table.
#' @keywords internal
#' @name table_functions

fix_gt_docx <- function(docx, pt_size = 10) {
  tmp <- tempfile(); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(docx, exdir = tmp)
  
  f <- file.path(tmp, "word", "document.xml")
  x <- readChar(f, file.size(f), useBytes = TRUE)
  x <- gsub('<w:sz w:val="[^"]*"\\s*/>',
            sprintf('<w:sz w:val="%d"/>', as.integer(round(pt_size * 2))), x, useBytes = TRUE)
  x <- gsub('xml:space="default"', 'xml:space="preserve"', x, fixed = TRUE, useBytes = TRUE)
  
  con <- file(f, "wb")                       # binary mode: no newline conversion on Windows
  writeChar(x, con, eos = NULL, useBytes = TRUE)
  close(con)
  
  files <- list.files(tmp, recursive = TRUE, all.files = TRUE)
  files <- c("[Content_Types].xml", setdiff(files, "[Content_Types].xml"))
  
  unlink(docx)
  zip::zipr(docx, files = files, root = tmp, include_directories = FALSE)
  invisible(docx)
}