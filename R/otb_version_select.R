# R/otb_version_select.R
# Internal helper: getrowotbVer()
#

#' Select "newest" OTB installation row index
#'
#' Heuristic: parse a version-like token from binDir/baseDir path. If none can be
#' parsed, select by lexical path order.
#'
#' @param paths Character vector of binDir paths.
#' @return Integer row index (1..length(paths))
#' @keywords internal
getrowotbVer <- function(paths) {
  .otb_newest_row(vapply(paths, .otb_path_version, character(1)), paths)
}

.otb_newest_row <- function(versions, paths) {
  if (!length(versions)) return(1L)
  valid <- !is.na(versions) & grepl("^[0-9]+([.][0-9]+)*$", versions)
  normalized <- versions
  normalized[!valid] <- "0"
  versions <- numeric_version(normalized)
  candidates <- which(versions == max(versions))
  candidates[order(tolower(paths[candidates]), paths[candidates])][1]
}
