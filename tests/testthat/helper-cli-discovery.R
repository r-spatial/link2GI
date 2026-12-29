make_review_cli <- function(root, name = "gdalinfo", version = "3.8.4") {
  bin <- file.path(root, "bin")
  dir.create(bin, recursive = TRUE, showWarnings = FALSE)
  exe <- file.path(bin, paste0(name, if (.Platform$OS.type == "windows") ".exe" else ""))
  writeLines(c("#!/bin/sh", paste0("echo '", if (name == "gdalinfo") "GDAL " else "SAGA Version: ", version, "'")), exe)
  Sys.chmod(exe, "0755")
  bin
}
