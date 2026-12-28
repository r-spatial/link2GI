make_otb_installation <- function(root, windows = FALSE, version = "9.1.1", env = NULL) {
  bin <- file.path(root, "bin")
  dir.create(bin, recursive = TRUE, showWarnings = FALSE)
  apps <- file.path(root, "lib", "otb", "applications")
  dir.create(apps, recursive = TRUE)
  launcher <- file.path(bin, paste0("otbApplicationLauncherCommandLine", if (windows) ".exe" else ""))
  if (windows) {
    file.create(launcher)
    file.create(file.path(apps, "otbapp_ReadImageInfo.dll"))
  } else {
    writeLines(c("#!/bin/sh", paste0("printf 'This is the ReadImageInfo application, version ", version,
                                    "\\nParameters:\\n-in <string> Input (mandatory)\\n'")), launcher)
    Sys.chmod(launcher, "0755")
    file.create(file.path(apps, "otbapp_ReadImageInfo.so"))
  }
  if (!is.null(env)) writeLines("", file.path(root, paste0("otbenv.", env)))
  normalizePath(bin, winslash = "/", mustWork = TRUE)
}
