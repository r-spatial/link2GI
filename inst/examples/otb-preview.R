# A command preview needs no installed OTB. This descriptor is for previews only.
otb_preview <- list(
  exist = TRUE,
  launcher = "otbApplicationLauncherCommandLine",
  otbCmd = "otbcli"
)
edge_cmd <- list(
  "EdgeExtraction",
  "in" = "input image.tif",
  out = c("edge image.tif", "float"),
  filter = "touzi"
)
edge_command <- link2GI::runOTB(edge_cmd, otb_preview, retCommand = TRUE)
cat(edge_command, "\n")
