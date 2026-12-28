# Set LINK2GI_OTB_BIN to the bin directory of your OTB installation.
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (nzchar(otb_bin)) {
  otb <- link2GI::linkOTB(bin_OTB = otb_bin)
  stopifnot(isTRUE(otb$exist))

  installations <- link2GI::findOTB(searchLocation = otb_bin)

  # Discovery returns application names; capabilities describe ONE application.
  applications <- link2GI::parseOTBAlgorithms(otb)
  print(grep("Edge|Dimensionality", applications, value = TRUE))
  caps <- link2GI::otb_capabilities("DimensionalityReduction", otb)
  spec <- link2GI::otb_args_spec("DimensionalityReduction", otb)
  print(spec[, c("key", "mandatory", "has_default", "active", "required")])

  required <- link2GI::otb_required("DimensionalityReduction", otb)
  required_with_output <- link2GI::otb_required_with_output("DimensionalityReduction", otb)
  optional <- link2GI::otb_optional("DimensionalityReduction", otb)
  print(required)
  print(required_with_output)
  overview <- link2GI::otb_show("EdgeExtraction", otb)
}
