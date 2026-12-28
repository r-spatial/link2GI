# Argument assembly itself does not require installed GDAL binaries.
# For an actual run, obtain the skeleton with gdal_skeleton(ctx, "gdal_translate").
skel <- list(cmd = "gdal_translate")
gdal_args <- link2GI::gdal_build_args(
  skel,
  opts = list(of = "GTiff", ot = "Float32"),
  positional = c("input image.tif", "output image.tif")
)
print(gdal_args)
