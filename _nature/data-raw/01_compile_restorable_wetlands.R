source("R/_load_pkgs.R")

# load the county boundaries and convert to a terra object
cprg_county <- readRDS("_meta/data/cprg_county.RDS") %>%
  terra::vect()

# CRS used by the downstream NLCD land cover workflow
crs_use <- terra::crs(cprg_county)

inpath_wetlands_raster_all <- paste0(here::here(), "/_nature/data-raw/mn_wetlands/mn_restorable_wetland_index.tif")

wetlands_raster_all <- terra::rast(inpath_wetlands_raster_all)

# project the county polygons to the raster's CRS so the raster is cropped to the
# region before any resampling happens
cprg_county_r <- terra::project(cprg_county, terra::crs(wetlands_raster_all))

wetlands_raster_cprg <- wetlands_raster_all %>%
  terra::crop(cprg_county_r, mask = TRUE) %>%
  # index values 4 and 5 become 1; everything else (1, 2, 3) becomes NA
  terra::classify(
    rcl = matrix(c(4, 1, 5, 1), ncol = 2, byrow = TRUE),
    others = NA
  ) %>%
  # only the regional raster is reprojected to match NLCD workflow
  terra::project(crs_use, method = "near")

# # plot
# terra::plot(wetlands_raster_cprg, col = "blue", legend = FALSE)

# save as GeoTIFF; saveRDS on a SpatRaster only stores a pointer that is
# invalid when read back
terra::writeRaster(
  wetlands_raster_cprg,
  "./_nature/data/mn_wetlands_msa.tif",
  datatype = "INT1U",
  gdal = c("COMPRESS=DEFLATE"),
  overwrite = TRUE
)
