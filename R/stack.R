#' Load Teal Waters raster stack for an area of interest
#'
#' Loads multiple Teal Waters raster collections into a single SpatRaster stack
#' (lazy-loaded in memory).
#'
#' @param aoi A terra SpatVector polygon (e.g., from \code{\link{get_aoi}} or HUC boundary)
#' @param collections Character vector of collection names to query. Default includes
#'   flow, terrain, TPI, and WIP collections
#' @param vars Character vector of specific asset/variable names to extract.
#'   If specified, only matching assets are included
#' @param crop Logical. If TRUE (default), crop all rasters to the AOI
#'
#' @return A SpatRaster object containing all requested rasters
#'
#' @details
#' Default collections:
#' - tw_tpi_10m
#' - tw_terrain_10m
#' - tw_flow_10m
#' - tw_wip_10m
#'
#' Note: Rasters are cropped per-collection before combining because collections
#' use different tiling schemes.
#'
#' @export
#' @seealso \code{\link{get_tw_stack}}
#'
#' @examples
#' \dontrun{
#' aoi <- get_aoi(-124.419997, -124.40723, 47.71678, 47.728989)
#' stack <- get_tw_stack(aoi)
#' }
#'
get_tw_stack <- function(aoi,
                         collections = c("tw_tpi_10m", "tw_terrain_10m", "tw_flow_10m", "tw_wip_10m"),
                         vars = c("hand", "twi", "tpi_50", "tpi_150", "tpi_300", "tmean", "vpdmax", "precip", "gradient_50", "gradient_150", "gradient_300", "plan_curvature_50", "plan_curvature_150", "plan_curvature_300", "prof_curvature_50", "prof_curvature_150", "prof_curvature_300"),
                         crop = TRUE) {

  r_list <- lapply(collections, \(collection) {
    # print(collection)
    items <- tw_stac() |> stac_search(
      collections = collection,
      bbox = as.vector(ext(project(aoi, "EPSG:4326")))[c(1,3,2,4)]
    ) |>
      get_request() |>
      items_fetch()

    assets <- intersect(vars, items_assets(items))
    if (length(assets) > 0) {
      r_list <- lapply(assets, \(a) {
        r <- lapply(az_url(assets_url(items, asset_names = a)), rast) |>
          sprc() |>
          vrt()
        names(r) <- a
        r
      })

      if (length(r_list) > 1) {
        r <- do.call(c, r_list)
      } else {
        r <- r_list[[1]]
      }

      # Need to crop FIRST because they don't use the same tiling scheme. Once they use the same tiling scheme we can crop after combining them all, I think.
      if (crop) {
        return(crop(r, project(aoi, crs(r))))
      }
      return(r)
    }
    NULL

  })

  if (length(r_list) > 1) {
    r <- do.call(c, r_list)
  } else {
    r <- r_list[[1]]
  }
  r
}

#' Load PRISM climate raster stack
#'
#' Loads PRISM climate data as a lazy-loaded SpatRaster stack, optionally
#' cropped to an area of interest.
#'
#' @param aoi A terra SpatVector polygon (optional). If provided, rasters
#'   are cropped to this extent
#' @param vars Character vector of variables to extract. Default: c("ppt", "tmean", "vpdmax")
#'   Available: "ppt" (precipitation), "tmean" (mean temperature), "vpdmax" (vapor pressure deficit)
#'
#' @return A SpatRaster object with requested climate variables
#'
#' @details
#' Data source: PRISM Climate Group, 800m resolution, 30-year averages (2020 baseline, 30s resolution)
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Load all PRISM data
#' prism <- get_prism_stack()
#'
#' # Load cropped to AOI
#' aoi <- get_aoi(-124.419997, -124.40723, 47.71678, 47.728989)
#' prism_crop <- get_prism_stack(aoi = aoi, vars = c("tmean", "ppt"))
#' }
#'
get_prism_stack <- function(aoi = NA, vars = c("ppt", "tmean", "vpdmax")) {
  collection <- "prism_climate_800m"
  items <- tw_stac() |> stac_search(
    collections = collection
  ) |>
    get_request() |>
    items_fetch()

  assets_ <- paste0("prism_", vars, "_us_30s_2020_avg_30y")
  assets <- intersect(assets_, items_assets(items))
  r <- assets_url(items, asset_names = assets) |>
    az_url() |>
    rast()
  names(r) <- vars[which(assets_ %in% assets)]
  if (!is.na(aoi)) {
    r <- crop(r, project(aoi, crs(r)))
  }
  r
}

