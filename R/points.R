
#' Extract Teal Waters raster data at point locations
#'
#' Queries the Teal Waters STAC endpoint for raster data and extracts values
#' at specified point locations. Visit https://eoapi.tealwaters.com/browser/
#' to see options for collections and assets.
#'
#' @param points A terra SpatVector of points to extract
#' @param collection Character string specifying the STAC collection
#' @param id_cols Character vector of identifying columns from \code{points}
#'   that should be included in output. Default: c("dataset", "dataset_sub", "prof_id")
#' @param write_csv Logical. If TRUE, write results to CSV file. Default: FALSE
#' @param csv_location Character string specifying output file path.
#'   Required if \code{write_csv = TRUE}
#' @param assets Character vector of asset names to extract. If NA (default),
#'   all available assets are extracted
#'
#' @return A data frame with \code{id_cols} and extracted asset values for each point
#'
#' @details
#' Requires Azure authentication credentials to be set:
#' \itemize{
#'   \item Set environment variable AZURE_STORAGE_ACCOUNT to "tealwaters"
#'   \item Set environment variable AZURE_STORAGE_ACCESS_KEY with your key
#'   \item Access keys can be obtained from the Azure Portal:
#'     https://learn.microsoft.com/en-us/azure/storage/common/storage-account-keys-manage
#' }
#'
#' Data is read on-the-fly using GDAL's /vsiaz/ handler without downloading
#' the entire file.
#'
#' @import rstac terra
#' @export
#'
get_tw <- function(points, # spatVector of points to extract
                   collection,
                   id_cols = c("dataset", "dataset_sub", "prof_id"), # identifying columns from points
                   write_csv = FALSE,
                   csv_location = NA,
                   assets = NA # if NA, then pull all
) {

  if (write_csv & is.na(csv_location)) stop("specify csv_location")

  items <- tw_stac() |> stac_search(
    collections = collection,
    # To-do change this to not use sf
    bbox = as.vector(ext(project(points, "EPSG:4326")))[c(1,3,2,4)]
  ) |>
    get_request() |>
    items_fetch()

  if (items_length(items) == 0) {
    tw_c <- tw_stac() |> collections() |> get_request()
    tw_c <- sapply(tw_c$collections, \(x) x$id)
    if (!collection %in% tw_c) {
      stop(collection, " is not a valid collection. valid collections: ", paste(tw_c, collapse = ", "))
    }
    message("no data found.")
    return(points)
  }

  if (all(is.na(assets))) {
    assets <- items_assets(items)
  } else if (!all(assets %in% items_assets(items))) {
    # To-do fix this
    stop("Assets not found: ", paste(setdiff(assets, items_assets(items)), collapse = ", "))
  }

  r_list <- lapply(assets, \(a) {

    r <- lapply(az_url(assets_url(items, asset_names = a)), rast) |>
      sprc() |>
      vrt()
    names(r) <- a
    r

  })

  r <- do.call(c, r_list)

  points <- extract(r, points, bind = TRUE)

  dt_names <- c(id_cols, assets)
  if (write_csv) {
    write.csv(points[, dt_names], csv_location, row.names = FALSE)
  }
  as.data.frame(points[, dt_names])
}


#' Extract Teal Waters data: convenience wrappers
#'
#' Convenience wrappers for extracting specific Teal Waters data types at point locations.
#'
#' \code{get_flow()} extracts flow-related metrics (HAND, normalized HAND, TWI).
#'
#' \code{get_wip_tw()} extracts WIP.
#'
#' \code{get_terrain()} extracts terrain metrics.
#'
#' \code{get_tpi()} extracts Topographic Position Index (tpi_) and Deviation from mean elevation (dev_) values.
#'
#' \code{get_elevation()} extracts USGS 1/3 arc-second elevation data.
#'
#' \code{get_prism_tw()} extracts PRISM climate data.
#'
#' @param points A terra SpatVector of points to extract
#' @param id_cols Character vector of identifying columns. Default: c("dataset", "dataset_sub", "prof_id")
#' @param write_csv Logical. If TRUE, write results to CSV. Default: FALSE
#' @param csv_location Character string for output file path
#' @param assets Character vector of asset names. If NA, all available assets extracted (where applicable)
#'
#' @return A data frame with identifying columns and extracted values
#'
#' @details
#' Collections:
#' - \code{get_flow()}: tw_flow_10m
#' - \code{get_wip_tw()}: tw_wip_10m
#' - \code{get_terrain()}: tw_terrain_10m
#' - \code{get_tpi()}: tw_tpi_10m
#' - \code{get_elevation()}: usgs_dem_13
#' - \code{get_prism_tw()}: prism_climate_800m
#'
#' All functions require Azure authentication. See \code{\link{get_tw}} for setup instructions.
#'
#' @export
#' @rdname tw_wrappers
#' @seealso \code{\link{get_tw}}
#'
get_flow <- function(points, # spatVector of points to extract
                     id_cols = c("dataset", "dataset_sub", "prof_id"), # identifying columns from points
                     write_csv = FALSE,
                     csv_location = "tw-flow.csv",
                     assets= c('hand', 'normalized_hand', 'twi')) {

  get_tw(points,
         "tw_flow_10m",
         id_cols = id_cols,
         write_csv = write_csv,
         csv_location = csv_location,
         assets = assets)
}


#' @rdname tw_wrappers
#' @export
get_wip_tw <- function(points, # spatVector of points to extract
                       id_cols = c("dataset", "dataset_sub", "prof_id"), # identifying columns from points
                       write_csv = FALSE,
                       csv_location = "tw-wip.csv") {
  get_tw(points = points,
         collection = "tw_wip_10m",
         id_cols = id_cols,
         write_csv = write_csv,
         csv_location = csv_location,
         assets = "probability")
}

#' @rdname tw_wrappers
#' @export
get_terrain <- function(points, # spatVector of points to extract
                        id_cols = c("dataset", "dataset_sub", "prof_id"), # identifying columns from points
                        write_csv = FALSE,
                        csv_location = "tw-terr.csv",
                        assets = NA) {
  get_tw(points = points,
         collection = "tw_terrain_10m",
         id_cols = id_cols,
         write_csv = write_csv,
         csv_location = csv_location,
         assets = assets)
}

#' @rdname tw_wrappers
#' @export
get_tpi <- function(points, # spatVector of points to extract
                    id_cols = c("dataset", "dataset_sub", "prof_id"), # identifying columns from points
                    write_csv = FALSE,
                    csv_location = "tw-tpi.csv",
                    assets = NA) {
  get_tw(points = points,
         collection = "tw_tpi_10m",
         id_cols = id_cols,
         write_csv = write_csv,
         csv_location = csv_location,
         assets = assets)
}

#' @rdname tw_wrappers
#' @export
get_elevation <- function(points, # spatVector of points to extract
                          id_cols = c("dataset", "dataset_sub", "prof_id"), # identifying columns from points
                          write_csv = FALSE,
                          csv_location = "usgs_dem.csv") {

  get_tw(points = points,
         collection = "usgs_dem_13",
         id_cols = id_cols,
         write_csv = write_csv,
         csv_location = csv_location,
         assets = NA)

}

#' @rdname tw_wrappers
#' @export
get_prism_tw <- function(points, # spatVector of points to extract
                         id_cols = c("dataset", "dataset_sub", "prof_id"), # identifying columns from points
                         write_csv = FALSE,
                         csv_location = "prism.csv",
                         assets = NA) {

  result <- get_tw(points = points,
                   collection = "prism_climate_800m",
                   id_cols = id_cols,
                   write_csv = write_csv,
                   csv_location = csv_location,
                   assets = assets)


  names(result) <- sub("^prism_(.*)_us_30s_2020_avg_30y$","\\1",names(result))
  result

}

