


#' Convert Azure and HTTP URLs to GDAL/VSI format
#'
#' Converts Azure blob storage URLs (az://) to /vsiaz/ format and HTTP URLs to /vsicurl/ format
#' for use with GDAL/terra raster functions.
#'
#' @param x Character vector of URLs
#'
#' @return Character vector of converted URLs
#'
#' @details
#' - Azure URLs (starting with "az://") are converted to "/vsiaz/" format
#' - HTTP URLs are wrapped with "/vsicurl/" prefix
#'
#' @keywords internal
az_url <- function(x) {
  vapply(x, \(y) {
    if (grepl("^az", y)) {
      sub("az://", "/vsiaz/", y)
    } else if (grepl("^http", y)) {
      paste0("/vsicurl/", y)
    }
  }, FUN.VALUE = character(1),
  USE.NAMES = F)

}

#' Connect to Teal Waters STAC endpoint
#'
#' Establishes connection to the Teal Waters STAC API.
#'
#' @return An rstac STAC object connected to the Teal Waters endpoint
#'
#' @details
#' Connects to: https://eoapi.tealwaters.com/stac
#'
#' Requires authentication via AZURE_STORAGE_ACCOUNT and AZURE_STORAGE_ACCESS_KEY
#' environment variables. See \code{\link{get_tw}} for setup instructions.
#'
#' @export
#'
tw_stac <- function() {
  stac_endpoint <- "https://eoapi.tealwaters.com/stac"
  stac(stac_endpoint)
}

#' Create area of interest (AOI) polygon from coordinates
#'
#' Creates a terra SpatVector polygon from bounding box coordinates.
#'
#' @param xmin Minimum x coordinate
#' @param xmax Maximum x coordinate
#' @param ymin Minimum y coordinate
#' @param ymax Maximum y coordinate
#' @param crs Coordinate reference system. Default: "epsg:4326" (WGS84)
#'
#' @return A terra SpatVector polygon
#'
#' @export
#'
#' @examples
#' \dontrun{
#' aoi <- get_aoi(-124.419997, -124.40723, 47.71678, 47.728989)
#' }
#'
get_aoi <- function(xmin, xmax, ymin, ymax, crs = "epsg:4326") {
  e <- ext(c(xmin, xmax, ymin, ymax))
  as.polygons(e, crs = crs)
}


#' Create area of interest (AOI) polygon from points
#'
#' Creates a terra SpatVector polygon bounding box from a set of points.
#'
#' @param points A terra SpatVector of points
#'
#' @return A terra SpatVector polygon (bounding box of input points)
#'
#' @export
#'
get_aoi_points <- function(points) {
  e <- ext(points)
  as.polygons(e, crs = crs(points))
}


#' List available Teal Waters STAC collections
#'
#' Retrieves all collection IDs available from the Teal Waters STAC endpoint.
#'
#' @return Character vector of collection names
#'
#' @export
#'
tw_collections <- function() {
  tw_c <- tw_stac() |> collections() |> get_request()
  sapply(tw_c$collections, \(x) x$id)
}
