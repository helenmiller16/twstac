twstac
================

# Prerequisites

## Credentials

You need Azure credentials for the teal waters storage account and will
need to make them available to R as environment variables. Follow the
documentation
[here](https://learn.microsoft.com/en-us/azure/storage/common/storage-account-keys-manage?tabs=azure-portal)
to learn how to obtain a key. Then set the environment variables
`AZURE_STORAGE_ACCOUNT` and `AZURE_STORAGE_ACCESS_KEY`. This could be in
an .Renviron file.

Do not put them in your R scripts or anywhere that will be shared.

## Installation

Install from github.

``` r
remotes::install_github("helenmiller16/twstac", build_vignettes = TRUE)
```

# Pulling data from the Teal Waters Stac server

``` r
library(terra)
```

    ## terra 1.9.11

``` r
library(twstac)
```

The two main functions are `get_tw` which pulls Teal Waters stac
resources for point locations, and `get_tw_stack` which will pull a
raster stack of variables for an area of interest.

You will need to know the name of the collection and assets you are
interested in. You can browse the options on at
<https://eoapi.tealwaters.com/browser> .

To start off, let’s define a couple of points to explore.

``` r
pts_df <- data.frame(
  id = c("a", "b"),
  lon = c(-122.33, -122.30),
  lat = c(47.61, 47.64)
)
pts <- terra::vect(pts_df, geom = c("lon", "lat"), crs = "EPSG:4326")
```

## Point extraction

Specify the collection and either request specific assets or all assets
(`assets = NA`).

``` r
data <- get_tw(
  points = pts,
  collection = "tw_flow_10m",
  id_cols = c("id"),
  assets = c("hand", "normalized_hand", "twi")
)
```

    ## Warning: [extract] transforming vector data to the CRS of the raster

``` r
head(data)
```

    ##   id     hand normalized_hand       twi
    ## 1  a 60.01310        533.1575  8.435588
    ## 2  b 12.27644         11.9041 11.289858

The package includes helpers for common collections. See `?get_flow` for
details.

## Get a raster stack of variables for an area of interest

Specify collections and which assets to include with the `vars`
argument.

``` r
aoi <- get_aoi_points(pts)
stack <- get_tw_stack(aoi, 
                      collections = "tw_flow_10m", 
                      vars = c("hand", "normalized_hand", "twi"))
plot(stack)
```

![](README_files/figure-gfm/get_tw_stack-1.png)<!-- -->

## Details

All functions depend on the `rstac` package. [Here’s
one](https://stacspec.org/en/tutorials/1-download-data-using-r/) basic
tutorial which shows some basics of what the package can do.

The `tw_stac` helper function wraps the `rstac::stac` function with the
Teal Waters stac endpoint. Using this, you can dig into the actual items
returned.

First, get a list of available collections.

``` r
tw_collections()
```

    ##  [1] "nhdplushr"                  "prism_climate_800m"        
    ##  [3] "sentinel-1-global-mosaics"  "sentinel-2-global-mosaics" 
    ##  [5] "tw_carbon_10m"              "tw_climatevulnerability_3m"
    ##  [7] "tw_flow_10m"                "tw_inundation_3m"          
    ##  [9] "tw_terrain_10m"             "tw_tpi_10m"

Choose a collection to explore and fetch the `doc_items` associated with
that collection. Then you have the full functionality of the `rstac`
`doc_items` API available to you (see `?items_functions` for some
options).

``` r
library(rstac)
flow_items <- tw_stac() |> 
  stac_search(collections = "tw_flow_10m") |> 
  get_request() |> 
  items_fetch()
```

    ##   |                                                                              |======================================================================| 100%

``` r
flow_sf <- items_as_sf(flow_items)
plot(sf::st_geometry(flow_sf))
```

![](README_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->
