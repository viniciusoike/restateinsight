# CARTO Basemap Tiles ----
#
# PURPOSE
#   Adds a CARTO raster basemap to a leaflet map. Since September 2026 CARTO
#   serves raster tiles only with an API key; without one,
#   leaflet::addProviderTiles("CartoDB.Positron") draws an "API KEY REQUIRED"
#   watermark.
#
#   The key lives in CARTO_API_KEY (project .Renviron, git-ignored). It ends
#   up in the rendered HTML, because readers' browsers request the tiles, so
#   it must stay restricted to restateinsight.com in CARTO's dashboard.
#   CARTO's terms require linked OpenStreetMap and CARTO attribution.
#
# USAGE
#   source(here::here("R/carto_tiles.R"))
#   leaflet() |> carto_tiles()                    # Positron (light_all)
#   leaflet() |> carto_tiles(style = "dark_all")  # Dark Matter

carto_tiles <- function(
  map,
  style = c("light_all", "dark_all", "voyager"),
  key = Sys.getenv("CARTO_API_KEY"),
  ...
) {
  style <- match.arg(style)
  if (!nzchar(key)) {
    cli::cli_abort(
      "Set {.envvar CARTO_API_KEY} in {.file .Renviron} to use CARTO tiles."
    )
  }

  # Voyager is served from rastertiles/; the other styles from the root
  tile_path <- if (style == "voyager") "rastertiles/voyager" else style
  url <- sprintf(
    "https://{s}.basemaps.cartocdn.com/%s/{z}/{x}/{y}{r}.png?key=%s",
    tile_path,
    key
  )
  leaflet::addTiles(
    map,
    urlTemplate = url,
    attribution = paste(
      '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a>',
      'contributors &copy; <a href="https://carto.com/attributions">CARTO</a>'
    ),
    options = leaflet::tileOptions(subdomains = "abcd", maxZoom = 20),
    ...
  )
}
