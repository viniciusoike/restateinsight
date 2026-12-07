# Tests for R/carto_tiles.R ----

source(here::here("R/carto_tiles.R"))

tile_call <- function(map) {
  calls <- map$x$calls
  calls[[length(calls)]]
}

test_that("the tile layer uses CARTO's keyed URL and links the attribution", {
  map <- carto_tiles(leaflet::leaflet(), key = "abc123")
  call <- tile_call(map)
  expect_equal(call$method, "addTiles")
  expect_equal(
    call$args[[1]],
    "https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png?key=abc123"
  )
  expect_match(
    call$args[[4]]$attribution,
    '<a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a>',
    fixed = TRUE
  )
  expect_match(
    call$args[[4]]$attribution,
    '<a href="https://carto.com/attributions">CARTO</a>',
    fixed = TRUE
  )
  expect_equal(call$args[[4]]$subdomains, "abcd")
})

test_that("the style argument picks the basemap", {
  map <- carto_tiles(leaflet::leaflet(), style = "dark_all", key = "abc123")
  expect_match(tile_call(map)$args[[1]], "/dark_all/")
  expect_error(carto_tiles(leaflet::leaflet(), style = "nope", key = "abc123"))
})

test_that("a missing key is an error that names the variable", {
  withr::local_envvar(CARTO_API_KEY = "")
  expect_error(carto_tiles(leaflet::leaflet()), "CARTO_API_KEY")
})

test_that("voyager uses CARTO's rastertiles path", {
  map <- carto_tiles(leaflet::leaflet(), style = "voyager", key = "abc123")
  expect_equal(
    tile_call(map)$args[[1]],
    "https://{s}.basemaps.cartocdn.com/rastertiles/voyager/{z}/{x}/{y}{r}.png?key=abc123"
  )
})
