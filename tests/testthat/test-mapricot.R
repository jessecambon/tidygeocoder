# Offline tests for the Mapricot provider.

mapricot_response <- jsonlite::fromJSON('{
  "attribution": [
    {"source":"openstreetmap","text":"OpenStreetMap contributors","url":"https://www.openstreetmap.org/copyright"},
    {"source":"openaddresses","text":"OpenAddresses","url":"https://openaddresses.io"}
  ],
  "results": [
    {"id":"example1","type":"address","label":"10 Downing Street, London, United Kingdom",
     "lat":51.50333,"lon":-0.127603,"source":"openstreetmap",
     "address":{"houseNumber":"10","street":"Downing Street","locality":"London","countryCode":"GB"}},
    {"id":"example2","type":"address","label":"Example address, London",
     "lat":51.5,"lon":-0.12,"source":"openaddresses",
     "address":{"houseNumber":"20","street":"Example Street","locality":"London","countryCode":"GB"}}
  ]
}')

test_that("Mapricot URLs and parameters match the API", {
  expect_identical(get_api_url("mapricot"), "https://api.mapricot.com/geocoding/v1/search")
  expect_identical(get_api_url("mapricot", reverse = TRUE), "https://api.mapricot.com/geocoding/v1/reverse")
  expect_identical(get_api_query("mapricot",
    list(address = "London", limit = 2), list(lang = "en")),
    list(q = "London", limit = 2, lang = "en"))
  expect_identical(get_api_query("mapricot", list(
    street = "10 Downing Street", city = "London", county = "Greater London",
    state = "England", postalcode = "SW1A 2AA", country = "GB", limit = 1)),
    list(address = "10 Downing Street", locality = "London", county = "Greater London",
      region = "England", postalCode = "SW1A 2AA", country = "GB", limit = 1))
  expect_identical(get_coord_parameters(list(), "mapricot", 51.5, -0.12),
    list(lat = 51.5, lon = -0.12))
  expect_identical(add_common_generic_parameters(list(address = "London"), "mapricot",
    no_query = FALSE, limit = 1), list(address = "London", limit = 1))
})

test_that("Mapricot keys are sent as bearer headers only", {
  key <- Sys.getenv("MAPRICOT_API_KEY", unset = NA_character_)
  tryCatch({
    Sys.setenv(MAPRICOT_API_KEY = "not-a-real-key")
    config <- get_mapricot_request_config(get_api_url("mapricot"))
    expect_identical(unname(config$headers[["Authorization"]]), "Bearer not-a-real-key")
    expect_false("api_key" %in% names(get_api_query("mapricot", list(api_key = "not-a-real-key"))))
    expect_error(get_mapricot_request_config("https://example.com/"), "requires https")
    expect_error(get_mapricot_request_config("http://api.mapricot.com/"), "requires https")
    Sys.unsetenv("MAPRICOT_API_KEY")
    expect_error(get_mapricot_request_config(get_api_url("mapricot")), "MAPRICOT_API_KEY")
    expect_error(suppressMessages(geo("London", method = "mapricot", no_query = TRUE)), NA)
    expect_error(suppressMessages(reverse_geo(51.5, -0.12, method = "mapricot", no_query = TRUE)), NA)
  }, finally = {
    if (is.na(key)) Sys.unsetenv("MAPRICOT_API_KEY") else Sys.setenv(MAPRICOT_API_KEY = key)
  })
})

test_that("Mapricot forward results return coordinates and retain attribution", {
  coords <- extract_results("mapricot", mapricot_response, full_results = FALSE, limit = 2)
  expect_equal(coords, data.frame(lat = c(51.50333, 51.5), lon = c(-0.127603, -0.12)))
  full <- extract_results("mapricot", mapricot_response, limit = 2)
  expect_equal(full$mapricot_address.houseNumber, c("10", "20"))
  expect_equal(full$attribution, rep(list(mapricot_response$attribution), 2))
  nested <- extract_results("mapricot", mapricot_response, flatten = FALSE, limit = 2)
  expect_equal(nested$mapricot_address$countryCode, c("GB", "GB"))
})

test_that("Mapricot reverse results return labels and retain attribution", {
  labels <- extract_reverse_results("mapricot", mapricot_response, full_results = FALSE, limit = 2)
  expect_equal(labels[[1]], mapricot_response$results$label)
  full <- extract_reverse_results("mapricot", mapricot_response, limit = 2)
  expect_equal(full$mapricot_lat, c(51.50333, 51.5))
  expect_equal(full$attribution, rep(list(mapricot_response$attribution), 2))
})

test_that("Mapricot empty results and errors follow package conventions", {
  empty <- jsonlite::fromJSON('{"results":[],"attribution":[]}')
  expect_equal(extract_results("mapricot", empty), get_na_value("lat", "long", 1))
  expect_equal(extract_reverse_results("mapricot", empty), tibble::tibble(address = NA_character_))
  expect_message(extract_errors_from_results("mapricot",
    '{"error":{"code":"unauthorized","message":"Invalid key"}}', FALSE), "Invalid key")
})

test_that("Mapricot public functions use header auth and parse the HTTP response", {
  skip_if_not("local_mocked_bindings" %in% getNamespaceExports("testthat"))
  key <- Sys.getenv("MAPRICOT_API_KEY", unset = NA_character_)
  tryCatch({
    Sys.setenv(MAPRICOT_API_KEY = "not-a-real-key")
    calls <- list()
    testthat::local_mocked_bindings(GET = function(url, ..., query) {
      config <- list(...)
      calls[[length(calls) + 1L]] <<- list(url = url, query = query,
        auth = config[[1]]$headers[["Authorization"]],
        follow = config[[2]]$options$followlocation)
      structure(list(
        status_code = 200L,
        url = url,
        headers = list("Content-Type" = "application/json"),
        content = charToRaw(jsonlite::toJSON(list(
          attribution = mapricot_response$attribution,
          results = mapricot_response$results[1, , drop = FALSE]
        ), auto_unbox = TRUE, digits = NA))
      ), class = "response")
    }, .package = "httr")
    forward <- suppressMessages(geo("10 Downing Street", method = "mapricot"))
    reverse <- suppressMessages(reverse_geo(51.50333, -0.127603, method = "mapricot"))
    expect_equal(forward$lat, 51.50333)
    expect_equal(forward$long, -0.127603)
    expect_equal(reverse$address, "10 Downing Street, London, United Kingdom")
    expect_identical(calls[[1]]$query$q, "10 Downing Street")
    expect_equal(calls[[2]]$query$lat, 51.50333)
    expect_equal(calls[[2]]$query$lon, -0.127603)
    expect_identical(vapply(calls, function(x) x$auth, character(1)), rep("Bearer not-a-real-key", 2))
    expect_true(all(vapply(calls, function(x) identical(x$follow, FALSE), logical(1))))
    expect_false(any(vapply(calls, function(x) any(grepl("not-a-real-key", unlist(x$query))), logical(1))))
  }, finally = {
    if (is.na(key)) Sys.unsetenv("MAPRICOT_API_KEY") else Sys.setenv(MAPRICOT_API_KEY = key)
  })
})
