context("Publication country")

geo <- read.csv(system.file("extdata/all_mapped_places_2026-12-08.csv", package = "fennica"),
                fileEncoding = "UTF-8")
country_of <- function(place) geo$country[match(place, geo$publication_place)]

test_that("No place appears twice in the coordinates table", {
  expect_equal(sum(duplicated(geo$publication_place)), 0)
})

test_that("Old country names are not used", {
  old <- c("England", "Scotland", "Wales", "Northern Ireland", "Czech Republic")
  expect_false(any(geo$country %in% old))
})

test_that("Known places get the right country", {
  expect_equal(country_of("Turku"), "Finland")
  expect_equal(country_of("Boston England"), "United Kingdom")
  expect_equal(country_of("Barby"), "Germany")
  expect_equal(country_of("Prague"), "Czechia")
  expect_equal(country_of("New Delhi"), "India")
  expect_equal(country_of("Beograd"), "Serbia")
  expect_equal(country_of("Dublin"), "Ireland")
  expect_equal(country_of("Petroskoi"), "Russia")
  expect_equal(country_of("Vyborg"), "Russia")
  expect_equal(country_of("Kotka"), "Finland")
  expect_equal(country_of("Oslo"), "Norway")
  expect_equal(country_of("Cairo"), "Egypt")
  expect_equal(country_of("Tartu"), "Estonia")
  expect_equal(country_of("Firenze"), "Italy")
})

test_that("Unknown-place phrases become NA", {
  expect_true(is.na(polish_place("[Kustannuspaikka tuntematon] :")))
})