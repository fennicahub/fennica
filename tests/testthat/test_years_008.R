context("Publication time from 008")

test_that("Single year", {
  x <- polish_years_008("1885")
  expect_equal(x$from, 1885)
  expect_true(is.na(x$till))
  expect_equal(x$publication_year, 1885)
  expect_equal(x$decade, 1880)
})

test_that("Two years give a range", {
  x <- polish_years_008("1885 1895")
  expect_equal(x$from, 1885)
  expect_equal(x$till, 1895)
  expect_equal(x$decade, 1880)
})

test_that("Reversed range is rejected", {
  x <- polish_years_008("1895 1885")
  expect_true(is.na(x$from))
  expect_true(is.na(x$till))
})

test_that("Future years are rejected, 9999 means open-ended", {
  expect_true(is.na(polish_years_008("2999")$from))
  x <- polish_years_008("1885 9999")
  expect_equal(x$from, 1885)
  expect_true(is.na(x$till))
})

test_that("Unknown digits and missing values give NA", {
  expect_true(is.na(suppressWarnings(polish_years_008("19uu"))$from))
  expect_true(is.na(polish_years_008(NA)$from))
})

test_that("Several records at once", {
  x <- polish_years_008(c("1640", "1900 1905", "2001"))
  expect_equal(x$from, c(1640, 1900, 2001))
  expect_equal(x$decade, c(1640, 1900, 2000))
})