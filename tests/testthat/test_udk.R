context("UDC 080")

udk_test <- data.frame(
  synonyme = c("8", "82", "821.511.111", "94", "3", "348"),
  name     = c("Kieli. Kirjallisuus", "Kirjallisuus", "Suomen kirjallisuus",
               "Historia", "Yhteiskuntatieteet", "Kirkkooikeus"),
  stringsAsFactors = FALSE
)
udk <- function(x) polish_udk(x, udk = udk_test)$full

test_that("Longest matching prefix is used", {
  expect_equal(udk("821.511.111-31")$converted, "Suomen kirjallisuus")
  expect_equal(udk("82-1")$converted, "Kirjallisuus")
})

test_that("Several codes in one record", {
  x <- udk("821.511.111|94")
  expect_equal(x$converted, "Suomen kirjallisuus;Historia")
  expect_equal(x$primary, "Suomen kirjallisuus")
  expect_equal(x$udk_count, 2)
  expect_true(x$multi_udk)
})

test_that("Duplicate codes are counted once", {
  expect_equal(udk("94;94")$udk_count, 1)
})

test_that("Unknown codes and missing values", {
  expect_equal(udk("999")$converted, "Undetermined")
  expect_equal(udk("999")$primary, "Undetermined")
  expect_true(is.na(udk(NA)$cleaned))
})

test_that("Place auxiliaries in parentheses do not change the class", {
  expect_equal(udk("3(480)")$converted, "Yhteiskuntatieteet")
})