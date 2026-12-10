context("Genre/form 655")

labels <- c("romaanit", "runot", "novellit")
g <- function(x) polish_genre_655(x, slm_labels = labels)$harmonized

test_that("Known genres are kept, trailing full stop removed", {
  expect_equal(g("romaanit."), "romaanit")
})

test_that("Several genres in one record", {
  expect_equal(g("romaanit|runot"), "romaanit; runot")
  expect_equal(g("romaanit|romaanit"), "romaanit")
})

test_that("Unknown genres are dropped", {
  expect_true(is.na(g("jokin muu")))
  expect_equal(g("romaanit|jokin muu"), "romaanit")
})

test_that("Missing and empty values", {
  expect_true(all(is.na(g(c(NA, "")))))
})