context("Physical extent, Fennica formats")

test_that("Finnish page statements are parsed", {
  x <- c("48 sivua :", "128 sivua ;", "4 numeroimatonta sivua ;",
         "[11] sivua :", "XIX, 183 sivua :")
  expect_equal(polish_physical_extent(x)$pagecount, c(48, 128, 4, 11, 202))
})

test_that("Online resources with pagination keep their page count", {
  expect_equal(polish_physical_extent("1 verkkoaineisto (4 sivua)")$pagecount, 4)
})

test_that("Records without pagination give NA", {
  x <- c("1 verkkoaineisto", "s. :", "1 C-kas.")
  expect_true(all(is.na(polish_physical_extent(x)$pagecount)))
})