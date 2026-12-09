context("Language")


test_that("Language recognition works correctly", {
  x <- polish_languages(c("swe;eng", "fin", "und", "lat;eng"))
  
  # Full language names
  expect_equal(x$full_language_name[1], "Swedish;English")
  expect_equal(x$full_language_name[2], "Finnish")
  expect_equal(x$full_language_name[3], "Undetermined")
  
  # Primary language is the first one listed
  expect_equal(x$language_primary[1], "Swedish")
  expect_equal(x$language_primary[4], "Latin")
  
  # Multilingual flag and count
  expect_true(x$multiple[1])
  expect_false(x$multiple[2])
  expect_equal(x$language_count[1], 2)
  expect_equal(x$language_count[2], 1)
  
  # Single codes and a trailing separator
  expect_equal(polish_languages("swe")$full_language_name, "Swedish")
  expect_equal(polish_languages("swe;")$full_language_name, "Swedish")
})