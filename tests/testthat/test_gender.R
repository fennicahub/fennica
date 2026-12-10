context("Gender")

# Small made-up dictionary, written to a temporary file so the tests do not
# depend on the real name list. It covers the spellings the function accepts.
dict_file <- tempfile(fileext = ".csv")
writeLines(c(
  "name,gender",
  "Aleksis,male",
  "Minna,female",
  "Johan,mies",      # Finnish spelling
  "Fredrika,nainen", # Finnish spelling
  "Elias,M",         # one-letter code, upper case
  "Helmi,F",
  "Kim,male",        # ambiguous: listed with both genders
  "Kim,female",
  "Ibrahim,fmale"    # typo: not a valid gender, must be ignored
), dict_file, useBytes = TRUE)

g <- function(x, ...) suppressMessages(assign_gender(x, dict_path = dict_file, ...))

test_that("Name formats: 'Surname, Firstname' and 'Firstname Surname'", {
  expect_equal(g("Kivi, Aleksis"), "male")
  expect_equal(g("Aleksis Kivi"), "male")
  expect_equal(g("Canth, Minna"), "female")
  expect_equal(g("Minna Canth"), "female")
})

test_that("Only the first first name is used", {
  expect_equal(g("Runeberg, Johan Ludvig"), "male")
})

test_that("Dictionary spellings are normalized", {
  expect_equal(g("Runeberg, Fredrika"), "female")  # nainen
  expect_equal(g("Runeberg, Johan"), "male")       # mies
  expect_equal(g("Lönnrot, Elias"), "male")        # M
  expect_equal(g("Helmi Krohn"), "female")         # F
})

test_that("Upper case and the 'name:' prefix do not matter", {
  expect_equal(g("KIVI, ALEKSIS"), "male")
  expect_equal(g("name:Kivi, Aleksis"), "male")
})

test_that("Unknown names and invalid dictionary entries give NA", {
  expect_true(is.na(g("Xyz, Abc")))
  expect_true(is.na(g("Ibrahim")))  # 'fmale' in the dictionary is ignored
})

test_that("Missing and empty values give NA", {
  expect_true(all(is.na(g(c(NA, "", "   ")))))
})

test_that("Several authors in one record", {
  expect_equal(g("Kivi, Aleksis | Canth, Minna"), "male | female")
  expect_equal(g("Kivi, Aleksis; Canth, Minna"), "male | female")  # legacy ';'
  expect_equal(g("Kivi, Aleksis|Canth, Minna|Runeberg, Johan"), "male | female | male")
})

test_that("Unknown authors in a multi-author record", {
  x <- "Kivi, Aleksis | Xyz, Abc | Canth, Minna"
  expect_equal(g(x), "male | female")                          # default: dropped
  expect_equal(g(x, keep_positions = TRUE), "male | NA | female")
  expect_true(is.na(g("Xyz, Abc | Qwe, Rty")))                  # none known
  expect_true(is.na(g("Xyz, Abc | Qwe, Rty", keep_positions = TRUE)))
})

test_that("Ambiguous first names", {
  expect_equal(g("Kim Smith"), "male")                          # first listed
  expect_true(is.na(g("Kim Smith", drop_ambiguous = TRUE)))
})

test_that("Records keep their order", {
  x <- c("Kivi, Aleksis", NA, "Canth, Minna", "", "Xyz, Abc", "Helmi Krohn")
  expect_equal(g(x), c("male", NA, "female", NA, NA, "female"))
})

test_that("Known genders are kept and not looked up", {
  x <- c("Kivi, Aleksis", "Canth, Minna", "Xyz, Abc")
  cur <- c("female", NA, "male")
  expect_equal(g(x, current_gender = cur), c("female", "female", "male"))
})


test_that("Known genders are normalized too", {
  x <- c("A", "B", "C", "D")
  cur <- c("nainen", "M", "male | female", "")
  out <- g(x, current_gender = cur)
  expect_equal(out[1:3], c("female", "male", "male | female"))
  expect_true(is.na(out[4]))  # empty known gender -> looked up; "D" is unknown
})

test_that("current_gender must match x in length", {
  expect_error(g(c("Kivi, Aleksis", "Canth, Minna"), current_gender = "male"))
})


real_dict <- system.file("extdata/fennica_name_genders.csv", package = "fennica")

test_that("Real dictionary: well-known names", {
  skip_if(real_dict == "", "real dictionary not found")
  real <- function(x) suppressMessages(assign_gender(x, dict_path = real_dict))
  
  expect_equal(
    real(c("Kivi, Aleksis", "Canth, Minna", "Karenina, Anna",
           "Ulitskaja, Ludmila", "Turgenev, Ivan", "Bassani, Matteo")),
    c("male", "female", "female", "female", "male", "male"))
  
  # Names corrected in the dictionary
  expect_equal(real(c("Sibelius, Jean", "Beauvoir, Simone de", "Dülmen, Andrea van", "Kaustell, Kim O.")),
               c("male", "female", "female", "male"))
})

test_that("Real dictionary: every gender value is a valid spelling", {
  skip_if(real_dict == "", "real dictionary not found")
  d <- data.table::fread(real_dict, colClasses = "character")
  allowed <- c("male", "female", "mies", "nainen", "m", "f")
  bad <- setdiff(unique(tolower(trimws(d$gender))), allowed)
  expect_equal(bad, character(0))
})