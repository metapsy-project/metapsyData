parse = metapsyData:::parseNumericColumns

test_that("decimal commas and decimal points are both read correctly", {
  d = parse(data.frame(a = c("0,53", "-1,2"), b = c(15.46, 7.5),
                       c = c("7.5", "8,25"), d = c("1e-3", "12")))
  expect_equal(d$a, c(0.53, -1.2))
  expect_equal(d$b, c(15.46, 7.5))
  expect_equal(d$c, c(7.5, 8.25))
  expect_equal(d$d, c(0.001, 12))
})

test_that("missing values do not prevent a column from being numeric", {
  expect_equal(parse(data.frame(a = c("1,5", NA, "", "\u00a0")))$a, c(1.5, NA, NA, NA))
})

test_that("text is never turned into numbers", {
  d = data.frame(id = c("NCT04719598", "NCT01"), length = c("60 to 90 minutes", "50"),
                 study = c("1", "2"), doi = c("10.1", "10.2"))
  expect_identical(parse(d), d)
})
