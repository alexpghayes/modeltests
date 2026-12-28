context("test-check_single_augment_output")

library(dplyr)

test_that("strict = FALSE", {

  orig <- iris
  au <- iris %>%
    mutate(
      .fitted = Sepal.Length,
      .resid = rnorm(Sepal.Length)
    ) %>%
    as_tibble()

  au_missing_col <- au %>%
    select(-Petal.Width)

  au_wrong_rows <- head(au)

  iris_rownames <- iris
  rownames(iris_rownames) <- paste0("obs", 1:nrow(iris))

  expect_silent(
    check_single_augment_output(au, iris, strict = FALSE)
  )

  expect_error(
    check_single_augment_output(au_missing_col, iris, strict = FALSE),
    "Original columns must be present in augmented data."
  )

  expect_error(
    check_single_augment_output(au_wrong_rows, iris, strict = FALSE),
    "Augmented data must have same number of rows as original data."
  )

  expect_silent(
    check_single_augment_output(au, iris_rownames, strict = FALSE)
  )
})

test_that("strict = TRUE", {

  iris_rownames <- iris
  rownames(iris_rownames) <- paste0("obs", 1:nrow(iris))

  expect_error(
    check_single_augment_output(as_tibble(iris), iris_rownames, strict = TRUE),
    "A `.rownames` column must be present in augmented data when input"
  )
})

test_that("poLCA: columns of the passed data are accepted", {
  data <- data.frame(item = c(1, 2, 1), id = 1:3)
  model <- structure(
    list(x = data.frame(X.Intercept. = c(1, 1, 1)), y = data["item"]),
    class = "poLCA"
  )
  au <- as_tibble(cbind(data, .class = 1L, .probability = 0.9))

  expect_silent(check_single_augment_output(au, data, model = model))
})
