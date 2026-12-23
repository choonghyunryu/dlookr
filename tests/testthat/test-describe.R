test_that("describe.grouped_df excludes numeric group_by variables", {
  skip_if_not_installed("dplyr")

  res <- anscombe %>%
    dplyr::group_by(x4) %>%
    describe()

  expect_false("x4" %in% res$described_variables)
  expect_setequal(
    unique(res$described_variables),
    c("x1", "x2", "x3", "y1", "y2", "y3", "y4")
  )
  expect_true("x4" %in% names(res))
})

test_that("describe.grouped_df excludes multiple numeric group_by variables and respects negative selection", {
  skip_if_not_installed("dplyr")

  res_multi <- anscombe %>%
    dplyr::group_by(x4, y4) %>%
    describe()

  expect_false(any(c("x4", "y4") %in% res_multi$described_variables))
  expect_setequal(
    unique(res_multi$described_variables),
    c("x1", "x2", "x3", "y1", "y2", "y3")
  )

  res_neg <- anscombe %>%
    dplyr::group_by(x4) %>%
    describe(-y1)

  expect_false(any(c("x4", "y1") %in% res_neg$described_variables))
  expect_setequal(
    unique(res_neg$described_variables),
    c("x1", "x2", "x3", "y2", "y3", "y4")
  )
})

test_that("describe.grouped_df returns NULL when no non-grouping numeric variables remain", {
  skip_if_not_installed("dplyr")

  df <- data.frame(x4 = c(1, 1, 2), label = c("a", "b", "c"))
  expect_message(
    res <- df %>% dplyr::group_by(x4) %>% describe(),
    "There is no numeric variable in the data or variable list."
  )
  expect_null(res)

  expect_message(
    res_only_grp <- anscombe %>% dplyr::group_by(x4) %>% describe(x4),
    "There is no numeric variable in the data or variable list."
  )
  expect_null(res_only_grp)
})

test_that("describe.grouped_df handles single selected variable and all.combinations = TRUE", {
  skip_if_not_installed("dplyr")

  res_single <- anscombe %>%
    dplyr::group_by(x4) %>%
    describe(x1)

  expect_equal(unique(res_single$described_variables), "x1")
  expect_equal(nrow(res_single), 2L)

  res_comb <- anscombe %>%
    dplyr::group_by(x4, y4) %>%
    describe(x1, all.combinations = TRUE)

  expect_false(any(c("x4", "y4") %in% res_comb$described_variables))
  expect_equal(unique(res_comb$described_variables), "x1")
})

