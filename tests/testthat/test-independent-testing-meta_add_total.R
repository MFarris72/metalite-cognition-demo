test_that("Output row count doubles for both population and observation datasets", {
  meta <- meta_example()
  orig_pop_nrow <- nrow(meta$data_population)
  orig_obs_nrow <- nrow(meta$data_observation)

  result <- meta_add_total(meta)

  expect_equal(nrow(result$data_population), 2 * orig_pop_nrow)
  expect_equal(nrow(result$data_observation), 2 * orig_obs_nrow)
})

test_that("Appended rows have group column set to 'Total'", {
  meta <- meta_example()
  orig_pop_nrow <- nrow(meta$data_population)
  orig_obs_nrow <- nrow(meta$data_observation)

  result <- meta_add_total(meta)

  # The appended rows are the second half of the dataset
  appended_pop <- result$data_population[(orig_pop_nrow + 1):(2 * orig_pop_nrow), ]
  appended_obs <- result$data_observation[(orig_obs_nrow + 1):(2 * orig_obs_nrow), ]

  expect_true(all(appended_pop$TRTA == "Total"))
  expect_true(all(appended_obs$TRTA == "Total"))

  # "Total" should now appear in the group column values
  expect_true("Total" %in% levels(result$data_population$TRTA))
  expect_true("Total" %in% levels(result$data_observation$TRTA))
})

test_that("Custom label support replaces default 'Total' with user-specified value", {
  meta <- meta_example()

  result <- meta_add_total(meta, total = "All Patients")
  orig_pop_nrow <- nrow(meta$data_population)

  appended_pop <- result$data_population[(orig_pop_nrow + 1):(2 * orig_pop_nrow), ]

  expect_true(all(appended_pop$TRTA == "All Patients"))
  expect_false("Total" %in% result$data_population$TRTA)
  expect_true("All Patients" %in% result$data_population$TRTA)
})

test_that("Invalid input is rejected when total has length > 1", {
  meta <- meta_example()

  expect_error(meta_add_total(meta, total = c("A", "B")))
})

test_that("Original data columns and values are preserved", {
  meta <- meta_example()
  orig_pop <- meta$data_population
  orig_obs <- meta$data_observation

  result <- meta_add_total(meta)

  # Column names are identical (no columns added or removed)
  expect_equal(names(result$data_population), names(orig_pop))
  expect_equal(names(result$data_observation), names(orig_obs))

  # The first half of rows retains original values for non-group columns
  first_half_pop <- result$data_population[seq_len(nrow(orig_pop)), ]
  non_grp_cols <- setdiff(names(orig_pop), "TRTA")

  expect_equal(
    first_half_pop[, non_grp_cols, drop = FALSE],
    orig_pop[, non_grp_cols, drop = FALSE],
    ignore_attr = TRUE
  )

  # Original TRTA values are unchanged in the first half
  expect_equal(as.character(first_half_pop$TRTA), as.character(orig_pop$TRTA))
})

test_that("Number of distinct treatment arms increases by exactly one", {
  meta <- meta_example()
  result <- meta_add_total(meta)

  expect_equal(
    dplyr::n_distinct(result$data_population$TRTA),
    dplyr::n_distinct(meta$data_population$TRTA) + 1
  )
  expect_equal(
    dplyr::n_distinct(result$data_observation$TRTA),
    dplyr::n_distinct(meta$data_observation$TRTA) + 1
  )
})
