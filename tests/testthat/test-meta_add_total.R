test_that("row count doubles after adding total group", {
  meta <- meta_example()
  original_pop_nrow <- nrow(meta$data_population)
  original_obs_nrow <- nrow(meta$data_observation)

  result <- meta_add_total(meta)

  expect_equal(nrow(result$data_population), 2 * original_pop_nrow)
  expect_equal(nrow(result$data_observation), 2 * original_obs_nrow)
})

test_that("appended rows are labeled Total in the group column", {
  meta <- meta_example()
  original_pop_nrow <- nrow(meta$data_population)
  original_obs_nrow <- nrow(meta$data_observation)

  result <- meta_add_total(meta)

  grp <- collect_adam_mapping(meta, "apat")$group

  pop_appended <- result$data_population[(original_pop_nrow + 1):(2 * original_pop_nrow), ]
  obs_appended <- result$data_observation[(original_obs_nrow + 1):(2 * original_obs_nrow), ]

  expect_true(all(pop_appended[[grp]] == "Total"))
  expect_true(all(obs_appended[[grp]] == "Total"))
  expect_true("Total" %in% levels(result$data_population[[grp]]))
  expect_true("Total" %in% levels(result$data_observation[[grp]]))
})

test_that("custom total label is respected", {
  meta <- meta_example()
  original_pop_nrow <- nrow(meta$data_population)
  original_obs_nrow <- nrow(meta$data_observation)

  result <- meta_add_total(meta, total = "All Subjects")

  grp <- collect_adam_mapping(meta, "apat")$group

  pop_appended <- result$data_population[(original_pop_nrow + 1):(2 * original_pop_nrow), ]
  obs_appended <- result$data_observation[(original_obs_nrow + 1):(2 * original_obs_nrow), ]

  expect_true(all(pop_appended[[grp]] == "All Subjects"))
  expect_true(all(obs_appended[[grp]] == "All Subjects"))
  expect_true("All Subjects" %in% levels(result$data_population[[grp]]))
  expect_true("All Subjects" %in% levels(result$data_observation[[grp]]))
})

test_that("multi-element total vector throws an error", {
  meta <- meta_example()
  expect_error(meta_add_total(meta, total = c("A", "B")))
})

test_that("original data rows are not mutated after adding total group", {
  meta <- meta_example()
  original_pop <- meta$data_population
  original_obs <- meta$data_observation
  original_pop_nrow <- nrow(original_pop)
  original_obs_nrow <- nrow(original_obs)

  result <- meta_add_total(meta)

  result_pop_head <- result$data_population[seq_len(original_pop_nrow), ]
  result_obs_head <- result$data_observation[seq_len(original_obs_nrow), ]

  expect_equal(result_pop_head, original_pop, ignore_attr = TRUE)
  expect_equal(result_obs_head, original_obs, ignore_attr = TRUE)
})
