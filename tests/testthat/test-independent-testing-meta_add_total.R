test_that("Test 1: meta_add_total returns a valid meta object with the same structure", {
  meta <- meta_example()
  result <- meta_add_total(meta)
  expect_equal(names(result), names(meta))
  expect_s3_class(result, "meta_adam")
})

test_that("Test 2: Row count doubles after adding total group", {
  meta <- meta_example()
  orig_pop_nrow <- nrow(meta$data_population)
  orig_obs_nrow <- nrow(meta$data_observation)

  result <- meta_add_total(meta)

  expect_equal(nrow(result$data_population), orig_pop_nrow * 2)
  expect_equal(nrow(result$data_observation), orig_obs_nrow * 2)
})

test_that("Test 3: 'Total' level is present in group column", {
  meta <- meta_example()
  result <- meta_add_total(meta)

  pop_grp <- vapply(meta$population, "[[", FUN.VALUE = character(1), "group")
  obs_grp <- vapply(meta$observation, "[[", FUN.VALUE = character(1), "group")
  grp <- unique(c(pop_grp, obs_grp))

  for (g in grp) {
    expect_true("Total" %in% result$data_population[[g]])
    expect_true("Total" %in% result$data_observation[[g]])
  }
})

test_that("Test 4: Custom total label replaces default 'Total'", {
  meta <- meta_example()
  result <- meta_add_total(meta, total = "Overall")

  pop_grp <- vapply(meta$population, "[[", FUN.VALUE = character(1), "group")
  obs_grp <- vapply(meta$observation, "[[", FUN.VALUE = character(1), "group")
  grp <- unique(c(pop_grp, obs_grp))

  for (g in grp) {
    expect_true("Overall" %in% result$data_population[[g]])
    expect_true("Overall" %in% result$data_observation[[g]])
    expect_false("Total" %in% result$data_population[[g]])
    expect_false("Total" %in% result$data_observation[[g]])
  }
})

test_that("Test 5: Original data rows are preserved unchanged", {
  meta <- meta_example()
  orig_pop <- meta$data_population
  orig_obs <- meta$data_observation

  pop_grp <- vapply(meta$population, "[[", FUN.VALUE = character(1), "group")
  obs_grp <- vapply(meta$observation, "[[", FUN.VALUE = character(1), "group")
  grp <- unique(c(pop_grp, obs_grp))

  result <- meta_add_total(meta)

  # The first half of the rbind should contain the original data values
  result_pop_first_half <- result$data_population[seq_len(nrow(orig_pop)), ]
  result_obs_first_half <- result$data_observation[seq_len(nrow(orig_obs)), ]

  # Check that all non-group columns are identical (as character values)
  pop_non_grp <- setdiff(names(orig_pop), grp)
  obs_non_grp <- setdiff(names(orig_obs), grp)

  for (col in pop_non_grp) {
    expect_identical(
      as.character(result_pop_first_half[[col]]),
      as.character(orig_pop[[col]])
    )
  }
  for (col in obs_non_grp) {
    expect_identical(
      as.character(result_obs_first_half[[col]]),
      as.character(orig_obs[[col]])
    )
  }

  # Check that the group column values match the originals for the first half
  for (g in grp) {
    expect_identical(
      as.character(result_pop_first_half[[g]]),
      as.character(orig_pop[[g]])
    )
    expect_identical(
      as.character(result_obs_first_half[[g]]),
      as.character(orig_obs[[g]])
    )
  }
})

test_that("Test 6: Input validation rejects total with length > 1", {
  meta <- meta_example()
  expect_error(meta_add_total(meta, total = c("A", "B")))
})

test_that("Test 7: Known bug - obs_grp reads from meta$population instead of meta$observation", {
  # Construct a meta object where population and observation have different
  # group columns, to expose the bug on line 39 of R/meta_add_total.R.
  # Bug: obs_grp <- vapply(meta$population, ...) should be
  #      obs_grp <- vapply(meta$observation, ...).

  adsl <- r2rtf::r2rtf_adsl
  adsl$TRTA <- adsl$TRT01A
  adsl$TRTA <- factor(adsl$TRTA,
    levels = c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
  )

  adae <- r2rtf::r2rtf_adae
  adae$TRTA <- factor(adae$TRTA,
    levels = c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
  )
  # Create a distinct observation group column
  adae$OBS_GRP <- adae$TRTA

  plan <- plan(
    analysis = "ae_summary", population = "apat",
    observation = "wk12", parameter = "any"
  )

  meta <- meta_adam(
    population = adsl,
    observation = adae
  ) |>
    define_plan(plan = plan) |>
    define_population(
      name = "apat",
      group = "TRTA",
      subset = quote(SAFFL == "Y")
    ) |>
    define_observation(
      name = "wk12",
      group = "OBS_GRP",
      subset = quote(SAFFL == "Y"),
      label = "Weeks 0 to 12"
    ) |>
    define_analysis(
      name = "ae_summary",
      title = "Summary of Adverse Events"
    ) |>
    meta_build()

  result <- meta_add_total(meta)

  # Because of the bug on line 39, obs_grp is pulled from meta$population
  # (which uses "TRTA") instead of meta$observation (which uses "OBS_GRP").
  # This means only "TRTA" is set to "Total" in the observation data,
  # while "OBS_GRP" is left unchanged.
  obs_total_rows <- result$data_observation[
    (nrow(adae) + 1):nrow(result$data_observation),
  ]

  # Current (buggy) behavior: OBS_GRP is NOT set to "Total"
  expect_false("Total" %in% obs_total_rows$OBS_GRP)

  # Current (buggy) behavior: TRTA IS set to "Total" (because obs_grp
  # was pulled from meta$population which maps group = "TRTA")
  expect_true("Total" %in% obs_total_rows$TRTA)
})
