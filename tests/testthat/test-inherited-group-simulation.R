test_that("inherited age groups select a new fitted model after a calendar birthday", {
  index <- as.Date("2025-10-31")
  birth <- as.Date("1960-11-02")
  rows <- data.frame(
    subject_id = "training", state_label = c("Alive", "Alive", "Dead"),
    state_start_date = index + c(0, 7, 14), state_end_date = index + c(6, 13, 20),
    birth_date = birth
  )
  groups <- list(age_group = list(column = "age", breaks = c(0, 65, Inf),
    labels = c("Under 65", "65+")))
  histories <- prepareTrajectories(
    addCovariateGroups(rows, groups, dateColumn = "state_start_date"),
    cycleLength = 7, states = c("Alive", "Dead"), absorbingStates = "Dead"
  )
  fit <- estimateTransitions(histories, strata = "age_group")
  strata <- fit$strata$stratum_id[match(c("Under 65", "65+"), fit$strata$age_group)]
  expect_equal(transitionMatrix(fit, stratum = strata[1])["Alive", "Dead"], 0)
  expect_equal(transitionMatrix(fit, stratum = strata[2])["Alive", "Dead"], 1)

  profile <- data.frame(subject_id = "simulated", state_label = "Alive",
    birth_date = birth, index_date = index)
  run <- function(bundle) simulateTrajectories(bundle, population = profile,
    nSteps = 2, terminalStates = "Dead", seed = 32)
  automatic <- run(createModelBundle(fit))
  explicit <- run(createModelBundle(fit, groups = groups))

  expect_equal(automatic$trajectories$elapsed_day, c(0, 7, 14))
  expect_equal(automatic$trajectories$age, c(64, 65, 65))
  expect_equal(automatic$trajectories$age_group, c("Under 65", "65+", "65+"))
  expect_equal(automatic$trajectories$state_label, c("Alive", "Alive", "Dead"))
  expect_equal(automatic$transitions$source_stratum, strata)
  expect_equal(automatic$transitions$transition_probability, c(1, 1))
  expect_identical(automatic$trajectories, explicit$trajectories)
  expect_identical(automatic$transitions, explicit$transitions)
  expect_identical(automatic$population, explicit$population)
})
