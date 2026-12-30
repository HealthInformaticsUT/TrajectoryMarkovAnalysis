test_that("extracted baseline covariates feed fitted stratified simulation without entry", {
  index <- as.Date("2026-01-01")
  rows <- data.frame(
    subject_id = c("001", "001", "002", "002", "003"),
    state_label = c("Alive", "Dead", "Alive", "Dead", "Dead"),
    state_start_date = index + c(0, 7, 14, 21, 28),
    state_end_date = index + c(6, 9, 20, 23, 30),
    age = c(64, 80, 70, 71, 64),
    treated = c(TRUE, FALSE, FALSE, TRUE, TRUE)
  )
  groups <- list(age_group = list(column = "age", breaks = c(0, 65, Inf),
    labels = c("Under 65", "65+")))
  histories <- prepareTrajectories(addCovariateGroups(rows, groups),
    cycleLength = 7, states = c("Alive", "Dead"), absorbingStates = "Dead")
  population <- extractBaselinePopulation(histories, covariates = c("age", "treated"))
  bundle <- createModelBundle(estimateTransitions(histories, strata = "age_group"),
    groups = groups)
  prevention <- list(from = "Alive", to = "Dead", multiplier = 0,
    redistributeTo = "Alive", eligible = function(source) source$treated)
  result <- simulateTrajectories(bundle, population = population, nSteps = 1,
    terminalStates = "Dead", transitionEffects = list(prevention = prevention), seed = 44)

  initial <- subset(result$trajectories, cycle == 0)
  initial <- initial[match(c("001", "002", "003"), initial$source_subject_id), ]
  expect_identical(initial$source_subject_id, c("001", "002", "003"))
  expect_equal(initial$index_date, index + c(0, 14, 28))
  expect_equal(initial$state_label, c("Alive", "Alive", "Dead"))
  expect_equal(initial$elapsed_day, rep(0, 3))
  expect_equal(initial$age, c(64, 70, 64))
  expect_equal(initial$treated, c(TRUE, FALSE, TRUE))

  final <- result$population[match(initial$simulation_id, result$population$simulation_id), ]
  expect_equal(final$state_label, c("Alive", "Dead", "Dead"))
  expect_equal(final$index_date, initial$index_date)
  expect_equal(final$elapsed_day, rep(7, 3))
  expect_equal(final$age, initial$age)
  expect_identical(result$effects$simulation_id, initial$simulation_id[1])
  expect_equal(result$effects$source_day, 0)
  expect_equal(nrow(result$transitions), 2)
  expect_equal(nrow(result$trajectories), 6)
  expect_null(result$entry)
})
