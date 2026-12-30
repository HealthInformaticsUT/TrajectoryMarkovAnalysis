tma_boundary_accounting_inputs <- function() {
  rows <- data.frame(
    subject_id = c(rep("boundary-late-death", 4), rep("boundary-living", 4),
                   rep("boundary-first-death", 3)),
    state_label = c("START", "Alive", "Dead", "EXIT",
                    "START", "Alive", "Alive", "EXIT", "START", "Dead", "EXIT"),
    state_start_date = as.Date(c(
      "2020-01-01", "2020-01-01", "2020-01-08", "2020-01-11",
      "2020-01-01", "2020-01-01", "2020-01-08", "2020-01-15",
      "2020-01-01", "2020-01-01", "2020-01-04")),
    state_end_date = as.Date(c(
      "2020-01-01", "2020-01-07", "2020-01-10", "2020-01-11",
      "2020-01-01", "2020-01-07", "2020-01-14", "2020-01-15",
      "2020-01-01", "2020-01-03", "2020-01-04"))
  )
  rows <- rows[c(11, 5, 1, 9, 3, 8, 2, 6, 10, 7, 4), ]
  prepare <- function(...) prepareTrajectories(
    rows, cycleLength = 7, states = c("Alive", "Dead"),
    absorbingStates = "Dead", ...
  )
  start_costs <- data.frame(
    subject_id = rep(c("boundary-late-death", "boundary-living",
                       "boundary-first-death"), each = 2),
    event_date = as.Date(c("2020-01-01", "2020-01-11", "2020-01-01",
                           "2020-01-15", "2020-01-01", "2020-01-04")),
    amount = c(10, 1000, 20, 2000, 30, 3000),
    currency_concept_id = "EUR", measure = "total_charge"
  )
  duration_costs <- data.frame(
    subject_id = c("boundary-late-death", "boundary-living", "boundary-first-death"),
    event_date = as.Date(c("2019-12-31", "2020-01-01", "2020-01-01")),
    event_end_date = as.Date(c("2020-01-11", "2020-01-15", "2020-01-04")),
    amount = c(120, 150, 40), currency_concept_id = "EUR", measure = "total_charge"
  )
  list(rows = rows, default = prepare(), explicit_default = prepare(keepBoundaryMarkers = FALSE),
       retained = prepare(keepBoundaryMarkers = TRUE),
       start_costs = start_costs, duration_costs = duration_costs)
}

tma_boundary_accounting_metric <- function(summary, metric) {
  summary$totals$total[match(metric, summary$totals$metric)]
}

test_that("retained boundaries leave fitted transitions, entry and observed occupancy unchanged", {
  input <- tma_boundary_accounting_inputs()
  expect_identical(input$default, input$explicit_default)
  expect_identical(prepareTrajectories(input$retained), input$retained)

  fitted <- estimateTransitions(input$retained)
  expect_identical(fitted, estimateTransitions(input$default))
  expect_equal(sum(fitted$estimates$count), 2)
  expect_equal(fitted$matrix["Alive", "Dead"], 0.5)
  expect_false(any(c("START", "EXIT") %in% fitted$metadata$states))
  expect_null(fitted$boundaryMarkers)
  expect_null(fitted$boundaryTransitions)

  entry <- estimateEntryTransitions(input$retained, entryState = "Alive")
  expect_identical(entry, estimateEntryTransitions(input$default, entryState = "Alive"))
  expect_equal(entry$matrix["Alive", "Dead"], 1 / 3)

  observed <- summariseOccupancy(input$retained, nCycles = 3)
  expect_identical(observed, summariseOccupancy(input$default, nCycles = 3))
  expect_equal(observed$coverage$denominator, c(3, 3, 2, 2))
  expect_equal(observed$coverage$carried_absorbing, c(0, 1, 2, 2))
  expect_equal(subset(observed$occupancy, state == "Dead")$known_count, c(1, 2, 2, 2))
  projection <- projectCohort(fitted, nCycles = 3, cohortSize = 3)
  expect_identical(compareOccupancy(input$retained, projection),
                   compareOccupancy(input$default, projection))
})

test_that("point boundaries add no cost days and survive the combined estimation wrapper", {
  input <- tma_boundary_accounting_inputs()
  costs <- estimateStateCosts(input$retained, input$start_costs)
  expect_identical(costs, estimateStateCosts(input$default, input$start_costs))
  expect_equal(sum(costs$estimates$observed_days), 27)
  expect_equal(sum(costs$estimates$total_cost), 60)
  expect_equal(sum(costs$unallocatedCosts$amount), 6000)

  duration <- estimateStateCosts(input$retained, input$duration_costs, allocation = "duration")
  expect_identical(duration, estimateStateCosts(input$default, input$duration_costs,
                                               allocation = "duration"))
  expect_equal(sum(duration$allocatedCosts$amount), 270)
  expect_equal(sum(duration$unallocatedCosts$amount), 40)

  combined <- TrajectoryMarkovAnalysis(input$retained,
    analyses = c("transitions", "costs"), costData = input$start_costs)
  expect_identical(combined$trajectories, input$retained)
  expect_identical(combined$transitions, estimateTransitions(input$default))
  expect_identical(combined$costs, costs)
  expect_gt(nrow(combined$trajectories$boundaryMarkers), 0)
  expect_gt(nrow(combined$trajectories$boundaryTransitions), 0)
  expect_null(combined$transitions$boundaryMarkers)
  expect_null(combined$costs$boundaryMarkers)
})

test_that("retained markers add no projection step or baseline reward", {
  input <- tma_boundary_accounting_inputs()
  default_fit <- estimateTransitions(input$default)
  retained_fit <- estimateTransitions(input$retained)
  zero <- projectCohort(retained_fit, nCycles = 0, initial = c(Alive = 1), cohortSize = 3)
  one <- projectCohort(retained_fit, nCycles = 1, initial = c(Alive = 1), cohortSize = 3)
  expect_identical(zero, projectCohort(default_fit, nCycles = 0,
                                      initial = c(Alive = 1), cohortSize = 3))
  expect_identical(one, projectCohort(default_fit, nCycles = 1,
                                     initial = c(Alive = 1), cohortSize = 3))
  expect_equal(nrow(zero$steps), 0)
  expect_equal(nrow(zero$flows), 0)
  expect_equal(unique(zero$occupancy$elapsed_day), 0)
  expect_equal(unique(one$occupancy$elapsed_day), c(0, 7))
  expect_null(zero$entry)

  rewards <- createRewardModel(stateCosts = c(Alive = 10, Dead = 0),
    aliveStates = "Alive", utilities = c(Alive = 1, Dead = 0),
    currency = "EUR", priceYear = 2026)
  zero_outcomes <- summariseOutcomes(zero, rewards)
  one_outcomes <- summariseOutcomes(one, rewards)
  expect_equal(tma_boundary_accounting_metric(zero_outcomes, "cost"), 0)
  expect_equal(tma_boundary_accounting_metric(zero_outcomes, "life_years"), 0)
  expect_equal(tma_boundary_accounting_metric(one_outcomes, "cost"), 30)
  expect_equal(tma_boundary_accounting_metric(one_outcomes, "life_years"), 21 / 365.25)

  zero_labels <- projectCosts(zero, stateCosts = c(Alive = 10, Dead = 0),
                              currency = "EUR", priceYear = 2026)
  one_labels <- projectCosts(one, stateCosts = c(Alive = 10, Dead = 0),
                             currency = "EUR", priceYear = 2026)
  expect_equal(zero_labels$byCycle$state_cost, 30)
  expect_equal(sum(one_labels$byCycle$state_cost), 45)

  entry <- estimateEntryTransitions(input$retained, entryState = "Alive")
  entered <- projectCohort(retained_fit, nCycles = 0, cohortSize = 3, entry = entry)
  entered_labels <- projectCosts(entered, stateCosts = c(Alive = 10, Dead = 0),
                                 currency = "EUR", priceYear = 2026)
  expect_equal(unique(entered$occupancy$elapsed_day), 0)
  expect_equal(entered_labels$byCycle$state_cost, 20)
})

test_that("retained prepared histories do not add stages or generated simulation events", {
  input <- tma_boundary_accounting_inputs()
  onset_rows <- input$rows
  onset_rows$state_label[onset_rows$state_label == "Dead"] <- "Alive"
  onset <- function(...) prepareTrajectories(onset_rows, cycleLength = 7,
    states = c("Alive", "Dead"), absorbingStates = "Dead", ...)
  ordinary <- prepareStageObservations(list(onset = onset(), mortality = input$default),
                                       entryState = "Alive")
  retained <- prepareStageObservations(list(onset = onset(keepBoundaryMarkers = TRUE),
    mortality = input$retained), entryState = "Alive")
  expect_identical(retained, ordinary)
  expect_equal(nrow(retained), 10)
  expect_setequal(retained$stage, c("onset", "mortality"))
  expect_identical(estimateStageTransitions(retained), estimateStageTransitions(ordinary))

  plain_bundle <- createModelBundle(estimateTransitions(input$default))
  kept_bundle <- createModelBundle(estimateTransitions(input$retained))
  expect_identical(kept_bundle, plain_bundle)
  expect_null(kept_bundle$boundaryMarkers)
  expect_null(kept_bundle$boundaryTransitions)
  run <- function(bundle, steps) simulateTrajectories(bundle,
    n = 24, initial = c(Alive = 1), nSteps = steps, terminalStates = "Dead", seed = 440,
    costRules = list(care = list(type = "recurring", amount = 10),
      death = list(type = "transition", from = "Alive", to = "Dead", amount = 40)),
    currency = "EUR", priceYear = 2026)
  full <- run(kept_bundle, 3)
  expect_identical(full, run(plain_bundle, 3))
  expect_identical(full, advanceSimulation(run(kept_bundle, 1), nSteps = 2))
  expect_equal(nrow(full$trajectories), 24 * (full$metadata$steps + 1))
  expect_false(any(full$trajectories$state_label %in% c("START", "EXIT")))
  summarise <- function(simulation) summariseSimulation(simulation,
    aliveStates = "Alive", utilities = c(Alive = 1, Dead = 0))
  expect_identical(summarise(full), summarise(run(plain_bundle, 3)))

  zero <- run(kept_bundle, 0)
  zero_summary <- summarise(zero)
  expect_equal(nrow(zero$transitions), 0)
  expect_equal(zero$metadata$steps, 0)
  expect_equal(zero_summary$byPatient$labelled_cycles, rep(1, 24))
  expect_equal(tma_boundary_accounting_metric(zero_summary, "cost"), 240)
  expect_equal(tma_boundary_accounting_metric(zero_summary, "life_years"), 24 * 7 / 365.25)
})
