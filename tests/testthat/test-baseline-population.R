baseline_rows <- function() {
  index <- as.Date("2026-01-01")
  data.frame(
    subject_id = c(rep("001", 4), "1", "gap", "gap", "unknown", "unknown"),
    state_label = c("START", "A", "B", "EXIT", "B", "START", "A", "OUT OF COHORT", "B"),
    state_start_date = index + c(0, 0, 7, 14, 2, 0, 7, 0, 7),
    state_end_date = index + c(0, 6, 13, 14, 4, 0, 13, 6, 13),
    age = c(80, 64, 65, 81, 50, 30, 31, 40, 41),
    treated = c(FALSE, TRUE, FALSE, FALSE, NA, TRUE, TRUE, FALSE, TRUE)
  )
}

test_that("only observed index labels and their selected covariates are used", {
  rows <- baseline_rows()
  histories <- prepareTrajectories(rows[9:1, ], 7, keepBoundaryMarkers = TRUE)
  original <- histories
  result <- extractBaselinePopulation(histories, c("treated", "age"), reportExcluded = TRUE)
  expect_named(result, c("population", "excluded"))
  expect_identical(result$population, data.frame(
    subject_id = c("001", "1"), index_date = as.Date("2026-01-01") + c(0, 2),
    state_label = c("A", "B"), treated = c(TRUE, NA), age = c(64, 50)
  ))
  expect_identical(result$excluded, data.frame(
    subject_id = c("gap", "unknown"), index_date = rep(as.Date("2026-01-01"), 2),
    reason = c("missing_first_cycle", "unresolved_first_cycle")
  ))
  expect_identical(histories, original)
  expect_identical(result, extractBaselinePopulation(prepareTrajectories(rows, 7),
    covariates = c("treated", "age"), reportExcluded = TRUE))

  expect_warning(population <- extractBaselinePopulation(histories), "Excluded 2 of 4")
  expect_identical(population, result$population[c("subject_id", "index_date", "state_label")])
  counts <- estimateTransitions(histories)$entryCounts
  expect_equal(tabulate(match(population$state_label, counts$state)), counts$count)
})

test_that("reports retain their columns when everyone or nobody has a baseline", {
  rows <- baseline_rows()
  complete <- prepareTrajectories(rows[1:5, ], 7)
  full <- extractBaselinePopulation(complete, reportExcluded = TRUE)
  expect_identical(full$population, extractBaselinePopulation(complete))
  expect_named(full$excluded, c("subject_id", "index_date", "reason"))
  expect_equal(nrow(full$excluded), 0L)

  missing <- prepareTrajectories(rows[6:9, ], 7)
  expect_error(extractBaselinePopulation(missing), "No patients.*reportExcluded")
  empty <- extractBaselinePopulation(missing, "treated", reportExcluded = TRUE)
  expect_equal(nrow(empty$population), 0L)
  expect_named(empty$population, c("subject_id", "index_date", "state_label", "treated"))
  expect_s3_class(empty$population$index_date, "Date")
  expect_type(empty$population$treated, "logical")
  expect_identical(empty$excluded$subject_id, missing$patients$subject_id)
})

test_that("selected covariates meet simulation input requirements", {
  rows <- baseline_rows()[1:4, ]
  rows$birth_date <- c(NA, "1961-01-08", NA, NA)
  rows$group <- factor(c("marker", "first", "later", "marker"))
  rows$note <- I(list(1, 2, 3, 4))
  histories <- prepareTrajectories(rows, 7)
  population <- extractBaselinePopulation(histories, c("group", "birth_date"))
  expect_identical(population$group, "first")
  expect_identical(population$birth_date, as.Date("1961-01-08"))
  expect_error(extractBaselinePopulation(histories, "note"), "atomic.*note")
  histories$data$birth_date[1] <- "2027-01-01"
  expect_error(extractBaselinePopulation(histories, "birth_date"), "after index_date")
  histories$data$birth_date[1] <- NA_character_
  expect_error(extractBaselinePopulation(histories, "birth_date"), "birth_date")
})

test_that("invalid selectors and protected columns fail before simulation", {
  rows <- baseline_rows()[1:4, ]
  rows$elapsed_day <- 21
  rows$simulation_id <- "original"
  histories <- prepareTrajectories(rows, 7)
  expect_error(extractBaselinePopulation(rows), "prepareTrajectories")
  expect_error(extractBaselinePopulation(histories, c("age", "sex")), "missing|Missing.*sex")
  for (bad in list(NA_character_, " ", c("age", "age"), 1, matrix("age"))) {
    expect_error(extractBaselinePopulation(histories, bad), "covariates")
  }
  for (field in c("state_label", "state_end_date", ".row_id", "elapsed_day", "simulation_id")) {
    expect_error(extractBaselinePopulation(histories, field), "Reserved")
  }
  for (bad in list(NA, 1, c(TRUE, FALSE), matrix(TRUE))) {
    expect_error(extractBaselinePopulation(histories, reportExcluded = bad), "reportExcluded")
  }
})
