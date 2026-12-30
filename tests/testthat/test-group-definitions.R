group_definition_rows <- function() {
  start <- as.Date("2026-01-01") + rep(c(0, 7), 2)
  data.frame(subject_id = rep(c("one", "two"), each = 2),
    state_label = c("A", "A", "A", "D"),
    state_start_date = start, state_end_date = start + 6,
    age = c(64, 65, 75, 75), score = c(0, 0, 1, 1),
    risk = c("low", "low", "high", "high"))
}

group_definition_rules <- function() {
  list(age_group = list(column = "age", breaks = c(0, 65, Inf),
                        labels = c("Under 65", "65+")),
       risk = list(column = "score", breaks = c(0, 1, Inf),
                   labels = c("low", "high")))
}

test_that("group definitions survive C2T preparation, re-preparation and RDS", {
  rows <- group_definition_rows()
  definition <- list(version = 1L, trajectoryType = "Discrete", cycleLength = 7L,
                     states = c("A", "D"), absorbingStates = "D")
  attr(rows, "trajectory_definition") <- definition
  rules <- group_definition_rules()
  grouped <- addCovariateGroups(rows, rules)
  expect_null(attr(rows, "tma_covariate_groups"))
  expect_identical(attr(grouped, "tma_covariate_groups"), rules)
  prepared <- prepareTrajectories(grouped, keepBoundaryMarkers = TRUE)
  expect_identical(attr(prepared, "trajectory_definition"), definition)
  expect_identical(attr(prepared, "tma_covariate_groups"), rules)
  expect_null(attr(prepared$data, "tma_covariate_groups"))
  expect_identical(prepareTrajectories(prepared, cycleLength = 7L), prepared)

  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(prepared, path)
  fit <- estimateTransitions(readRDS(path), strata = "age_group")
  expect_identical(fit$metadata$groups, rules["age_group"])
  expect_identical(fit, estimateTransitions(grouped, strata = "age_group"))
  expect_identical(fit, TrajectoryMarkovAnalysis(grouped, strata = "age_group")$transitions)
  saveRDS(fit, path)
  bundle <- createModelBundle(readRDS(path))
  expect_identical(bundle$groups, rules["age_group"])
  expect_identical(bundle, createModelBundle(fit, groups = rules["age_group"]))
  expect_identical(createModelBundle(estimateTransitions(prepared))$groups, list())
  expect_identical(createModelBundle(fit$models[[1]])$groups, list())
})

test_that("explicit groups must agree even if the labels and observed strata still fit", {
  rules <- group_definition_rules()
  grouped <- addCovariateGroups(group_definition_rows(), rules)
  fit <- estimateTransitions(grouped, 7, strata = names(rules))
  expect_identical(createModelBundle(fit, groups = rev(rules))$groups, rules)
  expect_identical(createModelBundle(fit, groups = rules["risk"])$groups, rules)
  changed <- rules["age_group"]
  changed$age_group$breaks[2] <- 70
  expect_error(createModelBundle(fit, groups = changed), "age_group.*conflict.*breaks")
  changed$age_group$breaks[2] <- 65 + 1e-10
  expect_error(createModelBundle(fit, groups = changed), "conflict.*breaks")
  changed <- rules["age_group"]
  changed$age_group$column <- "other_age"
  expect_error(createModelBundle(fit, groups = changed), "conflict.*column")
  changed <- rules["age_group"]
  changed$age_group$labels <- rev(changed$age_group$labels)
  expect_error(createModelBundle(fit, groups = changed), "conflict.*labels")
  expect_error(addCovariateGroups(grouped, changed), "conflict.*labels")
})

test_that("manual groups and cost-only rules can supplement inherited strata", {
  rules <- group_definition_rules()
  rows <- addCovariateGroups(group_definition_rows(), rules["age_group"])
  prepared <- prepareTrajectories(rows, 7, absorbingStates = "D")
  mixed <- estimateTransitions(prepared, strata = names(rules))
  expect_identical(createModelBundle(mixed)$groups, rules["age_group"])
  expect_identical(createModelBundle(mixed, groups = rules["risk"])$groups, rules)
  manual <- estimateTransitions(prepared, strata = "risk")
  expect_null(manual$metadata$groups)
  expect_identical(createModelBundle(manual)$groups, list())
  expect_identical(createModelBundle(manual, groups = rules["risk"])$groups, rules["risk"])

  age <- estimateTransitions(prepared, strata = "age_group")
  expect_error(createModelBundle(age, groups = rules["risk"]), "declared")
  events <- data.frame(subject_id = "one", event_date = rows$state_start_date[1],
                       amount = 100, currency_concept_id = "EUR")
  costs <- createCostModel(estimateStateCosts(prepared, events, strata = "risk"),
                           unit = "day", currency = "EUR", priceYear = 2026, terminal = "none")
  expect_identical(createModelBundle(age, costs, rules["risk"])$groups, rules)
})

test_that("successive grouping and definitions added after preparation are retained", {
  rules <- group_definition_rules()
  rows <- addCovariateGroups(group_definition_rows(), rules["age_group"])
  both <- addCovariateGroups(rows, rules["risk"])
  prepared <- prepareTrajectories(rows, 7)
  prepared$data <- addCovariateGroups(prepared$data, rules["risk"])
  fit <- estimateTransitions(prepared, strata = names(rules))
  expect_identical(fit, estimateTransitions(both, 7, strata = names(rules)))
  expect_identical(createModelBundle(fit)$groups, rules)
  prepared$data$age[1] <- 80
  expect_error(estimateTransitions(prepared, strata = "age_group"), "age_group.*conflict")
  expect_identical(estimateTransitions(prepared, strata = "risk")$metadata$groups, rules["risk"])
  rows$age_group[1] <- "65+"
  expect_error(estimateTransitions(rows, 7, strata = "age_group"), "age_group.*conflict")
})

test_that("only plain definitions are stored and equivalent numeric boundaries agree", {
  rows <- group_definition_rows()
  rules <- list(band = list(breaks = c(0L, 65L, 100L), column = "age"))
  attr(rules, "training") <- rows
  attr(rules$band, "training") <- rows
  attr(rules$band$column, "training") <- rows
  attr(rules$band$breaks, "training") <- rows
  explicit <- list(band = list(column = "age", breaks = c(0, 65, 100),
                               labels = c("[0,65)", "[65,100)")))
  grouped <- addCovariateGroups(rows, rules)
  expect_identical(attr(grouped, "tma_covariate_groups"), explicit)
  fit <- estimateTransitions(grouped, 7, strata = "band")
  expect_identical(fit$metadata$groups, explicit)
  expect_identical(createModelBundle(fit, groups = explicit)$groups, explicit)
  expect_identical(createModelBundle(fit)$groups, explicit)
})
