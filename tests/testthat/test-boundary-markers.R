boundary_marker_fixture <- function() {
  index <- as.Date("2026-01-01")
  data.frame(
    subject_id = rep(c("001", "002"), each = 4),
    state_label = c("START", "A", "D", "EXIT", "START", "A", "A", "EXIT"),
    state_start_date = index + rep(c(0, 0, 7, 14), 2),
    state_end_date = index + rep(c(0, 6, 13, 14), 2),
    group = rep(c("younger", "older"), each = 4)
  )
}

test_that("marker retention preserves clinical preparation and original input", {
  input <- boundary_marker_fixture()
  original <- input
  plain <- prepareTrajectories(input, 7, absorbingStates = "D")
  kept <- prepareTrajectories(input[c(8, 2, 4, 6, 1, 3, 5, 7), ], 7,
                              absorbingStates = "D", keepBoundaryMarkers = TRUE)
  expect_named(plain, c("data", "patients", "states", "absorbingStates",
                       "cycleLength", "diagnostics"))
  expect_identical(prepareTrajectories(kept, keepBoundaryMarkers = FALSE), plain)
  expect_identical(input, original)
  expect_identical(kept$boundaryMarkers$state_label, rep(c("START", "EXIT"), 2))
  expect_identical(kept$boundaryMarkers$group, rep(c("younger", "older"), each = 2))
  expect_identical(kept$boundaryMarkers$subject_id, rep(c("001", "002"), each = 2))
  expect_s3_class(kept$boundaryMarkers$state_start_date, "Date")
  expect_equal(kept$diagnostics$boundary_markers_removed, 4)
  expect_false(any(kept$data$state_label %in% c("START", "EXIT")))
  expect_equal(sum(kept$data$observed_days), 28)
})

test_that("boundary links retain dates, covariate links and absorbing exits", {
  kept <- prepareTrajectories(boundary_marker_fixture(), 7,
                              absorbingStates = "D", keepBoundaryMarkers = TRUE)
  events <- kept$boundaryTransitions
  expect_named(events, c("subject_id", "boundary", "from_state", "to_state",
                        "event_date", "elapsed_day", "marker_row_id",
                        "clinical_row_id", "gap_days", "observed"))
  expect_identical(events$from_state, c("START", "D", "START", "A"))
  expect_identical(events$to_state, c("A", "EXIT", "A", "EXIT"))
  expect_equal(events$elapsed_day, c(0, 14, 0, 14))
  expect_identical(events$event_date, kept$boundaryMarkers$state_start_date)
  expect_identical(events$marker_row_id, 1:4)
  expect_identical(events$clinical_row_id, 1:4)
  expect_identical(kept$data$group[match(events$clinical_row_id, kept$data$.row_id)],
                   rep(c("younger", "older"), each = 2))
  expect_true(all(events$observed))
  expect_equal(events$gap_days, rep(0, 4))
})

test_that("gaps retain actual boundaries without inventing endpoint states", {
  index <- as.Date("2026-01-01")
  input <- data.frame(
    subject_id = "one", state_label = c("START", "A", "B", "EXIT"),
    state_start_date = index + c(-2, 0, 5, 11),
    state_end_date = index + c(-2, 2, 7, 11)
  )
  kept <- prepareTrajectories(input, keepBoundaryMarkers = TRUE)
  events <- kept$boundaryTransitions
  expect_equal(events$gap_days, c(2, 3))
  expect_equal(events$elapsed_day, c(0, 13))
  expect_false(any(events$observed))
  expect_identical(events$from_state, c("START", NA_character_))
  expect_identical(events$to_state, c(NA_character_, "EXIT"))
  expect_identical(kept$data$state_label[events$clinical_row_id], c("A", "B"))
  expect_identical(events$event_date, input$state_start_date[c(1, 4)])
})

test_that("leading gaps, unresolved labels and partial exits remain distinct", {
  index <- as.Date("2026-01-01")
  input <- data.frame(
    subject_id = rep(c("leading", "unresolved", "partial"), each = 3),
    state_label = c("START", "A", "EXIT", "START", "OUT OF COHORT", "EXIT",
                    "START", "A", "EXIT"),
    state_start_date = index + c(0, 7, 14, 0, 0, 7, 0, 0, 3),
    state_end_date = index + c(0, 13, 14, 0, 6, 7, 0, 2, 3)
  )
  kept <- prepareTrajectories(input, 7, keepBoundaryMarkers = TRUE)
  events <- kept$boundaryTransitions
  leading <- events[events$subject_id == "leading", ]
  expect_equal(leading$gap_days, c(7, 0))
  expect_identical(leading$observed, c(FALSE, TRUE))
  expect_true(is.na(leading$to_state[1]))
  unknown <- events[events$subject_id == "unresolved", ]
  expect_false(any(unknown$observed))
  expect_true(is.na(unknown$to_state[1]))
  expect_true(is.na(unknown$from_state[2]))
  expect_identical(kept$data$state_label[unknown$clinical_row_id],
                   rep("OUT OF COHORT", 2))
  partial <- events[events$subject_id == "partial", ]
  expect_true(all(partial$observed))
  expect_equal(partial$elapsed_day, c(0, 3))
  expect_equal(kept$diagnostics$partial_cycles, 1)
  expect_equal(kept$data$observed_days[kept$data$subject_id == "partial"], 3)
})

test_that("missing markers are not manufactured and empty tables remain typed", {
  input <- boundary_marker_fixture()
  selected <- input[-c(1, 8), ]
  kept <- prepareTrajectories(selected, 7, absorbingStates = "D",
                              keepBoundaryMarkers = TRUE)
  expect_identical(kept$boundaryTransitions$boundary, c("EXIT", "START"))
  expect_identical(kept$boundaryTransitions$subject_id, c("001", "002"))
  expect_identical(kept$diagnostics$subjects_without_start, "001")
  expect_identical(kept$diagnostics$subjects_without_exit, "002")
  bare <- input[!input$state_label %in% c("START", "EXIT"), ]
  empty <- prepareTrajectories(bare, 7, absorbingStates = "D",
                               keepBoundaryMarkers = TRUE)
  expect_equal(nrow(empty$boundaryMarkers), 0)
  expect_equal(nrow(empty$boundaryTransitions), 0)
  expect_s3_class(empty$boundaryTransitions$event_date, "Date")
  expect_type(empty$boundaryTransitions$observed, "logical")
  expect_identical(prepareTrajectories(empty, keepBoundaryMarkers = TRUE), empty)
})

test_that("retention survives prepared reuse and RDS without reconstructing rows", {
  input <- boundary_marker_fixture()
  definition <- list(version = 1L, trajectoryType = "Discrete", cycleLength = 7L,
                     states = c("A", "D", "Unobserved"), absorbingStates = "D")
  attr(input, "trajectory_definition") <- definition
  kept <- prepareTrajectories(input, keepBoundaryMarkers = TRUE)
  expect_identical(prepareTrajectories(kept), kept)
  expect_identical(prepareTrajectories(kept, states = definition$states), kept)
  expect_identical(attr(kept, "trajectory_definition"), definition)
  expect_null(attr(kept$boundaryMarkers, "trajectory_definition"))
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(kept, path)
  expect_identical(prepareTrajectories(readRDS(path)), kept)
  plain <- prepareTrajectories(input)
  dropped <- prepareTrajectories(kept, keepBoundaryMarkers = FALSE)
  expect_identical(dropped, plain)
  expect_identical(kept$states, definition$states)
  expect_equal(nrow(kept$boundaryMarkers), 4)
  expect_error(prepareTrajectories(plain, keepBoundaryMarkers = TRUE),
                "original input rows")
  expect_error(prepareTrajectories(dropped, keepBoundaryMarkers = TRUE),
                "original input rows")
  expect_error(prepareTrajectories(kept, cycleLength = 14), "cycleLength conflicts")
})

test_that("retention accepts only a logical scalar and preserves marker validation", {
  input <- boundary_marker_fixture()
  for (value in list(NULL, logical(), NA, 1, "TRUE", c(TRUE, FALSE))) {
    expect_error(prepareTrajectories(input, keepBoundaryMarkers = value),
                  "keepBoundaryMarkers must be TRUE or FALSE")
  }
  invalid <- input
  invalid$state_end_date[1] <- invalid$state_start_date[1] + 1
  expect_error(prepareTrajectories(invalid, 7, keepBoundaryMarkers = TRUE),
                "single-date")
  expect_error(prepareTrajectories(input, 7, states = c("A", "D", "START"),
                                   keepBoundaryMarkers = TRUE), "clinical states only")
})
