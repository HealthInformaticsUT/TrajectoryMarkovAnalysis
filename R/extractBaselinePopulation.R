#' Extract one observed starting profile per patient
#'
#' @param trajectories A result from \code{\link{prepareTrajectories}()}.
#' @param covariates Optional character vector of extra columns to copy from
#'   the clinical row at index. Select only values known at that time.
#' @param reportExcluded If TRUE, return the population and a table of excluded
#'   patients. By default, warn when patients are excluded and stop if none
#'   have a known state at index.
#' @details The first label must start on the patient's index date. A known
#'   label counts even when the interval is short or the state is absorbing,
#'   as in the entry counts from \code{\link{estimateTransitions}()}. A later
#'   observation never fills a gap or an unresolved label at index.
#'
#'   Pass these profiles to \code{\link{simulateTrajectories}()} to start at
#'   the observed cycle-zero labels. To simulate entry itself, supply the
#'   clinical states and covariates from before the first outcome separately.
#'   START and EXIT rows never supply clinical states or covariates here.
#'
#'   Covariates must be atomic vectors. Factors become character vectors.
#'   A selected birth_date must contain valid Date values or ISO YYYY-MM-DD
#'   strings on or before index_date. Other missing covariate values are
#'   preserved. Check that the selected values meet your model's requirements.
#' @return A data frame with subject_id, index_date, state_label and the
#'   requested covariates in order. With reportExcluded = TRUE, a list with
#'   this data frame in population (possibly empty) and a data frame in
#'   excluded with subject_id, index_date and reason. Reasons are
#'   \code{missing_first_cycle} for a gap at index and
#'   \code{unresolved_first_cycle} for an OUT OF COHORT label at index.
#' @examples
#' rows <- data.frame(
#'   subject_id = c("A", "A", "B"),
#'   state_label = c("Stable", "Stable", "OUT OF COHORT"),
#'   state_start_date = as.Date("2026-01-01") + c(0, 7, 0),
#'   treated = c(TRUE, FALSE, FALSE)
#' )
#' rows$state_end_date <- rows$state_start_date + 6
#' histories <- prepareTrajectories(rows, cycleLength = 7)
#' baseline <- extractBaselinePopulation(histories, "treated", reportExcluded = TRUE)
#' baseline$excluded
#' bundle <- createModelBundle(estimateTransitions(histories))
#' sim <- simulateTrajectories(bundle, population = baseline$population, seed = 42)
#' sim$trajectories
#' @export
extractBaselinePopulation <- function(trajectories, covariates = NULL, reportExcluded = FALSE) {
  if (!inherits(trajectories, "tma_trajectories")) {
    stop("Supply trajectories prepared with prepareTrajectories().", call. = FALSE)
  }
  if (!is.logical(reportExcluded) || length(reportExcluded) != 1L ||
      !is.null(dim(reportExcluded)) || is.na(reportExcluded)) {
    stop("reportExcluded must be TRUE or FALSE.", call. = FALSE)
  }
  if (is.null(covariates)) covariates <- character()
  if (!is.character(covariates) || !is.null(dim(covariates)) || anyNA(covariates) ||
      any(!nzchar(trimws(covariates))) || anyDuplicated(covariates)) {
    stop("covariates must be unique, nonempty column names.", call. = FALSE)
  }
  reserved <- c("subject_id", "index_date", "state_label", "state_start_date",
                "state_end_date", "observation_end", "observed_days", ".row_id",
                "cycle", "elapsed_day", "simulation_id", "source_subject_id",
                "stratum_id", "model_phase")
  if (any(covariates %in% reserved)) {
    stop("Reserved columns cannot be selected as covariates: ",
         paste(intersect(covariates, reserved), collapse = ", "), ".", call. = FALSE)
  }
  prepared <- prepareTrajectories(trajectories)
  data <- prepared$data
  patients <- prepared$patients[c("subject_id", "index_date")]
  absent <- setdiff(covariates, names(data))
  if (length(absent)) {
    stop("Missing trajectory covariates: ", paste(absent, collapse = ", "), ".", call. = FALSE)
  }

  # Match on both keys so a later observation cannot replace a missing baseline.
  origins <- patients$index_date[match(data$subject_id, patients$subject_id)]
  rows <- which(data$state_start_date == origins)
  if (anyDuplicated(data$subject_id[rows])) {
    stop("Each patient must have at most one interval at index_date.", call. = FALSE)
  }
  first <- rows[match(patients$subject_id, data$subject_id[rows])]
  reason <- rep(NA_character_, nrow(patients))
  reason[is.na(first)] <- "missing_first_cycle"
  reason[!is.na(first) & data$state_label[first] == "OUT OF COHORT"] <- "unresolved_first_cycle"
  keep <- is.na(reason)
  population <- cbind(patients[keep, , drop = FALSE],
                      data[first[keep], c("state_label", covariates), drop = FALSE],
                      row.names = NULL)
  population <- .tmaSimulationData(population, "population", allowEmpty = TRUE)
  if ("birth_date" %in% covariates) {
    population$birth_date <- .tmaDates(population$birth_date, "birth_date")
    if (any(population$birth_date > population$index_date)) {
      stop("birth_date cannot be after index_date.", call. = FALSE)
    }
  }

  if (reportExcluded) {
    excluded <- patients[!keep, , drop = FALSE]
    excluded$reason <- reason[!keep]
    rownames(excluded) <- NULL
    return(list(population = population, excluded = excluded))
  }
  if (!any(keep)) {
    stop("No patients have a known state at index. Use reportExcluded = TRUE to inspect exclusions.",
         call. = FALSE)
  }
  if (any(!keep)) {
    warning("Excluded ", sum(!keep), " of ", nrow(patients),
            " patients without a known state at index. Use reportExcluded = TRUE for details.",
            call. = FALSE)
  }
  population
}
