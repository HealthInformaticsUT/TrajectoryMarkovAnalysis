#' Collect transition models and their covariate definitions
#'
#' @param transitions A result from estimateTransitions() or
#'   estimateStageTransitions(), with or without strata, a model from
#'   createMortalityTransitions(), or an ordinary model
#'   from composeTransitionStages().
#' @param costs Optional result from estimateStateCosts() or createCostModel().
#'   Raw estimates remain descriptive and are not charged. A cost model explicitly
#'   enables healthcare charges during simulation using its units, periods,
#'   covariates and terminal policy. No patient-level cost records are retained.
#' @param groups Optional named list of numeric grouping rules. Each name is an
#'   output column and each rule contains column, breaks and optionally labels.
#'   For example, list(age_group = list(column = "age",
#'   breaks = c(0, 65, 75, Inf))). Rules stored by \code{\link{estimateTransitions}()}
#'   are inherited automatically. You can supply additional rules for manual
#'   transition strata or cost-model strata. A rule for an inherited group
#'   must agree on the source column, all cutoffs and the ordered labels.
#'   Supply the raw inputs for active rules in simulation profiles. For age,
#'   birth_date and index_date can supply this input. Supply strata that have
#'   no grouping rule directly in the population.
#' @details Transition models share one clinical state dictionary, cycle length
#'   and set of follow-up periods. Covariate groups are separate from clinical
#'   states.
#'   Selection uses the complete combination of source-row covariates. Missing
#'   groups and unavailable probability rows are not replaced by another model.
#'
#'   The bundle keeps estimated counts and model definitions, not training
#'   patient histories or a starting population. Supply a population or a joint
#'   starting distribution separately when simulating. Composed models retain
#'   their stage definitions. Patient simulation samples the specified stages
#'   in order and records them as model-generated events. Net-cycle effect
#'   rules instead act on the combined matrix and do not invent stage paths.
#'
#'   Use extendModelBundle() to attach an explicit late transition model at a
#'   chosen source day. That model can use separate strata, groups and periods;
#'   the original transitions and cost configuration remain unchanged.
#' @return A tma_model_bundle with models, strata, groups, optional costEstimates
#'   or costModel, and metadata. Cost and transition models can use different
#'   covariates and periods. No database connection or patient-level cost records
#'   are kept.
#' @export
createModelBundle <- function(transitions, costs = NULL, groups = NULL) {
  if (inherits(transitions, "tma_stratified_transitions")) {
    models <- transitions$models
    registry <- transitions$strata
    columns <- transitions$metadata$strata
    inherited <- transitions$metadata[["groups"]]
    if (!is.null(inherited)) {
      groups <- .tmaMergeCovariateGroups(inherited, groups)
    }
  } else {
    models <- list(s1 = transitions)
    registry <- data.frame(stratum_id = "s1", stringsAsFactors = FALSE)
    columns <- character()
  }
  costEstimates <- NULL
  costModel <- NULL
  if (!is.null(costs)) {
    if (inherits(costs, "tma_cost_model")) {
      costModel <- costs
    } else {
      if (!inherits(costs, "tma_state_costs") || !is.data.frame(costs$estimates)) {
        stop("costs must be a result from estimateStateCosts() or createCostModel().", call. = FALSE)
      }
      costEstimates <- costs[c("estimates", "periods", "metadata")]
    }
  }
  bundle <- structure(list(models = models, strata = registry, groups = groups,
                           costEstimates = costEstimates, costModel = costModel,
                           metadata = list(strata = columns)),
                      class = "tma_model_bundle")
  .tmaValidateModelBundle(bundle)
}

.tmaValidateModelBundle <- function(bundle) {
  if (inherits(bundle, "tma_mortality_bundle")) {
    return(.tmaValidateFutureMortalityBundle(bundle))
  }
  if (!inherits(bundle, "tma_model_bundle") || !is.list(bundle$models) ||
      !length(bundle$models) || is.null(names(bundle$models)) ||
      anyNA(names(bundle$models)) || anyDuplicated(names(bundle$models)) ||
      any(!nzchar(names(bundle$models))) || !is.list(bundle$metadata)) {
    stop("Supply a model bundle created by createModelBundle().", call. = FALSE)
  }
  columns <- bundle$metadata$strata
  if (is.null(columns)) columns <- character()
  if (!is.character(columns) || anyNA(columns) || anyDuplicated(columns)) {
    stop("Bundle strata must be unique column names.", call. = FALSE)
  }
  registry <- bundle$strata
  if (!is.data.frame(registry) || anyDuplicated(names(registry)) ||
      !setequal(names(registry), c("stratum_id", columns)) ||
      !nrow(registry) || !is.character(registry$stratum_id) ||
      anyNA(registry$stratum_id) || anyDuplicated(registry$stratum_id) ||
      !setequal(registry$stratum_id, names(bundle$models))) {
    stop("Bundle strata must identify every model exactly once.", call. = FALSE)
  }
  if (!length(columns) && nrow(registry) != 1L) {
    stop("An unstratified bundle must contain exactly one model.", call. = FALSE)
  }
  if (length(columns)) {
    .tmaStrata(registry, columns)
    if (anyDuplicated(registry[columns])) {
      stop("Bundle strata contain duplicate covariate combinations.", call. = FALSE)
    }
  }
  first <- bundle$models[[1L]]
  if (!is.list(first$metadata) || !length(first$metadata$states)) {
    stop("Bundle models must declare their states and cycle length.", call. = FALSE)
  }
  states <- first$metadata$states
  absorbing <- first$metadata$absorbingStates
  cycleLength <- first$metadata$cycleLength
  commonPeriods <- NULL
  for (id in names(bundle$models)) {
    model <- bundle$models[[id]]
    if (!is.list(model$metadata) ||
        !identical(model$metadata$states, states) ||
        !setequal(model$metadata$absorbingStates, absorbing) ||
        !identical(model$metadata$cycleLength, cycleLength)) {
      stop("Bundle models must share states, absorbing states and cycleLength.", call. = FALSE)
    }
    # Reuse the existing checks for periods, matrices and optional stage products.
    checked <- projectCohort(model, nCycles = 0,
                             initial = stats::setNames(1, states[1L]))
    if (is.null(commonPeriods)) commonPeriods <- checked$metadata$periods
    if (!identical(checked$metadata$periods, commonPeriods)) {
      stop("Bundle models must use the same follow-up periods.", call. = FALSE)
    }
    model$matrices <- lapply(model$matrices[commonPeriods$period], function(x) x[states, states, drop = FALSE])
    model$periods <- commonPeriods
    model$matrix <- if (nrow(commonPeriods) == 1L) model$matrices[[1L]] else NULL
    # Preparation diagnostics can contain original patient IDs. Keep aggregates
    # and model inputs only, not the training cohort's patient-level diagnostics.
    keep <- c("matrices", "matrix", "periods", "entryCounts", "estimates", "metadata", "stageMatrices")
    bundle$models[[id]] <- model[intersect(keep, names(model))]
  }
  bundle$strata <- registry[c("stratum_id", columns)]
  bundle$metadata <- list(states = states, absorbingStates = absorbing,
                          cycleLength = cycleLength, strata = columns,
                          periods = commonPeriods,
                          selection = "source covariates and source elapsed day",
                          costs = "descriptive estimates retained; explicit simulation costRules required",
                          age = "completed years from birth_date and index_date plus elapsed_day when supplied")
  costColumns <- character()
  if (!is.null(bundle$costModel)) {
    bundle$costModel <- .tmaValidateCostModel(bundle$costModel, bundle)
    costColumns <- bundle$costModel$metadata$strata
    bundle$metadata$cost_strata <- costColumns
    bundle$metadata$costs <- "explicit fitted healthcare cost model plus optional costRules"
  }
  groups <- .tmaCovariateGroups(bundle$groups)
  if (length(groups) && any(!names(groups) %in% union(columns, costColumns))) {
    stop("Each grouping rule must create a declared transition or cost-model stratum column.", call. = FALSE)
  }
  for (name in names(groups)) {
    sources <- list()
    if (name %in% columns) sources <- c(sources, list(registry[[name]]))
    if (name %in% costColumns) sources <- c(sources, list(bundle$costModel$rates[[name]]))
    for (values in sources) {
      if (!(is.character(values) || is.factor(values)) ||
          any(!as.character(values) %in% groups[[name]]$labels)) {
        stop("Grouping labels for '", name,
             "' must match the fitted stratum values. Apply the same grouping rules before fitting.",
             call. = FALSE)
      }
    }
  }
  bundle$groups <- groups
  if (!is.null(bundle$extrapolation)) {
    bundle$extrapolation <- .tmaValidateBundleExtrapolation(bundle$extrapolation, bundle)
  }
  bundle
}

.tmaBundleModel <- function(bundle, population, allowUnmatched = FALSE) {
  .tmaBundleSelection(bundle, population, allowUnmatched)$stratum_id
}

.tmaBundleStratum <- function(bundle, population, allowUnmatched = FALSE) {
  columns <- bundle$metadata$strata
  if (!length(columns)) return(rep(bundle$strata$stratum_id[1L], nrow(population)))
  if (!all(columns %in% names(population))) {
    stop("Population is missing model covariates: ",
         paste(setdiff(columns, names(population)), collapse = ", "), ".", call. = FALSE)
  }
  .tmaStrata(population, columns)
  values <- as.data.frame(population[columns])
  registry <- bundle$strata
  for (column in columns) {
    if (is.factor(values[[column]])) values[[column]] <- as.character(values[[column]])
    if (is.factor(registry[[column]])) registry[[column]] <- as.character(registry[[column]])
  }
  matched <- dplyr::left_join(values, registry, by = columns)
  if (nrow(matched) != nrow(population) || (!allowUnmatched && anyNA(matched$stratum_id))) {
    stop("No transition model supports one or more current covariate combinations. Supply supported profiles or an explicit model; no fallback is applied.",
         call. = FALSE)
  }
  matched$stratum_id
}

#' Apply explicit numeric covariate groups to trajectory rows or patient profiles
#'
#' @param data A data frame. Original columns are retained.
#' @param groups Named list of grouping rules, as in createModelBundle(). Each
#'   rule names a numeric source column, increasing breaks and optional labels.
#' @param dateColumn Optional column containing the date at which age should be
#'   calculated. Requires birth_date and creates or replaces age with completed
#'   years. Leave NULL when supplying age or other covariates yourself.
#' @details Groups include their lower boundary and exclude their upper boundary.
#'   Values outside the supplied breaks or missing values are errors. No score,
#'   diagnosis or future measurement is inferred. Each trajectory row's values
#'   apply to that complete row. The user is responsible for their availability
#'   at the start of that interval.
#'
#'   Age uses calendar birthdays. A February 29 birthday is reached on March 1
#'   in a non-leap year. No birthday is invented from a birth year alone. The
#'   simulator uses the same calculation when profiles contain birth_date and
#'   index_date. Otherwise age changes only through the user's update callback.
#' @return A data frame retaining the input rows and raw covariates, with one
#'   character grouping column per rule. This function does not split intervals.
#'   The tma_covariate_groups attribute stores the rules for reuse when fitting
#'   transition strata. Successive calls can add rules. Reusing an output name
#'   requires the same definition. RDS preserves this attribute. After a CSV round trip,
#'   apply the rules again or supply them to \code{\link{createModelBundle}()}.
#' @examples
#' rows <- data.frame(
#'   subject_id = "one", state_label = c("Alive", "Alive", "Dead"),
#'   state_start_date = as.Date("2026-01-01") + c(0, 7, 14),
#'   birth_date = as.Date("1961-01-05")
#' )
#' rows$state_end_date <- rows$state_start_date + 6
#' groups <- list(age_group = list(column = "age", breaks = c(0, 65, Inf),
#'                                 labels = c("Under 65", "65+")))
#' grouped <- addCovariateGroups(rows, groups, dateColumn = "state_start_date")
#' histories <- prepareTrajectories(grouped, cycleLength = 7, absorbingStates = "Dead")
#' fit <- estimateTransitions(histories, strata = "age_group")
#' bundle <- createModelBundle(fit)
#' bundle$groups
#' @export
addCovariateGroups <- function(data, groups, dateColumn = NULL) {
  if (!is.data.frame(data) || anyDuplicated(names(data))) {
    stop("data must be a data frame with unique column names.", call. = FALSE)
  }
  data <- as.data.frame(data)
  if (!is.null(dateColumn)) {
    if (!is.character(dateColumn) || length(dateColumn) != 1L || is.na(dateColumn) ||
        !all(c("birth_date", dateColumn) %in% names(data))) {
      stop("dateColumn must name a date column and data must include birth_date.", call. = FALSE)
    }
    data$age <- .tmaAgeAtDate(data$birth_date, data[[dateColumn]])
  }
  definitions <- .tmaMergeCovariateGroups(attr(data, "tma_covariate_groups", exact = TRUE), groups)
  for (name in names(groups)) {
    rule <- definitions[[name]]
    data[[name]] <- .tmaGroupValues(data[[rule$column]], rule, name)
  }
  if (length(definitions)) attr(data, "tma_covariate_groups") <- definitions
  data
}

.tmaGroupValues <- function(x, rule, name) {
  if (is.null(x)) {
    stop("Grouping rule '", name, "' needs column '", rule$column, "'.", call. = FALSE)
  }
  if (!is.numeric(x) || is.complex(x) || inherits(x, "integer64") ||
      !is.null(dim(x)) || anyNA(x) || any(!is.finite(x))) {
    stop("Grouping column '", rule$column, "' must contain finite numeric values.", call. = FALSE)
  }
  grouped <- as.character(cut(x, breaks = rule$breaks, labels = rule$labels, right = FALSE))
  if (anyNA(grouped)) {
    stop("Grouping breaks for '", name, "' do not cover all values.", call. = FALSE)
  }
  grouped
}

.tmaCovariateGroups <- function(groups) {
  if (is.null(groups) || identical(groups, list())) return(list())
  if (!is.list(groups) || is.data.frame(groups) || is.null(names(groups)) ||
      anyNA(names(groups)) || anyDuplicated(names(groups)) || any(!nzchar(names(groups)))) {
    stop("groups must be a named list of covariate grouping rules.", call. = FALSE)
  }
  reserved <- c("subject_id", "simulation_id", "source_subject_id", "state_label",
                 "state_start_date", "state_end_date", "index_date", "birth_date",
                 "cycle", "elapsed_day", "stratum_id", "period", "model_phase", "age")
  if (any(names(groups) %in% reserved)) {
    stop("Grouping outputs must not replace identifiers, states, dates, age or simulation bookkeeping.", call. = FALSE)
  }
  definitions <- list()
  for (name in names(groups)) {
    rule <- groups[[name]]
    if (!is.list(rule) || is.data.frame(rule) || is.null(names(rule)) ||
        anyDuplicated(names(rule)) || !all(c("column", "breaks") %in% names(rule)) ||
        any(!names(rule) %in% c("column", "breaks", "labels")) ||
        !is.character(rule$column) || length(rule$column) != 1L || !is.null(dim(rule$column)) ||
        is.na(rule$column) || !nzchar(rule$column) || rule$column %in% names(groups)) {
      stop("Each group needs column and breaks, with optional labels. Source columns must remain separate from group outputs.", call. = FALSE)
    }
    breaks <- rule$breaks
    if (!is.numeric(breaks) || is.complex(breaks) || inherits(breaks, "integer64") ||
        !is.null(dim(breaks)) || length(breaks) < 2L || anyNA(breaks) ||
        anyNA(diff(breaks)) || any(diff(breaks) <= 0) ||
        any(!is.finite(breaks[-c(1L, length(breaks))]))) {
      stop("Group breaks must be increasing numeric boundaries, with infinity only at the ends.", call. = FALSE)
    }
    if (is.null(rule$labels)) {
      rule$labels <- paste0("[", head(breaks, -1L), ",", tail(breaks, -1L), ")")
    }
    if (!is.character(rule$labels) || !is.null(dim(rule$labels)) ||
        length(rule$labels) != length(breaks) - 1L ||
        anyNA(rule$labels) || anyDuplicated(rule$labels) || any(!nzchar(rule$labels))) {
      stop("Group labels must uniquely name every interval.", call. = FALSE)
    }
    # Store only the definition, without attributes from the training data.
    definitions[[name]] <- list(column = as.character(rule$column),
                                breaks = as.numeric(breaks), labels = as.character(rule$labels))
  }
  definitions
}

.tmaMergeCovariateGroups <- function(stored, supplied) {
  stored <- .tmaCovariateGroups(stored)
  supplied <- .tmaCovariateGroups(supplied)
  if (!length(stored)) return(supplied)
  if (!length(supplied)) return(stored)
  for (name in intersect(names(stored), names(supplied))) {
    for (field in c("column", "breaks", "labels")) {
      if (!identical(stored[[name]][[field]], supplied[[name]][[field]])) {
        stop("Grouping rule '", name, "' conflicts with its stored definition (", field, ").",
             call. = FALSE)
      }
    }
  }
  # A new output must not overwrite an existing rule's raw input or vice versa.
  .tmaCovariateGroups(c(stored, supplied[setdiff(names(supplied), names(stored))]))
}

.tmaAgeAtDate <- function(birth, date) {
  birth <- .tmaDates(birth, "birth_date")
  date <- .tmaDates(date, "age reference date")
  if (length(birth) != length(date) || any(birth > date)) {
    stop("birth_date must cover every row and cannot follow its reference date.", call. = FALSE)
  }
  as.integer(format(date, "%Y")) - as.integer(format(birth, "%Y")) -
    as.integer(format(date, "%m%d") < format(birth, "%m%d"))
}

.tmaSimulationCovariates <- function(bundle, population, deferMissing = FALSE) {
  if ("birth_date" %in% names(population)) {
    if (!"index_date" %in% names(population)) {
      stop("Profiles with birth_date need index_date to advance calendar age.", call. = FALSE)
    }
    population$index_date <- .tmaDates(population$index_date, "index_date")
    population$birth_date <- .tmaDates(population$birth_date, "birth_date")
    population$age <- .tmaAgeAtDate(population$birth_date,
                                    population$index_date + population$elapsed_day)
  }
  if (is.null(bundle$extrapolation)) {
    return(.tmaSimulationGroups(population, bundle$groups, deferMissing))
  }
  phase <- .tmaBundlePhase(bundle, population)
  costGroups <- bundle$groups[intersect(names(bundle$groups),
                                       bundle$costModel$metadata$strata)]
  for (currentPhase in unique(phase)) {
    rows <- which(phase == currentPhase)
    selected <- if (currentPhase == "base") bundle else bundle$extrapolation$bundle
    groups <- c(selected$groups, costGroups[setdiff(names(costGroups), names(selected$groups))])
    retained <- union(names(groups), union(selected$metadata$strata,
                                           bundle$costModel$metadata$strata))
    inactive <- intersect(setdiff(.tmaBundleGroupNames(bundle), retained), names(population))
    for (name in inactive) {
      if (is.factor(population[[name]])) population[[name]] <- as.character(population[[name]])
      population[[name]][rows] <- NA_character_
    }
    grouped <- .tmaSimulationGroups(population[rows, , drop = FALSE], groups, deferMissing)
    for (name in names(groups)) {
      if (!name %in% names(population)) population[[name]] <- rep(NA_character_, nrow(population))
      if (is.factor(population[[name]])) population[[name]] <- as.character(population[[name]])
      population[[name]][rows] <- grouped[[name]]
    }
  }
  population
}

# A destination callback may supply a newly needed raw value at the phase
# boundary. Defer only missing inputs, never invalid types or out-of-range data.
.tmaSimulationGroups <- function(population, groups, deferMissing) {
  groups <- .tmaCovariateGroups(groups)
  for (name in names(groups)) {
    rule <- groups[[name]]
    if (!deferMissing) {
      population[[name]] <- .tmaGroupValues(population[[rule$column]], rule, name)
      next
    }
    population[[name]] <- rep(NA_character_, nrow(population))
    if (!rule$column %in% names(population)) next
    values <- population[[rule$column]]
    if (!is.numeric(values) || is.complex(values) || inherits(values, "integer64") ||
        !is.null(dim(values)) || any(is.nan(values)) ||
        any(!is.finite(values[!is.na(values)]))) {
      stop("Grouping column '", rule$column, "' must contain finite numeric values.", call. = FALSE)
    }
    available <- which(!is.na(values))
    if (length(available)) {
      population[[name]][available] <- .tmaGroupValues(values[available], rule, name)
    }
  }
  population
}
