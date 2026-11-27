#!/usr/bin/env Rscript

required_packages <- c("survey", "jsonlite")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  stop(
    "Missing R package(s): ", paste(missing_packages, collapse = ", "),
    ". Install them with install.packages()."
  )
}

script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(script_arg)) {
  stop("Run this file with Rscript so its location can be resolved.")
}
script_dir <- dirname(normalizePath(sub("^--file=", "", script_arg[[1]])))
project_dir <- normalizePath(file.path(script_dir, "..", ".."), mustWork = TRUE)
data_path <- file.path(project_dir, "01_data", "df_tpb.rds")
output_dir <- file.path(project_dir, "docs", "data")

if (!file.exists(data_path)) {
  stop("Project data not found at ", data_path, ". Keep this script in docs/analysis.")
}

data <- readRDS(data_path)

ordinal_outcomes <- c(
  ce1_reduce = "reduce",
  ce2_2hand = "secondhand",
  ce3_repair = "repair",
  ce4_share = "share",
  ce5_donate = "donate",
  ce6_recycle = "recycle"
)

main_predictors <- c(
  "male", "age", "urban", "edu2", "job", "know2", "kids_13",
  "sec_home_owner", "sec_social_net", "sec_income"
)

barrier_predictors <- list(
  secondhand = c(
    "male", "age", "urban", "norm4_lifestyle",
    "pbc_sustainability", "pbc_durability",
    "barrier_2hand_effort", "barrier_2hand_available",
    "barrier_2hand_secure", "barrier_2hand_trust",
    "motiv_2hand_cheap", "motiv_2hand_easy",
    "motiv_2hand_enviro", "motiv_2hand_social"
  ),
  repair = c(
    "male", "age", "urban", "norm4_lifestyle",
    "pbc_sustainability", "pbc_durability",
    "barrier_repair_effort", "barrier_repair_available",
    "barrier_repair_peer", "barrier_repair_trust",
    "motiv_repair_convinient", "motiv_repair_easy",
    "motiv_repair_enviro", "motiv_repair_social"
  ),
  recycle = c(
    "male", "age", "urban", "norm4_lifestyle",
    "pbc_sustainability", "pbc_durability",
    "barrier_recycle_effort", "barrier_recycle_time",
    "barrier_recycle_available", "barrier_recycle_trust",
    "motiv_recycle_cheap", "motiv_recycle_easy",
    "motiv_recycle_enviro", "motiv_recycle_social"
  )
)

derived_predictors <- c("edu2", "know2")
required_columns <- unique(c(
  names(ordinal_outcomes), setdiff(main_predictors, derived_predictors),
  "edu", "know", "weights"
))
missing_columns <- setdiff(required_columns, names(data))
if (length(missing_columns)) {
  stop("Required project data column(s) missing: ", paste(missing_columns, collapse = ", "))
}

available_barrier_predictors <- lapply(
  barrier_predictors,
  function(predictors) intersect(predictors, names(data))
)
for (behaviour in names(available_barrier_predictors)) {
  if (!length(available_barrier_predictors[[behaviour]])) {
    stop("No barrier/enabler predictors are available for ", behaviour, ".")
  }
}

if (anyNA(data$weights) || any(!is.finite(data$weights)) || any(data$weights <= 0)) {
  stop("Survey weights must be complete, finite, and greater than zero.")
}

as_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

outcome_code <- function(x) {
  if (is.factor(x)) {
    return(match(as.character(x), c("Never", "Rarely", "Sometimes", "Often")) - 1L)
  }
  as_numeric(x)
}

data$male <- factor(as_numeric(data$male), levels = c(0, 1),
                    labels = c("Female", "Male"))
data$age <- factor(as_numeric(data$age), levels = c(30, 50, 70),
                   labels = c("18–39", "40–59", "60–80"))
data$urban <- factor(as_numeric(data$urban), levels = c(0, 1),
                     labels = c("Rural", "Urban"))
data$edu2 <- factor(
  ifelse(as_numeric(data$edu) %in% c(3, 4), 1, 0),
  levels = c(0, 1), labels = c("Lower", "High+")
)
data$job <- factor(as_numeric(data$job), levels = c(0, 0.5, 1),
                   labels = c("Unemployed", "Part-time", "Full-time"))
data$know2 <- factor(
  ifelse(as_numeric(data$know) %in% c(2, 3), 1, 0),
  levels = c(0, 1), labels = c("Lower", "Higher")
)
data$kids_13 <- factor(as.character(data$kids_13), levels = c("No", "Yes"))
data$sec_home_owner <- factor(as_numeric(data$sec_home_owner), levels = c(0, 1),
                              labels = c("No", "Yes"))
data$sec_social_net <- factor(as_numeric(data$sec_social_net), levels = c(0, 1),
                              labels = c("No", "Yes"))
data$sec_income <- factor(as_numeric(data$sec_income), levels = c(0, 0.5, 1),
                          labels = c("Insufficient", "Sometimes", "Sufficient"))

for (outcome in names(ordinal_outcomes)) {
  observed <- sort(unique(as_numeric(data[[outcome]])))
  if (!setequal(observed, 0:3)) {
    stop(outcome, " must use all four ordered codes 0, 1, 2, 3.")
  }
}

data$ce1_reduce <- ordered(as_numeric(data$ce1_reduce), levels = 0:3,
                           labels = c("Never", "Rarely", "Sometimes", "Often"))
data$ce2_2hand <- ordered(as_numeric(data$ce2_2hand), levels = 0:3,
                          labels = c("Never", "Rarely", "Sometimes", "Often"))
data$ce3_repair <- ordered(as_numeric(data$ce3_repair), levels = 0:3,
                           labels = c("Never", "Rarely", "Sometimes", "Often"))
data$ce4_share <- ordered(as_numeric(data$ce4_share), levels = 0:3,
                          labels = c("Never", "Rarely", "Sometimes", "Often"))
data$ce5_donate <- ordered(as_numeric(data$ce5_donate), levels = 0:3,
                           labels = c("Never", "Rarely", "Sometimes", "Often"))
data$ce6_recycle <- ordered(as_numeric(data$ce6_recycle), levels = 0:3,
                            labels = c("Never", "Rarely", "Sometimes", "Often"))

binary_outcomes <- c(
  secondhand = "ce2_2hand",
  repair = "ce3_repair",
  recycle = "ce6_recycle"
)
for (behaviour in names(binary_outcomes)) {
  data[[paste0("binary_", behaviour)]] <-
    as.integer(outcome_code(data[[binary_outcomes[[behaviour]]]]) >= 2)
}

design <- survey::svydesign(ids = ~1, weights = ~weights, data = data)

term_labels <- c(
  "maleMale" = "Men vs women",
  "age40–59" = "Age 40–59 vs 18–39",
  "age60–80" = "Age 60–80 vs 18–39",
  "urbanUrban" = "Urban vs rural",
  "edu2High+" = "Higher vs lower education",
  "jobPart-time" = "Part-time vs unemployed",
  "jobFull-time" = "Full-time vs unemployed",
  "know2Higher" = "Higher vs lower CE knowledge",
  "kids_13Yes" = "Children under 13 vs none",
  "sec_home_ownerYes" = "Home owner vs not",
  "sec_social_netYes" = "Social network vs not",
  "sec_incomeSometimes" = "Sometimes sufficient income",
  "sec_incomeSufficient" = "Sufficient vs insufficient income",
  "norm4_lifestyle" = "Lifestyle norms",
  "barrier_2hand_effort" = "Search effort / time",
  "barrier_2hand_available" = "Product availability",
  "barrier_2hand_secure" = "Security / fraud concern",
  "barrier_2hand_trust" = "Trust in product quality",
  "motiv_2hand_cheap" = "Value / cost savings",
  "motiv_2hand_easy" = "Ease / convenience",
  "motiv_2hand_enviro" = "Environmental motivation",
  "motiv_2hand_social" = "Social motivation",
  "barrier_repair_effort" = "Effort / complexity",
  "barrier_repair_available" = "Repair service availability",
  "barrier_repair_peer" = "Social pressure against repair",
  "barrier_repair_trust" = "Trust in repair quality",
  "motiv_repair_convinient" = "Repair convenience",
  "motiv_repair_easy" = "Repair ease",
  "motiv_repair_enviro" = "Environmental motivation",
  "motiv_repair_social" = "Social motivation",
  "barrier_recycle_effort" = "Effort / inconvenience",
  "barrier_recycle_time" = "Time constraints",
  "barrier_recycle_available" = "Recycling availability",
  "barrier_recycle_trust" = "Trust",
  "motiv_recycle_cheap" = "Cost motivation",
  "motiv_recycle_easy" = "Ease / convenience",
  "motiv_recycle_enviro" = "Environmental motivation",
  "motiv_recycle_social" = "Social motivation"
)

pretty_term <- function(term) {
  if (term %in% names(term_labels)) unname(term_labels[[term]]) else term
}

tidy_odds_ratios <- function(model, outcome, specification) {
  estimates <- stats::coef(model)
  estimates <- estimates[!grepl("\\|", names(estimates))]
  covariance <- stats::vcov(model)
  standard_errors <- sqrt(diag(covariance)[names(estimates)])
  z_values <- estimates / standard_errors
  critical_value <- stats::qnorm(0.975)
  data.frame(
    outcome = outcome,
    predictor = vapply(names(estimates), pretty_term, character(1)),
    odds_ratio = exp(unname(estimates)),
    ci_low = exp(unname(estimates) - critical_value * unname(standard_errors)),
    ci_high = exp(unname(estimates) + critical_value * unname(standard_errors)),
    p_value = 2 * stats::pnorm(abs(unname(z_values)), lower.tail = FALSE),
    model = specification,
    n = NROW(model$fitted.values),
    stringsAsFactors = FALSE
  )
}

main_rows <- lapply(names(ordinal_outcomes), function(outcome) {
  model <- tryCatch(
    survey::svyolr(
      stats::reformulate(main_predictors, response = outcome),
      design = design
    ),
    error = function(error) {
      stop("Ordinal model failed for ", outcome, ": ", conditionMessage(error))
    }
  )
  tidy_odds_ratios(
    model,
    unname(ordinal_outcomes[[outcome]]),
    "Survey-weighted ordinal logit; socio-economic predictors"
  )
})
main_results <- do.call(rbind, main_rows)

barrier_rows <- lapply(names(barrier_predictors), function(behaviour) {
  binary_outcome <- paste0("binary_", behaviour)
  predictors <- available_barrier_predictors[[behaviour]]
  model <- tryCatch(
    survey::svyglm(
      stats::reformulate(predictors, response = binary_outcome),
      design = design,
      family = stats::quasibinomial()
    ),
    error = function(error) {
      factor_levels <- vapply(predictors, function(predictor) {
        variable <- design$variables[[predictor]]
        if (is.factor(variable)) {
          paste(predictor, nlevels(droplevels(variable)), sep = "=")
        } else {
          NA_character_
        }
      }, character(1))
      stop(
        "Binary model failed for ", behaviour, ": ", conditionMessage(error),
        "; factor levels: ", paste(stats::na.omit(factor_levels), collapse = ", ")
      )
    }
  )
  tidy_odds_ratios(
    model,
    behaviour,
    "Survey-weighted binary logit; behaviour-specific barriers and enablers"
  )
})
barrier_results <- do.call(rbind, barrier_rows)
barrier_results <- barrier_results[barrier_results$predictor != "(Intercept)", , drop = FALSE]
rownames(main_results) <- NULL
rownames(barrier_results) <- NULL

frequency_rows <- lapply(names(ordinal_outcomes), function(outcome) {
  response <- outcome_code(data[[outcome]])
  valid <- !is.na(response)
  weights <- data$weights[valid]
  denominator <- sum(weights)
  percentages <- vapply(0:3, function(level) {
    sum(weights[response[valid] == level]) / denominator * 100
  }, numeric(1))
  data.frame(
    outcome = unname(ordinal_outcomes[[outcome]]),
    response = c("Never", "Rarely", "Sometimes", "Often"),
    weighted_percent = percentages,
    n = sum(valid),
    weighted_population = denominator,
    stringsAsFactors = FALSE
  )
})
frequency_results <- do.call(rbind, frequency_rows)

results <- list(
  metadata = list(
    sample_n = nrow(data),
    weighted_population = round(sum(data$weights)),
    primary_specification = paste(main_predictors, collapse = " + "),
    barrier_specifications = lapply(
      available_barrier_predictors, paste, collapse = " + "
    ),
    binary_threshold = "Never/Rarely = 0; Sometimes/Often = 1",
    ci_method = "95% normal-based Wald intervals from survey design-based covariance",
    ce6_project_label = "recycling",
    ce6_publication_label = "upcycling",
    raw_respondent_data_published = FALSE
  ),
  frequencies = frequency_results,
  main = main_results,
  barriers = barrier_results
)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
json <- jsonlite::toJSON(
  results,
  dataframe = "rows",
  auto_unbox = TRUE,
  na = "null",
  digits = 7,
  pretty = TRUE
)
writeLines(as.character(json), file.path(output_dir, "results.json"), useBytes = TRUE)
writeLines(
  paste0("window.CE_COMPANION_DATA = ", as.character(json), ";"),
  file.path(output_dir, "results.js"),
  useBytes = TRUE
)

message(
  "Wrote aggregate companion results for ", nrow(data), " respondents to ",
  normalizePath(output_dir)
)
