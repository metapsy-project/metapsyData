#' Meta-Analytic Depression Psychotherapy Database Dataset
#'
#' Effect sizes of trials that compared psychotherapy for depression with a control
#' group, published between 1977 and 2018. This is a fixed dataset that is included in the
#' package and is not updated. Use [getData()] to download the current databases.
#'
#' @format A `data.frame` with 411 rows and 20 variables, including:
#' - `study`, `year`: Study name and year of publication.
#' - `g`, `SE`: Effect size (Hedges' *g*) and its standard error.
#' - `n_intervention`, `n_control`, `n`: Sample size in the intervention group, the
#' control group, and in total.
#' - `type`, `format`, `n_sessions`: Type, format and number of sessions of the
#' intervention.
#' - `control_type`: Type of the control group.
#' - `age_category`, `target_group`, `comorbid_disorder`, `mean_age`, `percent_women`,
#' `recruitment`, `diagnosis`, `country`: Characteristics of the participants and the trial.
#' - `quality_criteria`: Quality rating of the trial (0 to 4).
#'
#' @source Meta-Analytic Depression Psychotherapy Database, maintained by the Vrije Universiteit Amsterdam.
#'
#' @usage data(depression)
#'
#' @author Pim Cuijpers
#'
"depression"
