#' Meta-Analytic Suicide Prevention Database Dataset
#'
#' Effects of trials on psychological interventions for suicidal ideation and suicide
#' attempts, published between 1985 and 2021. This is a fixed dataset that is included in
#' the package and is not updated. Use [getData()] to download the current databases.
#'
#' @format A `data.frame` with 113 rows and 21 variables, including:
#' - `Study`, `Year`: Study name and year of publication.
#' - `Intervention`, `Comparison`: Type of the intervention and of the control group.
#' - `Hedges' g ideation`, `Standard Error Ideation`: Effect on suicidal ideation and its
#' standard error.
#' - `RR_attempts`, `SE_attempts`: Effect on suicide attempts and its standard error.
#' - `Total number of participants`, `N_sessions`: Sample size and number of sessions.
#' - `Age_group`, `Target Group`, `Recruitment`, `Disorder`, `Country`: Characteristics
#' of the participants and the trial.
#' - Variables starting with `RoB`: Risk of bias ratings.
#'
#' @source Meta-Analytic Suicide Prevention Database, maintained by the Vrije Universiteit Amsterdam and 113 Zelfmoordpreventie.
#' @usage data(suicide)
#'
#' @author Wouter van Ballegooijen, Josine Rawee
#'
"suicide"
