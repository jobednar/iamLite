#' Default IAM parameter sets
#'
#' @title Default IAM parameter sets
#' @description
#' A named list of parameter sets. Each element reflects one distinct parameter set which corresponds to one IAM used for calibration.
#' Each list element is itself a named list with the components below (same structure across elements).
#'
#' @format A named list. For each element:
#' \describe{
#'   \item{MODEL}{Character scalar defining the IAM from which parameter set was obtained (e.g., `"WITCH 5.0"`).}
#'   \item{C_PRICE}{tibble/data.frame. Coefficient of marginal abatement cost function for: AFOLU, BIO, CCS_BIO, CCS_DAC,
#'     CCS_FOSS, CCS_IND, F, IND, NBR, NUC.}
#'   \item{PWR_PRICE}{tibble/data.frame. Power of marginal abatement cost function; same columns as \code{C_PRICE}.}
#'   \item{LAG}{tibble/data.frame. Lag parameter of marginal abatement cost function; same columns as \code{C_PRICE}.}
#'   \item{U}{tibble/data.frame. Price cap of marginal abatement cost function; same columns as \code{C_PRICE}.}
#'   \item{D}{tibble/data.frame. Price floor of marginal abatement cost function; same columns as \code{C_PRICE}.}
#'   \item{PWR}{numeric matrix/data.frame. Power of total abatement cost function;
#'     AFOLU, BIO, CCS_BIO, CCS_DAC, CCS_FOSS, CCS_IND, F, IND, NBR, NUC.}
#'   \item{COEF_COST}{tibble/data.frame. Coefficient of total abatement cost function;
#'     NBR, NUC, BIO, F, AFOLU, IND, CCS_FOSS, CCS_BIO, CCS_IND, CCS_DAC.}
#'   \item{ETA}{tibble/data.frame. Conversion efficiency from primary to final energy for types FOSS, BIO, NBR, NUC.}
#'   \item{SIG}{tibble/data.frame. Fossil fuel substitution efficiency for types NBR, NUC, BIO.}
#'   \item{BETA}{Numeric scalar. Carbon intensity of fossil fuels}
#'   \item{MAX_POT_CCS}{tibble/data.frame. Parameter to define CCS potentials for BIO, IND.}
#'   \item{W_FOSS_RES_RATIO}{Numeric scalar. Parameter to define minium residual fossil fuels.}
#'   \item{BASE}{tibble/data.frame. Baseline scenarios for NBR, NUC, BIO, AFOLU, IND,
#'     CCS_FOSS, CCS_BIO, CCS_IND, CCS_DAC, F, FOSS, TRAD.}
#'   \item{ENV}{tibble/data.frame. Upper bounds of output variables NBR, NUC, BIO, AFOLU, IND,
#'     CCS_FOSS, CCS_BIO, CCS_IND, CCS_DAC, F.}
#'   \item{CCS_POT_PARS}{data.frame. Parameters to compute fossil CCS potential: ccs_pot, S_CCS_POT_SLOPE,
#'     S_CCS_POT_INTERCEPT, S_CCS_POT_LOWER, S_CCS_POT_UPPER.}
#'   \item{MAX_PRICE_CARBON}{Numeric vector (length \code{N}). Maximum carbon price path set internally for stability.}
#'   \item{PRICE_CARBON}{Numeric vector (length \code{N}). Carbon price path to compute abatement.}
#'   \item{N}{Integer scalar; number of time steps/periods.}
#'   \item{COEF_F_DACCS}{Numeric scalar. Energy intensity of DACCS.}
#'   \item{ERFX}{tibble/data.frame:
#'     Intercept, Beta_W_foss, Beta_W_foss_p, Exponent.}
#' }
#'
#' @usage data(parameters_ls)
#' @keywords datasets
"parameters_ls"