#################
### Functions ###
#################

#' Truncate carbon price
#'
#' Computes the truncated carbon price for a given abatement option.
#' Truncation is defined as the difference between the price and the allowed bounds (U, D).
#'
#' @param id A character name of the abatement option (e.g., "NBR", "AFOLU").
#' @param pars A list of IAM parameters.
#'
#' @return A numeric vector of truncated prices.
#' @keywords internal
trunc_price_carbon <- function(id, pars) {
  pmin(pars$PRICE_CARBON, pars$U[[id]]) - pmin(pars$PRICE_CARBON, pars$D[[id]])
}



#' Check for required parameters
#'
#' Checks if a parameter list contains all required elements for running the model.
#'
#' @param parameters A list representing a single IAM parameter set.
#'
#' @return 0 if complete, otherwise a character string listing missing parameters.
#' @keywords internal
check_parameters <- function(parameters) {

  # Define the list of necessary parameter names
  required_parameters <- c(
    "C_PRICE", "PWR_PRICE", "LAG", "U", "D", "PWR", "COEF_COST", "ETA", "SIG",
    "BETA", "MAX_POT_CCS", "W_FOSS_RES_RATIO", "BASE", "ENV", "PRICE_CARBON",
    "CCS_POT_PARS", "MAX_PRICE_CARBON",
    "N", "CONSTR_F", "CONSTR_DACCS", "CONSTR_STORAGE"
  )

  # Find missing parameters
  missing_parameters <- setdiff(required_parameters, names(parameters))

  # Check if any parameters are missing
  if (length(missing_parameters) == 0) {
    return(0)
  } else {
    return(paste("Missing parameters:", paste(missing_parameters, collapse = ", ")))
  }
}

#' Calculate fossil CCS potential
#'
#' Applies piecewise-linear (PWL) parameters to emissions to compute fossil CCS potential.
#'
#' @param emissions A data frame with at least a `FOSS` column.
#' @param pwl_params A data frame with PWL parameters for fossil CCS.
#'
#' @return A numeric vector with CCS potentials.
#' @keywords internal
calculate_ccs_foss_pot <- function(emissions, pwl_params) {

  # Determine the PWL-segment for each emission value
  emissions <- emissions %>% mutate( segment_indices = as.integer(cut(FOSS,
                                                                      breaks = c(-Inf, pwl_params$S_CCS_POT_LOWER[-1], Inf),
                                                                      labels = seq_len(nrow(pwl_params)))))

  # Make sure, lower bound of fossil CCS is respected
  emissions <- emissions %>% mutate(segment_indices = ifelse(FOSS < pwl_params$S_CCS_POT_LOWER[1], NA, segment_indices) )

  # Join the emissions data with the PWL parameters
  emissions <- emissions %>%
    left_join(pwl_params, by = c("segment_indices" = "ccs_pot"))

  # Compute fossil CCS potential by applying linear functions
  emissions <- emissions %>% mutate(ccs_pot = FOSS * S_CCS_POT_SLOPE  + S_CCS_POT_INTERCEPT,
                                    ccs_pot = ifelse(is.na(ccs_pot), 0, ccs_pot))


  return(emissions %>% pull(ccs_pot))

}

#' Convert parameter vector to tibble
#'
#' Expands a named vector of parameters into a tibble with repeated rows.
#'
#' @param par A named vector or tibble to expand.
#' @param n_row Number of rows for the output tibble.
#'
#' @return A tibble with `n_row` rows.
#' @keywords internal
ptt <- function(par, n_row){

  if(nrow(par) == n_row) {
    return(par) # nothing to do...
  } else {
    return(tibble(!!!map(par, ~ rep(.x, n_row))))
  }


}


#' Implicit MAC function for primary energy
#'
#' Computes marginal abatement cost for primary energy supply based on model parameters.
#'
#' @param n Current time index.
#' @param id Energy type (e.g., "NBR", "BIO").
#' @param w Matrix of primary energy values.
#' @param n_lag Lag indices.
#' @param price_carbon_trunc Truncated carbon price matrix.
#' @param pars Parameter list.
#'
#' @return A numeric value.
#' @keywords internal
implicit_mac_function_w <- function(n, id, w, n_lag, price_carbon_trunc, pars){

  min(pars$BASE[[n, id]] +
        pars$LAG[[n_lag[n],id]] * (w[[n-1, id]] - pars$BASE[[n-1, id]]) +
        pars$C_PRICE[[id]] * (price_carbon_trunc[[n, id]] ^ pars$PWR_PRICE[[id]]),
      pars$ENV[[n, id]])

}


#' Implicit MAC function for final energy
#'
#' Computes marginal abatement cost for final energy demand. Note: Signs are different in function for F.
#'
#' @param n Current time index.
#' @param f Vector of final energy values.
#' @param n_lag Lag indices.
#' @param price_carbon_trunc Truncated carbon price matrix.
#' @param pars Parameter list.
#'
#' @return A numeric value.
#' @keywords internal
implicit_mac_function_f <- function(n, f, n_lag, price_carbon_trunc, pars){

  -min(-pars$BASE[[n, "F"]] +
         pars$LAG[[n_lag[n], "F"]] * (-f[n-1] + pars$BASE[[n-1, "F"]]) +
         pars$C_PRICE[[1, "F"]] * (price_carbon_trunc[[n, "F"]] ^ pars$PWR_PRICE[[1, "F"]]),
       -pars$ENV[[n, "F"]])

}


#' Implicit MAC function for emission reductions
#'
#' Computes abatement cost function for emission reductions (excluding AFOLU).
#'
#' @param n Current time index.
#' @param id Emission reduction category.
#' @param er Emission reduction matrix.
#' @param n_lag Lag indices.
#' @param price_carbon_trunc Truncated carbon price matrix.
#' @param pars Parameter list.
#'
#' @return A numeric value.
#' @keywords internal
implicit_mac_function_er <- function(n, id, er, n_lag, price_carbon_trunc, pars){

  min(pars$LAG[[n_lag[n],id]] * er[[n-1, id]] +
        pars$C_PRICE[[id]] * (price_carbon_trunc[[n, id]] ^ pars$PWR_PRICE[[id]]),
      pars$ENV[[n, id]])

}






#' Implicit MAC function for carbon capture
#'
#' Computes cost-constrained deployment of carbon capture options.
#'
#' @param n Current time index.
#' @param id CCS technology name.
#' @param ccs CCS matrix.
#' @param ccs_pot CCS potential matrix.
#' @param n_lag Lag indices.
#' @param price_carbon_trunc Truncated carbon price matrix.
#' @param pars Parameter list.
#'
#' @return A numeric value.
#' @keywords internal
implicit_mac_function_ccs <- function(n, id, ccs, ccs_pot, n_lag, price_carbon_trunc, pars){

  min(pars$BASE[[n, id]] +
        pars$LAG[[n_lag[n],id]] * (ccs[[n-1, id]] - pars$BASE[[n-1, id]]) +
        pars$C_PRICE[[id]] * (price_carbon_trunc[[n, id]] ^ pars$PWR_PRICE[[id]]),
      ccs_pot[[n, id]])

}

#' Implicit MAC function for AFOLU
#'
#' Computes cost-constrained emission reductions for the AFOLU sector. Note: Base is missing, because this is already included in emission reductions.
#'
#' @param n Current time index.
#' @param id Sector identifier ("AFOLU").
#' @param er Emission reduction matrix.
#' @param n_lag Lag indices.
#' @param price_carbon_trunc Truncated carbon price matrix.
#' @param pars Parameter list.
#'
#' @return A numeric value.
#' @keywords internal
implicit_mac_function_afolu <- function(n, id, er, n_lag, price_carbon_trunc, pars){

  min(pars$LAG[[n_lag[n],id]] * er[[n-1, id]] +
        pars$C_PRICE[[id]] * (price_carbon_trunc[[n, id]] ^ pars$PWR_PRICE[[id]]),
      pars$ENV[[n, id]])

}



#' Extend a data frame by repeating last known values
#'
#' This helper function extends a data frame by repeating the last non-NA values
#' in each column, up to a specified number of rows.
#'
#' @param df A data frame to extend.
#' @param nrow_target The target number of rows.
#'
#' @return A data frame with `nrow_target` rows.
#' @keywords internal
extend_df_last_value <- function(df, nrow_target) {
  current_nrow <- nrow(df)
  if (nrow_target <= current_nrow) return(df[1:nrow_target, ])

  warning("Parameter ENV or BASE extended using last known value!")
  last_known <- df %>%
    summarise(across(everything(), ~ tail(.[!is.na(.)], 1)))

  new_rows <- last_known[rep(1, nrow_target - current_nrow), ]
  extended_df <- bind_rows(df, new_rows)
  rownames(extended_df) <- NULL

  return(extended_df)
}
