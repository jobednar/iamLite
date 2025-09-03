#' Get default parameter sets
#'
#' Returns a list of pre-defined parameter sets for model runs (one parameter set for each complex IAM).
#' @return A list of parameter sets
#' @examples
#' parameters_ls <- iam_parameters()
#' @export
iam_parameters  <- function() {
  data("parameters_ls", package = "iamLite", envir = environment())
  parameters_ls
}




#' Get default parameter sets and include DACCS variants
#'
#' Returns all default parameter sets combined with all DACCS-specific parameter sets.
#' @return A list with parameter set including DACCS
#' @examples
#' parameters_ls <- iam_parameters_all_daccs()
#' @export
iam_parameters_all_daccs  <- function() {

  parameter_list <- iam_parameters()

  # Filter DACCS-enabled sets
  daccs_sets <- Filter(function(p) !is.null(p$COEF_F_DACCS) && p$COEF_F_DACCS > 0, parameter_list)

  # If no DACCS sets found, just return original
  if (length(daccs_sets) == 0) return(parameter_list)

  # Define DACCS parameter names to copy
  fields_to_copy <- c("C_PRICE", "PWR_PRICE", "LAG", "U", "D", "PWR",
                      "COEF_COST", "BASE", "ENV", "COEF_F_DACCS")

  # Expand the original list
  expanded <- list()

  for (i in seq_along(parameter_list)) {
    original <- parameter_list[[i]]

    for (daccs in daccs_sets) {
      # Deep copy of original
      modified <- original

      # Copy all DACCS fields
      for (field in fields_to_copy) {
        if (field == "COEF_F_DACCS") {
          modified[[field]] <- daccs[[field]]
        } else {
          modified[[field]][["CCS_DAC"]] <- daccs[[field]][["CCS_DAC"]]
        }
      }

      # Append new variant
      expanded[[length(expanded) + 1]] <- modified
    }
  }

  return(expanded)
}




