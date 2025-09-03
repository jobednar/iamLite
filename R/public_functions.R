
#' Extract nested elements from IAM results or parameters list
#'
#' Extracts a specified element (nested or flat) from a list of results or parameters and returns a tidy tibble.
#'
#' @param iam_ls Results object generated using `iam_run()`, `iam_parameters()`, or `iam_parameters_all_daccs()`.
#' @param path A character vector specifying the path to the nested element (e.g., c("parameters", "G", "NBR")).
#'
#' @return A tibble in long format with `id` and `order` columns.
#' @examples
#' # Load default parameter sets incl. DACCS
#' parameters_ls <- iam_parameters_all_daccs()
#'
#' # Extract bioenergy baselines from default parameter sets
#' bioenergy_baselines <- iam_extract_element(parameters_ls, c("BASE", "CCS_BIO"))
#'
#' # Run the model and extract net emissions from the results object
#' results_ls <- iam_run(parameters_ls)
#' net_emissions <- iam_extract_element(results_ls, c("em", "em_net"))
#' @export
iam_extract_element <- function(iam_ls, path) {
  stopifnot(is.list(iam_ls), is.character(path))
  value_name <- tail(path, 1)

  extract_nested <- function(obj, keys) {
    for (key in keys) {
      if (is.null(obj)) return(NULL)
      obj <- obj[[key]]
    }
    obj
  }

  out <- lapply(seq_along(iam_ls), function(i) {
    val <- extract_nested(iam_ls[[i]], path)

    if (is.null(val)) return(NULL)

    if (is.data.frame(val) || is.matrix(val)) {
      val <- as_tibble(val)
      val$id <- i
      val$order <- seq_len(nrow(val))
      val %>% relocate(id, order)
    } else if (is.vector(val)) {
      tibble(id = i, order = seq_along(val), value = val) %>%
        rename(!!value_name := value)
    } else {
      tibble(id = i, order = 1, value = list(val)) %>%
        rename(!!value_name := value)
    }
  })

  bind_rows(out)
}



#' Set a scalar parameter in all parameter sets
#'
#' Updates a scalar parameter (e.g., `BUDGET`, `N`) in all parameter sets.
#'
#' @param parameter_list A list of IAM parameter sets (see \code{\link{parameters_ls}}).
#' @param parameter_name A string naming the scalar parameter to modify.
#' @param value The value to assign (e.g., TRUE, FALSE, numeric).
#'
#' @return A list of updated parameter sets.
#' @examples
#' # Set planning horizon to 2300 (starting from 2020 with 10 year time steps)
#' parameters_ls <- iam_parameters()
#' parameters_ls <- iam_set_scalar_par(parameters_ls, "N", 29)
#' @export
iam_set_scalar_par <- function(parameter_list, parameter_name, value) {
  stopifnot(is.character(parameter_name), length(parameter_name) == 1)

  updated_list <- lapply(parameter_list, function(par) {
    par[[parameter_name]] <- value
    par
  })

  return(updated_list)
}

#' Set carbon price path for all parameter sets
#'
#' Updates the `PRICE_CARBON` field in each parameter set with a custom numeric vector.
#'
#' @param parameter_list A list of IAM parameter sets (see \code{\link{parameters_ls}}).
#' @param price_path A numeric vector of carbon prices. Its length must match the `N` value in each parameter set.
#'
#' @return A list of parameter sets with updated carbon price paths.
#' @examples
#' # Define a carbon price path until 2100 (10 year time steps from 2020)
#' carbon_price <- 100*(1.05)^c(1:9)
#'
#' # Load default parameter sets
#' parameters_ls <- iam_parameters()
#'
#' # Add the price path to parameter sets (default price = 0)
#' parameters_ls <- iam_set_carbon_price(parameters_ls, carbon_price)
#'
#' # Run the model
#' results_ls <- iam_run(parameters_ls)
#' @export
iam_set_carbon_price <- function(parameter_list, price_path) {
  stopifnot(is.numeric(price_path))

  updated_list <- lapply(parameter_list, function(par) {
    if (length(price_path) != par$N) {
      stop("Length of `price_path` (", length(price_path),
           ") must match parameter set N (", par$N, ").")
    }

    par$PRICE_CARBON <- price_path
    par
  })

  return(updated_list)
}
