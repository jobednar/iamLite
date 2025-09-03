#' Run the iamLite reduced complexity integrated assessment model for all parameter sets
#'
#' This function runs the model for a list of parameter sets.
#'
#' By default, it uses the output from `iam_parameters()` unless a custom list is supplied.
#'
#' @param parameter_list A list of parameter sets (see \code{\link{parameters_ls}}).  Defaults to
#'   the internally provided `iam_parameters()`.
#'
#' @return A list of model output objects, one for each parameter set.
#' Each object typically contains modeled variables such as energy use, emissions,
#' CCS deployment, and more.
#'
#' The abatement types for which cost functions are defined are:
#' \itemize{
#'   \item Primary energy from non-biomass renewables (\code{NBR})
#'   \item Nuclear primary energy (\code{NUC})
#'   \item Primary energy from biomass (\code{BIO})
#'   \item Final energy demand reductions (\code{F})
#'   \item Emission reductions in the AFOLU sector (\code{AFOLU})
#'   \item Industrial process emission reductions (\code{IND})
#'   \item Fossil CCS (\code{CCS_FOSS})
#'   \item Bioenergy with CCS (\code{CCS_BIO})
#'   \item CCS for industrial process emissions (\code{CCS_IND})
#'   \item Direct air carbon capture and storage (\code{CCS_DAC})
#' }
#'
#' The main output objects in each result are:
#' \describe{
#'   \item{\code{w}}{All primary energy paths (for \code{NBR}, \code{NUC}, \code{BIO})}
#'   \item{\code{f}}{Final energy demand path (\code{F})}
#'   \item{\code{er}}{Emission reductions or removals paths vs. baseline (for all abatement types)}
#'   \item{\code{ccs}}{Carbon capture and storage paths by type (\code{CCS_FOSS}, \code{CCS_BIO}, etc.)}
#'   \item{\code{em}}{Gross emissions/removals paths by type; AFOLU is net emissions. Moreover, \code{em_net} is total net emissions, \code{em_gross} is total gross emissions, \code{cdr} is total gross removals, and \code{storage} is total CO2 stored from various CCS types.}
#' }
#'
#'
#' @examples
#' # Load default parameter sets
#' parameters_ls <- iam_parameters_all_daccs()
#'
#' # Define a carbon price path until 2100 (10 year time steps from 2020)
#' carbon_price <- 100*(1.05)^c(1:9)
#'
#' # Add the price path to parameter sets (default price = 0)
#' parameters_ls <- iam_set_carbon_price(parameters_ls, carbon_price)
#'
#' # Run the model with default parameter sets
#' results_ls <- iam_run(parameters_ls)
#'
#' @references
#' A Reduced-Complexity Model of Process-Based IAMs (Bednar, J. and Baklanov, A., 2025).
#' IIASA Working Paper. Available at \url{https://pure.iiasa.ac.at/id/eprint/20834/}
#'
#' @export
iam_run <- function(parameter_list = iam_parameters()) {
  lapply(parameter_list, iam_run_core)
}


#' Run the Core IAM Model
#'
#' This is the main function that runs the core model using a parameter set.
#' @param parameters A list of model parameters.
#' @return A list with model results
#' @keywords internal
iam_run_core <- function(parameters){


  # Check if all parameters are available
  par_check <- check_parameters(parameters)
  if(par_check != 0) stop(par_check)


  ### Initialize the model by retrieving and formatting parameters
  N <- parameters$N
  CONSTR_F <- parameters$CONSTR_F
  CONSTR_DACCS <- parameters$CONSTR_DACCS
  CONSTR_STORAGE <- parameters$CONSTR_STORAGE
  C_PRICE <- parameters$C_PRICE
  PWR_PRICE <- parameters$PWR_PRICE
  LAG <- parameters$LAG
  U <- parameters$U
  D <- parameters$D
  PWR <- parameters$PWR
  COEF_COST <- parameters$COEF_COST
  ETA <- parameters$ETA
  SIG <- parameters$SIG
  BETA <- parameters$BETA
  MAX_POT_CCS <- parameters$MAX_POT_CCS
  W_FOSS_RES_RATIO <- parameters$W_FOSS_RES_RATIO
  BASE <- parameters$BASE
  ENV <- parameters$ENV
  PRICE_CARBON <- parameters$PRICE_CARBON
  CCS_POT_PARS <- parameters$CCS_POT_PARS
  MAX_PRICE_CARBON <- parameters$MAX_PRICE_CARBON

  # Ensure that ENV and BASE have length N
  parameters$ENV <- extend_df_last_value(parameters$ENV, N)
  parameters$BASE <- extend_df_last_value(parameters$BASE, N)
  BASE <- parameters$BASE
  ENV <- parameters$ENV

  # Check if carbon price time series has the right length
  if(length(PRICE_CARBON) < N) stop(paste0("Parameter PRICE_CARBON has length ", length(PRICE_CARBON), ", required length: ", N))

  # Generically extend MAX_PRICE_CARBON
  if(length(MAX_PRICE_CARBON) < N) {
    mpc <- max(MAX_PRICE_CARBON)
    MAX_PRICE_CARBON <- c(MAX_PRICE_CARBON, rep(mpc, N-length(MAX_PRICE_CARBON)))
  }



  # Define U envelope (U cannot exceed max carbon price, unless it would fall below D)
  U <- U[rep(1, N), ] %>%
    mutate(across(everything(), ~ pmax(pmin(., MAX_PRICE_CARBON[row_number()]), D[rep(1, N), ][[cur_column()]])))
  parameters$U <- U


  # Define growth parameter
  G <- ptt(C_PRICE[pe],N)*(U[pe]-ptt(D[pe],N))^ptt(PWR_PRICE[pe],N)
  parameters$G <- G

  # truncate carbon price path (this is equivalent to MAC floor and cap, see documentation)
  price_carbon_trunc <- as_tibble(sapply(all_sets, function(set_id) {
    trunc_price_carbon(set_id, parameters)
  }))

  # Set carbon price for reduction of final energy to zero if CONSTR_F == TRUE
  # Hence, F will follow baseline path
  if(CONSTR_F) price_carbon_trunc$F <- 0

  # Make lag a vector so it can be dynamically adjusted
  LAG <- LAG[rep(1, N), ]
  LAG[1:2, ] <- 0 # lag not relevant in first two periods (no abatement in first period, and second period abatement relies on lagged first period abatement, which is zero)
  parameters$LAG <- LAG


  ### Compute final and primary energy, as well as other emission reductions (IND, AFOLU)
  ### based on truncated carbon price and implicit cost function

  # Set initial values to baseline values
  # final energy
  f <- BASE[["F"]]

  # compute fossil primary energy pathway for baseline (values are updated later)
  w <- BASE[, c(pe, "TRAD")]
  w <- w %>%  mutate(FOSS = 1/ETA[["FOSS"]] *
                       ( f - BASE[["TRAD"]] - ETA[["NBR"]] * w[["NBR"]]  - ETA[["BIO"]] * w[["BIO"]]  - ETA[["NUC"]] * w[["NUC"]]))

  # compute emission reductions (initial values set to zero)
  er <- BASE[, oth] - BASE[, oth]

  # compute indices of U / LAG if it has length larger than one
  n_u <- if (nrow(U) > 1) 1:nrow(BASE) else rep(1, nrow(BASE))
  n_lag <-  if (nrow(LAG) > 1) 1:nrow(BASE) else rep(1, nrow(BASE))


  # Compute energy and other emission reductions based on implicit cost functions
  for (n in 2:N) {

    # primary energy
    for (id in pe) w[[n, id]] <- implicit_mac_function_w(n, id, w, n_lag, price_carbon_trunc, parameters)

    # final energy
    f[n] <- implicit_mac_function_f(n, f, n_lag, price_carbon_trunc, parameters)


    # Parameters for fossil fuel phase-out path
    if(n == 10) {
      # Parameters
      n_start <- n-1             # Starting index, corresponding to Year 2100
      year_start <- 2100          # Start year corresponding to n=9
      decade_step <- 10           # Each step represents a decade
      ff_phase_out_year <- 2200   # The year by which fossil fuel should be phased out

      # Calculate the final time step index for phase-out year
      n_phase_out <- n_start + (ff_phase_out_year - year_start) / decade_step

      # Current value of FOSS at n=9 (Year 2100)
      fossil_initial <- w[[n_start, "FOSS"]]

      # Calculate the decrement per time step (decade) to linearly decrease to zero by ff_phase_out_year
      decrement_per_step <- fossil_initial / (n_phase_out - n_start)

    }


    if (n <= 9) {
      # Fossil primary energy is computed from final energy and other types of primary energy
      w[[n, "FOSS"]] <-  1/ETA[["FOSS"]] *
        ( f[n] - BASE[[n, "TRAD"]] - ETA[["NBR"]] * w[[n, "NBR"]]  - ETA[["BIO"]] * w[[n, "BIO"]]  - ETA[["NUC"]] * w[[n, "NUC"]])

    } else {     # Compute fossil fuel phase-out path
      # Linearly reduce FOSS based on the calculated decrement
      w[[n, "FOSS"]] <- max( fossil_initial - decrement_per_step * (n - n_start), 0 )


      # Only NBR path determined by fossil fuel phase-out path
      w[[n, "NBR"]] <-  1/ETA[["NBR"]] *
        ( f[n] - BASE[[n, "TRAD"]] - ETA[["FOSS"]] * w[[n, "FOSS"]]  - ETA[["BIO"]] * w[[n, "BIO"]]  - ETA[["NUC"]] * w[[n, "NUC"]])

    }


    # If fossil primary energy is below lower bound, reduce carbon price until it is above bound
    # Note, due to inertia, this might not be possible. Then another price path is required.
    if(n <= 9){
      if(w[[n, "FOSS"]] < W_FOSS_RES_RATIO*BASE[[n,"FOSS"]]){
        # print(paste("Adjusting price in", seq(2020,2500,10)[n]))

        # initialize binary search
        p_upper <- max(U[n_u[n], c(pe,"F")]) # highest possible price
        p_lower <- 0 # lowest possible price
        p_mid <- 0.5*(p_upper + p_lower) # mid point

        while(p_upper - p_lower > 0.1){

          # check which abatement options to recompute (only where price cap
          # is larger then p_mid, the others are unaffected by definition)
          sets_to_recompute <- c(pe,"F")[U[n_u[n], c(pe,"F")] >= p_mid]
          price_carbon_trunc[sets_to_recompute][n,] <- p_mid

          # Recompute with updated prices
          for (id in sets_to_recompute) {
            if(id %in% pe) {
              # primary energy
              w[[n, id]] <- implicit_mac_function_w(n, id, w, n_lag, price_carbon_trunc, parameters)
            } else {
              # final energy
              f[n] <- implicit_mac_function_f(n, f, n_lag, price_carbon_trunc, parameters)
            }
          }

          # Recompute fossil primary energy from final energy and other types of primary energy
          w[[n, "FOSS"]] <-  1/ETA[["FOSS"]] *
            ( f[n] - BASE[[n, "TRAD"]] - ETA[["NBR"]] * w[[n, "NBR"]]  - ETA[["BIO"]] * w[[n, "BIO"]]  - ETA[["NUC"]] * w[[n, "NUC"]])

          # Update price bounds and mid-point
          if(w$FOSS[n] < W_FOSS_RES_RATIO*BASE[[n,"FOSS"]]) {
            p_upper <- p_mid
          } else {
            p_lower <- p_mid
          }
          p_mid <- 0.5*(p_upper + p_lower)
        }
      }
    }

    # If residual fossil fuels are still below limit, this is due to inertia. A different carbon price path is
    # necessary. Here set w_foss to minimum amount and drop warning message.
    # Note: use a tolerance, e.g. 0.9, because convergence is not exact
    if(n <= 9){
      if(w[[n, "FOSS"]] < 0.9*W_FOSS_RES_RATIO*BASE[[n,"FOSS"]]){
        stop("Energy overproduction due to inertia in the system. Choose different price path for consistency!")
      }
    }


    # AFOLU and industry emission reductions
    for (id in oth) er[[n, id]] <- implicit_mac_function_er(n, id, er, n_lag, price_carbon_trunc, parameters)

  }


  ### Compute CCS considering potentials (e.g., fossil emissions for fossil CCS)

  # Compute gross emissions (excl CCS) from fossil primary energy as basis for fossil CCS potential
  em <- BETA * w["FOSS"]

  # compute industry emissions based on baseline and emission reduction for industry CCS potential
  em <- em %>% mutate(BASE["IND"]-er["IND"])

  # Apply the PWL function to fossil emissions for fossil CCS potential,
  # and compute potentials for BECCS and industry CCS; for DACCS no potential is defined
  if(CONSTR_DACCS) ENV$CCS_DAC <- pmin(BASE$F * 0.05 / parameters$COEF_F_DACCS, ENV$CCS_DAC)

  ccs_pot <- tibble(CCS_FOSS = calculate_ccs_foss_pot(em, CCS_POT_PARS),
                    CCS_BIO = w$BIO * MAX_POT_CCS$BIO,
                    CCS_IND = em$IND * MAX_POT_CCS$IND,
                    CCS_DAC = ENV$CCS_DAC
  )

  # Reduce potentials if they are larger than the max envelope
  ccs_pot <- ccs_pot %>%  mutate(across(all_of(cc), ~ pmin(.x, ENV[[cur_column()]])))

  # Compute CCS based on implicit cost functions and potentials
  ccs <- BASE[,cc]

  # Compute maximum growth path for CCS:
  # Parameters growth model
  ccs_growth_rate <- 0.15        # Annual growth rate of CCS
  ccs_upper_bound <- parameters$MAX_STORAGE_RATE       # Upper bound
  ccs_limit <- 110               # Starting value CCS in 2030 in MtCO2

  for (n in 2:nrow(BASE)) {
    for (id in cc) ccs[[n, id]] <- implicit_mac_function_ccs(n, id, ccs, ccs_pot, n_lag, price_carbon_trunc, parameters)

    if(CONSTR_STORAGE){

      # Growth model:
      # for(i in c(1:10))  ccs_limit[i+1] <- ccs_limit[i] * (1 + ccs_growth_rate * (1 - ccs_limit[i]/ccs_upper_bound))
      # Compute ccs_limit[i+10] (see example model above) without explicit loop
      if(n > 2){
        ccs_limit <- Reduce(
          function(ccs_prev, dummy) ccs_prev * (1 + ccs_growth_rate * (1 - ccs_prev / ccs_upper_bound)),
          1:10,
          init = ccs_limit
        )
        ccs_limit <- min(as.numeric(rowSums(ccs[n,])), ccs_limit)
      }


      if(as.numeric(rowSums(ccs[n,])) > ccs_limit){
        # print(paste("Adjusting price for CCS in", seq(2020,2500,10)[n]))

        # initialize binary search
        p_upper <- max(U[n_u[n], cc]) # highest possible price
        p_lower <- 0 # lowest possible price
        p_mid <- 0.5*(p_upper + p_lower) # mid point

        while(p_upper - p_lower > 0.001){

          # check which abatement options to recompute (only where price cap
          # is larger then p_mid, the others are unaffected by definition)
          sets_to_recompute <- cc[U[n_u[n], cc] >= p_mid]
          price_carbon_trunc[sets_to_recompute][n,] <- p_mid

          # Recompute with updated prices
          for (id in sets_to_recompute) {
            ccs[[n, id]] <- implicit_mac_function_ccs(n, id, ccs, ccs_pot, n_lag, price_carbon_trunc, parameters)
          }


          # Update price bounds and mid-point
          if(rowSums(ccs[n,]) > ccs_limit) {
            p_upper <- p_mid
          } else {
            p_lower <- p_mid
          }
          p_mid <- 0.5*(p_upper + p_lower)
        }

      }

    }


  }



  ### Compute missing parts for emissions (em) and emission reductions (er) - er needed for cost functions

  # Add AFOLU to emissions
  em <- em %>% mutate(BASE["AFOLU"]-er["AFOLU"])

  # Add CCS to emissions with negative sign
  em <- cbind(em,-ccs)

  # Compute emission/removal aggregates
  em <- em %>% mutate(em_net = rowSums(em), # net emissions
                      cdr = CCS_BIO + CCS_DAC, # gross CDR (excl. AFOLU)
                      em_gross = em_net - cdr, # gross emissions
                      storage = CCS_IND + CCS_FOSS + cdr # geological storage
  )


  ### Try to achieve specific carbon budget by earlier phase-out of net negative emissions (if N > 9)
  if(N > 9) {

    # Interpolated emission vector for annual emissions
    annual_emissions <- approx(seq(2020, 2010 + N * 10, 10), em$em_net, c(2020:(2010 + N * 10)))$y

    # Find the number of years with net negative emissions starting from the tail
    # (Ignore earlier net negative phases, if there are any)
    negative_count <- which(rev(annual_emissions) > 0)[1] - 1

    if(negative_count > 0){

      # Create a matrix by replicating the emission vector for each row
      emission_matrix <- matrix(rep(annual_emissions, each = negative_count), nrow = negative_count)

      # Create a mask matrix to zero out elements progressively from the end
      mask <- upper.tri(matrix(1, nrow = negative_count, ncol = length(annual_emissions)), diag = TRUE)
      mask <- t(apply(mask, 1, rev)) # Reverse each row to start zeroing from the end

      # Apply the mask to the emission matrix to set NAs progressively
      emission_matrix <- ifelse(mask, emission_matrix, NA)

      # Convert the matrix to a tibble for easier viewing
      net_emissions <- as_tibble(t(emission_matrix))

      # Phase out the tail of net negative emissions
      net_emissions <- net_emissions %>%
        mutate(across(everything(), ~ {

          annual_decrement <- 500 # reduction of net negative emissions in tCO2

          column <- (.)

          # Find cumulative sum of NAs (treated as TRUE) from the last non-NA value
          zero_mask <- is.na(column)
          cum_increments <- cumsum(zero_mask) * annual_decrement

          # Last net negative value
          last_net_negative <- column[max(which(!zero_mask))]

          # Only add cumulative increments where values were zero
          column[zero_mask] <- last_net_negative + pmin(cum_increments[zero_mask],-last_net_negative)

          column
        }))



      # Define target value for cumulative emissions
      target_value <- parameters$BUDGET * 1000

      # Pick only decadal values, then interpolate back to annual to compute the sum of emissions
      # This is done, because original data is in decadal steps, hence moving to decadal data
      # some data points are lost (we lose theme here right away, so the sum is consistent)
      net_emissions_decade <- net_emissions %>%
        mutate(Year = c(2020 : (2010 + N * 10)), .before = 1) %>%
        filter(Year %in% seq(2020, 2010 + N * 10, 10))

      # Original decadal years
      decadal_years <- pull(net_emissions_decade, Year)

      # Define the target annual years sequence
      annual_years <- seq(min(decadal_years), max(decadal_years), by = 1)

      # Remove the Year column for interpolation
      net_emissions_decade <- select(net_emissions_decade, -Year)

      # Interpolate each column to annual values and combine with the new annual years
      net_emissions <- as_tibble(lapply(net_emissions_decade, function(column) {
        approx(x = decadal_years, y = column, xout = annual_years)$y
      }))

      # Calculate the sum of each column, ignoring NA values
      column_sums <- net_emissions %>%
        summarise(across(everything(), ~ sum(.x, na.rm = TRUE)))

      # Find the column with the sum closest to the target
      closest_column <- column_sums %>%
        pivot_longer(everything(), names_to = "column", values_to = "sum") %>%
        mutate(difference = abs(sum - target_value)) %>%
        arrange(difference) %>%
        slice(1) %>%
        pull(column)

      em_cumul <- column_sums %>% pull(closest_column)

      # Select the column from net_emissions that is closest to the target and switch to decadal values
      net_emissions <- net_emissions %>% mutate(Year = c(2020:(2010 + N * 10))) %>%
        filter(Year %in% seq(2020,(2010 + N * 10),10)) %>%
        pull(closest_column)

      # Now replace original net emissions
      em <- em %>% mutate(em_net = net_emissions)

      # Then make sure then emissions / removals are consistent with new net emissions path
      em <- em %>% mutate(cdr_updated = em_net - em_gross, # adjust CDR
                          CCS_BIO = ifelse(cdr == 0, 0, CCS_BIO * cdr_updated / cdr),
                          CCS_DAC = ifelse(cdr == 0, 0, CCS_DAC * cdr_updated / cdr),
                          cdr = cdr_updated,
                          storage = CCS_IND + CCS_FOSS + cdr # geological storage
      ) %>%
        select(-cdr_updated)

    }
  }



  # Add emissions reductions from primary energy substitution to er
  er <- er %>% cbind ( (w[pe] - BASE[pe]) * BETA * ptt(SIG[pe], n_row = N) )

  # Add emissions reductions from final energy reduction to er
  er <- er %>% mutate(-BETA/ETA$FOSS * (f - BASE["F"]))

  # Add emission reductions (i.e., compared to baseline) from CCS.
  # Note, since CCS often equals zero in baseline, this will be mostly equivalent to values in ccs object
  er <- er %>% mutate(ccs[cc] - BASE[cc])

  # re-order
  er <- er[all_sets]


  ### Compute costs

  # Compute base of power law part of cost function as base(t) = er(t) - lag * er(t-1)
  # Note: no costs in first time step, because there is no abatement
  base_cost_function <- er - ptt(LAG[all_sets], n_row = N)*lag(er)

  # Base needs to be positive, i.e. base_pos = max(base, 0)
  base_cost_function[base_cost_function < 0] <- 0

  # Apply cost function
  cost <- ptt(COEF_COST[all_sets], n_row = N) * base_cost_function ^ (ptt(PWR[all_sets], n_row = N)+1) + ptt(D[all_sets], n_row = N) * er

  # Remove NAs and NaNs
  cost[is.na(cost)] <- 0

  # Compute non-CO2 radiative forcing
  ERFX <- parameters$ERFX
  W_foss_p <- w$FOSS^ERFX[["Exponent"]]
  log_ERFx <- ERFX[["Intercept"]] +
    ERFX[["Beta_W_foss"]] * w$FOSS +
    ERFX[["Beta_W_foss_p"]] * W_foss_p
  erfx <- exp(log_ERFx)

  results <- list(w = w, f = f, em = em, er = er, cost = cost, erfx = erfx, price_trunc = price_carbon_trunc, parameters = parameters)
  return(results)
}
