#' @title Function to calculate weighted transitional spawning potential ratio
#'
#' @description An INTERNAL function used by \code{\link{yprBH_MinLL}} and \code{\link{yprBH_SlotLL}} to calculate weighted transitional spawning potential ratio with the dynamic pool model
#'
#' @param df A data frame containing results from the dynamic pool model by age.
#' @param SPRdat A named list that contains values for each `FLR`, `FLRint`, `FLRslope`, `MatAge`, and `ageInterval` See \code{\link{makeSPR}} for definitions of these parameters.
#'
#' @details This function is generally not used independently. It is called when requesting the spawning potential ratio while calculating yield-per-recruit.
#'
#'
#' @return A vector
#' \itemize{
#' \item `wtSPR` is a vector containing weighted transitional spawning potential ratio for each year of the simulation
#' }
#'
#'
#' @author Derek Ogle, \email{jason.doll@fmarion.edu}
#' @author Jason C. Doll, \email{DerekOgle51@gmail.com}
#'
#'
#' @keywords internal
#' @export

wtrans_spr <- function(df, SPRdat) {

  # Extract life-history parameters
  Linf <- df$Linf[1]
  K <- df$K[1]
  t0 <- df$t0[1]
  tmax <- df$tmax[1]
  minLL <- df$minLL[1]

  # Age at recruitment to the fishery
  tr <- t0 - log(1 - minLL / Linf) / K

  # Calculate fractional ages for each cohort
  df2 <- df |>
    dplyr::group_by(yc) |>
    dplyr::arrange(age, .by_group = TRUE) |>
    dplyr::mutate(R0 = dplyr::first(nstart)) |>
    dplyr::ungroup() |>
    ##dplyr::filter(age > 0) |>
    tidyr::uncount(weights = round(1 / SPRdat$ageInterval),.id = "step") |>
    dplyr::mutate(
      # Fractional age within each annual interval
      t = age + (step - 1) * SPRdat$ageInterval ) |>
    dplyr::filter(t <= tmax) |>
    dplyr::mutate(
      # Length at fractional age
      L_t = Linf * (1 - exp(-K * (t - t0))),
      # Fecundity
      Fec_t = iMakeFecundity(FLR = SPRdat$FLR, FLRint = SPRdat$FLRint,
                             FLRslope = SPRdat$FLRslope, t = t,
                             L_t = L_t, MatAge = SPRdat$MatAge),

      # Female proportion and spawning participation
      percF_t = dplyr::if_else(t < 1, 0, SPRdat$percF[pmax(1L, pmin(floor(t), length(SPRdat$percF)))]),
      percFSpawn_t = dplyr::if_else(t < 1,0,SPRdat$percFSpawn[pmax(1L, pmin(floor(t), length(SPRdat$percFSpawn)))]),
      # Fishing mortality only after reaching minimum length
      F_t = dplyr::if_else(t < tr, 0, F),
      M_t = M,
      Z_t = F_t + M_t) |>
    dplyr::group_by(yc) |>
    dplyr::arrange(t, .by_group = TRUE) |>
    dplyr::mutate(
      # Cumulative survival at fractional ages
      S_noexp = dplyr::lag(cumprod(exp(-M_t * SPRdat$ageInterval)), default = 1),
      S_exp = dplyr::lag(cumprod(exp(-Z_t * SPRdat$ageInterval)), default = 1),
      # Reproductive output
      Eggs_noexp = R0 * percF_t * percFSpawn_t * Fec_t * S_noexp,
      Eggs_exp = R0 * percF_t * percFSpawn_t * Fec_t * S_exp
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(year) |>
    dplyr::summarise(

      totaleggs_noexp = sum(Eggs_noexp),
      totaleggs_exp = sum(Eggs_exp),

      wtSPR = dplyr::if_else(totaleggs_noexp > 0,
                             totaleggs_exp / totaleggs_noexp, 0),.groups = "drop")

  return(df2$wtSPR)
}

