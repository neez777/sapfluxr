# R/03c_flux_density.R
# Sap Flux Density Conversion Functions
# Converts heat pulse velocity (Vh) to sap flux density (Jv)

#' Becker & Edwards (1999) Temperature-Dependent Heat-Capacity Coefficient
#'
#' Computes the dimensionless heat-capacity coefficient \eqn{k} used in the
#' Edwards & Warwick (1984) conversion of wound-corrected heat pulse velocity to
#' sap velocity. Becker & Edwards (1999) give a quadratic in temperature that
#' corrects the systematic bias introduced when wood heat capacity is assumed
#' constant (most pronounced at night and in cold conditions):
#'
#' \deqn{k = a_0 + a_1 T + a_2 T^2}
#'
#' with default coefficients \eqn{a_0 = 0.400}, \eqn{a_1 = 0.00214},
#' \eqn{a_2 = -0.000006} (\eqn{T} in degrees Celsius). Coefficients come from
#' the analysis configuration keys \code{becker_edwards.a0/a1/a2} so they can be
#' overridden via a custom YAML.
#'
#' @param temperature Numeric vector of wood temperatures (degrees Celsius).
#'   Intended for the physiologically relevant range 0-50 degC.
#' @param coefficients List with \code{a0}, \code{a1} and \code{a2}: the
#'   analysis's \code{becker_edwards} settings. \code{NULL} reads the package
#'   defaults.
#'
#' @return Numeric vector of heat-capacity coefficients \eqn{k}, the same length
#'   as \code{temperature}.
#'
#' @references
#' Becker P. & Edwards W.R.N. (1999) Corrected heat capacity of wood for sap
#'   flow calculations. *Tree Physiology* 19, 767-768.
#'   \doi{10.1093/treephys/19.11.767}
#'
#' Edwards W.R.N. & Warwick N.W.M. (1984) Transpiration from a kiwifruit vine as
#'   estimated by the heat pulse technique and the Penman-Monteith equation.
#'   *New Zealand Journal of Agricultural Research* 27, 537-543.
#'   \doi{10.1080/00288233.1984.10418016}
#'
#' @examples
#' calc_becker_edwards_k(20)          # ~0.4404
#' calc_becker_edwards_k(c(0, 25, 50))
#'
#' @family flux density functions
#' @keywords internal
#' @noRd
calc_becker_edwards_k <- function(temperature, coefficients = NULL) {
  if (!is.numeric(temperature)) {
    stop("temperature must be numeric (degrees Celsius)")
  }
  coefficients <- coefficients %||% get_analysis_param("becker_edwards")
  coefficients$a0 + coefficients$a1 * temperature + coefficients$a2 * temperature^2
}

#' Temperature-Dependent Sap Flux Conversion Factor
#'
#' Recomputes the sap flux conversion factor \eqn{Z} with the Becker & Edwards
#' (1999) temperature-dependent heat-capacity coefficient \eqn{k(T)} in place of
#' the fixed dry-wood / sap specific-heat ratio used by
#' \code{\link{calculate_wood_properties}}.
#'
#' This underlies both temperature-dependent modes of
#' `calc_flux_density()`. Supplying a single temperature gives the
#' \code{"static"} mode; supplying one temperature per measurement gives the
#' \code{"dynamic"} mode, which the package and the companion Shiny application
#' refer to as the Becker & Edwards conversion because it is where the
#' temperature dependence is actually exercised.
#'
#' The constant-temperature factor is
#' \deqn{Z = (\rho_{dw}/\rho_s)\,((c_{dw} + mc\,c_s)/c_s)
#'         = (\rho_{dw}/\rho_s)\,(c_{dw}/c_s + mc).}
#' Becker & Edwards' coefficient \eqn{k(T)} is the dry-wood-to-water specific-heat
#' ratio \eqn{c_{dw}/c_s}, so substituting gives the temperature-dependent factor
#' \deqn{Z(T) = (\rho_{dw}/\rho_s)\,(k(T) + mc).}
#'
#' NOTE: this substitution is documented and flagged for verification against the
#' source article in
#' \code{knowledge_docs/function_reasoning/260702_becker_edwards_heat_capacity_reasoning.md}.
#'
#' @param wood_properties WoodProperties R6 object with derived properties
#'   (run \code{\link{calculate_wood_properties}} first).
#' @param temperature Numeric vector of wood temperatures (degrees Celsius).
#' @param coefficients The analysis's \code{becker_edwards} settings, passed to
#'   \code{calc_becker_edwards_k()}.
#'
#' @return Numeric vector of conversion factors \eqn{Z(T)}, the same length as
#'   \code{temperature}.
#'
#' @family flux density functions
#' @keywords internal
#' @noRd
sap_flux_conversion_factor_at_temp <- function(wood_properties, temperature,
                                               coefficients = NULL) {
  if (!inherits(wood_properties, "WoodProperties")) {
    stop("wood_properties must be a WoodProperties R6 object")
  }
  deriv  <- wood_properties$derived_properties
  const  <- wood_properties$wood_constants
  rho_dw <- deriv$rho_dw_kg_m3
  mc     <- deriv$mc_kg_kg
  rho_s  <- const$rho_sap_kg_m3

  if (is.null(rho_dw) || is.na(rho_dw) || is.null(mc) || is.na(mc) ||
      is.null(rho_s) || is.na(rho_s)) {
    stop("wood_properties must have derived rho_dw_kg_m3 and mc_kg_kg and a sap ",
         "density constant. Run calculate_wood_properties() first.")
  }

  k_T <- calc_becker_edwards_k(temperature, coefficients)
  (rho_dw / rho_s) * (k_T + mc)
}

