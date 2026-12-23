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
#' the analysis settings \code{becker_edwards.a0/a1/a2} so they can be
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
#' the fixed heat capacity of wood used by \code{calculate_wood()}.
#'
#' This underlies both temperature-dependent modes of
#' `calc_flux_density()`. Supplying a single temperature gives the
#' \code{"static"} mode; supplying one temperature per measurement gives the
#' \code{"dynamic"} mode, which the package and the companion Shiny application
#' refer to as the Becker & Edwards conversion because it is where the
#' temperature dependence is actually exercised.
#'
#' One cm^3 of sapwood holds \eqn{V_{wood} = \rho_{dw}/\rho_{cw}} of wood
#' substance and \eqn{V_{water} = mc\,\rho_{dw}/\rho_s} of water. Edwards &
#' Warwick (1984) convert heat velocity with \eqn{0.505\,V_{wood} + V_{water}},
#' and Becker & Edwards replace the 0.505 with \eqn{k(T)}:
#' \deqn{Z(T) = k(T)\,V_{wood} + V_{water}
#'         = (\rho_{dw}/\rho_s)\,(k(T)\,\rho_s/\rho_{cw} + mc).}
#'
#' So \eqn{k(T)} is the heat capacity of wood substance over that of water for the
#' same *volume*, \eqn{\rho_{cw} c_{dw} / (\rho_s c_s)}, and not the ratio of their
#' specific heats, which are per unit of mass. At 20 degrees C \eqn{Z(T)} is
#' within about 0.1% of the constant factor. See
#' \code{knowledge_docs/function_reasoning/260702_becker_edwards_heat_capacity_reasoning.md}.
#'
#' @param derived The tree settings' calculated values: `dry_density_kg_m3` and
#'   `moisture_content_kg_kg` are used.
#' @param constants The analysis's `physical_constants` settings:
#'   `sap_density_kg_m3` and `cell_wall_density_kg_m3` are used.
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
sap_flux_conversion_factor_at_temp <- function(derived, constants, temperature,
                                               coefficients = NULL) {
  k_T <- calc_becker_edwards_k(temperature, coefficients)
  wood_volume <- derived$dry_density_kg_m3 / constants$cell_wall_density_kg_m3
  water_volume <- derived$moisture_content_kg_kg * derived$dry_density_kg_m3 /
    constants$sap_density_kg_m3
  k_T * wood_volume + water_volume
}
