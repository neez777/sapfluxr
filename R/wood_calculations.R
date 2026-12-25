# Wood properties calculated from a wood sample.

#' Wood properties from a sample's weights and volume, or its densities
#'
#' From the fresh and oven-dry weights and the fresh volume, or the dry and
#' fresh densities, calculates the moisture content, the thermal diffusivity
#' along the grain and the factor that converts heat velocity to sap flux
#' density. With both, the weights and volume are used.
#'
#' The diffusivity is the thermal conductivity over the density times the
#' specific heat, and the specific heat is that of the dry wood and sap by
#' weight (Burgess et al. 2001). The conductivity is that of Vandegehuchte &
#' Steppe (2012), who keep the water bound in the cell walls apart from the free
#' water, with the water content at fibre saturation from Roderick & Berry
#' (2001). The sap flux density factor is that of Barrett et al. (1995).
#'
#' @param wood The `wood` section of the tree settings.
#' @param constants The `physical_constants` of the analysis settings.
#' @return Named list: the densities, moisture content and thermal properties
#'   by name, with `sample_diffusivity_cm2_s` and
#'   `sap_flux_conversion_factor`. An empty list when the sample is incomplete.
#'
#' @references
#' Barrett D.J., Hatton T.J., Ash J.E. & Ball M.C. (1995) Evaluation of the heat
#'   pulse velocity technique for measurement of sap flow in rainforest and
#'   eucalypt forest species of south-eastern Australia. *Plant, Cell &
#'   Environment* 18, 463-469. \doi{10.1111/j.1365-3040.1995.tb00381.x}
#'
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' Roderick M.L. & Berry S.L. (2001) Linking wood density with tree growth and
#'   environment: a theoretical analysis based on the motion of water. *New
#'   Phytologist* 149, 473-485. \doi{10.1046/j.1469-8137.2001.00054.x}
#'
#' Vandegehuchte M.W. & Steppe K. (2012) Improving sap flux density measurements
#'   by correctly determining thermal diffusivity, differentiating between bound
#'   and unbound water. *Tree Physiology* 32, 930-942.
#'   \doi{10.1093/treephys/tps034}
#'
#' @keywords internal
#' @noRd
calculate_wood <- function(wood, constants) {
  out <- list()
  weights <- wood[c("fresh_weight_g", "dry_weight_g", "fresh_volume_cm3")]
  densities <- wood[c("dry_density_kg_m3", "fresh_density_kg_m3")]

  # With densities, a volume of 1 m^3: it cancels out below.
  if (!any(vapply(weights, is.null, logical(1)))) {
    fresh_kg <- weights$fresh_weight_g / 1000
    dry_kg <- weights$dry_weight_g / 1000
    volume_m3 <- weights$fresh_volume_cm3 / (100^3)
  } else if (!any(vapply(densities, is.null, logical(1)))) {
    volume_m3 <- 1
    fresh_kg <- densities$fresh_density_kg_m3 * volume_m3
    dry_kg <- densities$dry_density_kg_m3 * volume_m3
  } else {
    return(out)
  }

  rho_s <- constants$sap_density_kg_m3
  c_s <- constants$sap_specific_heat_j_kg_k
  c_dw <- constants$dry_wood_specific_heat_j_kg_k

  # Dry weight over fresh volume, also called the basic density.
  out$dry_density_kg_m3 <- dry_kg / volume_m3
  out$fresh_density_kg_m3 <- fresh_kg / volume_m3
  out$moisture_content_kg_kg <- (fresh_kg - dry_kg) / dry_kg

  # Fibre saturation point: moisture content, and the void fraction there.
  relative_density <- out$dry_density_kg_m3 / rho_s
  fsp_moisture <- 0.2 * relative_density^(-0.5)
  fsp_void <- 1 - relative_density *
    ((rho_s / constants$cell_wall_density_kg_m3) + fsp_moisture)

  # Thermal conductivity: dry wood at fibre saturation, then the free water.
  dry_conductivity <- constants$dry_wood_conductivity_coef * (21 - 20 * fsp_void)
  out$conductivity_w_m_k <- constants$sap_conductivity_w_m_k *
    (out$moisture_content_kg_kg - fsp_moisture) *
    (out$dry_density_kg_m3 / rho_s) + dry_conductivity
  out$specific_heat_j_kg_k <- (dry_kg * c_dw + c_s * (fresh_kg - dry_kg)) / fresh_kg

  # m^2/s to cm^2/s.
  out$sample_diffusivity_cm2_s <- out$conductivity_w_m_k /
    (out$fresh_density_kg_m3 * out$specific_heat_j_kg_k) * 100 * 100

  # Z: heat velocity to sap flux density.
  out$sap_flux_conversion_factor <- (out$dry_density_kg_m3 / rho_s) *
    ((c_dw + out$moisture_content_kg_kg * c_s) / c_s)
  out
}
