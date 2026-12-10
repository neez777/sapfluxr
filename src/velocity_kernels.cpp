// src/01e_heat_pulse_velocity.cpp
// C++ implementations of heat pulse velocity calculations
// Corresponds to R/01e_heat_pulse_velocity_core.R

#include <Rcpp.h>
#include <cmath>
#include <algorithm>
using namespace Rcpp;

// Helper struct to store peak information
struct PeakInfo {
  double dTdo_max, dTdi_max, dTuo_max, dTui_max;
  int idx_do, idx_di, idx_uo, idx_ui;
  double time_do, time_di, time_uo, time_ui;
};

// Helper function to find max value and index
inline void find_max_and_idx(const NumericVector& vec, double& max_val, int& max_idx) {
  max_val = R_NegInf;
  max_idx = 0;

  for (int i = 0; i < vec.size(); i++) {
    if (!NumericVector::is_na(vec[i]) && vec[i] > max_val) {
      max_val = vec[i];
      max_idx = i;
    }
  }
}

// Helper function to compute HRM velocity and temperature ratio for one sensor pair
static void calc_hrm_pair(const NumericVector& deltaT_down,
                          const NumericVector& deltaT_up,
                          const std::vector<int>& hrm_indices,
                          double diffusivity,
                          double probe_spacing,
                          bool ratio_of_means,
                          double& vh_out,
                          double& ratio_out) {
  vh_out = NA_REAL;
  ratio_out = NA_REAL;
  double ratio = NA_REAL;

  if (ratio_of_means) {
    double sum_down = 0.0;
    double sum_up = 0.0;
    int count = 0;

    for (int idx : hrm_indices) {
      double d = deltaT_down[idx];
      double u = deltaT_up[idx];
      if (!NumericVector::is_na(d) && std::isfinite(d) &&
          !NumericVector::is_na(u) && std::isfinite(u)) {
        sum_down += d;
        sum_up += u;
        count++;
      }
    }

    if (count > 0) {
      double mean_down = sum_down / count;
      double mean_up = sum_up / count;
      if (mean_up != 0.0) {
        double r = mean_down / mean_up;
        if (std::isfinite(r)) {
          ratio = r;
        }
      }
    }
  } else {
    double sum_ratio = 0.0;
    int count = 0;

    for (int idx : hrm_indices) {
      double d = deltaT_down[idx];
      double u = deltaT_up[idx];
      if (!NumericVector::is_na(d) && std::isfinite(d) &&
          !NumericVector::is_na(u) && std::isfinite(u) &&
          u != 0.0) {
        double r = d / u;
        if (std::isfinite(r) && r > 0.0) {
          sum_ratio += r;
          count++;
        }
      }
    }

    if (count > 0) {
      double r = sum_ratio / count;
      if (std::isfinite(r)) {
        ratio = r;
      }
    }
  }

  ratio_out = ratio;
  if (!NumericVector::is_na(ratio) && std::isfinite(ratio) && ratio > 0.0) {
    vh_out = diffusivity / probe_spacing * std::log(ratio) * 3600.0;
  }
}

//' Calculate HRM (Heat Ratio Method) - C++ Implementation
//'
//' @param deltaT_do Numeric vector of delta temperatures (downstream outer)
//' @param deltaT_di Numeric vector of delta temperatures (downstream inner)
//' @param deltaT_uo Numeric vector of delta temperatures (upstream outer)
//' @param deltaT_ui Numeric vector of delta temperatures (upstream inner)
//' @param HRM_period Logical vector indicating HRM sampling window
//' @param tp Numeric vector of time after pulse (seconds)
//' @param diffusivity Thermal diffusivity (cm2/s)
//' @param probe_spacing Probe spacing (cm)
//' @param ratio_of_means Logical; if TRUE, compute the ratio of mean downstream
//'   to mean upstream delta temperatures (ICT / Sap Flow Tool); if FALSE,
//'   compute the mean of per-sample ratios (Burgess et al. 2001)
//'
//' @return List containing HRM results for outer and inner sensors
//'
//' @keywords internal
// [[Rcpp::export]]
List calc_hrm_cpp(NumericVector deltaT_do,
                  NumericVector deltaT_di,
                  NumericVector deltaT_uo,
                  NumericVector deltaT_ui,
                  LogicalVector HRM_period,
                  NumericVector tp,
                  double diffusivity,
                  double probe_spacing,
                  bool ratio_of_means) {

  int n = deltaT_do.size();

  // Find HRM period indices
  std::vector<int> hrm_indices;
  for (int i = 0; i < n; i++) {
    if (!LogicalVector::is_na(HRM_period[i]) && HRM_period[i]) {
      hrm_indices.push_back(i);
    }
  }

  // Initialise return values
  double Vho_HRM = NA_REAL;
  double Vhi_HRM = NA_REAL;
  double temp_ratio_outer = NA_REAL;
  double temp_ratio_inner = NA_REAL;
  double window_start = NA_REAL;
  double window_end = NA_REAL;

  if (hrm_indices.empty()) {
    return List::create(
      Named("outer") = Vho_HRM,
      Named("inner") = Vhi_HRM,
      Named("temp_ratio_outer") = temp_ratio_outer,
      Named("temp_ratio_inner") = temp_ratio_inner,
      Named("window_start_outer") = window_start,
      Named("window_end_outer") = window_end,
      Named("window_start_inner") = window_start,
      Named("window_end_inner") = window_end,
      Named("calc_time_outer") = NA_REAL,
      Named("calc_time_inner") = NA_REAL
    );
  }

  // Get window boundaries in seconds
  window_start = tp[hrm_indices.front()];
  window_end = tp[hrm_indices.back()];

  // Calculate HRM for outer and inner sensor pairs
  calc_hrm_pair(deltaT_do, deltaT_uo, hrm_indices, diffusivity, probe_spacing,
                ratio_of_means, Vho_HRM, temp_ratio_outer);
  calc_hrm_pair(deltaT_di, deltaT_ui, hrm_indices, diffusivity, probe_spacing,
                ratio_of_means, Vhi_HRM, temp_ratio_inner);

  return List::create(
    Named("outer") = Vho_HRM,
    Named("inner") = Vhi_HRM,
    Named("temp_ratio_outer") = temp_ratio_outer,
    Named("temp_ratio_inner") = temp_ratio_inner,
    Named("window_start_outer") = window_start,
    Named("window_end_outer") = window_end,
    Named("window_start_inner") = window_start,
    Named("window_end_inner") = window_end,
    Named("calc_time_outer") = NA_REAL,
    Named("calc_time_inner") = NA_REAL
  );
}


//' Calculate MHR (Maximum Heat Ratio) - C++ Implementation
//'
//' @param deltaT_do Numeric vector of delta temperatures (downstream outer)
//' @param deltaT_di Numeric vector of delta temperatures (downstream inner)
//' @param deltaT_uo Numeric vector of delta temperatures (upstream outer)
//' @param deltaT_ui Numeric vector of delta temperatures (upstream inner)
//' @param diffusivity Thermal diffusivity (cm2/s)
//' @param probe_spacing Probe spacing (cm)
//' @param pre_pulse_rows Integer, number of pre-pulse rows (NOT seconds)
//' @param sampling_interval Double, seconds between consecutive measurements
//'
//' @return List containing MHR results for outer and inner sensors
//'
//' @keywords internal
// [[Rcpp::export]]
List calc_mhr_cpp(NumericVector deltaT_do,
                  NumericVector deltaT_di,
                  NumericVector deltaT_uo,
                  NumericVector deltaT_ui,
                  double diffusivity,
                  double probe_spacing,
                  int pre_pulse_rows,
                  double sampling_interval) {

  // Find maximum values and their indices
  double dTdo_max, dTdi_max, dTuo_max, dTui_max;
  int idx_do, idx_di, idx_uo, idx_ui;

  find_max_and_idx(deltaT_do, dTdo_max, idx_do);
  find_max_and_idx(deltaT_di, dTdi_max, idx_di);
  find_max_and_idx(deltaT_uo, dTuo_max, idx_uo);
  find_max_and_idx(deltaT_ui, dTui_max, idx_ui);

  // Calculate peak times relative to pulse injection (in seconds)
  double time_do = (idx_do - pre_pulse_rows) * sampling_interval;
  double time_di = (idx_di - pre_pulse_rows) * sampling_interval;
  double time_uo = (idx_uo - pre_pulse_rows) * sampling_interval;
  double time_ui = (idx_ui - pre_pulse_rows) * sampling_interval;

  // Check for valid maximums
  if (dTdo_max <= 0 || dTdi_max <= 0 || dTuo_max <= 0 || dTui_max <= 0 ||
      !std::isfinite(dTdo_max) || !std::isfinite(dTdi_max) ||
      !std::isfinite(dTuo_max) || !std::isfinite(dTui_max)) {
    return List::create(
      Named("outer") = NA_REAL,
      Named("inner") = NA_REAL,
      Named("temp_ratio_outer") = NA_REAL,
      Named("temp_ratio_inner") = NA_REAL,
      Named("window_start_outer") = NA_REAL,
      Named("window_end_outer") = NA_REAL,
      Named("window_start_inner") = NA_REAL,
      Named("window_end_inner") = NA_REAL,
      Named("calc_time_outer") = NA_REAL,
      Named("calc_time_inner") = NA_REAL
    );
  }

  // Calculate ratios
  double dTdo_max_dTuo_max = dTdo_max / dTuo_max;
  double dTdi_max_dTui_max = dTdi_max / dTui_max;

  // Calculate velocities
  double Vho_MHR = NA_REAL;
  double Vhi_MHR = NA_REAL;

  if (dTdo_max_dTuo_max > 0) {
    Vho_MHR = (diffusivity / probe_spacing) * std::log(dTdo_max_dTuo_max) * 3600.0;
  }

  if (dTdi_max_dTui_max > 0) {
    Vhi_MHR = (diffusivity / probe_spacing) * std::log(dTdi_max_dTui_max) * 3600.0;
  }

  return List::create(
    Named("outer") = Vho_MHR,
    Named("inner") = Vhi_MHR,
    Named("temp_ratio_outer") = dTdo_max_dTuo_max,
    Named("temp_ratio_inner") = dTdi_max_dTui_max,
    Named("window_start_outer") = time_uo,
    Named("window_end_outer") = time_do,
    Named("window_start_inner") = time_ui,
    Named("window_end_inner") = time_di,
    Named("calc_time_outer") = time_do,
    Named("calc_time_inner") = time_di
  );
}


//' Preprocess Pulse Data - C++ Implementation
//'
//' @description
//' Fast preprocessing of temperature data for a single pulse.
//' Calculates delta temperatures, ratios, and peak information in one pass.
//'
//' @param do_vec Numeric vector of downstream outer temperatures
//' @param di_vec Numeric vector of downstream inner temperatures
//' @param uo_vec Numeric vector of upstream outer temperatures
//' @param ui_vec Numeric vector of upstream inner temperatures
//' @param baseline_values Numeric vector of length 4: pre-pulse baseline
//'   temperatures in order do, di, uo, ui. Computed by
//'   \code{calculate_baseline()} using the configured baseline method.
//' @param pre_pulse_rows Integer, number of pre-pulse rows (NOT seconds).
//'   Used as the time-origin marker for peak-time calculations.
//' @param sampling_interval Double, seconds between consecutive measurements
//'
//' @return List containing delta temps, ratios, and peak info
//'
//' @keywords internal
// [[Rcpp::export]]
List preprocess_pulse_data_cpp(NumericVector do_vec,
                                NumericVector di_vec,
                                NumericVector uo_vec,
                                NumericVector ui_vec,
                                NumericVector baseline_values,
                                int pre_pulse_rows,
                                double sampling_interval) {

  int n = do_vec.size();

  // Baseline values computed in R (via calculate_baseline())
  // baseline_values order: do, di, uo, ui
  double do_mu_pre = baseline_values[0];
  double di_mu_pre = baseline_values[1];
  double uo_mu_pre = baseline_values[2];
  double ui_mu_pre = baseline_values[3];

  // Calculate delta temperatures
  NumericVector deltaT_do(n);
  NumericVector deltaT_di(n);
  NumericVector deltaT_uo(n);
  NumericVector deltaT_ui(n);

  for (int i = 0; i < n; i++) {
    if (i < pre_pulse_rows) {
      deltaT_do[i] = NA_REAL;
      deltaT_di[i] = NA_REAL;
      deltaT_uo[i] = NA_REAL;
      deltaT_ui[i] = NA_REAL;
    } else {
      deltaT_do[i] = do_vec[i] - do_mu_pre;
      deltaT_di[i] = di_vec[i] - di_mu_pre;
      deltaT_uo[i] = uo_vec[i] - uo_mu_pre;
      deltaT_ui[i] = ui_vec[i] - ui_mu_pre;
    }
  }

  // Calculate temperature ratios
  NumericVector dTratio_douo(n);
  NumericVector dTratio_diui(n);

  for (int i = 0; i < n; i++) {
    dTratio_douo[i] = deltaT_do[i] / deltaT_uo[i];
    dTratio_diui[i] = deltaT_di[i] / deltaT_ui[i];
  }

  // Find peaks
  PeakInfo peak_info;
  find_max_and_idx(deltaT_do, peak_info.dTdo_max, peak_info.idx_do);
  find_max_and_idx(deltaT_di, peak_info.dTdi_max, peak_info.idx_di);
  find_max_and_idx(deltaT_uo, peak_info.dTuo_max, peak_info.idx_uo);
  find_max_and_idx(deltaT_ui, peak_info.dTui_max, peak_info.idx_ui);

  // Calculate peak times relative to pulse injection (in seconds)
  peak_info.time_do = (peak_info.idx_do - pre_pulse_rows) * sampling_interval;
  peak_info.time_di = (peak_info.idx_di - pre_pulse_rows) * sampling_interval;
  peak_info.time_uo = (peak_info.idx_uo - pre_pulse_rows) * sampling_interval;
  peak_info.time_ui = (peak_info.idx_ui - pre_pulse_rows) * sampling_interval;

  return List::create(
    Named("deltaT_do") = deltaT_do,
    Named("deltaT_di") = deltaT_di,
    Named("deltaT_uo") = deltaT_uo,
    Named("deltaT_ui") = deltaT_ui,
    Named("dTratio_douo") = dTratio_douo,
    Named("dTratio_diui") = dTratio_diui,
    Named("peak_info") = List::create(
      Named("dTdo_max") = peak_info.dTdo_max,
      Named("dTdi_max") = peak_info.dTdi_max,
      Named("dTuo_max") = peak_info.dTuo_max,
      Named("dTui_max") = peak_info.dTui_max,
      Named("idx_do") = peak_info.idx_do + 1,  // +1 for R's 1-based indexing
      Named("idx_di") = peak_info.idx_di + 1,
      Named("idx_uo") = peak_info.idx_uo + 1,
      Named("idx_ui") = peak_info.idx_ui + 1,
      Named("time_do") = peak_info.time_do,
      Named("time_di") = peak_info.time_di,
      Named("time_uo") = peak_info.time_uo,
      Named("time_ui") = peak_info.time_ui
    )
  );
}


//' Calculate Tmax Cohen - C++ Implementation
//'
//' @param deltaT_do Numeric vector of delta temperatures (downstream outer)
//' @param deltaT_di Numeric vector of delta temperatures (downstream inner)
//' @param diffusivity Thermal diffusivity (cm2/s)
//' @param probe_spacing Probe spacing (cm)
//' @param pre_pulse_rows Number of pre-pulse rows
//' @param sampling_interval Sampling interval in seconds (e.g. 1.0 for 1Hz, 0.5 for 2Hz)
//'
//' @return List containing Tmax_Coh results
//'
//' @keywords internal
// [[Rcpp::export]]
List calc_tmax_coh_cpp(NumericVector deltaT_do,
                       NumericVector deltaT_di,
                       double diffusivity,
                       double probe_spacing,
                       int pre_pulse_rows,
                       double sampling_interval) {

  // Find maximum values and their indices
  double dTdo_max, dTdi_max;
  int idx_do, idx_di;

  find_max_and_idx(deltaT_do, dTdo_max, idx_do);
  find_max_and_idx(deltaT_di, dTdi_max, idx_di);

  // Calculate peak times in seconds relative to pulse injection
  double tmo = (idx_do - pre_pulse_rows) * sampling_interval;
  double tmi = (idx_di - pre_pulse_rows) * sampling_interval;

  // Initialize results
  double Vho_Tmax_Coh = NA_REAL;
  double Vhi_Tmax_Coh = NA_REAL;

  // Check for valid time to maximum
  if (tmo > 0) {
    // Convert to meters for calculation
    double x_m = probe_spacing / 100.0;
    double D_m = diffusivity / 10000.0;  // cm2/s to m2/s

    double discriminant_outer = x_m * x_m - 4.0 * D_m * tmo;

    if (discriminant_outer >= 0) {
      Vho_Tmax_Coh = std::sqrt(discriminant_outer) / tmo * 100.0 * 3600.0;  // Convert m/s to cm/hr
    }
  }

  if (tmi > 0) {
    double x_m = probe_spacing / 100.0;
    double D_m = diffusivity / 10000.0;

    double discriminant_inner = x_m * x_m - 4.0 * D_m * tmi;

    if (discriminant_inner >= 0) {
      Vhi_Tmax_Coh = std::sqrt(discriminant_inner) / tmi * 100.0 * 3600.0;
    }
  }

  return List::create(
    Named("outer") = Vho_Tmax_Coh,
    Named("inner") = Vhi_Tmax_Coh,
    Named("window_start_outer") = NA_REAL,
    Named("window_end_outer") = NA_REAL,
    Named("window_start_inner") = NA_REAL,
    Named("window_end_inner") = NA_REAL,
    Named("calc_time_outer") = tmo,
    Named("calc_time_inner") = tmi
  );
}


//' Calculate Tmax Kluitenberg - C++ Implementation
//'
//' @param deltaT_do Numeric vector of delta temperatures (downstream outer)
//' @param deltaT_di Numeric vector of delta temperatures (downstream inner)
//' @param diffusivity Thermal diffusivity (cm2/s)
//' @param probe_spacing Probe spacing (cm)
//' @param tp_1 Heat pulse duration (seconds)
//' @param pre_pulse_rows Number of pre-pulse rows
//' @param sampling_interval Sampling interval in seconds (e.g. 1.0 for 1Hz, 0.5 for 2Hz)
//'
//' @return List containing Tmax_Klu results
//'
//' @keywords internal
// [[Rcpp::export]]
List calc_tmax_klu_cpp(NumericVector deltaT_do,
                       NumericVector deltaT_di,
                       double diffusivity,
                       double probe_spacing,
                       double tp_1,
                       int pre_pulse_rows,
                       double sampling_interval) {

  // Find maximum values and their indices
  double dTdo_max, dTdi_max;
  int idx_do, idx_di;

  find_max_and_idx(deltaT_do, dTdo_max, idx_do);
  find_max_and_idx(deltaT_di, dTdi_max, idx_di);

  // Calculate peak times in seconds relative to pulse injection
  double tmo = (idx_do - pre_pulse_rows) * sampling_interval;
  double tmi = (idx_di - pre_pulse_rows) * sampling_interval;

  // Initialize results
  double Vho_Tmax_Klu = NA_REAL;
  double Vhi_Tmax_Klu = NA_REAL;

  // Outer sensor calculation
  if (tmo > tp_1) {
    double log_arg_outer = 1.0 - (tp_1 / tmo);

    if (log_arg_outer > 0) {
      double x_m = probe_spacing / 100.0;
      double D_m = diffusivity / 10000.0;

      double discriminant_outer = 4.0 * (D_m / tp_1) * std::log(log_arg_outer) +
        (x_m * x_m) / (tmo * (tmo - tp_1));

      if (discriminant_outer >= 0) {
        Vho_Tmax_Klu = std::sqrt(discriminant_outer) * 100.0 * 3600.0;
      }
    }
  }

  // Inner sensor calculation
  if (tmi > tp_1) {
    double log_arg_inner = 1.0 - (tp_1 / tmi);

    if (log_arg_inner > 0) {
      double x_m = probe_spacing / 100.0;
      double D_m = diffusivity / 10000.0;

      double discriminant_inner = 4.0 * (D_m / tp_1) * std::log(log_arg_inner) +
        (x_m * x_m) / (tmi * (tmi - tp_1));

      if (discriminant_inner >= 0) {
        Vhi_Tmax_Klu = std::sqrt(discriminant_inner) * 100.0 * 3600.0;
      }
    }
  }

  return List::create(
    Named("outer") = Vho_Tmax_Klu,
    Named("inner") = Vhi_Tmax_Klu,
    Named("window_start_outer") = NA_REAL,
    Named("window_end_outer") = NA_REAL,
    Named("window_start_inner") = NA_REAL,
    Named("window_end_inner") = NA_REAL,
    Named("calc_time_outer") = tmo,
    Named("calc_time_inner") = tmi
  );
}
