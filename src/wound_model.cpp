// src/wound_model.cpp
// Heat pulse in wounded sapwood (Swanson & Whitfield 1981) for deriving
// heat ratio method wound correction coefficients at any probe spacing.
#include <Rcpp.h>
#include <cmath>
#include <cstddef>
#include <vector>
using namespace Rcpp;

// Harmonic mean of two positive nodal conductivities, giving the effective
// face conductance for series heat flow across a control-volume interface.
static inline double harmonic_mean(double k1, double k2) {
  return 2.0 * k1 * k2 / (k1 + k2);
}

// Thomas algorithm for a tridiagonal system of size n using caller-owned
// scratch buffers (no heap allocation inside the time loop).
// Solves a[k] * x[k-1] + b[k] * x[k] + c[k] * x[k+1] = rhs[k].
static void thomas_solve(int n,
                         const std::vector<double>& a,
                         const std::vector<double>& b,
                         const std::vector<double>& c,
                         const std::vector<double>& rhs,
                         std::vector<double>& c_prime,
                         std::vector<double>& d_prime,
                         std::vector<double>& sol) {
  if (n <= 0) {
    return;
  }
  double inv_b0 = 1.0 / b[0];
  c_prime[0] = (n > 1) ? (c[0] * inv_b0) : 0.0;
  d_prime[0] = rhs[0] * inv_b0;

  for (int k = 1; k < n; ++k) {
    double inv_denom = 1.0 / (b[k] - a[k] * c_prime[k - 1]);
    c_prime[k] = (k < n - 1) ? (c[k] * inv_denom) : 0.0;
    d_prime[k] = (rhs[k] - a[k] * d_prime[k - 1]) * inv_denom;
  }

  sol[n - 1] = d_prime[n - 1];
  for (int k = n - 2; k >= 0; --k) {
    sol[k] = d_prime[k] - c_prime[k] * sol[k + 1];
  }
}

//' 2D Heat Pulse Model in Wounded Sapwood with Probe Inclusions
//'
//' Simulates a finite-duration heat pulse in sapwood with a probe wound band
//' and optional circular probe inclusions (Burgess et al. 2001) using
//' Peaceman-Rachford ADI on a node-centred half-domain grid.
//'
//' @param velocity_cm_s Sap heat pulse velocity (cm/s); may be negative.
//' @param wood_conductivity_x Axial thermal conductivity of sapwood
//'   (W cm^-1 K^-1).
//' @param wood_conductivity_y Tangential thermal conductivity of sapwood
//'   (W cm^-1 K^-1).
//' @param wood_capacity Volumetric heat capacity of sapwood (J cm^-3 K^-1).
//' @param probe_conductivity Isotropic thermal conductivity of probe material
//'   (W cm^-1 K^-1).
//' @param probe_capacity Volumetric heat capacity of probe material
//'   (J cm^-3 K^-1).
//' @param probe_diameter_cm Outer diameter of probes (cm); 0 disables probe
//'   inclusions and reproduces the uniform-property model.
//' @param probe_x_cm Axial centre positions of sensor probes on y = 0 (cm);
//'   may be empty. The heater probe centred at x = 0 is always included when
//'   probe_diameter_cm > 0.
//' @param wound_width_cm Total wound width centred on y = 0 (cm).
//' @param pulse_s Heat pulse duration (s).
//' @param x_min_cm Upstream axial domain boundary (cm, < 0).
//' @param x_max_cm Downstream axial domain boundary (cm, > 0).
//' @param y_max_cm Tangential half-domain boundary (cm, > 0).
//' @param dx_cm Axial grid spacing (cm).
//' @param dy_cm Tangential grid spacing (cm).
//' @param dt_s Time step size (s).
//' @param sample_x_cm Axial sample positions on y = 0 (cm).
//' @param sample_times_s Strictly increasing positive sample times (s).
//' @return NumericMatrix of temperatures (rows = sample times, cols = sample x).
//' @keywords internal
//' @noRd
// [[Rcpp::export]]
NumericMatrix wound_pulse_model_cpp(double velocity_cm_s,
                                    double wood_conductivity_x,
                                    double wood_conductivity_y,
                                    double wood_capacity,
                                    double probe_conductivity,
                                    double probe_capacity,
                                    double probe_diameter_cm,
                                    NumericVector probe_x_cm,
                                    double wound_width_cm,
                                    double pulse_s,
                                    double x_min_cm,
                                    double x_max_cm,
                                    double y_max_cm,
                                    double dx_cm,
                                    double dy_cm,
                                    double dt_s,
                                    NumericVector sample_x_cm,
                                    NumericVector sample_times_s) {
  if (!std::isfinite(velocity_cm_s)) {
    Rcpp::stop("velocity_cm_s must be finite.");
  }
  if (!std::isfinite(wood_conductivity_x) || wood_conductivity_x <= 0.0) {
    Rcpp::stop("wood_conductivity_x must be > 0.");
  }
  if (!std::isfinite(wood_conductivity_y) || wood_conductivity_y <= 0.0) {
    Rcpp::stop("wood_conductivity_y must be > 0.");
  }
  if (!std::isfinite(wood_capacity) || wood_capacity <= 0.0) {
    Rcpp::stop("wood_capacity must be > 0.");
  }
  if (!std::isfinite(probe_conductivity) || probe_conductivity <= 0.0) {
    Rcpp::stop("probe_conductivity must be > 0.");
  }
  if (!std::isfinite(probe_capacity) || probe_capacity <= 0.0) {
    Rcpp::stop("probe_capacity must be > 0.");
  }
  if (!std::isfinite(probe_diameter_cm) || probe_diameter_cm < 0.0) {
    Rcpp::stop("probe_diameter_cm must be >= 0.");
  }
  const int n_probes = probe_x_cm.size();
  for (int p = 0; p < n_probes; ++p) {
    if (!std::isfinite(probe_x_cm[p])) {
      Rcpp::stop("All probe_x_cm must be finite.");
    }
  }
  if (!std::isfinite(wound_width_cm) || wound_width_cm < 0.0) {
    Rcpp::stop("wound_width_cm must be >= 0.");
  }
  if (!std::isfinite(pulse_s) || pulse_s <= 0.0) {
    Rcpp::stop("pulse_s must be > 0.");
  }
  if (!std::isfinite(x_min_cm) || !std::isfinite(x_max_cm) ||
      !(x_min_cm < 0.0 && 0.0 < x_max_cm)) {
    Rcpp::stop("Require x_min_cm < 0 < x_max_cm.");
  }
  if (!std::isfinite(y_max_cm) || y_max_cm <= 0.0) {
    Rcpp::stop("y_max_cm must be > 0.");
  }
  if (!std::isfinite(dx_cm) || dx_cm <= 0.0) {
    Rcpp::stop("dx_cm must be > 0.");
  }
  if (!std::isfinite(dy_cm) || dy_cm <= 0.0) {
    Rcpp::stop("dy_cm must be > 0.");
  }
  if (!std::isfinite(dt_s) || dt_s <= 0.0) {
    Rcpp::stop("dt_s must be > 0.");
  }

  const int n_x_samples = sample_x_cm.size();
  const int n_times = sample_times_s.size();
  if (n_x_samples == 0) {
    Rcpp::stop("sample_x_cm must not be empty.");
  }
  if (n_times == 0) {
    Rcpp::stop("sample_times_s must not be empty.");
  }

  for (int k = 0; k < n_x_samples; ++k) {
    double sx = sample_x_cm[k];
    if (!std::isfinite(sx) || sx <= x_min_cm || sx >= x_max_cm) {
      Rcpp::stop("All sample_x_cm must lie within (x_min_cm, x_max_cm).");
    }
  }
  for (int m = 0; m < n_times; ++m) {
    double st = sample_times_s[m];
    if (!std::isfinite(st) || st <= 0.0) {
      Rcpp::stop("All sample_times_s must be > 0.");
    }
    if (m > 0 && st <= sample_times_s[m - 1]) {
      Rcpp::stop("sample_times_s must be strictly increasing.");
    }
  }

  // Node-centred uniform grid on [x_min, x_max] x [0, y_max].
  const int nx = static_cast<int>(std::lround((x_max_cm - x_min_cm) / dx_cm)) + 1;
  const int ny = static_cast<int>(std::lround(y_max_cm / dy_cm)) + 1;
  if (nx < 3) {
    Rcpp::stop("Axial grid must contain at least 3 nodes.");
  }
  if (ny < 2) {
    Rcpp::stop("Tangential grid must contain at least 2 nodes.");
  }
  const int mx = nx - 2; // Interior x nodes: i = 1 .. nx - 2
  const std::size_t grid_size =
      static_cast<std::size_t>(nx) * static_cast<std::size_t>(ny);

  // Heater node closest to x = 0 on the symmetry line j = 0.
  int i0 = static_cast<int>(std::lround(-x_min_cm / dx_cm));
  if (i0 < 1) {
    i0 = 1;
  } else if (i0 > nx - 2) {
    i0 = nx - 2;
  }

  // Tangential wood velocity profile: scale V by the fraction of each node's
  // control volume lying outside the wound band |y| <= w/2.
  const double half_w = 0.5 * wound_width_cm;
  std::vector<double> u_y(ny, 0.0);
  for (int j = 0; j < ny; ++j) {
    double y_lo = (j == 0) ? 0.0 : (static_cast<double>(j) - 0.5) * dy_cm;
    double y_hi = (j == ny - 1) ? (static_cast<double>(j) * dy_cm)
                                : (static_cast<double>(j) + 0.5) * dy_cm;
    double frac = 0.0;
    if (half_w <= y_lo) {
      frac = 1.0;
    } else if (half_w < y_hi) {
      frac = (y_hi - half_w) / (y_hi - y_lo);
    }
    u_y[j] = velocity_cm_s * frac;
  }

  // Assign nodal material properties for the conservative variable-property PDE:
  //   C(x,y) dT/dt = d/dx(Kx dT/dx) + d/dy(Ky dT/dy) - C_wood * u * dT/dx + Q.
  // Flat row-major storage: index(i, j) = j * nx + i.
  std::vector<double> kx_node(grid_size, wood_conductivity_x);
  std::vector<double> ky_node(grid_size, wood_conductivity_y);
  std::vector<double> inv_cap(grid_size, 1.0 / wood_capacity);
  std::vector<double> u_node(grid_size, 0.0);
  std::vector<double> q_rate(grid_size, 0.0);

  for (int j = 0; j < ny; ++j) {
    const std::size_t row = static_cast<std::size_t>(j) * nx;
    const double uj = u_y[j];
    for (int i = 0; i < nx; ++i) {
      u_node[row + i] = uj;
    }
  }

  const double inv_probe_cap = 1.0 / probe_capacity;
  const double rate = 1.0 / pulse_s;

  if (probe_diameter_cm > 0.0) {
    const double probe_r = 0.5 * probe_diameter_cm;
    const double probe_r2_tol = probe_r * probe_r * (1.0 + 1e-12);

    std::vector<double> sensor_x(n_probes);
    for (int p = 0; p < n_probes; ++p) {
      sensor_x[p] = probe_x_cm[p];
    }

    std::vector<std::size_t> heater_nodes;
    double heater_area_sum = 0.0;

    for (int j = 0; j < ny; ++j) {
      const double yj = static_cast<double>(j) * dy_cm;
      const double yj2 = yj * yj;
      if (yj2 > probe_r2_tol) {
        break;
      }
      const std::size_t row = static_cast<std::size_t>(j) * nx;
      const double cv_area =
          (j == 0 || j == ny - 1) ? (0.5 * dx_cm * dy_cm) : (dx_cm * dy_cm);

      for (int i = 0; i < nx; ++i) {
        const double xi = x_min_cm + static_cast<double>(i) * dx_cm;
        const bool in_heater = (xi * xi + yj2 <= probe_r2_tol);
        bool is_probe = in_heater;
        if (!is_probe) {
          for (int p = 0; p < n_probes; ++p) {
            const double dxp = xi - sensor_x[p];
            if (dxp * dxp + yj2 <= probe_r2_tol) {
              is_probe = true;
              break;
            }
          }
        }
        if (is_probe) {
          const std::size_t idx = row + i;
          kx_node[idx] = probe_conductivity;
          ky_node[idx] = probe_conductivity;
          inv_cap[idx] = inv_probe_cap;
          u_node[idx] = 0.0;
        }
        if (in_heater && i >= 1 && i <= nx - 2) {
          heater_nodes.push_back(row + i);
          heater_area_sum += cv_area;
        }
      }
    }

    // Spread heat release across interior heater-probe nodes in proportion to
    // control-volume area, giving dT/dt = rate / (sum(area) * C_ij).
    if (heater_nodes.empty()) {
      const std::size_t idx0 = static_cast<std::size_t>(i0);
      q_rate[idx0] = rate * inv_cap[idx0] / (0.5 * dx_cm * dy_cm);
    } else {
      const double rate_per_area = rate / heater_area_sum;
      for (std::size_t m = 0; m < heater_nodes.size(); ++m) {
        const std::size_t idx = heater_nodes[m];
        q_rate[idx] = rate_per_area * inv_cap[idx];
      }
    }
  } else {
    // No probe inclusions: deposit the full source on node (i0, 0) whose
    // half-domain control-volume area is dx * dy / 2.
    q_rate[static_cast<std::size_t>(i0)] =
        rate / (0.5 * dx_cm * dy_cm * wood_capacity);
  }

  // Precompute harmonic-mean face conductances so heat flux is conserved
  // across wood-probe interfaces.
  // kx_face(i + 1/2, j) is stored at j * (nx - 1) + i for i = 0 .. nx - 2.
  // ky_face(i, j + 1/2) is stored at j * nx + i for j = 0 .. ny - 2.
  const std::size_t kx_face_size =
      static_cast<std::size_t>(ny) * static_cast<std::size_t>(nx - 1);
  const std::size_t ky_face_size =
      static_cast<std::size_t>(ny - 1) * static_cast<std::size_t>(nx);
  std::vector<double> kx_face(kx_face_size);
  std::vector<double> ky_face(ky_face_size);

  for (int j = 0; j < ny; ++j) {
    const std::size_t row = static_cast<std::size_t>(j) * nx;
    const std::size_t row_kx = static_cast<std::size_t>(j) * (nx - 1);
    for (int i = 0; i < nx - 1; ++i) {
      kx_face[row_kx + i] = harmonic_mean(kx_node[row + i], kx_node[row + i + 1]);
    }
  }
  for (int j = 0; j < ny - 1; ++j) {
    const std::size_t row = static_cast<std::size_t>(j) * nx;
    const std::size_t row_up = static_cast<std::size_t>(j + 1) * nx;
    for (int i = 0; i < nx; ++i) {
      ky_face[row + i] = harmonic_mean(ky_node[row + i], ky_node[row_up + i]);
    }
  }

  // Precompute spatial interpolation indices and weights on row j = 0.
  std::vector<int> sample_ix(n_x_samples);
  std::vector<double> sample_wx(n_x_samples);
  for (int k = 0; k < n_x_samples; ++k) {
    double fx = (sample_x_cm[k] - x_min_cm) / dx_cm;
    int ix = static_cast<int>(std::floor(fx));
    double wx = fx - static_cast<double>(ix);
    if (ix < 0) {
      ix = 0;
      wx = 0.0;
    } else if (ix >= nx - 1) {
      ix = nx - 2;
      wx = 1.0;
    }
    sample_ix[k] = ix;
    sample_wx[k] = wx;
  }

  // Peaceman-Rachford ADI half-step scaling factors and nodal convection
  // coefficients: (dt/2) * (C_wood / C_ij) * u_ij / (2 * dx).
  const double half_dt = 0.5 * dt_s;
  const double half_dt_inv_dx2 = half_dt / (dx_cm * dx_cm);
  const double half_dt_inv_dy2 = half_dt / (dy_cm * dy_cm);
  const double conv_scale = wood_capacity * half_dt / (2.0 * dx_cm);

  std::vector<double> conv_coeff(grid_size, 0.0);
  for (std::size_t idx = 0; idx < grid_size; ++idx) {
    conv_coeff[idx] = conv_scale * inv_cap[idx] * u_node[idx];
  }

  // Temperature fields. Dirichlet BCs T = 0 at i = 0 and i = nx - 1 are
  // preserved throughout.
  std::vector<double> T(grid_size, 0.0);
  std::vector<double> T_star(grid_size, 0.0);
  std::vector<double> T_next(grid_size, 0.0);

  // Pre-allocated tridiagonal buffers for x- and y-sweeps (filled per line).
  std::vector<double> ax(mx, 0.0);
  std::vector<double> bx(mx, 0.0);
  std::vector<double> cx(mx, 0.0);
  std::vector<double> rhs_x(mx, 0.0);
  std::vector<double> sol_x(mx, 0.0);

  std::vector<double> ay(ny, 0.0);
  std::vector<double> by(ny, 0.0);
  std::vector<double> cy(ny, 0.0);
  std::vector<double> rhs_y(ny, 0.0);
  std::vector<double> sol_y(ny, 0.0);

  const int max_n = (mx > ny) ? mx : ny;
  std::vector<double> c_prime(max_n, 0.0);
  std::vector<double> d_prime(max_n, 0.0);

  const double t_end = sample_times_s[n_times - 1];
  int n_steps = static_cast<int>(std::ceil(t_end / dt_s - 1e-9));
  if (n_steps < 1) {
    n_steps = 1;
  }

  NumericMatrix out(n_times, n_x_samples);
  int next_sample = 0;

  for (int step = 1; step <= n_steps; ++step) {
    if (step % 100 == 0) {
      Rcpp::checkUserInterrupt();
    }

    const double t_prev = static_cast<double>(step - 1) * dt_s;
    const double t_mid = t_prev + half_dt;
    const double t_curr = static_cast<double>(step) * dt_s;

    // Effective source duration over each half-step, scaled if straddling pulse_s.
    double src_dt1 = 0.0;
    if (t_prev < pulse_s) {
      double f1 = (pulse_s - t_prev) / half_dt;
      if (f1 > 1.0) {
        f1 = 1.0;
      }
      src_dt1 = half_dt * f1;
    }
    double src_dt2 = 0.0;
    if (t_mid < pulse_s) {
      double f2 = (pulse_s - t_mid) / half_dt;
      if (f2 > 1.0) {
        f2 = 1.0;
      }
      src_dt2 = half_dt * f2;
    }

    // Half-step 1: (I - dt/2 Lx) T* = (I + dt/2 Ly) T^n + dt/2 Q.
    for (int j = 0; j < ny; ++j) {
      const std::size_t row = static_cast<std::size_t>(j) * nx;
      const std::size_t row_kx = static_cast<std::size_t>(j) * (nx - 1);

      for (int i = 1; i <= nx - 2; ++i) {
        const std::size_t idx = row + i;
        const double fx = half_dt_inv_dx2 * inv_cap[idx];
        const double rx_l = kx_face[row_kx + (i - 1)] * fx;
        const double rx_r = kx_face[row_kx + i] * fx;
        const double c_ij = conv_coeff[idx];
        const int p = i - 1;
        ax[p] = -(rx_l + c_ij);
        bx[p] = 1.0 + rx_l + rx_r;
        cx[p] = -(rx_r - c_ij);
      }
      ax[0] = 0.0;
      cx[mx - 1] = 0.0;

      // Explicit y-operator with zero-flux ghost conditions:
      // at j = 0, ghost T[-1] = T[1] and Ky[-1/2] = Ky[1/2];
      // at j = ny - 1, ghost T[ny] = T[ny - 2] and Ky[ny - 1/2] = Ky[ny - 3/2].
      if (j == 0) {
        const std::size_t row_up = static_cast<std::size_t>(1) * nx;
        for (int i = 1; i <= nx - 2; ++i) {
          const std::size_t idx = row + i;
          const double ry_u = ky_face[i] * half_dt_inv_dy2 * inv_cap[idx];
          rhs_x[i - 1] =
              (1.0 - 2.0 * ry_u) * T[idx] + 2.0 * ry_u * T[row_up + i];
        }
      } else if (j == ny - 1) {
        const std::size_t row_dn = static_cast<std::size_t>(ny - 2) * nx;
        for (int i = 1; i <= nx - 2; ++i) {
          const std::size_t idx = row + i;
          const double ry_d =
              ky_face[row_dn + i] * half_dt_inv_dy2 * inv_cap[idx];
          rhs_x[i - 1] =
              2.0 * ry_d * T[row_dn + i] + (1.0 - 2.0 * ry_d) * T[idx];
        }
      } else {
        const std::size_t row_dn = static_cast<std::size_t>(j - 1) * nx;
        const std::size_t row_up = static_cast<std::size_t>(j + 1) * nx;
        for (int i = 1; i <= nx - 2; ++i) {
          const std::size_t idx = row + i;
          const double fy = half_dt_inv_dy2 * inv_cap[idx];
          const double ry_d = ky_face[row_dn + i] * fy;
          const double ry_u = ky_face[row + i] * fy;
          rhs_x[i - 1] = ry_d * T[row_dn + i] +
                         (1.0 - ry_d - ry_u) * T[idx] +
                         ry_u * T[row_up + i];
        }
      }

      if (src_dt1 > 0.0) {
        for (int i = 1; i <= nx - 2; ++i) {
          rhs_x[i - 1] += src_dt1 * q_rate[row + i];
        }
      }

      thomas_solve(mx, ax, bx, cx, rhs_x, c_prime, d_prime, sol_x);

      for (int i = 1; i <= nx - 2; ++i) {
        T_star[row + i] = sol_x[i - 1];
      }
    }

    // Half-step 2: (I - dt/2 Ly) T^{n+1} = (I + dt/2 Lx) T* + dt/2 Q.
    for (int i = 1; i <= nx - 2; ++i) {
      for (int j = 0; j < ny; ++j) {
        const std::size_t row = static_cast<std::size_t>(j) * nx;
        const std::size_t idx = row + i;
        const std::size_t row_kx = static_cast<std::size_t>(j) * (nx - 1);

        const double fx = half_dt_inv_dx2 * inv_cap[idx];
        const double rx_l = kx_face[row_kx + (i - 1)] * fx;
        const double rx_r = kx_face[row_kx + i] * fx;
        const double c_ij = conv_coeff[idx];
        rhs_y[j] = (rx_l + c_ij) * T_star[row + (i - 1)] +
                   (1.0 - rx_l - rx_r) * T_star[idx] +
                   (rx_r - c_ij) * T_star[row + (i + 1)];
        if (src_dt2 > 0.0) {
          rhs_y[j] += src_dt2 * q_rate[idx];
        }

        // Implicit y-operator using the same symmetry/zero-flux ghost nodes
        // at j = 0 and j = ny - 1.
        const double fy = half_dt_inv_dy2 * inv_cap[idx];
        if (j == 0) {
          const double ry_u = ky_face[i] * fy;
          ay[0] = 0.0;
          by[0] = 1.0 + 2.0 * ry_u;
          cy[0] = -2.0 * ry_u;
        } else if (j == ny - 1) {
          const double ry_d =
              ky_face[static_cast<std::size_t>(ny - 2) * nx + i] * fy;
          ay[ny - 1] = -2.0 * ry_d;
          by[ny - 1] = 1.0 + 2.0 * ry_d;
          cy[ny - 1] = 0.0;
        } else {
          const double ry_d =
              ky_face[static_cast<std::size_t>(j - 1) * nx + i] * fy;
          const double ry_u = ky_face[row + i] * fy;
          ay[j] = -ry_d;
          by[j] = 1.0 + ry_d + ry_u;
          cy[j] = -ry_u;
        }
      }

      thomas_solve(ny, ay, by, cy, rhs_y, c_prime, d_prime, sol_y);

      for (int j = 0; j < ny; ++j) {
        T_next[static_cast<std::size_t>(j) * nx + i] = sol_y[j];
      }
    }

    // Linear interpolation in time and x along the probe line y = 0.
    while (next_sample < n_times &&
           (sample_times_s[next_sample] <= t_curr || step == n_steps)) {
      double wt = (sample_times_s[next_sample] - t_prev) / dt_s;
      if (wt < 0.0) {
        wt = 0.0;
      } else if (wt > 1.0) {
        wt = 1.0;
      }
      const double one_minus_wt = 1.0 - wt;

      for (int k = 0; k < n_x_samples; ++k) {
        const int ix = sample_ix[k];
        const double wx = sample_wx[k];
        const double one_minus_wx = 1.0 - wx;
        const double t_prev_val = one_minus_wx * T[ix] + wx * T[ix + 1];
        const double t_curr_val =
            one_minus_wx * T_next[ix] + wx * T_next[ix + 1];
        out(next_sample, k) = one_minus_wt * t_prev_val + wt * t_curr_val;
      }
      ++next_sample;
    }

    T.swap(T_next);
  }

  return out;
}
