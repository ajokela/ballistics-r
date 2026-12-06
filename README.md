# ballistics

[![R-universe](https://ajokela.r-universe.dev/badges/ballistics)](https://ajokela.r-universe.dev/ballistics)
[![R-CMD-check](https://github.com/ajokela/ballistics-r/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ajokela/ballistics-r/actions/workflows/R-CMD-check.yaml)
[![Release Binaries](https://github.com/ajokela/ballistics-r/actions/workflows/release-binaries.yaml/badge.svg)](https://github.com/ajokela/ballistics-r/actions/workflows/release-binaries.yaml)

Native R bindings to the [`ballistics-engine`](https://crates.io/crates/ballistics-engine) Rust crate (v0.51.0) powered by [`extendr`](https://extendr.github.io/).

Runs natively in R and RStudio on **macOS (Apple Silicon & Intel)**, **Linux (`x86_64` & `aarch64`)**, and **Windows (`x86_64`, Rtools / UCRT)** with zero Python or CLI subprocess dependencies.

> **If you installed 0.51.0, update to 0.51.0.1.** In 0.51.0, `solve_trajectory(auto_zero = TRUE)` and the zero solvers zeroed on the bore line instead of the line of sight, so auto-zeroed trajectories shot low by the sight height at the zero range and more with distance (with a 1.5 in sight height and a 100 yd zero: 1.5 in low at 100 yd, 15 in at 1000 yd). 0.51.0.1 fixes that and dozens of other bugs, so expect more to change than the zero:
>
> - **Some results move even without `auto_zero`.** Several functions now default to the CLI's 2 in sight height instead of 1.5 in, and Monte Carlo now fires from 1.5 m above the ground.
> - **Some scripts that ran on 0.51.0 now stop with an error,** for example wind segments with unitless keys such as `speed`, unknown bullet types, and percentiles given as 50 instead of 0.5.
>
> [NEWS.md](NEWS.md) marks every such change **changed**; read it before rerunning old scripts. To update, run the install line below again in a fresh R session (one that has not loaded `ballistics`).

## Features

Exposes the full `ballistics-engine` library across all domains:

- **Trajectory Solvers & Integrators:** `solve_trajectory()`, `ballistics_solver()`, `solve_v1()`, `calculate_zero_angle()`, `calculate_zero_range()`, `fast_integrate()`, `integrate_trajectory()` (RK45 / RK4 / Euler), `compute_derivatives()`, `sample_trajectory()`, `estimate_bc()`, powder temperature curves, and all physical constants (`ballistics_constants()`).
- **Atmosphere & Wind:** `calculate_atmosphere()`, `air_density_cipm()`, `moist_speed_of_sound()`, `station_air()`, `atmo_sock()`, `air_at()`, `reduce_qnh()`, `pressure_altitude()`, `faa_density_altitude()`, `density_matched_altitude()`, `density_altitude()`, `wind_vector()`, `wind_sock()`, `wind_field()` (`constant`, `profile`, `log`, `ekman`, `HeightOffset`), boundary-layer wind shear, and minimax wind-scenario hold corridors (`solve_robust_hold()`).
- **Drag & Ballistic Coefficients:** Vectorized `drag_coefficient()` across G1–G8/GI/GS/RA4, `drag_table()`, `.drg` Doppler parser (`parse_drg()`), transonic wave-drag & Reynolds corrections, `convert_bc_at_mach()`, `convert_bc_segments()`, `recommend_bc_family()`, `estimate_bc_segments()`, `cluster_bc_predict()`, and 5D ML BC tables (`bc5d_table_load()`, `bc5d_manager()`).
- **Advanced Exterior Ballistics Physics:** Litz, enhanced, and advanced spin drift; spin decay & moments of inertia; pitch damping; epicyclic precession/nutation; aerodynamic jump; Miller & Courtney-Miller plastic-tip stability; Brent root finder.
- **Monte Carlo, WEZ & Decision Support:** `run_monte_carlo()`, `run_monte_carlo_adaptive()`, `welford()`, `confidence_sequence()`, `wilson_interval()`, `compute_wez()`, perturbation sensitivity kernel (`perturbation_axes()`, `perturbation_central_difference()`, `perturbation_bisect_axis()`), counterfactual `explain_difference()`, `error_budget()`, and `tolerance_envelope()`.
- **Truing Suite:** `correct_chrono_velocity()`, `true_velocity()`, `multi_observation_truing()`, `plan_truing_experiment()`, Bayesian MAP `uncertainty_truing()`, `dsf_table()`, `derive_dsf_point()`, `true_wind()`, and `tall_target()`.
- **Optics, Reticles, Cards & PDF:** Turret click/MIL/MOA/SMOA/IPHY quantization, `plan_corrections()`, `reticle_catalog()`, parametric reticles (`reticle_mil_dot()`, `reticle_mil_grid()`, `reticle_tree()`, `reticle_bdc_from_drops()`), Ventum JSON & `.reticle` XML importers, `hold_curve()`, `come_ups()`, `range_table()`, `wind_card()`, printable PDF dope cards (`pdf_card()`, `generate_dope_card_pdf()`), and Braille/ASCII terminal charts.
- **Profiles, Field Utilities & Unified Bridge:** `validate_profile()`, ArcherBC2 `.a7p` binary `import_a7p()` / `export_a7p()`, `calculate_lead()`, SAAMI `free_recoil()`, USPSA/IDPA/SASS `power_factor()` / `evaluate_power_factor()`, and `bridge_call()` for all 23+ versioned JSON bridge commands.

## Installation

### Option 1: One-Line Install from R-universe (Recommended — No Rust or Compilers Needed)

Installs precompiled binaries automatically in R and RStudio on **Windows (`x86_64`)**, **macOS (Apple Silicon & Intel)**, and **Linux (`x86_64` & `aarch64`)**:

```r
install.packages(
  "ballistics",
  repos = c("https://ajokela.r-universe.dev", "https://cloud.r-project.org")
)
```

### Option 2: Download a Precompiled Binary from GitHub Releases

Download the package archive matching your **OS**, **CPU architecture**, and **R `major.minor` version** (e.g., `R4.6` or `R4.5`) from the [GitHub Releases page](https://github.com/ajokela/ballistics-r/releases), then install in R or RStudio:

| Platform | Architecture | File Format | Install Command in R / RStudio |
| --- | --- | --- | --- |
| **Windows** | `x86_64` | `.zip` | `install.packages("ballistics_0.51.0.1_windows-x86_64_R4.6.zip", repos = NULL, type = "win.binary")` |
| **macOS (Apple Silicon)** | `arm64` (M1–M4) | `.tgz` | `install.packages("ballistics_0.51.0.1_macos-arm64_R4.6.tgz", repos = NULL, type = "mac.binary")` |
| **macOS (Intel)** | `x86_64` | `.tgz` | `install.packages("ballistics_0.51.0.1_macos-x86_64_R4.6.tgz", repos = NULL, type = "mac.binary")` |
| **Linux** | `x86_64` | `.tar.gz` | `install.packages("ballistics_0.51.0.1_linux-x86_64-ubuntu24.04_R4.6.tar.gz", repos = NULL, type = "source")` |
| **Linux** | `aarch64` | `.tar.gz` | `install.packages("ballistics_0.51.0.1_linux-aarch64-ubuntu24.04_R4.6.tar.gz", repos = NULL, type = "source")` |

> **RStudio GUI:** You can also click **Tools → Install Packages… → Install from: Package Archive File (.zip; .tar.gz)** and browse to the downloaded file. (Note: on Linux, R's `type = "source"` invokes `R CMD INSTALL`, which automatically detects the precompiled binary tarball and unpacks it without compiling.)

### Option 3: Install from Source (Any OS / Architecture / R >= 4.2)

Requires a C compiler (Xcode CLT on macOS, `build-essential` on Linux, Rtools on Windows) and Rust (`rustc >= 1.71` from [rustup.rs](https://rustup.rs); on Windows also run `rustup target add x86_64-pc-windows-gnu`):

```r
# Directly from GitHub (requires Rust):
pak::pak("ajokela/ballistics-r")

# From a downloaded source tarball:
install.packages("ballistics_0.51.0.1.tar.gz", repos = NULL, type = "source")

# Or from a local checkout:
install.packages(".", repos = NULL, type = "source")
```

### Release & Local Build Scripts

- **GitHub Releases:** Pushing a version tag (e.g., `git tag v0.51.0.1 && git push --tags`) triggers `.github/workflows/release-binaries.yaml`, which builds, tests, checksums (`SHA256SUMS.txt`), and publishes binaries for **Windows `x86_64`**, **macOS `arm64`**, **macOS `x86_64`**, **Linux `x86_64`**, **Linux `aarch64`**, and the **universal source `.tar.gz`** across both R `release` and `oldrel-1`.
- **R-universe Registry:** Tracked via [`ajokela/ajokela.r-universe.dev`](https://github.com/ajokela/ajokela.r-universe.dev) and published at [https://ajokela.r-universe.dev](https://ajokela.r-universe.dev).
- **Local package build scripts:**
  - `./scripts/build-macos-binary.sh` — builds and verifies the universal source tarball and host macOS `.tgz`.
  - `./scripts/build-linux-binaries.sh` — builds and verifies Linux `aarch64` and `x86_64` binary `.tar.gz` packages via Docker (`rocker/r-ver`).

## Quick Start

```r
library(ballistics)

# Metric (SI) default:
inp <- ballistic_inputs(
  bc_value = 0.243,
  bc_type = "G7",
  bullet_mass = 0.010886,      # kg (168 gr)
  muzzle_velocity = 807.72,    # m/s (2650 fps)
  bullet_diameter = 0.0078232, # m (0.308 in)
  sight_height = 0.0381,       # m (1.5 in)
  target_distance = 100
)
traj <- solve_trajectory(
  inp,
  wind = wind_conditions(speed = 4.5, direction = pi / 2),
  max_range = 1000,
  auto_zero = TRUE
)
print(traj)
plot(traj, y = "drop")              # drop below the line of sight
head(traj$points[, c("x", "drop", "z")])  # `drop` is the CLI's Drop column

# Imperial convenience mode:
traj_imp <- solve_trajectory(
  ballistic_inputs(
    bc_value = 0.243, bc_type = "G7",
    bullet_mass = 168, muzzle_velocity = 2650,
    bullet_diameter = 0.308, sight_height = 1.5,
    target_distance = 100
  ),
  wind = wind_conditions(speed = 10, direction = pi / 2),
  max_range = 1000,
  units = "imperial",
  auto_zero = TRUE
)
print(traj_imp)
```
