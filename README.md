# ballistics

[![R-universe](https://ajokela.r-universe.dev/badges/ballistics)](https://ajokela.r-universe.dev/ballistics)
[![R-CMD-check](https://github.com/ajokela/ballistics-r/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ajokela/ballistics-r/actions/workflows/R-CMD-check.yaml)
[![Release Binaries](https://github.com/ajokela/ballistics-r/actions/workflows/release-binaries.yaml/badge.svg)](https://github.com/ajokela/ballistics-r/actions/workflows/release-binaries.yaml)

Native R bindings to the [`ballistics-engine`](https://crates.io/crates/ballistics-engine) Rust crate (v0.52.0) powered by [`extendr`](https://extendr.github.io/).

Runs natively in R and RStudio on **macOS (Apple Silicon & Intel)**, **Linux (`x86_64` & `aarch64`)**, and **Windows (`x86_64`, Rtools / UCRT)** with zero Python or CLI subprocess dependencies.

> **If you installed 0.51.0 or 0.51.0.1, update to 0.52.0.** It fixes results that disagreed with the CLI for the same load, so some numbers move, and some calls that ran now stop with an error:
>
> - **Zeroing.** `calculate_zero_angle()` and `calculate_zero_range()` read `target_height = 0` as the line of sight, as the CLI's `zero` does; in 0.51.0.1 an explicit `0` still meant the bore line (175 gr .308 at 2650 fps, G7 0.262, 1.5 in sight, 100 yd zero: 0.720 mrad, now the CLI's 1.137 mrad). A zero with Coriolis on leaves it out of the zero, as the CLI's does: in `solve_v1()`, shooting East at 45° N with a 100 yd zero, the 600 yd drop moves from 93.193 to 93.061 in.
> - **Defaults give the CLI's answer.** In imperial a sight height left out is exactly 2 in (a 100 yd zero moves from 1.242065 to 1.251221 mrad); `solve_trajectory()` without `max_range` stops at 1000 yd in imperial instead of 1000 m; `enable_wind_shear = TRUE` alone flies the power law (a 10 mph crosswind at 1200 yd: -158.68 in, now -167.26 in); `use_powder_sensitivity = TRUE` alone applies 1 fps/°F from 70 °F; `range_table()` blows a wind given without a direction from the right.
> - **Engine 0.52.0.** An uphill or downhill `solve_v1()` request zeroes on a level range, as the CLI does; a card's `zero_set_windage_bias_mil` dials the way its help says; `derive_dsf_point()` reaches the transonic ranges it refused. The wind shear models `"ekman_spiral"` and `"custom_layers"` now apply, as on the CLI, where they flew with no shear at all: a .308 launched at 10° to 2500 yd into a 10 mph headwind drifted 0 yd and now drifts -1.2951 yd at latitude 45 and +1.2951 yd at -45 (the wind aloft turns), and at 2° in a 10 mph crosswind its 1200 yd drift moves from -4.4077 to -4.6824 yd under `"ekman_spiral"` at either latitude. The new `wind_layers` input gives `"custom_layers"` its winds by height, as the CLI's `--wind-layer` (10 mph at the ground and 20 mph at 100 ft: -6.4038 yd at 1200 yd); the layers are the wind, so they are refused beside a wind speed or wind segments. `solve_trajectory()` with `wind_segments` and shear on now applies the shear, which it dropped: one 10 mph segment's 1200 yd drift at 2° moves from -4.4088 to -4.6828 yd under `"logarithmic"` and to -4.6467 yd under `"power_law"`.
> - **Newly erroring:** a ballistic coefficient given without its drag model, in every function that takes one (`bc_value` without `bc_type`, `bc` without `drag_model`); `"ekman_spiral"` without a `latitude` at least 5° from the equator, and `"custom_layers"` without `wind_layers`, with `enable_wind_shear = TRUE` (and such a profile in `wind_shear_at_altitude()`); a bare number as a target size (`"5"`; write `"circle:10"`). Unknown shear model names were already refused.
>
> [NEWS.md](NEWS.md) lists every change with its numbers, marked **changed**, and starts with the calls that now error; read it before rerunning old scripts. To update, run the install line below again in a fresh R session (one that has not loaded `ballistics`).

## Features

Exposes the full `ballistics-engine` library across all domains:

- **Trajectory Solvers & Integrators:** `solve_trajectory()`, `ballistics_solver()`, `solve_v1()`, `calculate_zero_angle()`, `calculate_zero_range()`, `fast_integrate()`, `integrate_trajectory()` (RK45 / RK4), `compute_derivatives()`, `sample_trajectory()`, `estimate_bc()`, powder temperature curves, and all physical constants (`ballistics_constants()`).
- **Atmosphere & Wind:** `calculate_atmosphere()`, `air_density_cipm()`, `moist_speed_of_sound()`, `station_air()`, `atmo_sock()`, `air_at()`, `reduce_qnh()`, `pressure_altitude()`, `faa_density_altitude()`, `density_matched_altitude()`, `density_altitude()`, `wind_vector()`, `wind_sock()`, `wind_field()` (`constant`, `profile`, `log`, `ekman`, `HeightOffset`), boundary-layer wind shear, and minimax wind-scenario hold corridors (`solve_robust_hold()`).
- **Drag & Ballistic Coefficients:** Vectorized `drag_coefficient()` across G1–G8/GI/GS/RA4, `drag_table()`, `.drg` Doppler parser (`parse_drg()`), transonic wave-drag & Reynolds corrections, `convert_bc_at_mach()`, `convert_bc_segments()`, `recommend_bc_family()`, `estimate_bc_segments()`, `cluster_bc_predict()`, and 5D ML BC tables (`bc5d_table_load()`, `bc5d_manager()`).
- **Advanced Exterior Ballistics Physics:** Litz, enhanced, and advanced spin drift; spin decay & moments of inertia; pitch damping; epicyclic precession/nutation; aerodynamic jump; Miller & Courtney-Miller plastic-tip stability; Brent root finder.
- **Monte Carlo, WEZ & Decision Support:** `run_monte_carlo()`, `run_monte_carlo_adaptive()`, `welford()`, `confidence_sequence()`, `wilson_interval()`, `compute_wez()`, group miss radii from each shot's sideways and vertical position, `x` and `y` (`calculate_cep()`, `confidence_ellipse()`, and `radial_dispersion()` for the measured and Rayleigh mean radius and R50 to R99), perturbation sensitivity kernel (`perturbation_axes()`, `perturbation_central_difference()`, `perturbation_bisect_axis()`), counterfactual `explain_difference()`, `error_budget()`, and `tolerance_envelope()`.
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
| **Windows** | `x86_64` | `.zip` | `install.packages("ballistics_0.52.0_windows-x86_64_R4.6.zip", repos = NULL, type = "win.binary")` |
| **macOS (Apple Silicon)** | `arm64` (M1–M4) | `.tgz` | `install.packages("ballistics_0.52.0_macos-arm64_R4.6.tgz", repos = NULL, type = "mac.binary")` |
| **macOS (Intel)** | `x86_64` | `.tgz` | `install.packages("ballistics_0.52.0_macos-x86_64_R4.6.tgz", repos = NULL, type = "mac.binary")` |
| **Linux** | `x86_64` | `.tar.gz` | `install.packages("ballistics_0.52.0_linux-x86_64-ubuntu24.04_R4.6.tar.gz", repos = NULL, type = "source")` |
| **Linux** | `aarch64` | `.tar.gz` | `install.packages("ballistics_0.52.0_linux-aarch64-ubuntu24.04_R4.6.tar.gz", repos = NULL, type = "source")` |

> **RStudio GUI:** You can also click **Tools → Install Packages… → Install from: Package Archive File (.zip; .tar.gz)** and browse to the downloaded file. (Note: on Linux, R's `type = "source"` invokes `R CMD INSTALL`, which automatically detects the precompiled binary tarball and unpacks it without compiling.)

### Option 3: Install from Source (Any OS / Architecture / R >= 4.2)

Requires a C compiler (Xcode CLT on macOS, `build-essential` on Linux, Rtools on Windows) and Rust (`rustc >= 1.71` from [rustup.rs](https://rustup.rs); on Windows also run `rustup target add x86_64-pc-windows-gnu`):

```r
# Directly from GitHub (requires Rust):
pak::pak("ajokela/ballistics-r")

# From a downloaded source tarball:
install.packages("ballistics_0.52.0.tar.gz", repos = NULL, type = "source")

# Or from a local checkout:
install.packages(".", repos = NULL, type = "source")
```

### Release & Local Build Scripts

- **GitHub Releases:** Pushing a version tag (e.g., `git tag v0.52.0 && git push --tags`) triggers `.github/workflows/release-binaries.yaml`, which builds, tests, checksums (`SHA256SUMS.txt`), and publishes binaries for **Windows `x86_64`**, **macOS `arm64`**, **macOS `x86_64`**, **Linux `x86_64`**, **Linux `aarch64`**, and the **universal source `.tar.gz`** across both R `release` and `oldrel-1`.
- **R-universe Registry:** Tracked via [`ajokela/ajokela.r-universe.dev`](https://github.com/ajokela/ajokela.r-universe.dev) and published at [https://ajokela.r-universe.dev](https://ajokela.r-universe.dev).
- **Local package build scripts:**
  - `./scripts/build-macos-binary.sh` — builds and verifies the universal source tarball and host macOS `.tgz`.
  - `./scripts/build-linux-binaries.sh` — builds and verifies Linux `aarch64` and `x86_64` binary `.tar.gz` packages via Docker (`rocker/r-ver`).

## Quick Start

For a guided tour with one load (units, zeroing, a trajectory, range cards, wind, moving targets, stability and groups), read the vignette [Getting started with ballistics](vignettes/ballistics.Rmd); installed from R-universe, `vignette("ballistics")` opens it.

To judge or design a rifle system (stability across twist and muzzle velocity, first-round hit probability, and how far the misses land), read [Is this rifle system precise?](vignettes/rifle-system.Rmd); `vignette("rifle-system")` opens it.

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
