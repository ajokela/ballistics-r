# ballistics

[![R-universe](https://ajokela.r-universe.dev/badges/ballistics)](https://ajokela.r-universe.dev/ballistics)
[![R-CMD-check](https://github.com/ajokela/ballistics-r/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ajokela/ballistics-r/actions/workflows/R-CMD-check.yaml)
[![Release Binaries](https://github.com/ajokela/ballistics-r/actions/workflows/release-binaries.yaml/badge.svg)](https://github.com/ajokela/ballistics-r/actions/workflows/release-binaries.yaml)

Native R bindings to the [`ballistics-engine`](https://crates.io/crates/ballistics-engine) Rust crate (v0.54.0) powered by [`extendr`](https://extendr.github.io/).

Runs natively in R and RStudio on **macOS (Apple Silicon & Intel)**, **Linux (`x86_64` & `aarch64`)**, and **Windows (`x86_64`, Rtools / UCRT)** with zero Python or CLI subprocess dependencies.

> **If you installed 0.53.0 or earlier, update to 0.54.0.** It is built on engine 0.54.0. Some numbers move, two calls that ran now stop with an error, and lists with a mistyped name or an angle in degrees now warn:
>
> - **Stability below 1120 ft/s.** Miller's velocity correction keeps its 1120 ft/s value below that speed (Miller 2005, Courtney & Miller 2012); it kept falling, so a subsonic load read less stable than it is. A 300 BLK 220 gr .308, 1.5 in long, from a 1:8 in twist at 1000 ft/s: `effective_sg()`, `stability_coefficient()` and `dynamic_stability_spin()` give 2.04932, where they gave 1.973349. `stability_report()` gives Sg 2.05, where it gave 1.97. With G1 0.6, a 1.5 in sight height and a 100 yd zero, its 200 yd spin drift goes from 1.654107 to 1.693707 in. Launches at 1120 ft/s or faster do not move.
> - **Aerodynamic jump.** `aerodynamic_jump()` and `crosswind_jump_sensitivity()` run the jump every solve flies, Litz's estimator, where they ran an older heuristic that gave about a seventh of it. For a 175 gr .308 at 2650 ft/s, 1:10 in twist, in a 10 mph wind from the right, the jump goes from 0.0704 to 0.4649 MOA with the new `bullet_length_m` at 1.24 in. Leaving out the length uses the engine's estimate and gives 0.4767. The old `spin_rate_rad_s`, `barrel_length_m` and `initial_yaw_rad` do nothing now and warn when given.
> - **`integrate_trajectory()` spin drift.** `params$enable_spin_drift = TRUE` adds Litz's spin drift, where it added none and only turned the Magnus force off. The 175 gr load above, G7 0.262, launched level, ends 0.284408 m right at 900 m, where it ended at 0.
> - **Sampled zero flags.** The `zero_crossing` flag is found on the solver's dense trajectory and marks the sample nearest each exact crossing, now returned as `line_of_sight_crossings_m` and `_yd`. A sign change between two samples missed two crossings in one interval, and a zero at the very end of the flight was found only by chance. For 168 gr, G1 0.475 at 2700 ft/s, 2 in sight height, sampled every 100 yd:
>   - With a 100 yd zero, the 100 yd sample is flagged `zero_crossing,apex`, where no sample was. The crossings are at 77.46 and 99.66 yd.
>   - With a 200 yd zero, the flags move from the 100 and 200 yd samples to the 0 and 200 yd ones.
> - **Newly erroring:**
>   - `courtney_miller_plastic_tip()` with a tip that cannot be part of the bullet (as long as the bullet, negative, or not a number). It returned the Sg unchanged.
>   - `stability_report()` with a `length` of 0 or less. It reported Sg 0.00 for a length of 0.
> - **New warnings** (the call still flies as given; `suppressWarnings()` silences them):
>   - **A list with a name no function reads.** `enable_spin_drift = TRUE` in the inputs list did nothing (1000 yd spin drift 0 in, where `use_enhanced_spin_drift = TRUE` gives 11.69 in). It now warns and names `use_enhanced_spin_drift`.
>   - **An angle taken in radians that is larger than it can be,** which is what an angle in degrees looks like. `wind_angle = 90` flew 90 radians: 85.91 in of drift at 1000 yd, where `pi / 2` gives 96.57.
>   - **`run_monte_carlo()` when most trials fall short of the target distance,** naming how to zero the rifle at the target.
> - **New:**
>   - plastic tips, through `plastic_tip_length` in `ballistic_inputs()`, `stability_report()` and the solves. A 178 gr .308, 1.40 in long, 1:10 in twist, 2650 ft/s goes from Sg 1.73 to 2.05 with a 0.12 in tip;
>   - a confidence interval for sigma in `radial_dispersion()` and the Monte Carlo `dispersion` (90 % by default);
>   - the exact line-of-sight crossings;
>   - the vignette "First-shot hit probability: an elk at 720 yards" (`vignette("elk-720")`).
> - **Builds:** the two causes of R-universe's failed WebAssembly (webR) and Windows arm64 builds are fixed (see NEWS); whether those binaries now appear shows on R-universe.
>
> [NEWS.md](NEWS.md) lists every change with its numbers.
>
> **If you installed 0.52.0 or earlier, 0.53.0 changed these too.** It is built on engine 0.53.0 and flies inputs that 0.52.0 dropped, so some numbers move, some calls that ran now stop with an error, and three functions take new argument names:
>
> - **The inputs list's air and wind are flown** when the `atmosphere` or `wind` argument is left out; 0.52.0 flew standard sea-level air and no wind whatever the list said. For 175 gr, G7 0.262 at 2650 fps, 1.5 in sight height, zeroed at 100 yd in imperial, a list with `temperature = 95, pressure = 25.5, altitude = 5000, humidity_percent = 20` moves the 600 yd drop from 96.8171 to 89.6307 in and the velocity from 1715.31 to 1878.58 fps, and `wind_speed = 10, wind_angle = pi / 2` moves the 600 yd drift from 0 to -29.1533 in. `stability_coefficient()` and `effective_sg()` read the list's air too: Sg 2.415598, now 2.629706, for that bullet (1.24 in, 1:10 in twist) in a list with `temperature = -10, pressure = 850`.
> - **Zeroing.** `calculate_zero_angle()` zeroes at the list's `target_distance` when its own is left out: 200 yd gave 1.136780 mrad (a 100 yd zero) and now gives the CLI's 1.714325 mrad. `solve_trajectory(auto_zero = TRUE)` without a `target_distance` zeroes at 100 yd in imperial, not 100 m: the 500 yd drop goes from 59.2232 to 59.8549 in.
> - **Drag.** `bc_segments_data` is flown whenever it is given, as the CLI's `--bc-segment`, not only with `use_bc_segments = TRUE`: with G7 0.24, 0.255 and 0.262 bands the 1000 yd drop of the load above goes from 387.2682 to 396.3415 in. `use_bc_segments = TRUE` without a ladder flies the estimated ladder in `solve_trajectory()`, `ballistics_solver()`, `fast_integrate()` and the zero and lead functions, which flew the plain BC: 140 gr G7 0.326 at 2710 fps reads 2044.72 ft/s at 500 yd, where it read 2051.11. `recommend_bc_family()` and `analyze_bc_segments()` try the CLI's G1 and G7 by default: G1 bands of 0.45 and 0.475 recommended G8 and now recommend G7.
> - **Air, truing and output.** `stability_report()` flies standard air at its `altitude`: for the 175 gr bullet (1.24 in, 1:10 in twist) Sg at 5000 ft goes from 2.42 to the CLI's 2.80. Card requests, `compare_loads()` and the truing functions fly an omitted pressure as 1013.25 hPa, not 29.92 inHg: for 168 gr G1 0.475 at 2700 fps zeroed at 100 yd the 600 yd elevation goes from 4.3487383 to 4.3488237 mil. `true_velocity()` reads the drop at the range itself: for that 168 gr load 3.65 mil at 600 yd gives 2901.90 fps, where it gave 2906.25. `integrate_trajectory()`'s RK45 ends on the state at `t_span[2]`: a G1 0.475 bullet launched at 823 m/s ends 839.179 m out after 1.5 s, where its last row was 835.468 m. A printed `run_monte_carlo()` gives the population SD, as the CLI: a seeded 200-trial run's impact-velocity SD is 19.89 m/s, where it printed 19.94. The sampled `zero_crossing` flag marks the sample nearest each crossing: the 168 gr load zeroed at 200 yd and sampled every 100 yd flags 0 and 200 yd, where it flagged 100 and 300 yd (in 0.53.0 two crossings between the same two samples still flag none; 0.54.0, on engine 0.54.0, flags the sample nearest each and returns the exact crossings, `line_of_sight_crossings_yd`). `estimate_bc(units = "imperial")` gives `rms_error` in inches or ft/s, not metres: 0.003877 in, where it gave 9.844e-05. Every unit constant is exact, which moves results in their last digits (the 168 gr load's time of flight to 600 yd goes from 0.847055138 to 0.847055124 s).
> - **Newly erroring:** `run_monte_carlo()` and `run_monte_carlo_adaptive()` given a base wind both in `params` and in the inputs list ("give the base wind once: either params$base_wind_speed / params$base_wind_direction or the inputs' wind_speed / wind_angle, not both"); `integrate_trajectory(method = "Euler")`, which ran RK45 ("integrate_trajectory() has no Euler method: the engine's integration kernel runs "RK45" and "RK4" only ..."); `wind_at_position()` with `"ekman_spiral"` and no `latitude_deg` ("wind shear model ekman_spiral needs the latitude: ...") or `"custom_layers"` and no `wind_layers` ("wind shear model custom_layers needs at least one wind layer; set wind_layers"), where it gave the logarithmic wind or the segment's. An unknown shear model name is still refused, now in the engine's words: "unknown wind shear model 'garbage': the models are none, logarithmic, power_law, ekman_spiral and custom_layers".
> - **Renamed arguments.** `calculate_cep()`, `confidence_ellipse()` and `sample_points_for_viz()` take each shot's position as `x` and `y`. The old names `wind_drift` and `drop` still work, with a warning naming the new ones, and give the same results; calls that pass the positions by position do not warn.
> - **New:** `radial_dispersion(x, y)`, a group's measured and Rayleigh mean radius and R50 to R99; the `dispersion` of a `run_monte_carlo()` result, the CLI's `monte-carlo` `dispersion` (printed as R50 and R95); `lead_table()` and `calculate_lead()`'s SMOA, IPHY, clicks, `windage_cf` and `target_length`, as the CLI's `lead` (3.309 mil and 11.911 SMOA for a 5 mph crossing target at 500 yd with the 175 gr load); `wind_at_position()`'s `latitude_deg` and `wind_layers` (300 m up at 45° N a 10 m/s crosswind is turned to 0.443 m/s downrange and 16.478 m/s across, where it gave the logarithmic 15.863 m/s across); and the vignette "Is this rifle system precise?" (`vignette("rifle-system")`).
>
> [NEWS.md](NEWS.md) lists every change of each version with its numbers, marked **changed**, and starts with the calls that now error; read it before rerunning old scripts. To update, run the install line below again in a fresh R session (one that has not loaded `ballistics`).

> **If you installed 0.51.0 or 0.51.0.1, 0.52.0 changed these too.** It fixed results that disagreed with the CLI for the same load, so some numbers moved, and some calls that ran stopped with an error:
>
> - **Zeroing.** `calculate_zero_angle()` and `calculate_zero_range()` read `target_height = 0` as the line of sight, as the CLI's `zero` does; in 0.51.0.1 an explicit `0` still meant the bore line (175 gr .308 at 2650 fps, G7 0.262, 1.5 in sight, 100 yd zero: 0.720 mrad, now the CLI's 1.137 mrad). A zero with Coriolis on leaves it out of the zero, as the CLI's does: in `solve_v1()`, shooting East at 45° N with a 100 yd zero, the 600 yd drop moves from 93.193 to 93.061 in.
> - **Defaults give the CLI's answer.** In imperial a sight height left out is exactly 2 in (a 100 yd zero moves from 1.242065 to 1.251221 mrad); `solve_trajectory()` without `max_range` stops at 1000 yd in imperial instead of 1000 m; `enable_wind_shear = TRUE` alone flies the power law (a 10 mph crosswind at 1200 yd: -158.68 in, now -167.26 in); `use_powder_sensitivity = TRUE` alone applies 1 fps/°F from 70 °F; `range_table()` blows a wind given without a direction from the right.
> - **Engine 0.52.0.** An uphill or downhill `solve_v1()` request zeroes on a level range, as the CLI does; a card's `zero_set_windage_bias_mil` dials the way its help says; `derive_dsf_point()` reaches the transonic ranges it refused. The wind shear models `"ekman_spiral"` and `"custom_layers"` now apply, as on the CLI, where they flew with no shear at all: a .308 launched at 10° to 2500 yd into a 10 mph headwind drifted 0 yd and now drifts -1.2951 yd at latitude 45 and +1.2951 yd at -45 (the wind aloft turns), and at 2° in a 10 mph crosswind its 1200 yd drift moves from -4.4077 to -4.6824 yd under `"ekman_spiral"` at either latitude. The new `wind_layers` input gives `"custom_layers"` its winds by height, as the CLI's `--wind-layer` (10 mph at the ground and 20 mph at 100 ft: -6.4038 yd at 1200 yd); the layers are the wind, so they are refused beside a wind speed or wind segments. `solve_trajectory()` with `wind_segments` and shear on now applies the shear, which it dropped: one 10 mph segment's 1200 yd drift at 2° moves from -4.4088 to -4.6828 yd under `"logarithmic"` and to -4.6467 yd under `"power_law"`.
> - **Newly erroring:** a ballistic coefficient given without its drag model, in every function that takes one (`bc_value` without `bc_type`, `bc` without `drag_model`); `"ekman_spiral"` without a `latitude` at least 5° from the equator, and `"custom_layers"` without `wind_layers`, with `enable_wind_shear = TRUE` (and such a profile in `wind_shear_at_altitude()`); a bare number as a target size (`"5"`; write `"circle:10"`). Unknown shear model names were already refused.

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
| **Windows** | `x86_64` | `.zip` | `install.packages("ballistics_0.54.0_windows-x86_64_R4.6.zip", repos = NULL, type = "win.binary")` |
| **macOS (Apple Silicon)** | `arm64` (M1–M4) | `.tgz` | `install.packages("ballistics_0.54.0_macos-arm64_R4.6.tgz", repos = NULL, type = "mac.binary")` |
| **macOS (Intel)** | `x86_64` | `.tgz` | `install.packages("ballistics_0.54.0_macos-x86_64_R4.6.tgz", repos = NULL, type = "mac.binary")` |
| **Linux** | `x86_64` | `.tar.gz` | `install.packages("ballistics_0.54.0_linux-x86_64-ubuntu24.04_R4.6.tar.gz", repos = NULL, type = "source")` |
| **Linux** | `aarch64` | `.tar.gz` | `install.packages("ballistics_0.54.0_linux-aarch64-ubuntu24.04_R4.6.tar.gz", repos = NULL, type = "source")` |

> **RStudio GUI:** You can also click **Tools → Install Packages… → Install from: Package Archive File (.zip; .tar.gz)** and browse to the downloaded file. (Note: on Linux, R's `type = "source"` invokes `R CMD INSTALL`, which automatically detects the precompiled binary tarball and unpacks it without compiling.)

### Option 3: Install from Source (Any OS / Architecture / R >= 4.2)

Requires a C compiler (Xcode CLT on macOS, `build-essential` on Linux, Rtools on Windows) and Rust (`rustc >= 1.71` from [rustup.rs](https://rustup.rs); on Windows also run `rustup target add x86_64-pc-windows-gnu`):

```r
# Directly from GitHub (requires Rust):
pak::pak("ajokela/ballistics-r")

# From a downloaded source tarball:
install.packages("ballistics_0.54.0.tar.gz", repos = NULL, type = "source")

# Or from a local checkout:
install.packages(".", repos = NULL, type = "source")
```

### Release & Local Build Scripts

- **GitHub Releases:** Pushing a version tag (e.g., `git tag v0.54.0 && git push --tags`) triggers `.github/workflows/release-binaries.yaml`, which builds, tests, checksums (`SHA256SUMS.txt`), and publishes binaries for **Windows `x86_64`**, **macOS `arm64`**, **macOS `x86_64`**, **Linux `x86_64`**, **Linux `aarch64`**, and the **universal source `.tar.gz`** across both R `release` and `oldrel-1`.
- **R-universe Registry:** Tracked via [`ajokela/ajokela.r-universe.dev`](https://github.com/ajokela/ajokela.r-universe.dev) and published at [https://ajokela.r-universe.dev](https://ajokela.r-universe.dev).
- **Local package build scripts:**
  - `./scripts/build-macos-binary.sh` — builds and verifies the universal source tarball and host macOS `.tgz`.
  - `./scripts/build-linux-binaries.sh` — builds and verifies Linux `aarch64` and `x86_64` binary `.tar.gz` packages via Docker (`rocker/r-ver`).

## Quick Start

For a guided tour with one load (units, zeroing, a trajectory, range cards, wind, moving targets, stability and groups), read the vignette [Getting started with ballistics](vignettes/ballistics.Rmd); installed from R-universe, `vignette("ballistics")` opens it.

To judge or design a rifle system (stability across twist and muzzle velocity, first-round hit probability, and how far the misses land), read [Is this rifle system precise?](vignettes/rifle-system.Rmd); `vignette("rifle-system")` opens it.

To see those tools on one real shot (truing a model to the rifle, a rangefinder's equivalent range against the slope, Coriolis, and the first-shot hit probability with the dial the hunter used and with the right one), read [First-shot hit probability: an elk at 720 yards](vignettes/elk-720.Rmd); `vignette("elk-720")` opens it.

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

The inputs list, `wind_conditions()`, `atmospheric_conditions()` and the Monte Carlo `params` take their fields by name, and a name no function reads warns when the list is flown, naming the field it most likely meant (`enable_spin_drift = TRUE` warns "Did you mean `use_enhanced_spin_drift`?"). Angles are in radians: an angle larger than a radian value can be (a wind direction over 2 * pi, a slope over pi / 2) warns that it looks like degrees.
