# ballistics 0.54.0

Built on engine 0.54.0. Each "now" number below was measured with this version, each "was"
with 0.53.0.

## Newly erroring calls

- `courtney_miller_plastic_tip()` stops when the tip cannot be part of the bullet: a tip at
  least as long as `total_length_inches`, a negative one, or one that is not a number. 0.53.0
  returned the Sg unchanged (1.728864 for a 178 gr .308, 1.40 in long, given a 1.40 in tip);
  it now gives the engine's reason, for example "courtney_miller_plastic_tip():
  tip_length_inches = 1.4 in with total_length_inches = 1.4 in: the plastic tip must be
  shorter than the bullet (its length includes the tip)". A tip of 0 still returns the Sg
  unchanged.
- `stability_report()` stops when `length` is 0, negative or not a number, as the CLI's
  `stability` now does: "stability_report(): length = 0 in: the bullet length must be greater
  than 0". 0.53.0 reported an Sg of 0.00 for a length of 0 and -4.54 for -1 in (178 gr .308,
  1:10 in twist, 2650 ft/s).

## Results that move

- **changed** Below 1120 ft/s Miller's velocity correction keeps its 1120 ft/s value (engine
  0.54.0; Miller 2005, Courtney & Miller 2012). Through 0.53.0 it kept falling below the speed
  of sound, so a subsonic load read less stable than it is. For a 300 BLK 220 gr .308, 1.5 in
  long, from a 1:8 in twist at 1000 ft/s, `stability_report()` gives Sg 2.05 and minimum
  twists of 9.4 and 11.5 in, where it gave 1.97, 9.2 and 11.2 in (the CLI's `stability`);
  `effective_sg()`, `stability_coefficient()` and `dynamic_stability_spin()` give 2.04932,
  where they gave 1.973349, and `advanced_stability()` 1.793442, where it gave 1.726956. A
  solve flies the same Sg: with G1 0.6, a 1.5 in sight height and a 100 yd zero, the 200 yd
  spin drift (`use_enhanced_spin_drift = TRUE`) goes from 1.654107 to 1.693707 in and the
  aerodynamic jump in a 10 mph wind from the right from 0.4004517 to 0.4080489 MOA. Launches
  at 1120 ft/s or faster do not move.
- **changed** `aerodynamic_jump()` and `crosswind_jump_sensitivity()` run the jump every
  solve flies: Litz's estimator on the bullet's Miller Sg (engine 0.54.0). They ran an older
  heuristic no solver used, which gave about a seventh of the solver's jump and barely moved
  with the twist. For a 175 gr .308 at 2650 ft/s in a 10 mph wind from the right, the jump
  at 1:8, 1:10 and 1:14 in twist goes from 0.0722, 0.0704 and 0.0683 MOA to 0.6008, 0.4649
  and 0.3466 MOA with the new `bullet_length_m` at 1.24 in (the jump `solve_trajectory()`
  flies for that bullet), or 0.6184, 0.4767 and 0.3533 MOA with the length left out (the
  engine's estimate, 1.222 in). `crosswind_jump_sensitivity()` at 1:10 goes from 0.0154 MOA
  per m/s to 0.1040 with the 1.24 in length, 0.1066 without it. The list's
  `magnus_component_moa` and `yaw_component_moa` are now 0: they split the old heuristic's
  jump 80/20, and Litz's estimator has no such parts.
- **changed** `integrate_trajectory()`'s `params$enable_spin_drift = TRUE` adds Litz's spin
  drift, `1.25 (Sg + 1.2) t^1.83` inches, to `z` at every row, with the launch Sg as
  `effective_sg()` forms it (engine 0.54.0). Through 0.53.0 it added nothing and only turned
  the Magnus force off, which it still does, as in every solve. A 175 gr .308, 1.24 in long,
  from a 1:10 in twist, G7 0.262 at 2650 ft/s launched level, ends 0.284408 m right at 900 m,
  where it ended at 0.
- **changed** The `zero_crossing` flag of `solve_trajectory()`'s `sampled_points` and of
  `sample_trajectory()` is found on the solver's dense trajectory and marks the sample
  nearest each crossing (engine 0.54.0). It was found only where the drop changed sign
  between two samples, so two crossings inside one interval were both missed. For 168 gr, G1
  0.475 at 2700 ft/s, sampled every 100 yd: with a 2 in sight height and a 100 yd zero, the
  100 yd sample is flagged `zero_crossing,apex`, where no sample was flagged (the crossings
  are at 77.46 and 99.66 yd); with a 2 in sight height and a 200 yd zero, the flags move from
  the 100 and 200 yd samples to the 0 and 200 yd ones (crossings at 37.30 and 200.00 yd).
  Distances, drops, drifts and times do not move. A zero at the very end of a sampled flight
  (a maximum range equal to the zero distance), which the drop's sign found only by chance, is
  always found: a flight that ends within the zero search's 0.1 mm of the line of sight counts
  its last point as a crossing.
- **changed** A printed `radial_dispersion()`, and the printed `dispersion` of a
  `run_monte_carlo()` result, end with a row for the 90 % confidence interval of sigma, and
  `export_a7p()`'s `not_carried` has 34 entries, where it had 33: the new
  `plastic_tip_length`, which the format cannot hold.

## New warnings

- `run_monte_carlo()` and `run_monte_carlo_adaptive()` warn when more than half the trials
  fall short of a `params$target_distance` you gave, the rule the CLI's `monte-carlo` prints
  its note by (engine 0.54.0's `MONTE_CARLO_SHORTFALL_NOTE_ABOVE`). Nothing zeroes the rifle
  in a run: each trial is launched at the inputs' `muzzle_angle` (level when the list sets
  none) from a bore 1.5 m above the ground. A 175 gr .308, G7 0.262 at 2650 ft/s, launched
  level, lands about 440 yd out, so every trial misses a 600 yd target; 0.53.0 returned the
  misses without a word. It now warns, in the run's units: "run_monte_carlo(): 100.0 % of the
  trials fell short of the target distance, 600 yd: each is launched from a bore 4.9 ft above
  the ground at muzzle_angle 0 (level), with no zero solved, and a trial that reaches the
  ground first is a miss. Zero the rifle at the target first, as the CLI's monte-carlo
  --auto-zero does: inputs$muzzle_angle <- calculate_zero_angle(inputs, 600, units =
  "imperial"). Or raise the bore with inputs$muzzle_height." Zeroed at 600 yd, every trial
  arrives and nothing warns. The adaptive run is metric, so it warns in metres.

- An angle the package takes in radians warns when it is larger than it can be, because that
  is what an angle in degrees looks like. A direction warns over a full turn (2 * pi): the
  inputs list's `wind_angle` and `shot_azimuth` and its `wind_layers` `direction`, a
  `wind_conditions()` list's `direction`, `run_monte_carlo()`'s `base_wind_direction` and
  `wind_direction_std_dev`, and `compute_wez()`'s `wind_direction` and `wind_direction_std`.
  A slope, launch angle, cant or aim offset, or the SD of one, warns over a quarter turn
  (pi / 2): `shooting_angle`, `muzzle_angle`, `cant_angle` and `azimuth_angle`, the Monte
  Carlo `angle_std_dev` and `azimuth_std_dev`, and `compute_wez()`'s `angle`, `angle_std`
  and `cant`. Every function that flies an inputs list checks it, whenever it was set. In
  0.53.0, `wind_angle = 90` flew 90 radians with no message: a wind from 116.6 degrees, 89%
  of a full crosswind plus a tailwind. For a 175 gr G7 0.262 load at 2650 fps in a 10 mph
  wind with a 100 yd zero, the 1000 yd drift was 85.91 in instead of the 96.57 in of a wind
  from the right (`pi / 2`). The value still flies as given; `suppressWarnings()` silences
  the warning, and under `options(warn = 2)` it is an error. An angle in degrees small
  enough to be a legal radian value (a 1 degree cant) cannot be told apart and does not
  warn. `integrate_trajectory()`'s `params$shooting_angle` warns the same way.
- A list flown with a name no function reads warns, naming the name and the field it most
  likely meant. In 0.53.0 such a name was dropped without a word, so the call flew as if it
  were not there. For a 175 gr G7 0.262 load at 2650 fps (1.24 in, 1:10 in twist, 1.5 in
  sight height, 100 yd zero, imperial), `enable_spin_drift = TRUE` in the inputs list gave
  a 1000 yd drift of 0 in, where `use_enhanced_spin_drift = TRUE` gives 11.69 in; it now
  warns "The inputs list has `enable_spin_drift`, which no function reads, so it does
  nothing. Did you mean `use_enhanced_spin_drift`?". A 10 mph wind list with
  `angle = pi / 2` drifted 0 in, where `direction = pi / 2` drifts -96.57 in, and an
  atmosphere list with `altitude_ft = 9000, temperature = 25` flew 25 °F air at sea level
  (1139.23 ft/s at 1000 yd, against 1507.74 ft/s with `altitude = 9000`). The check covers the inputs list in every function that flies
  one, `wind_conditions()` and `atmospheric_conditions()` lists, the `atmosphere` of
  `fast_integrate()`, `compute_derivatives()`, `aerodynamic_jump_launch_offset()`, `air_at()`
  and `integrate_trajectory()` (which also read `temperature_c`, `pressure_hpa`,
  `altitude_m` and `density_kg_m3`), the Monte Carlo
  `params` and the adaptive Monte Carlo's `convergence`, and `integrate_trajectory()`'s
  `params`. A name the function takes as its own argument (`max_range` or `auto_zero` in the
  inputs list, `seed` or `wind_direction_std_dev` in `params`) says to give it there;
  `caliber_inches` and `weight_grains`, which every solve derives from `bullet_diameter` and
  `bullet_mass`, say so. Names are matched as written, so `Muzzle_Velocity` warns too. The
  list still flies as given; `suppressWarnings()` silences the warning.

## New

- **Plastic tips** (engine 0.54.0). `ballistic_inputs(plastic_tip_length = )` is the tip's
  length, part of `bullet_length`, in the list's length unit (inches imperial, metres
  metric). Every function that flies an inputs list applies the Courtney & Miller correction
  (2012, arXiv:1410.5340) to the Miller Sg with it, which takes the bullet's moment of inertia
  from its metal length, so a tip raises the Sg and the spin drift. For a 178 gr .308, 1.40
  in long with a 0.12 in tip, from a 1:10 in twist at 2650 ft/s, `effective_sg()` goes from
  1.728864 to 2.049648 and the 1000 yd spin drift (G7 0.24, 1.5 in sight height, 100 yd zero)
  from 10.2878 to 11.4146 in. `stability_report(plastic_tip_length = )` reports 2.05 and
  minimum twists of 11.7 and 14.3 in, against 1.73, 10.7 and 13.1 untipped, the CLI's
  `stability --plastic-tip-length 0.12`. `integrate_trajectory()`'s `params$plastic_tip_length`
  (m), `solve_request_v1(plastic_tip_length_m = )`, `aerodynamic_jump()`'s and
  `crosswind_jump_sensitivity()`'s `plastic_tip_length_m`, and a saved profile's
  `plastic_tip_length` (read by `validate_profile()`) take it too. A tip needs the bullet's
  length and must be at least 0 and shorter than it; otherwise the call stops with the
  engine's reason, in the caller's names and units: "plastic_tip_length = 1.5 in with
  bullet_length = 1.4 in: the plastic tip must be shorter than the bullet (its length
  includes the tip)". `courtney_miller_plastic_tip()` gives the same Sg as the inputs field.
  `advanced_stability()`'s `has_plastic_tip` still does nothing; pass its Sg to
  `courtney_miller_plastic_tip()` (its "hunting" Sg of 1.593477 for that bullet becomes
  1.889140).
- **A confidence interval for sigma** (engine 0.54.0). `radial_dispersion()` and the
  `dispersion` of a `run_monte_carlo()` result give `sigma_confidence` (0.9 by default),
  `rayleigh_sigma_lower` and `rayleigh_sigma_upper`, the chi-square interval for the true
  Rayleigh sigma with 2(n - 1) degrees of freedom. `radial_dispersion(sigma_confidence = )`
  asks for another level. For the ten shots of `?radial_dispersion` the sigma of 0.5180 in
  lies between 0.4034 and 0.7072 in at 90 %, 0.3860 and 0.7554 in at 95 %. The three fields
  follow `rayleigh_sigma`, so code that reads either list by position past it must move.
- **Exact line-of-sight crossings** (engine 0.54.0). With sampling, `solve_trajectory()`
  returns `line_of_sight_crossings_m` (`line_of_sight_crossings_yd` in imperial), the
  distances where the path crosses the line of sight, ascending, found on the dense
  trajectory; `sample_trajectory()` returns them as the attribute
  `line_of_sight_crossings_m` of its data frame. These are the distances to quote; the flags
  only mark the nearest sample.
- `aerodynamic_jump()` takes `bullet_length_m` and `plastic_tip_length_m`, and
  `crosswind_jump_sensitivity()` `bullet_length_m`, `plastic_tip_length_m` and
  `air_density_kg_m3`, each appended after the existing arguments. `spin_rate_rad_s`,
  `barrel_length_m` and `initial_yaw_rad`, which Litz's estimator does not use, now default
  to `NULL` and warn when given; `aerodynamic_jump()` no longer needs `spin_rate_rad_s`.
  Calls that pass them, by name or by position, still run.

## Vignettes

- **new** "First-shot hit probability: an elk at 720 yards" (`vignette("elk-720")`) works
  through a real hunt a reader sent: a .300 Win Mag shot 720 yd downhill at 25 °F, dialled
  3.4 mil up and 0.87 mil right for the 690 yd the rangefinder called. It trues the muzzle
  velocity to the hunter's own check (2940.8 ft/s, against the published 2925, makes a
  level 690 yd need 3.4 mil) and shows `true_velocity()`'s answer for a rifle zeroed in the
  check's air (2949.2 ft/s); takes the slope from the two elevations (8.92° down) and the
  engine's equivalent range (712.5 yd, not 690); finds the hold the shot needed (3.593 mil,
  3.628 with Coriolis at an assumed 40° N) and where the dial put the group (5.00 in low and
  3.09 in right, 5.91 in low and 4.19 in right with Coriolis); and gives the first-shot hit
  probability on 12 in and 18 in circles for the right dial, his elevation alone and his
  dial as flown, with five-shot groups of 1 and 2 MOA (each converted to a per-axis SD by
  simulating the five-shot extreme spread) and a wind call off by 1 and 2 mph (for a 1 MOA
  group and 1 mph: 85.1 %, 37.6 % and 25.1 % on the 12 in circle, 98.6 %, 79.6 % and 65.3 %
  on the 18 in). It says what the engine cannot know: how the rangefinder computed 690 yd,
  and where exactly the elk stood. "Getting started" and "Is this rifle system precise?"
  link to it.
- Both group plots in "Getting started" and "Is this rifle system precise?" plot height
  above the aim point on an ordinary axis, labelled "Horizontal from aim (in, right +)" and
  "Vertical from aim (in, up +)", so a low shot plots low. They put inches below aim on a
  reversed axis, which read as a mislabel. In "Is this rifle system precise?" the sentence
  after the 4000-group table names the 10-shot paper group its R95 comes from, a line under
  the table says what its two columns are, the impacts paragraph says `x` is always 0 (each
  shot is measured on the plate), and both vignettes say their chunks run in order, from the
  top, in one session.
- "Is this rifle system precise?" gives the 90 % confidence interval for the ten-shot paper
  group's sigma (0.40 to 0.71 in, about the estimate of 0.52 in) and so for its R95 (0.99 to
  1.73 in), and its printed groups show the interval's row. No other printed number in the
  three vignettes moves on engine 0.54.0; the elk vignette is unchanged.

## Help pages

- `?solve_trajectory` and `?sample_trajectory` no longer say a crossing is found only where
  the drop changes sign between two samples (0.53.0's rule; see "Results that move").
- `?effective_sg`, `?stability_coefficient`, `?dynamic_stability_spin`,
  `?advanced_stability` and `?stability_report` give the 1120 ft/s floor;
  `?courtney_miller_plastic_tip` says which Sg it corrects (Miller's 1.73 to 2.05, the
  advanced "hunting" path's 1.59 to 1.89, a factor of 1.186 for the tipped 178 gr .308) and
  cites Courtney & Miller (2012); `?validate_profile` and `?export_a7p` list
  `plastic_tip_length`.
- `?run_monte_carlo` has a "Far targets" section: nothing zeroes the rifle in a run, so a far
  target is out of reach from a level bore, and the remedy is `calculate_zero_angle()`.
- `?integrate_trajectory` lists `ground_threshold` among the `params` it reads, and
  `?ballistic_inputs`, `?wind_conditions`, `?atmospheric_conditions` and
  `?run_monte_carlo` say that a name no function reads warns.
- `?bc5d_table_load` says that in WebAssembly (webR), where the engine has no path cache,
  `verified = TRUE` gives the file the same header, checksum and caliber checks and reads
  it on every call.

## Builds

- R-universe's WebAssembly (webR) and Windows arm64 builds failed in 0.52.0 and 0.53.0, so
  neither had a binary. WebAssembly: `bc5d_table_load(verified = TRUE)` called the engine's
  BC5D path cache, which the engine leaves out on wasm32, so the package did not compile;
  on wasm32 it now reads and checks the file without the cache. Windows arm64: pest 2.9.3
  and later, which the engine reaches through ndarray-npy, pulls in stacker and psm, whose
  build scripts compile C for the build host, and that runner's host has no MSVC headers.
  The package holds pest below 2.9.3, so no crate in its build compiles C. Both now build:
  the WebAssembly binary passed its check, and the Windows arm64 one compiled and ran the
  tests. One test failed there: it compared a `calculate_lead()` time of flight with the
  CLI's to the last bit, which that platform's libm rounds differently (0.67676926867822633 s
  against 0.67676926867822629 s). It and the one `lead_table()` test that compared to the
  last bit now allow 1e-12.

# ballistics 0.53.0

## Newly erroring calls

- `run_monte_carlo()` and `run_monte_carlo_adaptive()` with a base wind in `params`
  (`base_wind_speed` / `base_wind_direction`) and an inputs list that names `wind_speed` or
  `wind_angle` stop with "give the base wind once: either params$base_wind_speed /
  params$base_wind_direction or the inputs' wind_speed / wind_angle, not both". In 0.52.0
  the list's wind was dropped, so the call flew `params`' wind alone.
- `integrate_trajectory(method = "Euler")` stops with "integrate_trajectory() has no Euler
  method: the engine's integration kernel runs "RK45" and "RK4" only". In 0.52.0 it ran RK45
  and returned RK45's rows under the name Euler. For Euler steps, solve with
  `solve_trajectory()` and `use_rk4 = FALSE` in the inputs. The methods are now `"RK45"` (the
  default) and `"RK4"`.
- `wind_at_position()` gives the wind the trajectory solvers fly (engine 0.53.0's
  `try_get_wind_at_position()`), so a shear it cannot fly stops, in the engine's words:
  `"ekman_spiral"` without the new `latitude_deg` ("wind shear model ekman_spiral needs the
  latitude: ..."; 0.52.0 gave the logarithmic wind at every height), `"custom_layers"`
  without the new `wind_layers` ("... needs at least one wind layer; set wind_layers"; 0.52.0
  gave the segment's wind), and layers beside a segment that blows or with another model. An
  unknown model name is still an error, now in the engine's words: "unknown wind shear model
  'garbage': the models are none, logarithmic, power_law, ekman_spiral and custom_layers".

## Renamed arguments

- **changed** `calculate_cep()`, `confidence_ellipse()` and `sample_points_for_viz()` take each
  shot's position as `x` (sideways) and `y` (vertical), in any one unit. The old names
  `wind_drift` and `drop` read like a trajectory's outputs at a series of ranges, which these
  are not. They still work, with a warning (class `"deprecatedWarning"`) naming the new ones,
  and give identical results; calls that pass the positions by position are unchanged and do
  not warn. `sample_points_for_viz()` still returns the columns `wind_drift` and `drop`.
  `radial_dispersion()`, new in this version, takes `x` and `y` only.

## Results that move

Engine 0.53.0 and this version's fixes move these results. Each "now" number is what the 0.53.0
CLI prints for the same shot where it has the command.

- **changed** `stability_report()` flies standard air at `altitude` when `temperature` and
  `pressure` are left out, as the CLI's `stability` does: both now default to `NULL`, the
  ICAO standard value at `altitude`. In 0.52.0 they defaulted to 59 F and 29.92 inHg (15 C
  and 1013.25 hPa) at any altitude, so `altitude` alone changed nothing. For 175 gr, 1.24 in,
  1:10 in twist and 2650 ft/s at `altitude = 5000`, Sg goes from 2.42 to 2.80 and the
  minimum twists for Sg 1.5 and 1.0 from 12.7 and 15.5 in to 13.7 and 16.7 in, the CLI's
  `stability --altitude 5000`. A temperature or pressure you give is flown as given.
- **changed** Card requests without a pressure (`range_table()`, `come_ups()`,
  `wind_card()`, the bridge's card service) and `compare_loads()` fly 1013.25 hPa, engine
  0.53.0's omitted imperial pressure, where they flew 29.92 inHg (1013.2079 hPa). For 168 gr,
  G1 0.475 at 2700 ft/s zeroed at 100 yd, the 600 yd elevation goes from 4.3487383 to
  4.3488237 mil and the velocity from 1678.519 to 1678.483 ft/s (printed 1679 and now 1678);
  a 10 mph crosswind's hold from -1.4697245 to -1.4698009 mil. A `compare_loads()` row moves
  in its last printed digit (57.85 to 57.86 in at 500 yd for 175 gr G7 0.262 at 2650 ft/s).
  Pass `pressure = 29.92` for the old air.
- **changed** `true_velocity()`, `correct_chrono_velocity()` and
  `multi_observation_truing()` fly an omitted pressure as 1013.25 hPa, as the CLI's
  `true-velocity` does; the binding filled in 29.92 inHg. With a G1 0.475 168 gr .308,
  `correct_chrono_velocity(2650, screen_distance_m = 3.048)` goes from 2656.39433 to
  2656.39460 ft/s, and the joint fit of drops 1.15, 3.65 and 6.7 mil at 300, 600 and 900 yd
  from BC 0.9174211 to 0.9174593.
- **changed** `true_velocity()` finds the velocity that reproduces the measured drop
  (engine 0.53.0 reads the drop exactly at the range; it read it at the first integration
  step past it). 3.65 mil at 600 yd with G1 0.475, 168 gr, goes from 2906.25 to
  2901.90 ft/s; 4.9 mil with G7 0.243 from 2568.42 to 2561.23 ft/s.
- **changed** Every unit conversion uses its exact constant: m/s to ft/s is 1 / 0.3048
  (engine 0.53.0; it was 3.28084) and the inch of mercury 33.86388640341 hPa, in the engine
  and in this package, which used 33.863886666667 (inputs lists, atmospheres, the truing
  functions' metric pressure) and 33.8639 (`unit_convert()` from hPa to inHg, the dope card
  PDF's header). Results move in their last digits, about 1e-8 relative: the time of flight
  to 600 yd for 168 gr G1 0.475 at 2700 ft/s goes from 0.847055138 to 0.847055124 s, and
  `unit_convert(1013.25, "pressure", "from_metric", "imperial")` from 29.9212436 to
  29.9212556 inHg. A dope card PDF given no pressure heads its standard air with DA 0 ft,
  where it read DA 1 ft. A wind segment's `speed_kmh` is converted at exactly 1/3.6 m/s per
  km/h where the integration kernel used 0.2777778: a 36 km/h segment is 10 m/s in
  `wind_at_position()`, where it was 10.0000008.
- **changed** `integrate_trajectory(method = "RK45")`'s last row is the state the flight
  ended in, at `t_span[2]` or below `ground_threshold` (engine 0.53.0). It was the last row
  saved every `target_distance_m / 50`: for a G1 0.475 bullet launched at 823 m/s and flown
  for 1.5 s, the last row moves from 835.468 m (at 1.4905 s) to 839.179 m (at 1.5 s).
- **changed** Printing a `run_monte_carlo()` result gives each SD as the population SD, as the
  CLI's `monte-carlo` summary does; it gave the sample SD (n - 1). A seeded 200-trial run's
  impact-velocity SD prints 19.89 m/s, the CLI's Std Dev Velocity, where it printed 19.94.
- **changed** `use_bc_segments = TRUE` in an inputs list without a BC ladder
  (`bc_segments_data`) flies the velocity-BC ladder the engine estimates from the bullet on
  every path (engine 0.53.0): `solve_trajectory()`, `ballistics_solver()`, `fast_integrate()`,
  `calculate_zero_angle()`, `calculate_lead()` and the other functions that fly an inputs list
  through `TrajectorySolver` or `fast_integrate`. In 0.52.0 those flew the plain BC there; the
  RK45 kernel (the CLI's `trajectory --use-bc-segments`, `integrate_trajectory()`) already flew
  the ladder. For 140 gr, .264 in, G7 0.326 at 2710 ft/s, 1.5 in sight height, zeroed at 100
  yd: the velocity at 500 yd goes from 2051.11 to 2044.72 ft/s (`solve_trajectory()`,
  `ballistics_solver()` and `fast_integrate()` alike), the drop at 1000 yd from 319.04 to
  321.07 in, `calculate_lead()`'s time of flight to 1000 yd from 1.495124 to 1.502201 s and the
  600 yd zero from 5.034 to 5.044 mrad. The CLI's `trajectory --use-bc-segments` gives 2044.81
  ft/s and 321.04 in, the difference being its RK45 integrator. `use_bc_segments = FALSE` is
  unchanged.
- **changed** The `zero_crossing` flag of `solve_trajectory()`'s `sampled_points` and of
  `sample_trajectory()` marks the sample nearest each crossing of the line of sight (engine
  0.53.0); it marked the first sample past it. Distances, drops, drifts and times do not move.
  For 168 gr, G1 0.475 at 2700 ft/s, 1.5 in sight height, zeroed at 200 yd and sampled every
  100 yd, the flags move from the 100 and 300 yd samples (the latter 8.44 in low) to the 0 and
  200 yd ones, the samples the CLI's `trajectory --sample-trajectory` flags. A crossing is
  still found only where the drop changes sign between two samples, so a coarse interval can
  miss both: zeroed at 100 yd with a 2 in sight height and sampled every 100 yd, the bullet
  crosses twice before the 100 yd sample, which is 0.0024 in low, and no sample is flagged.

## The inputs list's air and wind are flown

- **changed** The air and wind an inputs list names (`altitude`, `temperature`, `pressure`,
  `humidity_percent` or `humidity`, `wind_speed`, `wind_angle`) are flown when the function's
  own `atmosphere` or `wind` argument is left out. In 0.52.0 they were dropped: the call flew
  standard sea-level air and no wind, whatever the list said. An argument that is given is
  still flown instead of the list's, as in the Python binding. A `temperature` or `pressure`
  in the list is a reading and flies as given; one left out is the standard value at the
  list's `altitude`. This changes `solve_trajectory()` (and its `auto_zero`),
  `calculate_zero_angle()`, `calculate_zero_range()`, `calculate_lead()`,
  `ballistics_solver()`, `apply_dsf_trajectory()`, the base wind of `run_monte_carlo()` and
  `run_monte_carlo_adaptive()` (their air already came from the list), and the kernels
  `fast_integrate()` (the list's wind blows over the whole flight when `wind_segments` is left
  out), `compute_derivatives()` (when `wind_vector` is left out) and
  `aerodynamic_jump_launch_offset()`. `solve_trajectory_mc()` and
  `adjusted_muzzle_velocity()` already read the list and are unchanged. A list without air or
  wind gives the same numbers as before. From a run of 0.52.0 against this version (175 gr,
  G7 0.262, 2650 ft/s, 1.5 in sight height, `units = "imperial"`, zeroed at 100 yd):
  - `temperature = 95, pressure = 25.5, altitude = 5000, humidity_percent = 20`: at 600 yd
    the drop below the line of sight goes from 96.8171 to 89.6307 in and the velocity from
    1715.31 to 1878.58 fps, the numbers `atmosphere = atmospheric_conditions(95, 25.5, 20,
    5000)` gave in 0.52.0. The 300 yd zero goes from 2.510071 to 2.444458 mrad, and
    `calculate_lead()`'s time of flight to 500 yd from 0.676769 to 0.652345 s.
  - `wind_speed = 10, wind_angle = pi / 2` (10 mph from the right): the drift at 600 yd goes
    from 0 to -29.1533 in. `wind_speed = 40, wind_angle = 0` (a 40 mph headwind) moves the
    300 yd zero from 2.510071 to 2.520752 mrad.
  - With the same air and wind and the CLI's 60 in muzzle height, the 500 yd point matches
    `ballistics trajectory --temperature 95 --pressure 25.5 --altitude 5000 --humidity 20
    --wind-speed 10 --wind-direction 90 --muzzle-height 60` to every digit it prints: 1997.335
    fps, 0.6523309 s, 5.422 in high, 15.188 in left.
- **changed** `effective_sg()` and `stability_coefficient()` read the list's air too: their
  temperature and pressure arguments now default to `NULL`, which means the list's
  `temperature` and `pressure` (or the standard values at its `altitude`), or 15 °C and
  1013.25 hPa when the list names none. A temperature or pressure you pass still wins, value
  by value. For the 175 gr bullet, 1.24 in long, 1:10 in twist, a list with
  `temperature = -10, pressure = 850` gave Sg 2.415598 (sea-level air) and now gives 2.629706.

## Zeroing

- **changed** `calculate_zero_angle()` zeroes at the list's `target_distance` when its own
  `target_distance` is left out, as `solve_trajectory(auto_zero = TRUE)` already did; an
  argument that is given still wins. In 0.52.0 it ignored the list. For 175 gr, G7 0.262,
  2650 ft/s, 1.5 in sight height and `target_distance = 200` in imperial, the angle goes from
  1.136780 mrad (a 100 yd zero) to 1.714325 mrad, the 1.71 mrad of `ballistics zero
  --target-distance 200`. Its `target_distance` argument now defaults to `NULL`.
- **changed** Without a `target_distance` in the list or the call, both zero at 100 yd in
  imperial and 100 m in metric, as the CLI's zero distance. `solve_trajectory(auto_zero =
  TRUE)` zeroed at 100 m (109.36 yd) in imperial too: for the load above without a
  `target_distance`, the bullet now crosses the line of sight at 100.02 yd (was 109.47 yd) and
  drops 59.855 in at 500 yd (was 59.223 in). Metric does not change, nor does a list that
  names its `target_distance`.

## Drag

- **fixed** A `drag_table()` handle is a `custom_drag_table` wherever a data frame is: in an
  inputs list (`solve_trajectory()`, `calculate_zero_angle()`, `ballistics_solver()`,
  `run_monte_carlo()` and the other functions that fly one), in `integrate_trajectory()`'s
  `params`, `compute_wez()` and a `compare_loads()` load. It flies the numbers of its
  `$as_data_frame()`. In 0.52.0 each refused it with "Expected a named R list". Any other
  value now names the argument: "custom_drag_table must be a drag_table() handle, a
  data.frame with the columns mach and cd, or a list of mach_values and cd_values".
- **changed** `bc_segments_data` is flown when given, as the CLI's `--bc-segment` (which
  implies `--use-bc-segments`), in an inputs list and in `integrate_trajectory()`'s `params`.
  In 0.52.0 it was flown only with `use_bc_segments = TRUE` and otherwise dropped without a
  word. For the load above zeroed at 100 yd, with G7 0.24 below 1800 ft/s, 0.255 to 2400 ft/s
  and 0.262 above, the drop at 1000 yd goes from 387.268 in (the plain 0.262) to 396.342 in.
  `use_bc_segments = FALSE` still flies the plain BC.
- **new** A `compare_loads()` load (a list) takes the rest of a saved profile's drag, as the
  CLI's `compare --profile` flies it: `use_bc_segments` (the schedule the solver estimates
  from `bc`), `bc_reference_standard` (`"icao"` or `"asm"`) and `dsf_points` (a
  `dsf_table()` handle or a data frame of `mach` and `dsf`). In 0.52.0 they were ignored and
  the load flew its plain BC. For 175 gr G7 0.262 at 2650 ft/s, 59 F, 29.92 inHg and a 10 mph
  crosswind, the 1200 yd drop is 657.66 in plain, 669.98 in with `use_bc_segments`, 669.29 in
  with `"asm"` and 679.99 in with DSF 1.04 at Mach 0.9 and 1.02 at Mach 1.0, the CLI's numbers
  for the same profiles. `notes` names a load's DSF table, and says when the estimator, which
  knows G1 and G7 only, estimates another model's schedule as G1.
- **changed** `recommend_bc_family()` and `analyze_bc_segments()` try the CLI's candidates,
  G1 and G7, by default; 0.52.0 also tried G8. For G1 bands of 0.45 (2000 to 2500 ft/s) and
  0.475 (2500 to 3000 ft/s) the recommendation goes from G8 to G7 (BC 0.231894), as
  `ballistics bc-convert` recommends. `candidates = c("G1", "G7", "G8")` gives the old set.

## Fits, profiles and messages

- **fixed** `estimate_bc(units = "imperial")` gives `rms_error` in the unit of the points,
  inches for drops and ft/s for velocities, as the CLI's Fit RMS. 0.52.0 gave metres and m/s:
  for drops of 14.83, 59.85 and 145.63 in at 300, 500 and 700 yd it reported 9.844e-05 and
  now reports 0.003877 in (the CLI prints 0.004 in); for velocities of 2650, 2154.7 and
  1715.3 ft/s at 0, 300 and 600 yd, 0.005777 became 0.018943 ft/s (the CLI's 0.019 fps).
  Metric does not change.
- **fixed** A metric profile without `temperature` or `pressure` is read as 15 C and
  1013.25 hPa. 0.52.0 filled in the imperial 59 and 29.92, read as 59 C and 29.92 hPa, so
  `validate_profile()` called it invalid (impossible air) and `export_a7p()` stopped with
  "pressure: 29.92 hPa is outside what .a7p accepts". Both now take it, and the file
  carries 15 C and 1013.3 hPa. Imperial profiles still default to 59 F and 29.92 inHg.
- **fixed** `export_a7p()` reports each rounding once; the muzzle velocity's was listed twice.
- **fixed** `profile_optic()` errors name the profile's fields (`elevation_travel_up_mil`,
  `hold_bound_down_mil`, `elevation_click`, ...), not the CLI's flags (`--travel-up`,
  `--hold-down`, `--elevation-click`).
- **fixed** An error message with a percent sign prints as written. 0.52.0 garbled the text
  after it, for example "(0.5 = 50 nan sensor reading ..." from
  `validate_relative_humidity(45, is_fraction = TRUE)` and "(0.5 = 50 ):" from
  `tolerance_envelope()`; they read "(0.5 = 50 %; a sensor reading ..." and "(0.5 = 50 %):".
- **fixed** `derive_dsf_point()` refusing a supersonic point names the R functions to use
  ("calibrate the muzzle velocity first with true_velocity() or uncertainty_truing(), then
  derive DSF points at Mach 1.20 or below") instead of "use true.fit".
- **fixed** The handle methods that change their handle return invisibly, so they no longer
  print `NULL` at the console: `$push()` of `welford()`, `$update()` and `$update_batch()` of
  `confidence_sequence()`, `$set()` of `terminal_canvas()` and `$set_max_range()`,
  `$set_time_step()`, `$set_wind_segments()` and `$set_atmo_segments()` of
  `ballistics_solver()`.
- `integrate_trajectory()`'s help says which rows each method returns: RK4 a row per step up
  to `t_span[2]`; RK45 a row every `target_distance_m / 50` downrange (20 m by default), the
  target crossing, and the state the flight ends in.

## Miss radii

- **new** `radial_dispersion(x, y)` gives a group's miss radii about its own
  centre, as Ballistipedia and the `mcgs` tool report a group (engine 0.53.0's
  `monte_carlo::radial_dispersion`). It gives the measured mean radius, R50 (the CEP, equal
  to `calculate_cep()` bit for bit), R90, R95 and R99, beside the Rayleigh (circular normal)
  figures fitted to every shot and their sigma, Ballistipedia's unbiased estimate. Its fields
  are those of the CLI's `monte-carlo -o json` `dispersion` object, in the units of the
  input. `measured_supported` says which measured percentiles have at least 10 shots beyond
  them: R50 needs 20 shots, R90 100, R95 200 and R99 1000. The print method marks the others
  with `*`: on a small group a measured R90 to R99 runs low, not just noisy (over 10-shot
  circular groups the measured R99 averages 0.724 of the true R99, the Rayleigh R99 1.000),
  so read the Rayleigh figure there. It refuses `NA`, `NaN`, infinite, mismatched and
  single-shot input.
- **new** `run_monte_carlo()` returns `dispersion`, the miss radii of the shots that reached
  the target plane about their own centre (`radial_dispersion()`'s fields, metres, lateral
  as x and vertical as y), the CLI's `monte-carlo -o json` `dispersion` object: for the same
  seed and inputs the two agree to the last digit. It is `NULL` when fewer than two shots
  arrive. The print method gives R50 and R95 from it. `run_monte_carlo_adaptive()` and
  `solve_trajectory_mc()` keep running totals rather than each shot, so they have none.

## Aerodynamic jump

- **new** `crosswind_jump_sensitivity()` and `aerodynamic_jump()` take the twist as
  `twist_rate_inches`, inches per turn, as every other twist argument in the package does.
  It is converted with the bullet's diameter: `twist_rate_calibers = twist_rate_inches *
  0.0254 / caliber_m`. Give it or `twist_rate_calibers`, not both; the new argument comes
  last, so calls that pass `twist_rate_calibers` by name or by position give the same numbers
  as before. `crosswind_jump_sensitivity()` with neither stops with "needs the barrel twist";
  `aerodynamic_jump()` with neither keeps its 32.5-caliber default. The help examples use
  `twist_rate_inches`.

## Moving targets

- **new** `calculate_lead()` gives the CLI `lead`'s output options. It adds `lead_smoa` and
  `lead_iphy` (shooter's MOA and inches per hundred yards, the same number) to every result,
  after the fields it had, whose names and values do not change (0.677 s and 3.309 mil for a
  5 mph crossing target at 500 yd with 175 gr G7 0.262 at 2650 ft/s, the CLI's `lead`; 11.911
  SMOA). New arguments, each as the CLI's flag of the same name: `windage_cf`, the scope's
  windage tracking correction factor, strictly between 0.5 and 1.5, divides every angular lead
  and the clicks but not the linear lead (`windage_cf = 0.97` gives 3.411 mil);
  `windage_click_value` (such as `"0.25moa"`) adds `lead_clicks`, the lead in whole turret
  clicks (47 there); `target_length` (inches in imperial, mm in metric) adds `bodies`, the
  lead in target lengths (1.99 for a 30 in target).
- **new** `lead_table()` is the CLI `lead`'s table: a row per range from `start` to `end` by
  `step` (100 to 600 by 100 by default), with the columns of `lead -o csv`, the dial column in
  `adjustment_unit` (`"mil"`, `"moa"`, `"smoa"`, `"iphy"` or `"clicks"`, which needs
  `windage_click_value`), and `bodies` with `target_length`. A range it cannot solve carries
  its error, as the CLI prints it. It is a separate function so `calculate_lead()` keeps
  returning one list. Every row matches the CLI's to the digits it prints: in 1/4 MOA clicks
  the 100 to 600 yd leads of the load above are 39, 41, 42, 44, 46 and 47 clicks.

## Wind

- **new** `wind_at_position()` takes `latitude_deg`, for `"ekman_spiral"`, and `wind_layers`,
  for `"custom_layers"` (a `data.frame` of `altitude_m`, `speed_mps` and `direction_deg`, as
  `fast_integrate()`'s `params$wind_layers`). It gives the wind the solvers fly: 300 m above
  the muzzle at 45 degrees north, a 10 m/s crosswind from a segment is turned to 0.443 m/s
  downrange and 16.478 m/s across, where 0.52.0 gave the logarithmic 15.863 m/s across at
  every height. See "Newly erroring calls" for what it refuses.

## Help pages

- `adjusted_muzzle_velocity()`'s title names it: "Adjusted muzzle velocity: the muzzle
  velocity corrected for powder temperature".
- `solve_trajectory()` and `sample_trajectory()` say which sample the `zero_crossing` flag
  marks.
- Every exported function's help page was checked against "Writing R Extensions": each has a
  `\value` section and documents every argument, and each numeric argument now states its
  unit or that it has none. Thirteen did not and now do: `compare_loads()`'s
  `zero_distance`, `start`, `end`, `step`, `wind_speed`, `temperature` and `altitude` (yards
  or metres, mph or m/s, F or C, feet or metres; its `sight_height` and `pressure` say theirs
  outright too), `compute_wez()`'s `num_sims` (a count) and `cd_scale` (dimensionless),
  `integrate_trajectory()`'s `tolerance`, `unit_convert()`'s `value`,
  `stability_coefficient()`'s `density_ratio` and `advanced_stability()`'s `temperature_k`.
  The powder-curve arguments of `interpolate_powder_curve()` and `resolve_powder_velocity()`
  spell out the units their column names carry.

## Vignettes

- **new** "Is this rifle system precise?" (`vignette("rifle-system")`) judges or designs a
  rifle system from what the engine computes: Sg across a grid of twists and muzzle
  velocities with `stability_report()`; the handbook's first-round hit probability on a 12 in
  plate at 800 yd, its sensitivity analysis and its factory-against-handload comparison, with
  `run_monte_carlo()`, `wilson_interval()`, `p_hit_bivariate()` and `error_budget()`, and
  which R argument each CLI flag becomes; the miss radii of the simulated shots and of a
  10-shot group with `radial_dispersion()`; and what the engine does not model. "Getting
  started" links to it.

## Release binaries

- The binaries attached to a GitHub release are installed from the source tarball, so they
  carry the vignette: `vignette("ballistics")` works after installing one. Through 0.52.0
  they had none.

# ballistics 0.52.0

## Newly erroring calls

A ballistic coefficient means nothing without the drag model it was published for, so every
function that takes a BC now refuses one given without its drag model instead of reading it
as some default model. Each call below ran in 0.51.0.1, which read the BC as the model in
brackets, and now stops with this error, naming the argument or field you gave and the one
to add:

```
bc 0.475 was given without drag_model; a BC means nothing without the drag model it was published for, so pass drag_model (g1, g2, g5, g6, g7, g8, gi, gs or ra4).
```

- `ballistic_inputs()` with `bc_value`, or with `bc_segments_data` or `bc_segments`, but no
  `bc_type` (G1). Likewise an inputs list you build yourself that holds `bc_value`,
  `bc_segments` or `bc_segments_data` but no `bc_type`, in every function that reads one:
  `solve_trajectory()`, `ballistics_solver()`, `calculate_zero_angle()`,
  `calculate_zero_range()`, `run_monte_carlo()`, `run_monte_carlo_adaptive()`,
  `solve_trajectory_mc()`, `fast_integrate()`, `compute_derivatives()`, `calculate_lead()`,
  `apply_dsf_trajectory()` and the rest (G1).
- `compute_derivatives()` with `bc_used` and an `inputs` without `bc_type` (G1).
- `solve_request_v1()` with `ballistic_coefficient` but no `drag_model` (G7).
- `integrate_trajectory()` whose `params` hold `bc`, `bc_segments` or `bc_segments_data` but
  no `drag_model` (G1).
- `true_velocity()` without `drag_model`; `correct_chrono_velocity()` with `bc` or
  `bc_segments` but no `drag_model`; `multi_observation_truing()` with `bc_input` or
  `bc_segments` but no `drag_model` (all G7).
- `estimate_bc_segments()` without `drag_model` (G7).
- `convert_bc_at_mach()`, `convert_bc_at_velocity()`, `convert_bc_segments()`,
  `recommend_bc_family()` and `analyze_bc_segments()` without `source_model` (G1).
- `identify_bullet_type()` with `bc_value` but no `drag_model` (G7), and
  `cluster_bc_predict()` without `drag_model` (G1).
- `compute_wez()` without `drag_model`, unless it has a `custom_drag_table`, which replaces
  both (G7).
- `quick_drop_estimate()` without its new `drag_model` argument (G1). Its formula knows only
  G1, so `drag_model` must be `"G1"`; another model is an error that points to
  `convert_bc_at_velocity()`.
- `hold_curve()` whose `load` holds `bc` (or `bc_value`) but no `drag_model` (or `bc_type`)
  (G7), and `solve_robust_hold()` likewise (G1).
- `come_ups()`, `range_table()`, `wind_card()` and `pdf_card()` with a request that has no
  `drag_model`, which the engine's card service flew as G7. A stored card's request that
  left the model out flew G7, so reprint it with `pdf_card()` and `drag_model = "g7"`.
- `bridge_call()` with a `card.*` command whose request holds `ballistic_coefficient` or
  `bc_segments` but no `drag_model` (G7).
- `compare_loads()` with a load list that has `bc` but no `drag_model` (G7).
- `generate_dope_card_pdf()` with `config$bc` but no `config$drag_model`, which printed the BC
  as a G7 BC.

A call that gives neither a BC nor a model still runs, on the documented default pair: BC 0.5
G1 in `ballistic_inputs()`, an inputs list, `integrate_trajectory()` and `solve_robust_hold()`;
0.243 G7 in `solve_request_v1()`; 0.5 G7 in `hold_curve()` and `generate_dope_card_pdf()`;
0.5 G1 in `correct_chrono_velocity()` and 0.25 G1 in `multi_observation_truing()` (both G7 in
0.51.0.1; see "Defaults as the CLI"). Changing the BC of a list you already have
(`inp[["bc_value"]] <- 0.3`, `req$projectile$ballistic_coefficient`, or
`perturbation_with_axis(req, "ballistic_coefficient", 0.3)`) keeps that list's drag model.
`solve_v1()`, the truing requests and the profile functions already required `drag_model` and
do not change. The CLI does not change either: there, `-b` without `--drag-model` is still G1.

Also newly erroring, described in their own sections: a bare number as a target (`"5"`), more
hits than trials in `wilson_interval()`, a shortened shear model name in
`boundary_layer_speed_ratio()` (`"e"`, `"lo"`), and, now that the shear models
`"ekman_spiral"` and `"custom_layers"` are flown, either one without what it needs: a
latitude at least 5 degrees from the equator, or wind layers (under Engine 0.52.0).

## Engine 0.52.0

The package now builds on `ballistics-engine` 0.52.0. For R users that changes:

- **fixed** The wind shear models `"ekman_spiral"` and `"custom_layers"` (and their aliases)
  are flown, as on the CLI. Through 0.51.0.1 R read both names and then flew the wind exactly
  as entered, bit-identical to `"none"`, in `solve_trajectory()` and every function that flies
  a `ballistic_inputs()` list, `integrate_trajectory()`, `fast_integrate()` and `solve_v1()`
  (where `"custom_layers"` was refused as unknown).
  - `"ekman_spiral"` is the neutral atmospheric boundary layer: the `"logarithmic"` profile,
    bit for bit, up to the top of the surface layer (104.5 m above the ground for a 10 mph
    wind at 45 degrees), then an Ekman spiral that turns the wind with height, veering north
    of the equator and backing south of it, and strengthens it to the geostrophic wind at the
    top of the layer (8.55 m/s, turned 23.3 degrees, at 1045 m for that wind). It reads
    `latitude` (`params$latitude_deg` in `integrate_trajectory()`,
    `atmosphere$latitude_rad` in `solve_request_v1()`); `enable_coriolis` need not be on.
    `solve_trajectory(auto_zero = TRUE)` keeps the latitude for the zero when the shear reads
    it.
  - `"custom_layers"` flies the new `wind_layers` (below).
  - For a .308 168 gr G1 0.475 at 2700 ft/s launched at 2 degrees in a 10 mph full-value
    crosswind, the drift at 1200 yd was -4.4077 yd under both; it is now -4.6824 yd under
    `"ekman_spiral"` at latitude 45 or -45, the same as `"logarithmic"` (the shot never leaves
    the surface layer), and -6.4038 yd with the layers 10 mph at the ground and 20 mph at
    100 ft. Launched at 10 degrees to 2500 yd into a 10 mph headwind it drifted 0 yd; it now
    drifts -1.2951 yd at latitude 45 (left: the wind aloft veers to come from the right) and
    +1.2951 yd at -45. In the crosswind the same shot drifted -20.5197 yd, and now -29.9140 yd
    at 45 and -30.0967 yd at -45 (-28.6143 under `"logarithmic"`). R and the CLI give the
    same numbers.
  - **Newly erroring:** `"ekman_spiral"` with `enable_wind_shear = TRUE` and no `latitude`, or
    one within 5 degrees of the equator, which flew unsheared, now stops with the engine's
    "wind shear model ekman_spiral needs the latitude: the Ekman layer's depth, its
    geostrophic wind and which way it turns all follow from the Coriolis parameter f = 2 Omega
    sin(latitude); set latitude" (or "... needs a latitude at least 5 degrees from the
    equator, not 3 degrees: ..."); in `solve_v1()`, `InvalidValue: effects.wind_shear_model
    "ekman_spiral" needs atmosphere.latitude_rad: ...`. `"custom_layers"` without
    `wind_layers` stops with "wind shear model custom_layers needs at least one wind layer;
    set wind_layers". An unknown model name was already an error in 0.51.0.1.
- **new** `wind_layers`, the winds by height that `"custom_layers"` flies, as the CLI's
  `--wind-layer SPEED:ANGLE:HEIGHT`: in `ballistic_inputs()` a `data.frame` of `height`
  (above the ground: m, or feet in imperial), `speed` (m/s, or mph) and `direction` (radians,
  wind FROM, as `wind_angle`); in `integrate_trajectory()`'s `params` one of `altitude_m`,
  `speed_mps` and `direction_deg`; in a `solve_request_v1()` request `wind$layers`. The wind
  is interpolated linearly, component by component, between the layers and held beyond
  them, and one layer is a constant wind of that speed, exactly. The layers are the wind:
  with a wind speed or wind segments ("custom wind layers are the wind: give the layers or
  an entered wind (a wind speed or range wind segments), not both"), without
  `wind_shear_model = "custom_layers"` ("wind layers are given but the wind shear model is
  not custom_layers: ..."), at one height twice, or with a negative or non-finite height or
  speed, they are an error.
- **changed** Wind segments with shear now get the shear. `solve_trajectory()` with
  `wind_segments` (and `BallisticsSolver$set_wind_segments()`) dropped the shear model:
  with `enable_wind_shear = TRUE`, `"power_law"`, `"logarithmic"` and `"ekman_spiral"` all
  flew the segments' wind as entered, the same as `"none"`. The solver now applies the shear
  to each segment's wind, read as the wind at 10 m, as `fast_integrate()` and
  `integrate_trajectory()` with segments already did. The CLI refuses `--wind-segment` with
  shear, so there is no CLI number to match. From a run of 0.51.0.1 against 0.52.0 (168 gr,
  G1 0.475, 2700 ft/s, launched at 2 degrees, drift at 1200 yd in yards):
  - one segment, 10 mph (16.09344 km/h) from 90 degrees for the whole flight: -4.4088 under
    every model before; now -4.6467 under `"power_law"` and -4.6828 under `"logarithmic"`
    (and `"ekman_spiral"`, which a shot this flat reads as `"logarithmic"`).
  - 10 mph to 600 yd (`until_m = 548.64`), then 20 mph: -5.9526 before; now -6.3567 under
    `"power_law"` and -6.4168 under `"logarithmic"`.

  Shear off or `"none"` does not move (-4.4088 and -5.9526). Code that turned shear on
  beside wind segments and relied on it doing nothing should turn it off.
- **changed** `wind_shear_at_altitude()` and `wind_shear_sock_vector()` give the
  `"ekman_spiral"` profile the solvers fly. The profile took a straight line from the
  surface wind to a geostrophic wind 1.5 times as strong, turned 30 degrees, at a fixed
  1000 m: for a 10 mph (4.4704 m/s) headwind, `(wx, wz)` was `(-4.4927, -0.0235)` m/s at
  10 m and `(-5.3976, -1.4463)` at 500 m; at latitude 45 it is now the surface wind,
  `(-4.4704, 0)`, at 10 m and `(-8.6539, -2.7490)` at 500 m. The profile takes the new
  `latitude_deg`, and `geostrophic_wind`'s `altitude_m` is now the depth of the boundary
  layer. **Newly erroring:** an `"ekman_spiral"` profile with neither `latitude_deg` nor
  `geostrophic_wind`, and a `"custom_layers"` profile without layers (which gave the
  surface wind), are the engine's error.
- **changed** `wind_at_position()` with `"ekman_spiral"` and shear on gives the Ekman model's
  surface layer, the logarithmic wind, at every height; it gave the segment's wind
  unchanged. A 10 mph headwind at 500 m above the muzzle reads `wx = -7.4832` m/s instead of
  `-4.4704`. It takes no latitude, so above the surface layer it is not the wind the solvers
  fly: the profile functions above give that. `boundary_layer_speed_ratio()` gives 1 for
  `"ekman_spiral"`, as before.
- **changed** `solve_v1()`, and every function that takes a `solve_request_v1()` request
  (`error_budget()`, `tolerance_envelope()`, `explain_difference()`, the `perturbation_*()`
  functions and the rest), and `calculate_zero_angle()` with `enable_coriolis = TRUE` solve the
  zero without the shot's Coriolis, as the CLI's
  `trajectory --auto-zero` and `solve_trajectory(auto_zero = TRUE)` (see Defaults as the CLI)
  do: a rifle is zeroed once and carried to every shot, so the Earth's rotation belongs to the
  shot, which still carries it. For a .308 168 gr G1 0.475 at 2700 ft/s with a 2 in sight,
  zeroed at 100 yd and shot East at 45 degrees north in ICAO sea-level air, the zero moves from
  0.0713400 to 0.0716897 degrees, the CLI's, and the drop from 13.339 to 13.273 in at 300 yd
  and from 93.193 to 93.061 in at 600 yd. Shot West, the zero moves from 0.0720394 to 0.0716897
  degrees and the 600 yd drop from 94.667 to 94.799 in; shot North or South it does not move.
  Shots without Coriolis do not change.
- **changed** `solve_v1()`, and every function that takes a `solve_request_v1()` request,
  zeroes an uphill or downhill shot the way the CLI does when the request has a zero distance
  and no `shot$target_height_m`: the rifle is zeroed level, then the shot is flown at the
  angle. Earlier engines aimed that zero at a level line of sight, which cancelled the
  incline: `solve_request_v1()` with `shot$shooting_angle_rad = 0.3` solved a muzzle angle of
  -0.2987 rad, 30.9 m below the line of sight at the 100 m zero. It now solves 0.0012939 rad:
  3.6 mm above the line of sight at 100 m, and 0.112, 0.426 and 1.809 m below it at 200, 300
  and 500 m. Level shots, and requests that set `target_height_m` or `muzzle_angle_rad`, do
  not change. The resolved request records the choice as `shot$zero_frame = "level"`.
- **fixed** `derive_dsf_point()` ended its flight where the bullet fell 60 inches below the
  muzzle, so it refused the transonic and subsonic ranges it exists for: a 2800 fps .308
  (G7 0.25, 175 gr, 1.5 in sight height, 100 yd zero) failed past 527 yd with `trajectory
  does not reach ...`. It now derives a point at 1100 yd (Mach 1.006) and 1300 yd (Mach
  0.903). A point that derived before derives the same values. Its reliability warning now
  appears only when the flight ended early.
- **fixed** `wind_card()` in clicks takes `windage_click_value` on its own; it asked for
  `elevation_click_value`.
- **changed** A target given as text means the same thing everywhere: `"WIDTHxHEIGHT"` or
  `"rect:WIDTHxHEIGHT"` for a rectangle, `"circle:DIAMETER"` for a circle. `parse_target_size()`
  and `compute_wez()` read a bare number as a circle's radius, while `parse_target_spec()` and
  `solve_robust_hold()` read `"circle:10"` as its diameter, so the same 10 was a target twice
  as wide in one as in the other. A bare number is now an error that gives the conversion:
  `"5"` (a radius of 5) is `"circle:10"`. Rectangles give the same results as before, and
  `parse_target_spec()` and `solve_robust_hold()` now also take `"18x30"` without `rect:`.
- **changed** A card's `zero_set_windage_bias_mil` dials the way its help says: positive means
  dial right more. The cards added it to their windage columns, which give the drift
  (positive = the bullet goes right), so a correction moved the windage the wrong way. For a
  rifle hitting 0.1 mil right at its 100 yd zero (`zero_set_windage_bias_mil = -0.1`), a 10 mph
  wind from the right at 300 yd read -0.705 mil instead of -0.505, the value the same zero
  gives as `zero_poi_horizontal`. Elevation was right and does not change.
- **fixed** `compare_loads()`'s text said "(- is down/left)" under its table, but a positive
  drop is a bullet below the line of sight. It now gives each column's sign. No number
  changes.
- **fixed** `pdf_card()` states the sign of its Drop, Wind and Lead columns in a line under
  the table on every page, and every line now fits inside the margins at every font scale: a
  long rifle, location, powder or bullet name is shortened with `...` instead of running off
  the page or pushing the wind reading off header line 1. No number and no pagination
  changes.

## Zeroing

- **changed** `calculate_zero_angle()` and `calculate_zero_range()` take `target_height` as
  an offset from the line of sight, positive up, as the CLI's `ballistics zero
  --target-height` does. `0`, now the default, zeroes on the line of sight; `NULL` still
  means the same. In 0.51.0.1 an explicit `0` still meant the bore line, one sight height
  low, so a script that kept `target_height = 0` from the 0.51.0 usage line got the bore-line
  angle: for a 175 gr .308 at 2650 fps (G7 BC 0.262, 1.5 in sight height, 100 yd zero),
  0.720 mrad instead of the CLI's 1.137 mrad.
- **changed** `solve_trajectory(auto_zero = TRUE)` always zeroes on the line of sight, as the
  CLI and the browser terminal do, and no longer reads `inputs$target_height`. That field is
  the target's height above the ground, used with `drops_reference = "target"`; to zero high
  or low, set `zero_poi_vertical_m`.

## Field names

- **fixed** A field left out of a list you pass could be answered by another field whose name
  starts with it, because R's `$` matches a name by its prefix. Two cases moved results: a
  card request with `sight_height_unit` but no `sight_height` flew the engine's 1.5 in (38 mm)
  instead of the 2 in (50 mm) the help promises (for a G1 BC of 0.475 at 2700 fps, 600 yd:
  4.4629 MIL, now 4.3487, the CLI's); and in imperial, `powder_temp_sensitivity` without
  `powder_temp` was read as the reference temperature too (2700 fps, 1 fps/F, at 95 F:
  2794.000 fps; now 2725.000, from the CLI's 70 F reference, under "Defaults as the CLI"
  below), while a `powder_temp_curve` without `powder_temp` was refused. The package now reads
  every field by its exact name, and a test fails if it ever reads one with `$` again.

## Defaults as the CLI

A value you leave out now gives the CLI's answer for the same load wherever the two differed.
The examples fly a 168 gr .308 (G1 BC 0.475) at 2700 fps.

- **changed** `true_velocity()`, `correct_chrono_velocity()` and `multi_observation_truing()`
  no longer read a BC without its drag model: `bc` or `bc_input` without `drag_model` is an
  error (see "Newly erroring calls"), where 0.51.0.1 read it as G7. `true_velocity()`, whose
  `bc` has no default, always needs `drag_model`. The model defaults to `"G1"`, as the CLI's
  `true-velocity`, only with the default BC, where it was `"G7"`: `correct_chrono_velocity()`
  without `bc` flies 0.5 G1, so a 2650 fps chronograph reading 10 ft out corrects to
  2656.074 fps (0.5 G7 gives 2653.052), and `multi_observation_truing()` without `bc_input`
  keeps 0.25 G7, a G7 BC for its default 168 gr .308, as in 0.51.0.1, so its result does
  not move. Calls that pass `drag_model` do not change.
- **changed** `estimate_bc_segments()` defaults `model` to `""`, no model name, as the CLI's
  `generate-bc-segments`; it was `"Match"`. Its `drag_model` has no default any more: it
  must come with `base_bc` (see "Newly erroring calls"; 0.51.0.1 read the BC as G7). For a
  G1 BC of 0.475 (`drag_model = "G1"`) it now gives the CLI's four bands, 0.4750 above 2800
  fps, 0.4703 down to 2200, 0.4609 down to 1600 and 0.4515 below; `model = "Match"`, the
  old default, gives five, 0.4750, 0.4680, 0.4586, 0.4492 and 0.4398, split at 2800, 2400,
  2000 and 1600 fps.
- **changed** With `use_powder_sensitivity = TRUE`, a `powder_temp_sensitivity` left out is
  1 fps per °F (0.54864 m/s per °C) and a `powder_temp` left out is 70 °F (21.1111 °C), in
  both unit systems, as the CLI's `--use-powder-sensitivity`. They were the engine's 0 and
  15 °C, so switching the model on alone did nothing: at 95 °F the muzzle velocity stayed
  2700.000 fps; it is now 2725.000, the CLI's. A slope given alone now runs from 70 °F
  (2725.000 fps at 1 fps per °F; it ran from 59 °F, 2736.000). This holds wherever a
  `ballistic_inputs()` list is read, including `adjusted_muzzle_velocity()`.
- **changed** `resolve_powder_velocity()` is the CLI's `powder` command by default: the linear
  model is on, at 1 fps per °F (0.54864 m/s per °C) from 70 °F. It was off with a slope of
  0, so it returned the base velocity: 2700 fps at 95 °F gave 2700; it now gives 2725 fps.
- **changed** `enable_wind_shear = TRUE` without a `wind_shear_model` flies `"power_law"`, as
  the CLI's `--enable-wind-shear`, in a `ballistic_inputs()` list and in
  `integrate_trajectory()`'s `params`. It flew `"none"`, so the switch alone did nothing:
  a 10 mph wind from 90 drifted a 2 degree shot -158.68 in at 1200 yd with or without it;
  it now drifts -167.26 in, the CLI's.
- **changed** `solve_trajectory()` with no `max_range` stops at 1000 of the unit system's
  distance unit, as the CLI's `trajectory`: 1000 yd in imperial (time of flight 1.700 s),
  where it flew the engine's 1000 m (1093.61 yd, 1.942 s). Metric does not change.
- **changed** In imperial, a `sight_height` left out of the inputs is exactly 2 in, as the
  CLI, in `solve_trajectory()`, `calculate_zero_angle()`, `calculate_zero_range()`,
  `calculate_lead()` and `run_monte_carlo()`. It was the engine's 0.05 m (1.9685 in), while
  the help said 2 in: a 100 yd zero was 1.242065 mrad, and is now 1.251221, the CLI's
  `zero`. Metric keeps 0.05 m, the CLI's 50 mm. `run_monte_carlo()`'s results do not
  depend on the sight height.
- **changed** `range_table()` blows a `wind_speed` given without `wind_direction_deg` from 90,
  a full-value wind from the right, as the CLI's `range-table`. It blew from 0, a headwind,
  so 10 mph left the windage at 0.000 mil at 600 yd; it is now -1.470 mil. `come_ups()`
  keeps 0, as the CLI's `come-ups`. `?card_request` now says both; it told only what
  happens when a request gives neither.
- **changed** `solve_trajectory(auto_zero = TRUE)` solves the zero on a level range without the
  shot's Coriolis, as the CLI's `trajectory --auto-zero` and the browser terminal: the shot's
  `shooting_angle`, `cant_angle`, `enable_coriolis`, `latitude` and `shot_azimuth` are left
  out of the zero solve, then flown. Only a Coriolis shot moves: zeroed at 100 yd from a 60 in
  bore at latitude 45, bearing 90, the height at 300 yd goes from 48.659 to 48.725 in and at
  600 yd from -31.191 to -31.059 in, the CLI's. Inclined and canted shots already zeroed as the
  CLI.
- **fixed** `?run_monte_carlo` said a spread left out was 0, with "Default 0" against the
  muzzle velocity SD. Left out, `params` is `list(num_simulations = 500, velocity_std_dev =
  3.0)`: 500 trials with a velocity SD of 3.0 (m/s in metric, fps in imperial) and every
  other spread 0. The help now says so, gives what a field left out of a list you build
  defaults to, and lists the CLI's `monte-carlo` defaults for comparison (1000 trials, SDs
  of 1.0 velocity, 0.1 degree angle, 0.01 BC and 1.0 wind) with a `params` list that
  reproduces them. `?run_monte_carlo_adaptive` likewise states its default
  `list(velocity_std_dev = 3.0)`. No result changes.
- **fixed** `?compute_wez` states that `velocity_std`, `bc_std` and `wind_std` default to 0,
  which switches them off, against the CLI's 1 fps, 0.01 and 1 mph. No result changes.
- **fixed** The help of `calculate_zero_angle()`, `calculate_zero_range()`, `estimate_bc()`,
  `run_monte_carlo()` and `compute_wez()` states that `units` defaults to `"metric"`; the
  CLI defaults to imperial. No result changes.

## Cards

- **changed** `come_ups()`, `range_table()`, `wind_card()` and `pdf_card()` refuse a request
  without `drag_model` (see "Newly erroring calls"). They sent it on to the engine's card
  service, which flies it as G7 so that stored card requests reprint, while `?card_request`
  said G1, the CLI's card commands' default: a G1 BC sent without its model was read as a G7
  BC. `?card_request` now lists `drag_model` among the required fields. A request that names
  its model is unchanged.
- Printing a card from `come_ups()`, `range_table()` or `wind_card()` shows its table, zero
  and units; it printed only the number of rows. `as.data.frame()` returns the rows as a data
  frame, with one `wind_<speed>` column per wind speed on a wind card.
- New help page `?card_request` lists every card request field with its unit in both unit
  systems, and every column of the returned card.

## Wind

- **fixed** Every wind-shear model name the CLI's `--wind-shear-model` takes is accepted:
  `"exponential"` and `"power-law"` (the power law), `"ekman-spiral"` and `"custom-layers"`
  were refused with "Unknown wind shear model" as the `wind_shear_model` of an inputs list
  (in `solve_trajectory()` and every function that reads one), of `integrate_trajectory()`
  and of `wind_at_position()`, and as the `model` of a `wind_shear_at_altitude()` profile.
  The names R already took (`"log"`, `"power"`, `"powerlaw"`, `"ekman"`, `"ekmanspiral"`,
  `"custom"`, `"customlayers"`, any case) still work, and the error lists every name.
  `boundary_layer_speed_ratio()` now reads the same names in any case; it took only the
  five model names, in lower case, and their abbreviations (`"lo"`, `"e"`), which are
  refused now. `solve_request_v1()`'s `effects$wind_shear_model` is the request's own field
  and takes only `"none"`, `"logarithmic"`, `"power_law"`, `"ekman_spiral"` and, from engine
  0.52.0, `"custom_layers"` (see Engine 0.52.0).
- New help page `?wind_segments` defines the segment fields, their units, the wind-from
  direction convention, which segment applies at which range, and the wind vector
  convention. `?wind_sock` documents the handle's methods.

## Printed results

- Printing an `error_budget()` shows each range's drop and windage spread, its 95% ellipse,
  its hit probability, the sources ranked by their share of the spread, and the sources the
  budget could not use; it printed only the number of ranges.
- Printing a `tolerance_envelope()` shows each input's nominal value and the low and high
  values at which the impact leaves the target; it printed only the number of inputs.
- Printing a `compute_wez()` result adds each range's main error source and the share of the
  spread from the wind call, the muzzle-velocity spread and everything else.
- Printing a `run_monte_carlo()` result adds the spread at the target, the share of shots that
  fell short, and the impact velocity. These results are in metric units whatever `units`
  was, and the print now says so.

## Uncertainty and air

- **changed** `run_monte_carlo_adaptive()` stops by the CLI's `monte-carlo --adaptive`
  defaults: a confidence half-width of 0.02, at least 1000 and at most 100000 trials, in
  batches of 500. It used 0.05, 50, 2000 and 50, and filled a field left out of
  `convergence` with yet other values (0.02, 100, 10000, 100). Calls that pass every field
  are unchanged; calls that rely on the defaults run more trials and report a tighter
  interval.
- `tolerance_envelope()` requires `domains` and names any axis that lacks one. Its default
  was `NULL`, but every call without a domain for each axis failed.
- `wilson_interval()` and a confidence sequence's `$update_batch()` refuse more hits than
  trials; they returned an interval.
- `perturbation_with_axis()` reads a drag model or twist hand in any case (`"g7"`,
  `"Left"`), as `solve_request_v1()` does. It refused `"g1"` and `"Left"`.
- `air_at()` gives `NA` for the pressure of uniform air; it gave `0`.
- `density_altitude()` reads an empty `atmosphere = list()` as standard air; it refused it.

## Help pages

- Every exported function's help now lists the fields of each list it takes and returns,
  with their units in both unit systems, and states its angle and sign conventions.

# ballistics 0.51.0.1

**If you installed 0.51.0, update.** Its `auto_zero` zeroed on the bore line instead of the
line of sight, so every auto-zeroed trajectory shot low by the sight height at the zero range,
and more with distance: with a 1.5 in sight height and a 100 yd zero, 1.5 in low at 100 yd,
7.5 in at 500 yd and 15 in at 1000 yd.

Updating changes more than the zero. Some results move even without `auto_zero`: several
functions now default to the CLI's 2 in sight height instead of 1.5 in, and Monte Carlo fires
from 1.5 m above the ground. Some calls that ran on 0.51.0 now stop with an error, for example
wind segments with unitless keys such as `speed`, unknown bullet types, and percentiles given
as 50 instead of 0.5. Every such change is marked **changed** below; check them before
rerunning old scripts.

A fix release of the R package on the same engine, `ballistics-engine` 0.51.0. Four audits
of the R-to-Rust boundary, each checked against the 0.51.0 CLI, found the bugs below. Every
one is fixed and has a regression test. Several fixes change results or names; those are
marked **changed**.

## Zeroing and drop

- **changed** `solve_trajectory(auto_zero = TRUE)`, `calculate_zero_angle()` and
  `calculate_zero_range()` zero on the line of sight (`muzzle_height + sight_height`), as the
  CLI does. They used to zero on the bore line (`target_height = 0`), one sight height low, so
  with a 1.5 in sight height a 100 yd zero shot 1.5 in low at 100 yd, 7.5 in low at 500 yd and
  15 in low at 1000 yd. `target_height` now defaults to `NULL` (the line of sight); `0` still
  means the bore line.
- `auto_zero` also steers the launch by `zero_poi_horizontal_m` and `sight_offset_lateral_m`,
  as the CLI's zero does.
- Trajectory `points` gain a `drop` column: the drop below the line of sight, the CLI's Drop
  column and `solve_v1()`'s `drop_m`. `plot(traj, y = "drop")` plots it (it used to plot the
  solver-frame height); `y = "height"` plots the height.
- **changed** `solve_v1()` returns `samples` as a data frame, as documented.

## Units

- **changed** `compute_wez()` passed its angles (aim, aim SD, wind direction, its SD, cant)
  to the engine in radians where the engine takes degrees. Its automatic zero is now on the
  WEZ's own line of sight, at 100 m in metric and 100 yd in imperial, with the WEZ's drag
  table, `cd_scale` and humidity.
- **changed** In imperial results, every converted field is named for its unit:
  `line_of_sight_height_in`, `station_speed_of_sound_fps`, `mach_*_distance_yd`.
  `max_height` is in inches, as `points$y` is.
- **changed** In imperial inputs, fields whose name states a unit (`sight_offset_lateral_m`,
  `zero_poi_vertical_m`, `zero_poi_horizontal_m`) stay in that unit; they were scaled as
  inches. `powder_temp`, `powder_temp_sensitivity` and `powder_temp_curve` are now converted
  from °F and fps.
- **changed** Wind and atmosphere segments refuse the bare keys `speed`, `angle`, `until`,
  `vertical`, `temperature`, `pressure` and `humidity`, which were read as km/h, degrees,
  °C, hPa and percent while the same names mean other units elsewhere in a call. Use
  `speed_kmh`, `angle_deg`, `until_m`, `vertical_mps`, `temperature_c`, `pressure_hpa`,
  `humidity_percent`.
- **changed** `confidence_ellipse()$angle_rad` is in radians (it was degrees).
- **changed** `sight_correction_for_jump()` returns radians (it returned MOA);
  `crosswind_jump_sensitivity()` is MOA per m/s (it was per mph); `quick_drop_estimate()`
  returns inches (it returned meters).
- **changed** `mc_percentile()` takes a probability in `[0, 1]`, as documented now, and
  refuses anything else (a percent used to return the maximum).
- `unit_convert()` documents the CLI's metric input units (grams, millimetres) and converts
  `temperature_delta` from metric.

## Defaults now match the CLI

- **changed** The default sight height is the CLI's 2 in / 50 mm in `solve_request_v1()`,
  `estimate_bc()`, `true_velocity()`, `multi_observation_truing()`, `compare_loads()`,
  `hold_curve()`, `solve_robust_hold()`, `sight_correction_for_jump()` and the card functions
  (`come_ups()`, `range_table()`, `wind_card()`, `pdf_card()`). `solve_robust_hold()`
  defaults to the G1 drag model, as `hold-corridor` does.
- **changed** `run_monte_carlo()` and `run_monte_carlo_adaptive()` fly the CLI's Monte Carlo
  geometry (the bore 1.5 m above the ground, the ground at 0) unless the inputs set
  `muzzle_height` or `ground_threshold`; without it, "mean range" was the range cap.
  `params$base_wind_speed` and `base_wind_direction` now act (they were ignored).
- BC conversion defaults to the ICAO speed of sound the CLI uses (about 1116.437 fps).

## Air

- The powder model reads the air temperature the solve flies; with an `atmosphere` it always
  evaluated at 15 °C.
- `solve_robust_hold()` and `hold_curve()` treat the documented `temperature_c` /
  `pressure_hpa` as typed readings, which fly as typed at altitude; they were treated as
  omitted and replaced by standard air.
- `fast_integrate()`, `compute_derivatives()`, `integrate_trajectory()` and the jump offset
  apply the omitted-reading rule (ICAO standard air at the altitude); they flew sea-level air.
- `generate_dope_card_pdf()` derives the header's density altitude and second pressure figure
  from the air it is given.

## Cards, optics and truing

- `multi_observation_truing(dial_cf =)` applies the tracking factor to dialed observations
  before the fit, as the CLI does; inch drops never scale, and the factor must be between
  0.5 and 1.5.
- `adjustment_display()`, `compare_loads()` and the card functions use a click graduation only
  with the clicks unit; with MIL or MOA they printed click counts under that label, and the
  clicks unit without a graduation printed MIL. The card functions work around an engine
  0.51.0 card-service bug here.

## Decision support

- **changed** A resolved request must be marked as resolved: `solve_v1()$resolved_request` is,
  and `as_resolved_request()` marks one built another way. The functions used to guess from
  the request's shape, which applied compass wind and QNH pressure zero times or twice.
- Errors raised inside R callbacks reach the caller: `brent_root_find()` reported success
  and `perturbation_bisect_axis()` returned `NULL`.

## Names and checks

- **changed** Unknown bullet types, inertia shapes, wind-shear model names and drag model
  names are errors; the engine silently fell back to generic coefficients or no shear.
  `"match"` means the same coefficients in every function; `"log"` and `"power"` are accepted
  shear names, and drag models are case-insensitive everywhere.
- `parse_wind_segment()`: `has_explicit_vertical` now says whether a vertical was given, and
  the new `angle_was_clock` says whether the angle was a clock position (the old field
  reported that instead).
- `cluster_bc_predict()` reports a multiplier of 1 for non-G7 BCs, which the engine leaves
  unchanged.
- `BallisticsSolver$effective_drag_coefficient()` passes the engine its velocity and speed of
  sound; `fast_integrate()` labels its apex and ground events correctly; `sample_trajectory()`
  measures drop from a level line of sight by default; `compute_derivatives()` uses the
  bullet's own caliber and weight.
- Whole-number R doubles go to the engine as JSON integers, so `schema_version = 1` and
  counts are accepted.
- `engine_version()` and the PDF footer report the engine's version, not the package's.
- `print()` of a WEZ lists P(hit) per range.
- Corrected examples and descriptions: wind segment, clock and target strings; card request
  field names; the wind observation format; `plan_corrections()` preferences; inputs the
  engine ignores (`density_ratio`, `temperature_k`, `has_plastic_tip`, `caliber`, `vert_m`).

# ballistics 0.51.0

First release: native R bindings to `ballistics-engine` 0.51.0.
