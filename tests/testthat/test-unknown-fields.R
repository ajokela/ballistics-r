# A list flown with a name no function reads warns, naming the field it most likely meant. In
# 0.53.0 every such name was dropped without a word: `ballistic_inputs(enable_spin_drift = TRUE)`
# (integrate_trajectory()'s and the CLI's name) flew no spin drift, and `list(speed = 10,
# angle = pi / 2)` as a wind flew a headwind.

load <- function(...) {
  ballistic_inputs(muzzle_velocity = 2650, bc_value = 0.262, bc_type = "G7", bullet_mass = 175,
                   bullet_diameter = 0.308, bullet_length = 1.24, twist_rate = 10,
                   sight_height = 1.5, enable_trajectory_sampling = TRUE, sample_interval = 1000,
                   ...)
}
at1000 <- function(inp, ...) {
  sp <- solve_trajectory(inp, ..., max_range = 1000, auto_zero = TRUE,
                         units = "imperial")$sampled_points
  sp[sp$distance_yd == 1000, c("drop_in", "wind_drift_in")]
}
# The check runs before the engine is called, so it warns even when the call then fails.
quiet <- function(expr) tryCatch(expr, error = function(e) NULL)

test_that("enable_spin_drift in an inputs list warns and names use_enhanced_spin_drift", {
  expect_warning(
    typo <- at1000(load(enable_spin_drift = TRUE)),
    paste0("The inputs list has `enable_spin_drift`, which no function reads, so it does ",
           "nothing. Did you mean `use_enhanced_spin_drift`?"),
    fixed = TRUE
  )
  # It flew no spin drift: the same shot as without it. The real switch drifts the bullet.
  expect_no_warning(none <- at1000(load()))
  expect_no_warning(spin <- at1000(load(use_enhanced_spin_drift = TRUE)))
  expect_equal(typo, none)
  expect_equal(typo$wind_drift_in, 0)
  expect_gt(spin$wind_drift_in, 10)
})

test_that("a name set on the list afterwards, or built by hand, is checked too", {
  inp <- load()
  inp$Muzzle_Velocity <- 2900
  expect_warning(at1000(inp), "`Muzzle_Velocity`, which no function reads, so it does nothing. Did you mean `muzzle_velocity`?", fixed = TRUE)
  hand <- unclass(load())
  hand$velocity <- 2900
  expect_warning(at1000(hand), "Did you mean `muzzle_velocity`?", fixed = TRUE)
})

test_that("a misspelt field is matched to the nearest real one", {
  expect_warning(at1000(load(twist_rat = 10)), "Did you mean `twist_rate`?", fixed = TRUE)
  expect_warning(at1000(load(sight_hieght = 1.5)), "Did you mean `sight_height`?", fixed = TRUE)
  expect_warning(at1000(load(enable_coriollis = TRUE)), "Did you mean `enable_coriolis`?",
                 fixed = TRUE)
  expect_warning(at1000(load(drag_model = "G7")), "Did you mean `bc_type`?", fixed = TRUE)
  expect_warning(at1000(load(wind_direction = pi / 2)), "Did you mean `wind_angle`?",
                 fixed = TRUE)
})

test_that("each unknown name warns once, and every documented field is silent", {
  w <- character()
  withCallingHandlers(
    at1000(load(spin_drift = TRUE, coriolis = TRUE)),
    warning = function(cond) {
      w <<- c(w, conditionMessage(cond))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(w, 2)
  expect_match(w[[1]], "`spin_drift`.*`use_enhanced_spin_drift`")
  expect_match(w[[2]], "`coriolis`.*`enable_coriolis`")
  expect_no_warning(at1000(load(
    use_enhanced_spin_drift = TRUE, enable_coriolis = TRUE, latitude = 40, shot_azimuth = 1,
    enable_aerodynamic_jump = TRUE, wind_speed = 10, wind_angle = pi / 2, altitude = 5000,
    temperature = 40, humidity_percent = 30, use_powder_sensitivity = TRUE, powder_temp = 70,
    muzzle_height = 60, ground_threshold = -1000, drops_reference = "los"
  )))
  # A NULL entry sets nothing and is skipped.
  inp <- load()
  inp["not_a_field"] <- list(NULL)
  expect_no_warning(at1000(inp))
})

test_that("a name that is the function's own argument says so", {
  expect_warning(quiet(at1000(load(max_range = 1000))),
                 paste0("The inputs list has `max_range`, which no function reads from the ",
                        "list, so it does nothing. Give it as the function's own `max_range` ",
                        "argument."),
                 fixed = TRUE)
})

test_that("caliber_inches and weight_grains, which every solve derives, warn", {
  expect_warning(at1000(load(caliber_inches = 0.338)),
                 paste0("The inputs list has `caliber_inches`, which every solve derives from ",
                        "`bullet_diameter`, so the value given does nothing. Give ",
                        "`bullet_diameter` instead."),
                 fixed = TRUE)
  expect_warning(at1000(load(weight_grains = 250)), "derives from `bullet_mass`", fixed = TRUE)
})

test_that("a wind list read without its direction warns, and so does its speed", {
  inp <- load()
  expect_warning(
    headwind <- at1000(inp, wind = list(speed = 10, angle = pi / 2)),
    "The wind list has `angle`, which no function reads, so it does nothing. Did you mean `direction`?",
    fixed = TRUE
  )
  right <- at1000(inp, wind = wind_conditions(speed = 10, direction = pi / 2))
  # The `angle` was dropped: a 10 mph headwind drifts nothing; from the right it drifts 96 in.
  expect_equal(headwind$wind_drift_in, 0)
  expect_lt(right$wind_drift_in, -90)
  expect_warning(at1000(inp, wind = list(wind_speed = 10, direction = pi / 2)),
                 "Did you mean `speed`?", fixed = TRUE)
  expect_no_warning(at1000(inp, wind = wind_conditions(10, pi / 2, 1)))
})

test_that("an atmosphere list is checked against the names its reader takes", {
  inp <- load()
  expect_warning(at1000(inp, atmosphere = list(altitude_ft = 9000, temperature = 25)),
                 "The atmosphere list has `altitude_ft`, which no function reads, so it does nothing. Did you mean `altitude`?",
                 fixed = TRUE)
  expect_warning(at1000(inp, atmosphere = list(temperature_c = -4)),
                 "Did you mean `temperature`?", fixed = TRUE)
  expect_no_warning(at1000(inp, atmosphere = atmospheric_conditions(25, 21.5, 50, 9000)))
  # The integration kernels read temperature_c, pressure_hpa and altitude_m too.
  si <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 0.01134,
                         muzzle_velocity = 807.7, bullet_diameter = 0.00782)
  expect_no_warning(compute_derivatives(c(0, 0, 0), c(800, 0, 0), si,
                                        atmosphere = list(temperature_c = -4, altitude_m = 2700)))
  expect_warning(compute_derivatives(c(0, 0, 0), c(800, 0, 0), si,
                                     atmosphere = list(temp_f = 25)),
                 "The atmosphere list has `temp_f`", fixed = TRUE)
  expect_warning(air_at(list(density = 1.1, speed_of_sound_mps = 340)),
                 "Did you mean `density_kg_m3`?", fixed = TRUE)
  expect_warning(quiet(estimate_bc(2650, 175, 0.308, list(c(100, 0), c(300, 10)),
                                   atmosphere = list(alt = 5000), units = "imperial")),
                 "The atmosphere list has `alt`", fixed = TRUE)
})

test_that("Monte Carlo params and convergence lists are checked", {
  inp <- load()
  inp$muzzle_angle <- calculate_zero_angle(inp, 100, units = "imperial")
  mc <- function(...) run_monte_carlo(inp, ..., seed = 1, units = "imperial")
  expect_warning(
    typo <- mc(params = list(num_simulations = 50, velocity_sd = 10, target_distance = 300)),
    "The Monte Carlo params list has `velocity_sd`, which no function reads, so it does nothing. Did you mean `velocity_std_dev`?",
    fixed = TRUE
  )
  real <- mc(params = list(num_simulations = 50, velocity_std_dev = 10, target_distance = 300))
  # The misspelt SD flew no spread at all.
  expect_true(all(typo$impacts$reached_target) && all(real$impacts$reached_target))
  expect_lt(sd(typo$impacts$y), 1e-9)
  expect_gt(sd(real$impacts$y), 0.001)
  expect_warning(mc(params = list(num_simulations = 5, wind_direction_std_dev = 0.1)),
                 "Give it as the function's own `wind_direction_std_dev` argument.", fixed = TRUE)
  expect_warning(
    quiet(run_monte_carlo_adaptive(ballistic_inputs(), params = list(velocity_std_dev = 1),
                                   convergence = list(half_width = 0.1, max_samples = 10,
                                                      min_samples = 10, batch_size = 10))),
    "The convergence list has `half_width`, which no function reads, so it does nothing. Did you mean `target_half_width`?",
    fixed = TRUE
  )
})

test_that("integrate_trajectory() checks its params against the kernel's names", {
  v0 <- 2650 * 0.3048
  p <- list(mass_kg = 0.01134, bc = 0.262, drag_model = "G7", bullet_diameter = 0.00782,
            bullet_length = 0.0315, target_distance_m = 900)
  run <- function(params) {
    tr <- integrate_trajectory(c(0, 0, 0, v0, 0.0011 * v0, 0), c(0, 3), params, "RK4", 1e-6,
                               0.001)
    tr[nrow(tr), "y"]
  }
  # Here the inputs list's names are the wrong ones.
  expect_warning(
    run(c(p, use_enhanced_spin_drift = TRUE)),
    "integrate_trajectory()'s params list has `use_enhanced_spin_drift`, which no function reads, so it does nothing. Did you mean `enable_spin_drift`?",
    fixed = TRUE
  )
  no_bc <- p[names(p) != "bc"]
  expect_warning(y_typo <- run(c(no_bc, bc_value = 0.262)), "Did you mean `bc`?", fixed = TRUE)
  # It flew the kernel's default BC, 0.5, not the 0.262 given.
  expect_equal(y_typo, run(no_bc))
  expect_gt(abs(y_typo - run(p)), 0.5)
  expect_warning(run(c(p, latitude = 40)), "Did you mean `latitude_deg`?", fixed = TRUE)
  expect_warning(run(c(p, list(atmosphere = list(altitude_ft = 9000)))),
                 "The atmosphere list has `altitude_ft`", fixed = TRUE)
  expect_warning(quiet(run(c(p, shooting_angle = 10))), "shooting_angle = 10 is read in radians",
                 fixed = TRUE)
})

test_that("every function that flies an inputs list checks its names", {
  bad <- load(enable_spin_drift = TRUE)
  bad$bc_type <- "not a drag model"   # the engine refuses it at once, after the check
  calls <- list(
    solve_trajectory = function() solve_trajectory(bad),
    calculate_zero_angle = function() calculate_zero_angle(bad, 100),
    calculate_zero_range = function() calculate_zero_range(bad, 0.001),
    ballistics_solver = function() ballistics_solver(bad),
    calculate_lead = function() calculate_lead(bad),
    lead_table = function() lead_table(bad),
    run_monte_carlo = function() run_monte_carlo(bad, params = list(num_simulations = 5)),
    run_monte_carlo_adaptive = function() run_monte_carlo_adaptive(bad),
    solve_trajectory_mc = function() solve_trajectory_mc(bad),
    apply_dsf_trajectory = function() apply_dsf_trajectory(bad, data.frame()),
    fast_integrate = function() fast_integrate(bad, c(0, 0, 0, 800, 0, 0)),
    aerodynamic_jump_launch_offset = function() aerodynamic_jump_launch_offset(bad),
    compute_derivatives = function() compute_derivatives(c(0, 0, 0), c(800, 0, 0), bad),
    derivatives_interpolated_bc = function() derivatives_interpolated_bc(1, data.frame(), bad),
    effective_sg = function() effective_sg(bad),
    stability_coefficient = function() stability_coefficient(bad),
    adjusted_muzzle_velocity = function() adjusted_muzzle_velocity(bad)
  )
  for (nm in names(calls)) {
    expect_warning(quiet(calls[[nm]]()), "`enable_spin_drift`, which no function reads",
                   fixed = TRUE, info = nm)
  }
})

test_that("suppressWarnings() silences it, and under options(warn = 2) it is an error", {
  expect_no_warning(suppressWarnings(at1000(load(enable_spin_drift = TRUE))))
  old <- options(warn = 2)
  on.exit(options(old))
  expect_error(at1000(load(enable_spin_drift = TRUE)), "`enable_spin_drift`", fixed = TRUE)
})

# The lists of names are the names the Rust mappers read. Run from the source tree, the test
# reads them out of the mappers, so a field added there without being added here fails.
mapper_fields <- function(file, fn) {
  path <- test_path("..", "..", "src", "rust", "src", file)
  if (!file.exists(path)) return(NULL)
  src <- readLines(path, warn = FALSE)
  start <- grep(sprintf("fn %s(", fn), src, fixed = TRUE)[[1]]
  end <- start + which(grepl("^}", src[-seq_len(start)]))[[1]]
  body <- paste(src[start:end], collapse = "\n")
  pat <- '(get_[a-z0-9]+\\(&(m|map|pm), "[a-z_0-9]+"\\)|\\.get\\("[a-z_0-9]+"\\)|contains_key\\("[a-z_0-9]+"\\))'
  hits <- regmatches(body, gregexpr(pat, body))[[1]]
  unique(sub('^[^"]*"([a-z_0-9]+)".*$', "\\1", hits))
}

test_that("each list's names are exactly the names its Rust reader reads", {
  inputs <- mapper_fields("mappers.rs", "robj_to_ballistic_inputs")
  skip_if(is.null(inputs), "run from the source tree")
  fields <- ballistics:::.FIELDS
  # caliber_inches and weight_grains are read, then always replaced (they warn as derived).
  expect_setequal(setdiff(inputs, c("caliber_inches", "weight_grains")), fields$inputs)
  expect_setequal(mapper_fields("mappers.rs", "robj_to_wind_conditions"), fields$wind)
  expect_setequal(mapper_fields("mappers.rs", "robj_to_atmosphere_with_presence"),
                  fields$atmosphere)
  expect_setequal(mapper_fields("mappers.rs", "robj_to_mc_params"), fields$mc_params)
  expect_setequal(mapper_fields("mappers.rs", "robj_to_mc_convergence"), fields$convergence)
  expect_setequal(mapper_fields("mod_solver.rs", "robj_to_kernel_atmosphere"),
                  fields$kernel_atmosphere)
  expect_setequal(mapper_fields("mod_solver.rs", "rust_integrate_trajectory"),
                  fields$integration_params)
  # The readers of an inputs list's own wind and air, and of the params' base wind, read no
  # name the lists above leave out.
  expect_true(all(mapper_fields("mappers.rs", "inputs_wind") %in% fields$inputs))
  expect_true(all(mapper_fields("mappers.rs", "inputs_air") %in% fields$inputs))
  expect_true(all(mapper_fields("mod_uncertainty.rs", "mc_base_wind") %in% fields$mc_params))
  # Every hint names a real field of its list.
  for (kind in names(ballistics:::.FIELD_HINTS)) {
    expect_true(all(ballistics:::.FIELD_HINTS[[kind]] %in% fields[[kind]]), info = kind)
  }
})
