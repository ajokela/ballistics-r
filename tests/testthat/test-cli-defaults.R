# A default left out flies the CLI's value wherever leaving it out of the CLI gives another
# answer for the same load. The pinned numbers come from the 0.51.0 CLI, run as noted, or the
# 0.53.0 CLI where 0.53.0 moved them (the comment says which). The
# CLI reads `-b` without `--drag-model` as G1; R refuses a BC without its model, so the R
# calls name G1.

load_308 <- function(...) {
  ballistic_inputs(muzzle_velocity = 2700, bc_value = 0.475, bc_type = "G1", bullet_mass = 168,
                   bullet_diameter = 0.308, ...)
}

rd_text <- function(topic) {
  db <- tools::Rd_db("ballistics")
  out <- utils::capture.output(
    tools::Rd2txt(db[[paste0(topic, ".Rd")]], options = list(code_quote = FALSE))
  )
  gsub("\\s+", " ", paste(out, collapse = " "))
}

test_that("the truing functions, given a G1 BC, give the CLI's numbers", {
  # 0.53.0 CLI: ballistics true-velocity --offline --measured-drop 3.65 --range 600 --bc 0.475
  # -m 168 -d 0.308: effective_velocity 2901.9012451171875 (0.51.0: 2906.25).
  tv <- true_velocity(3.65, 600, 0.475, drag_model = "G1", units = "imperial")
  expect_equal(tv[["effective_velocity_fps"]], 2901.9012451171875, tolerance = 1e-6)

  # ... --chrono-velocity 2650 --chrono-distance 10: effective_velocity 2901.9012451171875 and
  # velocity_adjustment 245.50664592792918, so the screen reading back-solves to 2656.395.
  cc <- correct_chrono_velocity(2650, screen_distance_m = 3.048, bc = 0.475, drag_model = "G1",
                                units = "imperial")
  expect_equal(cc[["muzzle_velocity_fps"]], 2901.9012451171875 - 245.50664592792918,
               tolerance = 1e-6)

  # ... --measured-drop 1.15 --range 300 --observed 600:3.65 --observed 900:6.7 (0.53.0):
  # fitted_muzzle_velocity 2654.959902590803, fitted_bc 0.9174593324820616.
  obs <- data.frame(range_yd = c(300, 600, 900), drop = c(1.15, 3.65, 6.7))
  fit <- multi_observation_truing(obs, bc_input = 0.475, drag_model = "G1")
  expect_equal(fit[["fitted_mv_fps"]], 2654.959902590803, tolerance = 1e-6)
  expect_equal(fit[["fitted_bc"]], 0.9174593324820616, tolerance = 1e-6)
  expect_true(fit[["bc_fitted"]])

  # Each default BC goes with the model it is a BC of: 0.5 is a G1 BC and 0.25 a G7 BC for the
  # default 168 gr .308.
  expect_identical(correct_chrono_velocity(2650),
                   correct_chrono_velocity(2650, bc = 0.5, drag_model = "G1"))
  expect_identical(multi_observation_truing(obs),
                   multi_observation_truing(obs, bc_input = 0.25, drag_model = "G7"))
})

test_that("estimate_bc_segments takes the CLI's model", {
  # ballistics generate-bc-segments -b 0.475 -m 168 -d 0.308 -o json: four bands.
  seg <- estimate_bc_segments(0.475, drag_model = "G1")
  expect_equal(seg[["velocity_min"]], c(2800, 2200, 1600, 0))
  expect_equal(seg[["velocity_max"]], c(5000, 2800, 2200, 1600))
  expect_equal(seg[["bc_value"]],
               c(0.475, 0.4703062083333333, 0.46091862499999997, 0.45153104166666663),
               tolerance = 1e-12)
  expect_identical(seg, estimate_bc_segments(0.475, model = "", drag_model = "G1"))
})

test_that("the powder model switched on alone flies the CLI's 1 fps/F from 70 F", {
  v0 <- function(inp, atm, units) {
    tr <- solve_trajectory(inp, atmosphere = atm, units = units, max_range = 100)
    tr[["points"]][["velocity_magnitude"]][1]
  }
  hot_f <- atmospheric_conditions(temperature = 95)
  # ballistics trajectory -v 2700 -b 0.475 -m 168 -d 0.308 --use-powder-sensitivity
  # --temperature 95: 2725.0 fps at the muzzle (it was 2700, no change at all).
  expect_equal(v0(load_308(use_powder_sensitivity = TRUE), hot_f, "imperial"), 2725,
               tolerance = 1e-9)
  # ... --powder-temp-sensitivity 2: 2750.0; ... --powder-temp 59: 2736.0.
  expect_equal(v0(load_308(use_powder_sensitivity = TRUE, powder_temp_sensitivity = 2),
                  hot_f, "imperial"), 2750, tolerance = 1e-9)
  expect_equal(v0(load_308(use_powder_sensitivity = TRUE, powder_temp = 59), hot_f,
                  "imperial"), 2736, tolerance = 1e-9)
  # -u metric trajectory -v 822.96 ... --use-powder-sensitivity --temperature 35: 830.58.
  metric <- ballistic_inputs(muzzle_velocity = 822.96, bc_value = 0.475, bc_type = "G1",
                             bullet_mass = 0.010886, bullet_diameter = 0.0078232,
                             use_powder_sensitivity = TRUE)
  expect_equal(v0(metric, atmospheric_conditions(temperature = 35), "metric"), 830.58,
               tolerance = 1e-9)
  # Switched off, nothing changes.
  expect_equal(v0(load_308(), hot_f, "imperial"), 2700, tolerance = 1e-9)
  # adjusted_muzzle_velocity() reads the same SI inputs.
  si <- c(metric, list(temperature = 35))
  expect_equal(adjusted_muzzle_velocity(si), 830.58, tolerance = 1e-9)
})

test_that("resolve_powder_velocity is the CLI's powder command by default", {
  # ballistics powder -v 2700 --temperature 95: 2725.0 (it returned 2700).
  expect_equal(resolve_powder_velocity(2700 * 0.3048, (95 - 32) * 5 / 9) / 0.3048, 2725,
               tolerance = 1e-9)
  # ballistics -u metric powder -v 822.96 --temperature 35: 830.6 (to one decimal).
  expect_equal(resolve_powder_velocity(822.96, 35), 822.96 + 0.54864 * (35 - 190 / 9),
               tolerance = 1e-12)
  expect_equal(resolve_powder_velocity(822.96, 35, use_powder_sensitivity = FALSE), 822.96)
})

test_that("wind shear switched on alone is the CLI's power law", {
  # ballistics trajectory -v 2700 -b 0.475 -m 168 -d 0.308 --wind-speed 10
  # --wind-direction 90 --angle 2 --max-range 1500 --ignore-ground-impact
  # [--enable-wind-shear]: lateral at 1200 yd -158.6776 in without shear, -167.2645 with.
  lateral_1200 <- function(...) {
    inp <- load_308(sight_height = 2, muzzle_height = 60, ground_threshold = -1e9,
                    muzzle_angle = 2 * pi / 180, ...)
    tr <- solve_trajectory(inp, wind = wind_conditions(10, pi / 2),
                           atmosphere = atmospheric_conditions(temperature = 59,
                                                               pressure = 29.92),
                           units = "imperial", max_range = 1500)
    stats::approx(tr[["points"]][["x"]], tr[["points"]][["z"]], xout = 1200)[["y"]]
  }
  plain <- lateral_1200()
  sheared <- lateral_1200(enable_wind_shear = TRUE)
  expect_equal(plain, -158.6776, tolerance = 0.01 / 158)
  expect_equal(sheared, -167.2645, tolerance = 0.01 / 167)
  expect_identical(sheared, lateral_1200(enable_wind_shear = TRUE,
                                         wind_shear_model = "power_law"))
  expect_identical(plain, lateral_1200(enable_wind_shear = TRUE, wind_shear_model = "none"))

  # integrate_trajectory()'s params read the switch the same way.
  side <- function(...) {
    params <- c(list(mass_kg = 0.010886, bc = 0.475, drag_model = "G1",
                     wind_segments = data.frame(speed_kmh = 16.09344, angle_deg = 90,
                                                until_m = 3000)), list(...))
    out <- integrate_trajectory(c(0, 1.5, 0, 823, 30, 0), c(0, 1.5), params)
    out[["z"]][nrow(out)]
  }
  expect_identical(side(enable_wind_shear = TRUE),
                   side(enable_wind_shear = TRUE, wind_shear_model = "power_law"))
  expect_false(identical(side(enable_wind_shear = TRUE), side()))
})

test_that("solve_trajectory stops at 1000 of the unit system's distance unit, as the CLI", {
  # ballistics trajectory ... --max-range 1000 --ignore-ground-impact ends at 1000 yd, TOF
  # 1.700 s; R ended at the engine's 1000 m (1093.61 yd, TOF 1.942 s).
  imp <- solve_trajectory(load_308(), units = "imperial")
  expect_equal(imp[["max_range"]], 1000, tolerance = 1e-6)
  expect_equal(imp[["time_of_flight"]], 1.700, tolerance = 0.001)
  expect_identical(imp, solve_trajectory(load_308(), units = "imperial", max_range = 1000))
  met <- solve_trajectory(load_308(), units = "metric")
  expect_equal(met[["max_range"]], 1000, tolerance = 1e-6)
})

test_that("an imperial sight height left out is the CLI's 2 in", {
  # ballistics zero -v 2700 -b 0.475 -m 168 -d 0.308 --target-distance 100:
  # zero_angle_mrad 1.2512207031250004 (0.05 m, the engine's, gave 1.242065).
  expect_equal(calculate_zero_angle(load_308(), 100, units = "imperial") * 1000,
               1.2512207031250004, tolerance = 1e-6)
  expect_identical(calculate_zero_angle(load_308(), 100, units = "imperial"),
                   calculate_zero_angle(load_308(sight_height = 2), 100, units = "imperial"))
  # ballistics zero ... --from-angle 0.08: near 54.00985 yd, far 141.18396 yd.
  zr <- calculate_zero_range(load_308(), zero_angle_rad = 0.08 * pi / 180, units = "imperial")
  expect_equal(zr[["near_yd"]], 54.00985341225179, tolerance = 1e-4)
  expect_equal(zr[["far_yd"]], 141.18396044091847, tolerance = 1e-4)
  # auto_zero flies the same 2 in.
  expect_identical(solve_trajectory(load_308(), units = "imperial", auto_zero = TRUE),
                   solve_trajectory(load_308(sight_height = 2), units = "imperial",
                                    auto_zero = TRUE))
  # Metric keeps 0.05 m, the CLI's 50 mm.
  m <- ballistic_inputs(muzzle_velocity = 822.96, bc_value = 0.475, bc_type = "G1",
                        bullet_mass = 0.010886, bullet_diameter = 0.0078232)
  expect_identical(calculate_zero_angle(m, 100),
                   calculate_zero_angle(c(m, list(sight_height = 0.05)), 100))
})

test_that("range_table blows a wind speed without a direction from 90, come_ups from 0", {
  req <- list(muzzle_velocity = 2700, ballistic_coefficient = 0.475, drag_model = "g1",
              mass = 168, diameter = 0.308, zero_distance = 100, start = 600, end = 600,
              step = 100, wind_speed = 10)
  # ballistics range-table -v 2700 -b 0.475 -m 168 -d 0.308 --zero-distance 100 --start 600
  # --end 600 --step 100 --wind-speed 10: wind_adj -1.4698008958731672 on 0.53.0 (R gave 0;
  # 0.51.0 -1.469724450725938, before the 1013.25 hPa default pressure).
  rt <- as.data.frame(range_table(req))
  expect_equal(rt[["wind_adj"]], -1.4698008958731672, tolerance = 1e-9)
  expect_identical(rt, as.data.frame(range_table(c(req, list(wind_direction_deg = 90)))))
  # ballistics come-ups ... --wind-speed 10: come_up 4.372727785754953 on 0.53.0
  # (4.372640909138055 on 0.51.0), a headwind.
  cu <- as.data.frame(come_ups(req))
  expect_equal(cu[["drop_adj"]], 4.372727785754953, tolerance = 1e-9)
  expect_identical(cu, as.data.frame(come_ups(c(req, list(wind_direction_deg = 0)))))
  # ?card_request says so.
  cards <- rd_text("card_request")
  expect_false(grepl("when given neither).", cards, fixed = TRUE))
  expect_true(grepl("blows from 90, a full-value wind from the right, in range_table()",
                    cards, fixed = TRUE))
})

test_that("the help states the defaults the functions use", {
  mc <- rd_text("run_monte_carlo")
  expect_false(grepl("muzzle velocity SD (m/s metric, fps imperial). Default 0", mc,
                     fixed = TRUE))
  expect_false(grepl("wind_direction_std_dev; a spread you leave out is 0", mc, fixed = TRUE))
  expect_true(grepl("Left out, params is list(num_simulations = 500, velocity_std_dev = 3.0)",
                    mc, fixed = TRUE))
  expect_true(grepl("The CLI's monte-carlo defaults differ", mc, fixed = TRUE))
  ad <- rd_text("run_monte_carlo_adaptive")
  expect_false(grepl("A spread you leave out is 0.", ad, fixed = TRUE))
  expect_true(grepl("Default list(velocity_std_dev = 3.0)", ad, fixed = TRUE))
  wez <- rd_text("compute_wez")
  expect_false(grepl("Every SD you leave at 0 is switched off", wez, fixed = TRUE))
  for (p in c("--velocity-std: 1.0", "--bc-std: 0.01", "--wind-std: 1.0")) {
    expect_true(grepl(p, wez, fixed = TRUE), info = p)
  }
  for (topic in c("calculate_zero_angle", "calculate_zero_range", "estimate_bc",
                  "run_monte_carlo", "compute_wez")) {
    expect_true(grepl('"metric" (the default)', rd_text(topic), fixed = TRUE), info = topic)
  }
})
