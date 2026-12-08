# The print methods show the results, not only a count of them (a tester could not see what
# error_budget(), tolerance_envelope(), compute_wez() and run_monte_carlo() had found).

test_that("an error budget prints each range's spread, its sources and the unavailable ones", {
  q <- solve_request_v1()
  q$wind <- list(speed_mps = 4, direction_from_rad = pi / 2)
  eb <- error_budget(q, list(muzzle_velocity_mps = 3, wind_speed = 1, coriolis_enabled = 1),
                     c(300, 600), list(radius_m = 0.15))
  out <- capture.output(res <- print(eb))
  expect_identical(res, eb)
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "2 ranges, 2 sources")
  expect_match(txt, "At 300 m: SD drop", fixed = TRUE)
  expect_match(txt, "At 600 m: SD drop", fixed = TRUE)
  expect_match(txt, "wind_speed +1 +m/s", perl = TRUE)
  expect_match(txt, "muzzle_velocity_mps +3 +m/s", perl = TRUE)
  share <- sprintf("%.1f%%", 100 * eb$rows[[2]]$sources[[1]]$variance_share)
  expect_match(txt, share, fixed = TRUE)
  expect_match(txt, sprintf("P(hit) %.1f%%", 100 * eb$rows[[2]]$p_hit), fixed = TRUE)
  expect_match(txt, "Not propagated:\n    coriolis_enabled (categorical_axis)", fixed = TRUE)
})

test_that("a tolerance envelope prints each input's bounds", {
  q <- solve_request_v1()
  te <- tolerance_envelope(q, c("muzzle_velocity_mps", "latitude"), 600, list(radius_m = 0.25),
                           domains = list(muzzle_velocity_mps = c(700, 900),
                                          latitude = c(-1, 1)))
  txt <- paste(capture.output(print(te)), collapse = "\n")
  ax <- te$axes[[1]]
  expect_match(txt, "at 600 m, 1 input", fixed = TRUE)
  expect_match(txt, format(signif(ax$near_bound, 4)), fixed = TRUE)
  expect_match(txt, format(signif(ax$far_bound, 4)), fixed = TRUE)
  expect_match(txt, "latitude (axis_absent)", fixed = TRUE)
})

test_that("a WEZ prints each range's hit probability and the shares behind it", {
  w <- compute_wez(velocity = 800, bc = 0.25, drag_model = "G7", mass = 0.0113,
                   diameter = 0.00782, num_sims = 20,
                   velocity_std = 3, wez_start = 100, wez_end = 200, wez_step = 100,
                   target_size = list(radius_m = 0.15))
  txt <- paste(capture.output(print(w)), collapse = "\n")
  expect_match(txt, "one hold on the line of sight", fixed = TRUE)
  expect_match(txt, "100.0 m", fixed = TRUE)
  expect_match(txt, sprintf("%.1f%%", 100 * w$rows[[2]]$p_hit), fixed = TRUE)
  expect_match(txt, "wind_call", fixed = TRUE)
})

test_that("a Monte Carlo result prints its spread, shortfall and impact velocity", {
  m <- run_monte_carlo(seed = 1, params = list(num_simulations = 20, velocity_std_dev = 3,
                                               target_distance = 300))
  txt <- paste(capture.output(print(m)), collapse = "\n")
  expect_match(txt, "short: 0.0%", fixed = TRUE)
  expect_match(txt, "SD vertical", fixed = TRUE)
  expect_match(txt, sprintf("mean %s m/s", format(signif(mean(m$impact_velocities), 4))),
               fixed = TRUE)
})

# Inputs these functions used to take without complaint, or refuse for no good reason.

test_that("tolerance_envelope() names the axes that lack a search domain", {
  q <- solve_request_v1()
  expect_error(tolerance_envelope(q, c("wind_speed", "temperature"), 300, list(radius_m = 0.1),
                                  domains = list(wind_speed = c(0, 10))),
               "missing: temperature", fixed = TRUE)
  expect_error(tolerance_envelope(q, "wind_speed", 300, list(radius_m = 0.1)),
               "missing: wind_speed", fixed = TRUE)
})

test_that("more hits than trials is an error", {
  expect_error(wilson_interval(11, 10, "p95"), "cannot exceed trials")
  cs <- confidence_sequence("p95")
  expect_error(cs$update_batch(11, 10), "cannot exceed trials")
  expect_length(wilson_interval(10, 10, "p95"), 2L)
})

test_that("perturbation_with_axis() reads drag models and twist hands in any case", {
  q <- solve_request_v1()
  lower <- perturbation_with_axis(q, "drag_model", "g1")
  upper <- perturbation_with_axis(q, "drag_model", "G1")
  expect_identical(lower$projectile$drag_model, "G1")
  expect_identical(lower, upper)
  expect_identical(perturbation_with_axis(q, "twist_direction", "Left")$rifle$twist_direction,
                   "left")
  expect_error(perturbation_with_axis(q, "twist_direction", "G1"), "Invalid categorical")
})

test_that("run_monte_carlo_adaptive() fills an omitted convergence field with the CLI default", {
  # min_samples left out: the CLI's 1000, not the 100 this binding used to put there.
  amc <- run_monte_carlo_adaptive(
    ballistic_inputs(target_distance = 100),
    params = list(velocity_std_dev = 3, target_distance = 100),
    convergence = list(target_half_width = 0.5, batch_size = 500),
    seed = 1
  )
  expect_gte(amc$samples, 1000)
})

test_that("density_altitude() reads an empty atmosphere as standard air", {
  da <- density_altitude()
  expect_identical(density_altitude(list(atmosphere = list())), da)
  # The request itself must still name its atmosphere, and the error says so.
  expect_error(density_altitude(list()), "missing required field `atmosphere`", fixed = TRUE)
  expect_equal(da$atmosphere$pressure_pa, 101325, tolerance = 1e-6)
})

test_that("air_at() gives NA, not 0, for the pressure of uniform air", {
  u <- air_at(list(density_kg_m3 = 1.2, speed_of_sound_mps = 340), downrange_m = c(0, 100))
  expect_true(all(is.na(u$pressure_pa)))
  expect_equal(u$density_kg_m3, c(1.2, 1.2))
  s <- air_at(NULL, downrange_m = 0)
  expect_equal(s$pressure_pa, 101325, tolerance = 1e-6)
})

test_that("compare_loads() makes the CLI's checks before it solves", {
  two <- c("A:G7:0.25:175:2700:0.308", "B:G7:0.24:168:2750:0.308")
  expect_error(compare_loads(two, step = 0, units = "imperial"), "`step` must be between")
  expect_error(compare_loads(two[1], units = "imperial"), "at least 2 loads")
  expect_error(compare_loads(two, start = 500, end = 300, units = "imperial"),
               "`start` must be less than `end`", fixed = TRUE)
  expect_match(compare_loads(two, end = 300, units = "imperial")$text, "Load Comparison",
               fixed = TRUE)
})

test_that("render_terminal_chart() takes a whole-number matrix", {
  m <- matrix(c(1:5, c(2L, 4L, 1L, 3L, 5L)), ncol = 2)
  expect_identical(render_terminal_chart(list(a = m), 20, 6),
                   render_terminal_chart(list(a = m + 0), 20, 6))
})

test_that("wind_field() names the settings a profile type needs", {
  expect_error(wind_field("log", reference_speed_mps = 5),
               "needs reference_height_m, roughness_m, direction_from_deg", fixed = TRUE)
  expect_s3_class(wind_field("constant", wx = -3), class(wind_field("constant")))
})
