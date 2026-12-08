# The air and wind an inputs list names are flown when the `atmosphere` / `wind` argument is
# left out, and the argument is flown instead when it is given (0.52.0 dropped the list's).

si <- function(...) {
  ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175 * 0.00006479891,
                   muzzle_velocity = 2650 * 0.3048, bullet_diameter = 0.308 * 0.0254,
                   bullet_length = 1.24 * 0.0254, twist_rate = 10, sight_height = 0.0381, ...)
}
air <- atmospheric_conditions(temperature = 35, pressure = 900, humidity = 20, altitude = 1500)
wnd <- wind_conditions(5, pi / 2)
inp <- si(temperature = 35, pressure = 900, humidity_percent = 20, altitude = 1500,
          wind_speed = 5, wind_angle = pi / 2)

test_that("solve_trajectory flies the list's air and wind, in both unit systems", {
  expect_identical(solve_trajectory(inp, max_range = 600)$points,
                   solve_trajectory(si(), wind = wnd, atmosphere = air, max_range = 600)$points)
  imp <- function(...) {
    ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175, muzzle_velocity = 2650,
                     bullet_diameter = 0.308, sight_height = 1.5, target_distance = 100, ...)
  }
  a <- solve_trajectory(imp(temperature = 95, pressure = 25.5, altitude = 5000, humidity_percent = 20,
                            wind_speed = 10, wind_angle = pi / 2),
                        max_range = 600, units = "imperial", auto_zero = TRUE)
  b <- solve_trajectory(imp(), max_range = 600, units = "imperial", auto_zero = TRUE,
                        wind = wind_conditions(10, pi / 2),
                        atmosphere = atmospheric_conditions(95, 25.5, 20, 5000))
  expect_identical(a$points, b$points)
  # Not the 0.52.0 numbers, which ignored the list: the hot, thin air keeps more velocity.
  plain <- solve_trajectory(imp(), max_range = 600, units = "imperial", auto_zero = TRUE)
  expect_gt(a$impact_velocity, plain$impact_velocity + 100)
  expect_lt(tail(a$points$z, 1), -20)
})

test_that("an argument is flown instead of the list's air and wind", {
  expect_identical(
    solve_trajectory(si(temperature = -30, wind_speed = 20), wind = wnd, atmosphere = air)$points,
    solve_trajectory(si(), wind = wnd, atmosphere = air)$points)
})

test_that("an omitted temperature or pressure is the standard value at the list's altitude", {
  expect_identical(solve_trajectory(si(altitude = 1500))$points,
                   solve_trajectory(si(), atmosphere = atmospheric_conditions(altitude = 1500))$points)
})

test_that("the powder model reads the air the list names", {
  expect_identical(
    solve_trajectory(si(use_powder_sensitivity = TRUE, temperature = 0))$points,
    solve_trajectory(si(use_powder_sensitivity = TRUE),
                     atmosphere = atmospheric_conditions(temperature = 0))$points)
})

test_that("zero, zero range, lead, the solver object and DSF truing fly the list's air and wind", {
  expect_identical(calculate_zero_angle(inp, target_distance = 300),
                   calculate_zero_angle(si(), target_distance = 300, wind = wnd, atmosphere = air))
  expect_identical(calculate_zero_range(inp, 0.003),
                   calculate_zero_range(si(), 0.003, wind = wnd, atmosphere = air))
  expect_identical(calculate_lead(inp, 4, 90, 400),
                   calculate_lead(si(), 4, 90, 400, wind = wnd, atmosphere = air))
  obs <- function(i, ...) {
    s <- ballistics_solver(i, ...); s$set_max_range(600); invisible(s$solve())
    s$observation_at_range(500)
  }
  expect_identical(obs(inp), obs(si(), wind = wnd, atmosphere = air))
  dsf <- data.frame(mach = c(0.8, 1.1), dsf = c(1.02, 1))
  expect_identical(apply_dsf_trajectory(inp, max_range_m = 600, dsf_points = dsf),
                   apply_dsf_trajectory(si(), wind = wnd, atmosphere = air, max_range_m = 600,
                                        dsf_points = dsf))
})

test_that("the Monte Carlo base wind falls back to the list's wind", {
  aimed <- function(i) { i$muzzle_angle <- 0.0025; i }
  p <- list(num_simulations = 20, target_distance = 500, velocity_std_dev = 2)
  expect_identical(run_monte_carlo(aimed(inp), params = p, seed = 1),
                   run_monte_carlo(aimed(si()), wind = wnd, atmosphere = air, params = p, seed = 1))
  expect_error(run_monte_carlo(aimed(inp), params = c(p, base_wind_speed = 3), seed = 1),
               "give the base wind once")
  expect_identical(run_monte_carlo(aimed(si(wind_speed = 9)), wind = wnd, params = p, seed = 1),
                   run_monte_carlo(aimed(si()), wind = wnd, params = p, seed = 1))
})

test_that("the kernels fly the list's air and wind", {
  v0 <- 2650 * 0.3048
  st <- c(0, 0, 0, v0 * cos(0.0025), v0 * sin(0.0025), 0)
  expect_identical(
    fast_integrate(inp, st, t_span = c(0, 2), horiz_m = 500)$trajectory,
    fast_integrate(si(), st, t_span = c(0, 2), horiz_m = 500,
                   atmosphere = list(temperature_c = 35, pressure_hpa = 900, humidity_percent = 20,
                                     altitude_m = 1500),
                   wind_segments = data.frame(speed_kmh = 18, angle_deg = 90,
                                              until_m = .Machine$double.xmax))$trajectory)
  expect_identical(
    compute_derivatives(c(0, 0, 0), c(v0, 0, 0), inputs = inp),
    compute_derivatives(c(0, 0, 0), c(v0, 0, 0), inputs = si(),
                        wind_vector = wind_vector(5, pi / 2),
                        atmosphere = list(temperature_c = 35, pressure_hpa = 900,
                                          humidity_percent = 20, altitude_m = 1500)))
  j <- si(wind_speed = 5, wind_angle = pi / 2, enable_aerodynamic_jump = TRUE)
  expect_identical(aerodynamic_jump_launch_offset(c(j, temperature = -10, pressure = 850)),
                   aerodynamic_jump_launch_offset(j, atmosphere = list(temperature_c = -10,
                                                                       pressure_hpa = 850)))
})

test_that("the stability functions read the list's air, value by value", {
  cold <- si(temperature = -10, pressure = 850)
  expect_identical(effective_sg(cold), effective_sg(si(), temp_c = -10, press_hpa = 850))
  expect_identical(stability_coefficient(cold),
                   stability_coefficient(si(), temperature_c = -10, pressure_hpa = 850))
  expect_identical(effective_sg(cold, temp_c = 20), effective_sg(si(), temp_c = 20, press_hpa = 850))
  expect_identical(effective_sg(si()), effective_sg(si(), temp_c = 15, press_hpa = 1013.25))
})
