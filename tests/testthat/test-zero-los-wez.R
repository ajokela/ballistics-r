imperial_308 <- function() {
  ballistic_inputs(
    bc_value = 0.243, bc_type = "G7", bullet_mass = 168, muzzle_velocity = 2650,
    bullet_diameter = 0.308, sight_height = 1.5, target_distance = 100
  )
}

test_that("auto_zero zeroes on the line of sight, as the CLI and solve_v1 do", {
  traj <- solve_trajectory(
    imperial_308(),
    wind = wind_conditions(speed = 10, direction = pi / 2),
    max_range = 1000, units = "imperial", auto_zero = TRUE
  )
  p <- traj$points
  expect_true("drop" %in% names(p))
  # The muzzle sits one sight height below the line of sight.
  expect_equal(p$drop[1], 1.5, tolerance = 1e-9)
  drop_at <- function(r) stats::approx(p$x, p$drop, xout = r)$y
  # Zeroed: the bullet crosses the line of sight at the zero range (was 1.5 in low).
  expect_lt(abs(drop_at(100)), 0.01)
  # The same load through the explicit-SI v1 contract (the CLI's `solve-json`).
  req <- solve_request_v1(
    wind = list(speed_mps = 4.4704, direction_from_rad = pi / 2), sight_height_m = 0.0381,
    max_range_m = 914.4, zero_distance_m = 91.44, sampling = list(interval_m = 91.44)
  )
  v1 <- solve_v1(req)
  v1_drop_in <- v1$samples$drop_m[nrow(v1$samples)] / 0.0254
  expect_equal(drop_at(1000), v1_drop_in, tolerance = 1e-4)
  # drop is the line of sight minus the solver-frame height.
  expect_equal(p$drop, 1.5 - p$y, tolerance = 1e-9)
})

test_that("zero solvers take target_height as an offset from the line of sight, as the CLI", {
  inp <- imperial_308()
  los <- calculate_zero_angle(inp, 100, units = "imperial")
  expect_equal(calculate_zero_angle(inp, 100, target_height = 0, units = "imperial"), los)
  expect_equal(calculate_zero_angle(inp, 100, target_height = NULL, units = "imperial"), los)
  # 1.5 in above the line of sight at 100 yd: about 1.5 in / 100 yd steeper.
  high <- calculate_zero_angle(inp, 100, target_height = 1.5, units = "imperial")
  expect_equal(high - los, 0.0381 / 91.44, tolerance = 0.02)
  zr <- calculate_zero_range(inp, los, units = "imperial")
  expect_true(any(abs(unlist(zr) - 100) < 1))
  expect_equal(calculate_zero_range(inp, los, target_height = 0, units = "imperial"), zr)
})

test_that("calculate_zero_angle matches the CLI's zero command bit for bit", {
  # ballistics 0.51.0: zero --velocity 2650 --bc 0.262 --mass 175 --diameter 0.308
  #   --target-distance 100 --sight-height 1.5 --drag-model g1|g7 [--target-height 0.0416667]
  #   -o json, zero_angle_mrad. A tester's script passed target_height = 0, the 0.51.0 usage
  #   line's default, which 0.51.0.1 still read as the bore line (0.720 mrad, not 1.137).
  load <- function(bc_type) {
    ballistic_inputs(muzzle_velocity = 2650, bc_value = 0.262, bc_type = bc_type,
                     bullet_mass = 175, bullet_diameter = 0.308, sight_height = 1.5)
  }
  expect_equal(calculate_zero_angle(load("G1"), 100, target_height = 0, units = "imperial") * 1000,
               1.1688232421875002, tolerance = 1e-9)
  expect_equal(calculate_zero_angle(load("G7"), 100, target_height = 0, units = "imperial") * 1000,
               1.13677978515625, tolerance = 1e-9)
  # The CLI takes --target-height in yards; 0.0416667 yd is 1.5 in.
  expect_equal(calculate_zero_angle(load("G7"), 100, target_height = 0.0416667 * 36,
                                    units = "imperial") * 1000,
               1.5533447265625002, tolerance = 1e-6)
})

test_that("auto_zero ignores inputs$target_height and zeroes on the line of sight", {
  inp <- imperial_308()
  inp$target_distance <- 100
  base <- solve_trajectory(inp, units = "imperial", auto_zero = TRUE, max_range = 300)
  inp$target_height <- 0
  same <- solve_trajectory(inp, units = "imperial", auto_zero = TRUE, max_range = 300)
  expect_equal(same$points$y, base$points$y)
  inp$target_height <- 40
  expect_equal(solve_trajectory(inp, units = "imperial", auto_zero = TRUE, max_range = 300)$points$y,
               base$points$y)
})

test_that("solve_v1 returns its samples as a data.frame", {
  res <- solve_v1(solve_request_v1(max_range_m = 500, sampling = list(interval_m = 100)))
  s <- res$samples
  expect_true(is.data.frame(s))
  expect_equal(
    names(s)[1:7],
    c("distance_m", "time_s", "speed_mps", "energy_j", "drop_m", "windage_m", "mach")
  )
  expect_equal(nrow(s), 6)
  expect_true(is.list(s$flags))
  expect_equal(s$distance_m, seq(0, 500, by = 100), tolerance = 1e-9)
})

test_that("compute_wez passes its angles to the engine in degrees", {
  # Same inputs as `ballistics monte-carlo -v 2650 -a 0.15 -b 0.462 -m 168 -d 0.308 -n 200
  #   --velocity-std 10 --angle-std 0.0166667 --bc-std 0 --wind-std 1 --wind-direction-std 0
  #   --wind-speed 10 --wind-direction 90 --cant 2 --wez --target-size 18x30
  #   --wez-start 100 --wez-end 700 --wez-step 200`, which prints P(hit) 100%, 92%, 0%, 0%
  #   on CLI 0.51.0. Passing radians (the 0.51.0 bug) read the wind as nearly a headwind and
  #   gave 0% at 300 yd.
  w <- compute_wez(
    velocity = 2650, angle = 0.15 * pi / 180, bc = 0.462, mass = 168, diameter = 0.308,
    num_sims = 200, velocity_std = 10, angle_std = 0.0166667 * pi / 180, bc_std = 0,
    wind_std = 1, wind_direction_std = 0, wind_speed = 10, wind_direction = pi / 2,
    cant = 2 * pi / 180, target_size = "18x30", wez_start = 100, wez_end = 700,
    wez_step = 200, drag_model = "G1", units = "imperial"
  )
  p <- vapply(w$rows, function(r) r$p_hit, numeric(1))
  expect_equal(p[1], 1)
  expect_gt(p[2], 0.85)
  expect_lt(p[2], 0.98)
  expect_equal(p[3:4], c(0, 0))
})

test_that("compute_wez's automatic zero lands on its own line of sight", {
  # No dispersion and no wind: the zeroed baseline must hit a 2 x 2 in box at the zero range.
  w <- compute_wez(
    velocity = 2650, bc = 0.243, mass = 168, diameter = 0.308, num_sims = 20,
    velocity_std = 0, angle_std = 0, bc_std = 0, wind_std = 0, wind_direction_std = 0,
    wind_speed = 0, target_size = "2x2", wez_start = 100, wez_end = 100, wez_step = 100,
    drag_model = "G7", units = "imperial"
  )
  expect_equal(w$rows[[1]]$p_hit, 1)
})

test_that("plot draws drop below the line of sight and the solver-frame height", {
  traj <- solve_trajectory(imperial_308(), max_range = 500, units = "imperial", auto_zero = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_invisible(plot(traj, y = "drop"))
  expect_invisible(plot(traj, y = "height"))
  expect_invisible(plot(traj, y = "windage", col = "red"))
})

test_that("auto_zero zeroes on a level range without the shot's Coriolis, as the CLI", {
  # CLI: trajectory -v 2700 -b 0.475 -m 168 -d 0.308 --drag-model g1 --sight-height 2
  #   --auto-zero 100 --max-range 700 --full --ignore-ground-impact -o json, with
  #   --shooting-angle 20 / --cant 5 / --enable-coriolis --latitude 45 --shot-direction 90; its
  #   60 in bore.
  #   The zero angle is 0.071689665528 deg in every case. Heights are inches above the ground,
  #   interpolated from the CLI's points; the paths sample differently, so 0.01 in.
  at <- function(r, R, col) stats::approx(r$points[["x"]], r$points[[col]], xout = R)$y
  fly <- function(...) {
    inp <- ballistic_inputs(bc_value = 0.475, bc_type = "G1", bullet_mass = 168,
                            muzzle_velocity = 2700, bullet_diameter = 0.308, sight_height = 2,
                            target_distance = 100, muzzle_height = 60, ground_threshold = -1e6,
                            ...)
    solve_trajectory(inp, units = "imperial", auto_zero = TRUE, max_range = 700)
  }
  cor <- fly(enable_coriolis = TRUE, latitude = 45, shot_azimuth = pi / 2)
  expect_lt(abs(at(cor, 300, "y") - (48.7252)), 0.01)
  expect_lt(abs(at(cor, 600, "y") - (-31.0572)), 0.01)
  expect_lt(abs(at(cor, 600, "z") - (0.8687)), 0.01)
  incl <- fly(shooting_angle = 20 * pi / 180)
  expect_lt(abs(at(incl, 300, "y") - (50.0126)), 0.01)
  expect_lt(abs(at(incl, 600, "y") - (-24.9614)), 0.01)
  cant <- fly(cant_angle = 5 * pi / 180)
  expect_lt(abs(at(cant, 600, "y") - (-32.0212)), 0.01)
  expect_lt(abs(at(cant, 600, "z") - (2.1812)), 0.01)
})

test_that("calculate_zero_angle() reads the list's target_distance, and both zeroes default as the CLI", {
  # 175 gr G7 0.262 at 2650 fps, 1.5 in sight height.
  load <- function(...) {
    ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175, muzzle_velocity = 2650,
                     bullet_diameter = 0.308, sight_height = 1.5, ...)
  }
  # The list's 200 yd is the zero: `ballistics zero -u imperial ... --target-distance 200`
  # prints 1.71 mrad. 0.52.0 ignored the list and zeroed at 100 yd (1.13678 mrad).
  at200 <- calculate_zero_angle(load(target_distance = 200), units = "imperial")
  expect_equal(at200 * 1000, 1.714324951, tolerance = 1e-8)
  expect_identical(at200, calculate_zero_angle(load(), 200, units = "imperial"))
  # An argument given is used instead of the list's.
  expect_identical(calculate_zero_angle(load(target_distance = 200), 300, units = "imperial"),
                   calculate_zero_angle(load(), 300, units = "imperial"))
  # Without either, 100 yd in imperial and 100 m in metric, as the CLI.
  expect_identical(calculate_zero_angle(load(), units = "imperial"),
                   calculate_zero_angle(load(), 100, units = "imperial"))
  si <- ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175 * 0.00006479891,
                         muzzle_velocity = 2650 * 0.3048, bullet_diameter = 0.308 * 0.0254,
                         sight_height = 1.5 * 0.0254)
  expect_identical(calculate_zero_angle(si), calculate_zero_angle(si, 100))

  # solve_trajectory(auto_zero = TRUE) without a target_distance zeroes at 100 yd in imperial,
  # as calculate_zero_angle() does: the bullet crosses the line of sight again at 100 yd. 0.52.0
  # zeroed at 100 m there, a far crossing at 109.466 yd and 59.223 in of drop at 500 yd.
  far_crossing <- function(tr) {
    p <- tr$points
    i <- utils::tail(which(diff(sign(p$drop)) > 0), 1)
    p$x[i] - p$drop[i] / (p$drop[i + 1] - p$drop[i]) * (p$x[i + 1] - p$x[i])
  }
  sampled <- function(...) load(enable_trajectory_sampling = TRUE, sample_interval = 100, ...)
  tr <- solve_trajectory(sampled(), units = "imperial", auto_zero = TRUE, max_range = 500)
  expect_equal(far_crossing(tr), 100.0194971, tolerance = 1e-8)
  # 0.53.0 CLI: trajectory -v 2650 -b 0.262 --drag-model g7 -m 175 -d 0.308 --sight-height 1.5
  # --auto-zero 100 --bore-height 0 --ignore-ground-impact --max-range 500 --sample-trajectory
  # -o json, the 500 yd drop (59.85489316 before 0.53.0's exact unit constants).
  expect_equal(tr$sampled_points$drop_in[6], 59.854891809434854, tolerance = 1e-8)
  expect_identical(tr$sampled_points,
                   solve_trajectory(sampled(target_distance = 100), units = "imperial",
                                    auto_zero = TRUE, max_range = 500)$sampled_points)
})
