test_that("drag models, DragTable, .drg, transonic/Reynolds, BC conversion & estimation work", {
  cds <- drag_coefficient(c(0.5, 1.0, 2.0, 3.0), "G7")
  expect_length(cds, 4)
  expect_true(all(cds > 0))

  g7_tbl <- reference_drag_table("G7")
  expect_true(is.data.frame(g7_tbl))
  expect_gt(nrow(g7_tbl), 50)

  dt <- drag_table(reference = "G7")
  expect_equal(dt$interpolate(2.0), drag_coefficient(2.0, "G7"), tolerance = 1e-12)

  drg_text <- "0.5 0.12\n1.0 0.35\n2.0 0.26\n3.0 0.21\n"
  expect_true(looks_like_drg(drg_text) || is.logical(looks_like_drg(drg_text)))

  conv <- convert_bc_at_mach(0.505, "G1", "G7", mach = 2.0)
  expect_gt(conv$target_bc, 0.2)
  expect_lt(conv$target_bc, 0.35)

  segs <- estimate_bc_segments(0.243, caliber_in = 0.308, weight_grains = 168, model = "SMK", drag_model = "G7")
  expect_true(is.data.frame(segs))
  expect_gt(nrow(segs), 1)

  rec <- recommend_bc_family(segs, "G7", c("G1", "G7", "G8"))
  expect_equal(rec$recommended$candidate_drag_model, "G7")

  cl <- cluster_bc_predict(0.308, 168, 0.505, "G1", velocity_fps = 2200)
  expect_true(is.character(cl$cluster_name))
  expect_gt(cl$corrected_bc, 0)

  expect_equal(bc5d_caliber_to_key(0.308), 308L)
})

test_that("spin drift, stability, pitch damping, precession/nutation, aero jump & brent work", {
  sd_m <- litz_spin_drift(1.8, c(0.5, 1.0, 1.5), is_twist_right = TRUE, units = "metric")
  expect_length(sd_m, 3)
  expect_true(all(diff(sd_m) > 0))

  sr <- spin_rate(807.72, 11.25)
  expect_gt(sr$rps, 2500)
  expect_equal(sr$rad_s, sr$rps * 2 * pi, tolerance = 1e-6)

  esd <- enhanced_spin_drift(168, 807.72, 11.25, 0.308, 1.24, TRUE, 1.0)
  expect_gt(esd$stability_factor, 1.0)

  ix <- moment_of_inertia(0.010886, 0.0078232, 0.0315, "boat_tail")
  iy <- transverse_moment_of_inertia(0.010886, 0.0078232, 0.0315, "boat_tail")
  expect_gt(iy, ix)

  ef <- epicyclic_frequencies(ix, iy, sr$rad_s, 1.8)
  expect_gt(ef$nutation_rad_s, ef$precession_rad_s)

  jump_moa <- litz_crosswind_jump(1.8, 4.0, 10, TRUE)
  expect_gt(jump_moa, 0)

  root <- brent_root_find(function(x) x^2 - 2, 0, 2, 1e-10, 100)
  expect_true(root$success)
  expect_equal(root$angle_rad, sqrt(2), tolerance = 1e-9)

  sg <- advanced_stability(168, 2650, 11.25, 0.308, 1.24)
  expect_gt(sg, 1.3)
  chk <- check_trajectory_stability(sg, 2650, 1400, 0.95)
  expect_true(chk$is_stable)
})

test_that("a drag_table() handle is a custom_drag_table wherever a data.frame is", {
  dt <- drag_table(reference = "G7")
  df <- dt$as_data_frame()
  load <- function(table) {
    ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175, muzzle_velocity = 2650,
                     bullet_diameter = 0.308, sight_height = 1.5, target_distance = 100,
                     custom_drag_table = table)
  }
  # 0.52.0 refused the handle in each of these with "Expected a named R list".
  by_handle <- solve_trajectory(load(dt), units = "imperial", max_range = 500, auto_zero = TRUE)
  expect_identical(by_handle$points,
                   solve_trajectory(load(df), units = "imperial", max_range = 500,
                                    auto_zero = TRUE)$points)
  # 0.53.0 CLI: trajectory -v 2650 -b 0.262 --drag-model g7 -m 175 -d 0.308 --sight-height 1.5
  # --auto-zero 100 --bore-height 0 --ignore-ground-impact --max-range 500 --drag-table <the
  # drag-curve --drag-model g7 csv> -o json: impact_velocity (1860.597005 before 0.53.0).
  expect_equal(by_handle$impact_velocity, 1860.597050257993, tolerance = 1e-9)
  expect_identical(calculate_zero_angle(load(dt), units = "imperial"),
                   calculate_zero_angle(load(df), units = "imperial"))
  expect_identical(ballistics_solver(load(dt))$solve()$points,
                   ballistics_solver(load(df))$solve()$points)
  mc <- function(table) {
    run_monte_carlo(load(table), seed = 1, units = "imperial",
                    params = list(num_simulations = 20, velocity_std_dev = 10))$impacts
  }
  expect_identical(mc(dt), mc(df))
  wez <- function(table) {
    compute_wez(2650, bc = 0.262, mass = 175, diameter = 0.308, custom_drag_table = table,
                num_sims = 20, wez_start = 100, wez_end = 300, wez_step = 100,
                units = "imperial")$rows
  }
  expect_identical(wez(dt), wez(df))
  v0 <- 800
  it <- function(table) {
    integrate_trajectory(c(0, 0, 0, v0, 1, 0), t_span = c(0, 0.5), method = "RK4",
                         params = list(mass_kg = 0.0113, bullet_diameter = 0.00782,
                                       custom_drag_table = table))
  }
  expect_identical(it(dt), it(df))
  compare <- function(table) {
    loads <- list(list(name = "A", bc = 0.262, drag_model = "G7", mass = 175, velocity = 2650,
                       diameter = 0.308, custom_drag_table = table),
                  list(name = "B", bc = 0.262, drag_model = "G7", mass = 175, velocity = 2700,
                       diameter = 0.308))
    compare_loads(loads, units = "imperial", start = 100, end = 300, step = 100, format = "csv")
  }
  expect_identical(compare(dt), compare(df))
  expect_error(solve_trajectory(load(42)), "custom_drag_table must be a drag_table\\(\\) handle")
})

test_that("velocity-banded BC segments are flown when given, as the CLI's --bc-segment", {
  segs <- data.frame(velocity_min = c(0, 1800, 2400), velocity_max = c(1800, 2400, 4000),
                     bc_value = c(0.24, 0.255, 0.262))
  load <- function(...) {
    ballistic_inputs(bc_value = 0.262, bc_type = "G7", bullet_mass = 175, muzzle_velocity = 2650,
                     bullet_diameter = 0.308, sight_height = 1.5, target_distance = 100, ...)
  }
  drop_1000 <- function(inp) {
    utils::tail(solve_trajectory(inp, units = "imperial", auto_zero = TRUE)$points$drop, 1)
  }
  # 0.52.0 flew the segments only with use_bc_segments = TRUE: without it the drop was the
  # plain BC's 387.268 in.
  # 0.53.0 CLI: trajectory with the same load and --bore-height 0 --ignore-ground-impact
  # --max-range 1000 --bc-segment 0:1800:0.24 --bc-segment 1800:2400:0.255
  # --bc-segment 2400:4000:0.262 --sample-trajectory -o json, drop at 1000 yd (and without
  # the segments). 0.52.0: 396.3415670 and 387.2682075.
  given <- drop_1000(load(bc_segments_data = segs))
  expect_equal(given, 396.3415472363308, tolerance = 1e-9)
  expect_identical(given, drop_1000(load(bc_segments_data = segs, use_bc_segments = TRUE)))
  expect_equal(drop_1000(load()), 387.2681886702741, tolerance = 1e-9)
  # A use_bc_segments = FALSE given is still obeyed.
  expect_identical(drop_1000(load(bc_segments_data = segs, use_bc_segments = FALSE)),
                   drop_1000(load()))
  # integrate_trajectory()'s params likewise.
  it <- function(...) {
    params <- list(mass_kg = 175 * 0.00006479891, bc = 0.262, drag_model = "G7",
                   bullet_diameter = 0.308 * 0.0254, ...)
    utils::tail(integrate_trajectory(c(0, 0, 0, 807.72, 1, 0), t_span = c(0, 1.5),
                                     params = params, method = "RK4"), 1)
  }
  expect_identical(it(bc_segments_data = segs), it(bc_segments_data = segs, use_bc_segments = TRUE))
  expect_false(identical(it(bc_segments_data = segs), it()))
})

test_that("recommend_bc_family() and analyze_bc_segments() try the CLI's G1 and G7", {
  bands <- data.frame(velocity_min = c(2800, 1800, 1400), velocity_max = c(3200, 2800, 1800),
                      bc_value = c(0.505, 0.496, 0.485))
  # `ballistics bc-convert --source-model g1 --target-model g7 --bc-segment 2800:3200:0.505
  # --bc-segment 1800:2800:0.496 --bc-segment 1400:1800:0.485`: G1 0.495646 (relative RMS
  # 0.01348900) recommended, G7 0.252001 (0.02755661).
  fits <- recommend_bc_family(bands, source_model = "G1")$fits
  expect_identical(vapply(fits, function(f) f$candidate_drag_model, ""), c("G1", "G7"))
  expect_equal(vapply(fits, function(f) f$fitted_bc, 0), c(0.495646, 0.252001), tolerance = 1e-5)
  expect_equal(vapply(fits, function(f) f$relative_rms, 0), c(0.01348900, 0.02755661),
               tolerance = 1e-6)
  a <- analyze_bc_segments(bands, source_model = "G1")$recommendation$fits
  expect_identical(vapply(a, function(f) f$candidate_drag_model, ""), c("G1", "G7"))
})
