# Behaviour the package gets from ballistics-engine 0.52.0. Each test fails on 0.51.0.

test_that("an inclined solve_v1 zero is zeroed level, as the CLI does", {
  level <- solve_v1(solve_request_v1())
  for (a in c(0.3, -0.3)) {
    req <- solve_request_v1()
    req$shot$shooting_angle_rad <- a
    res <- solve_v1(req)
    # The level zero, not an angle that cancels the incline (-0.2987 rad on 0.51.0).
    expect_equal(res$resolved_request$shot$muzzle_angle_rad,
                 level$resolved_request$shot$muzzle_angle_rad)
    expect_identical(res$resolved_request$shot$zero_frame, "level")
    at <- res$samples[res$samples$distance_m == 100, "drop_m"]
    expect_lt(abs(at), 0.01)
  }
  expect_null(level$resolved_request$shot$zero_frame)
})

test_that("derive_dsf_point() reaches transonic ranges past the old ground stop", {
  model <- list(muzzle_velocity_fps = 2800, ballistic_coefficient = 0.25, drag_model = "g7",
                mass_gr = 175, diameter_in = 0.308, zero_distance_yd = 100,
                sight_height_in = 1.5, humidity_pct = 0, altitude_ft = 0)
  # 0.51.0 stopped this flight at 527 yd ("trajectory does not reach ...").
  pt <- derive_dsf_point(list(model = model, range_yd = 1100, observed_drop = 12,
                              drop_unit = "mil"))
  expect_equal(pt$mach, 1.006, tolerance = 1e-3)
  expect_length(pt$warnings, 0)
  expect_error(derive_dsf_point(list(model = model, range_yd = 600, observed_drop = 5,
                                     drop_unit = "mil")), "supersonic")
})

test_that("a wind card in clicks takes the windage click value alone", {
  w <- wind_card(list(muzzle_velocity = 2650, ballistic_coefficient = 0.262,
                      drag_model = "g7", mass = 175, diameter = 0.308, sight_height = 1.5,
                      zero_distance = 100, start = 100, end = 500, step = 100,
                      adjustment_unit = "clicks", windage_click_value = "0.25moa",
                      wind_speeds = c(5, 10)))
  d <- as.data.frame(w)
  expect_equal(d$wind_5, c(-1, -3, -4, -6, -7))
  expect_equal(d$wind_10, c(-3, -5, -8, -11, -15))
})

test_that("every text target reads a circle by its diameter and refuses a bare number", {
  c10 <- parse_target_size("circle:10", "metric")
  expect_equal(c10$radius_m, 0.05)
  expect_equal(c10$diameter_m, 0.10)
  expect_equal(parse_target_spec("circle:10", "metric")$diameter_m, 0.10)
  expect_error(parse_target_size("5", "metric"), "circle:10")
  expect_error(parse_target_spec("5", "metric"), "circle:DIAMETER")
  expect_identical(parse_target_spec("18x30", "imperial"),
                   parse_target_spec("rect:18x30", "imperial"))
  expect_identical(parse_target_size("rect:18x30", "imperial"),
                   parse_target_size("18x30", "imperial"))
  wez <- function(t) {
    compute_wez(velocity = 807.72, angle = 0.05, bc = 0.243, drag_model = "G7",
                mass = 0.010886, diameter = 0.0078232, num_sims = 200, target_size = t,
                wez_start = 100, wez_end = 300, wez_step = 100)
  }
  expect_identical(wez("circle:20")$rows, wez(list(radius_m = 0.10))$rows)
})

test_that("a zero set's windage dials the same way as the zero offset it stands for", {
  base <- list(muzzle_velocity = 2650, ballistic_coefficient = 0.262, drag_model = "g7",
               mass = 175, diameter = 0.308, sight_height = 1.5, zero_distance = 100,
               start = 300, end = 300, step = 100, wind_speed = 10,
               wind_direction_deg = 90)
  # A rifle hitting 0.1 mil high and right at 100 yd (0.36 in each way), described as a
  # zero offset, and as the zero set that corrects it (dial 0.1 mil down and left).
  offset <- as.data.frame(range_table(c(base, list(zero_poi_vertical = 0.36,
                                                   zero_poi_horizontal = 0.36))))
  zset <- as.data.frame(range_table(c(base, list(zero_set_elevation_bias_mil = -0.1,
                                                 zero_set_windage_bias_mil = -0.1))))
  plain <- as.data.frame(range_table(base))
  expect_lt(zset$drop_adj, plain$drop_adj)
  expect_gt(zset$wind_adj, plain$wind_adj)
  expect_equal(zset$drop_adj, offset$drop_adj, tolerance = 0.002)
  expect_equal(zset$wind_adj, offset$wind_adj, tolerance = 0.002)
})

test_that("derive_dsf_point() refuses a supersonic point naming the R functions to use", {
  model <- list(muzzle_velocity_fps = 2650, ballistic_coefficient = 0.262, drag_model = "g7",
                mass_gr = 175, diameter_in = 0.308, zero_distance_yd = 100,
                sight_height_in = 1.5, humidity_pct = 50, altitude_ft = 0)
  # 0.52.0 said "use true.fit to correct muzzle velocity instead", the name of a bridge call.
  err <- tryCatch(derive_dsf_point(list(model = model, range_yd = 300, observed_drop = 2,
                                        drop_unit = "mil")),
                  error = conditionMessage)
  expect_identical(err, paste0(
    "observation at Mach 1.93 is supersonic (ceiling 1.20); calibrate the muzzle velocity ",
    "first with true_velocity() or uncertainty_truing(), then derive DSF points at Mach 1.20 ",
    "or below"))
  expect_false(grepl("true.fit", err, fixed = TRUE))
})
