test_that("truing suite (chrono, true_velocity, multi-obs, DSF, tall-target, plan, wind) works", {
  cc <- correct_chrono_velocity(2640, screen_distance_m = 3.0, bc = 0.243, drag_model = "G7",
                                mass = 168, diameter = 0.308, units = "imperial")
  expect_gt(cc$muzzle_velocity_fps, 2640)

  tv <- true_velocity(measured_drop_mil = 7.5, range = 800, bc = 0.243, drag_model = "G7",
                      mass = 168, diameter = 0.308, zero_distance = 100, sight_height = 1.5,
                      units = "imperial")
  expect_gt(tv$effective_velocity_fps, 2000)

  # DSF table handle
  dsf <- dsf_table()
  expect_equal(dsf$upsert(1.05, 1.03), "appended")
  expect_equal(dsf$factor_at(1.05), 1.03, tolerance = 1e-6)
  expect_equal(dsf$factor_at(1.5), 1.0, tolerance = 1e-6)
  expect_equal(nrow(dsf$points()), 1)

  # Tall target tracking correction factor
  tt <- tall_target(list(
    dialed = 10.0,
    measured = 36.36,
    range = 100.0,
    unit = "mil",
    metric = FALSE
  ))
  expect_equal(tt$correction_factor, 1.01, tolerance = 1e-2)

  # Discretize candidate ranges
  rngs <- discretize_truing_ranges(300, 900, 300)
  expect_equal(rngs, c(300, 600, 900))

  # Plan truing experiment
  model_v1 <- list(
    muzzle_velocity_fps = 2650,
    ballistic_coefficient = 0.243,
    drag_model = "g7",
    mass_gr = 168,
    diameter_in = 0.308,
    zero_distance_yd = 100,
    sight_height_in = 1.5,
    humidity_pct = 50,
    altitude_ft = 0
  )
  plan <- plan_truing_experiment(list(
    model = model_v1,
    candidate_ranges_yd = c(300, 500, 700, 900, 1100),
    observation_count = 2L,
    minimum_separation_yd = 200,
    measurement_sigma_1sd = 0.1,
    drop_unit = "mil"
  ))
  expect_equal(length(plan$selected_stations), 2)

  # OpticProfile validation & dial/hold/hybrid engagement planning
  opt <- list(
    elevation_click = "0.1mil",
    windage_click = "0.1mil",
    clicks_per_revolution = 100L,
    zero_stop = TRUE,
    elevation_travel = list(up_mil = 15.0, down_mil = 0.5),
    windage_travel = list(up_mil = 6.0, down_mil = 6.0),
    reticle_hold_bounds = list(up_mil = 2.0, down_mil = 10.0, left_mil = 5.0, right_mil = 5.0)
  )
  expect_true(validate_optic(opt))
  dp <- plan_corrections(list(elevation_mil = 6.5, windage_mil = 1.4), opt, range_m = 700)
  expect_gte(length(dp$plans), 1)
})

test_that("adjustments, optics, reticles, and catalog work", {
  expect_equal(adjustment_factor("mil"), 1000)
  expect_equal(adjustment_factor("moa"), 3438)

  cv <- parse_click_value("0.1mil")
  expect_equal(cv$size, 0.1)
  expect_equal(cv$base, "mil")

  q <- quantize_angle(2.34, "0.1mil")
  expect_equal(q$clicks, 23)
  expect_equal(q$residual, 0.04, tolerance = 1e-12)

  expect_true(tracking_cf_in_range(1.01))
  expect_false(tracking_cf_in_range(2.5))

  # Reticle catalog + parametric generators + hold_point_in_reticle
  cat_df <- reticle_catalog()
  expect_true(is.data.frame(cat_df))
  expect_gte(nrow(cat_df), 5)

  md <- reticle_by_id(cat_df$id[1])
  expect_true(validate_reticle(md))

  grid <- reticle_mil_grid(0.5, 10)
  tree <- reticle_tree(8, 1.0, 0.5)
  expect_true(validate_reticle(grid))
  expect_true(validate_reticle(tree))

  marks <- reticle_scaled_marks(tree, 10)
  expect_true(is.data.frame(marks))
  expect_gt(nrow(marks), 10)

  hold <- hold_point_in_reticle(drop_mil = 3.2, wind_mil = 1.1, magnification = 10, reticle = tree)
  expect_false(hold$off_reticle)
})
