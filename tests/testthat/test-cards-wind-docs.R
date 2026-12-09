card_req <- function(...) {
  utils::modifyList(list(
    units = "imperial", muzzle_velocity = 2650, ballistic_coefficient = 0.262,
    drag_model = "g7", mass = 175, diameter = 0.308, sight_height = 1.5,
    zero_distance = 100, start = 100, end = 500, step = 100
  ), list(...))
}

test_that("a come-ups card becomes a data frame in the CLI's column order", {
  card <- come_ups(card_req(adjustment_unit = "moa"))
  df <- as.data.frame(card)
  expect_s3_class(df, "data.frame")
  expect_equal(names(df), c("range", "drop_adj", "come_up", "velocity", "energy", "time"))
  expect_equal(df$range, c(100, 200, 300, 400, 500))
  expect_equal(df$drop_adj, vapply(card$rows, function(r) r$drop_adj, numeric(1)))
  # ballistics 0.51.0: come-ups ... --adjustment-unit moa prints 11.432 MOA at 500 yd.
  expect_equal(df$drop_adj[5], 11.432, tolerance = 1e-4)
  expect_equal(df$come_up[-1], diff(df$drop_adj), tolerance = 1e-9)
})

test_that("printing a card shows its table, not just a row count", {
  card <- come_ups(card_req(adjustment_unit = "moa"))
  out <- capture.output(print(card))
  expect_true(any(grepl("Come-up table, zero 100 yd", out, fixed = TRUE)))
  expect_true(any(grepl("elevation MOA", out, fixed = TRUE)))
  expect_true(any(grepl("drop_adj", out, fixed = TRUE)))
  expect_gte(length(out), 2 + 1 + 5)
  capture.output(v <- withVisible(print(card)))
  expect_false(v$visible)
  expect_true(any(grepl("11.432", out, fixed = TRUE)))
})

test_that("a card request without a drag model is refused, as ?card_request says", {
  req <- list(muzzle_velocity = 2700, ballistic_coefficient = 0.475, mass = 168,
              diameter = 0.308, zero_distance = 100, start = 600, end = 600, step = 100)
  refusal <- "ballistic_coefficient 0.475 was given without drag_model"
  expect_error(range_table(req), refusal, fixed = TRUE)
  expect_error(come_ups(req), refusal, fixed = TRUE)
  g1 <- as.data.frame(range_table(c(req, list(drag_model = "G1"))))
  g7 <- as.data.frame(range_table(c(req, list(drag_model = "g7"))))
  # The CLI's `range-table -v 2700 -b 0.475 -m 168 -d 0.308 --zero-distance 100
  # --wind-speed 0`, whose -b without --drag-model is G1, prints 4.349 MIL at 1678 fps at
  # 600 yd (1679 before 0.53.0 flew the omitted pressure as 1013.25 hPa); G7 is 3.490 at 2151.
  expect_equal(g1$drop_adj, 4.349, tolerance = 0.0005 / 4.349)
  expect_equal(round(g1$velocity), 1678)
  expect_gt(g1$drop_adj - g7$drop_adj, 0.8)
  expect_identical(as.data.frame(come_ups(c(req, list(drag_model = "G1")))),
                   as.data.frame(come_ups(c(req, list(drag_model = "g1")))))
})

test_that("range table and wind card rows become data frames", {
  rt <- as.data.frame(range_table(card_req(wind_speed = 10, wind_direction_deg = 90)))
  expect_equal(names(rt), c("range", "drop_linear", "drop_adj", "wind_linear", "wind_adj",
                            "velocity", "energy", "time"))
  expect_true(all(rt$wind_linear[-1] < 0)) # wind from the right drifts left
  wc <- wind_card(card_req(wind_speeds = c(5, 10, 2.5)))
  wdf <- as.data.frame(wc)
  expect_equal(names(wdf), c("range", "wind_5", "wind_10", "wind_2.5"))
  expect_equal(wdf$wind_10, vapply(wc$rows, function(r) r$wind_columns[2], numeric(1)))
  two <- as.data.frame(wind_card(card_req(wind_speeds = c(5, 10), wind_angles_deg = c(90, 270))))
  expect_equal(names(two)[1], "angle_deg")
  expect_equal(nrow(two), 10)
  expect_equal(two$wind_10[two$angle_deg == 270], -two$wind_10[two$angle_deg == 90],
               tolerance = 1e-6)
})

test_that("wind segments behave as ?wind_segments says", {
  ws <- wind_sock(data.frame(speed_kmh = c(10, 5) * 1.609344, angle_deg = c(90, 270),
                             until_m = c(500, 1100) * 0.9144))
  expect_equal(ws$vector_for_range(200), c(0, 0, -4.4704), tolerance = 1e-9)
  expect_equal(ws$vector_for_range(600), c(0, 0, 2.2352), tolerance = 1e-9)
  expect_equal(ws$vector_for_range(1100 * 0.9144), c(0, 0, 0))
  expect_equal(ws$max_speed_mps(), 4.4704, tolerance = 1e-9)
  head <- wind_sock(data.frame(speed_kmh = 36, angle_deg = 0, until_m = 100))
  expect_equal(head$vector_for_range(10), c(-10, 0, 0), tolerance = 1e-9)
  # Unsorted segments are sorted by until_m.
  rev_ws <- wind_sock(data.frame(speed_kmh = c(5, 10) * 1.609344, angle_deg = c(270, 90),
                                 until_m = c(1100, 500) * 0.9144))
  expect_equal(rev_ws$vector_for_range(200), ws$vector_for_range(200))

  load <- ballistic_inputs(muzzle_velocity = 2650, bc_value = 0.262, bc_type = "G7",
                           bullet_mass = 175, bullet_diameter = 0.308, sight_height = 1.5,
                           target_distance = 100)
  one <- data.frame(speed_kmh = 10 * 1.609344, angle_deg = 90, until_m = 1100 * 0.9144)
  seg <- solve_trajectory(load, wind_segments = one, max_range = 1000, units = "imperial",
                          auto_zero = TRUE)
  const <- solve_trajectory(load, wind = wind_conditions(speed = 10, direction = pi / 2),
                            max_range = 1000, units = "imperial", auto_zero = TRUE)
  expect_equal(tail(seg$points$z, 1), tail(const$points$z, 1), tolerance = 1e-4)
  expect_lt(tail(seg$points$z, 1), 0)
  # With segments given, they replace `wind` in the flight (fixed launch angle, so the
  # zero solve, which flies `wind`, does not enter).
  fixed <- load
  fixed$muzzle_angle <- 0.0012
  seg_fixed <- solve_trajectory(fixed, wind_segments = one, max_range = 1000, units = "imperial")
  both <- solve_trajectory(fixed, wind = wind_conditions(speed = 30, direction = -pi / 2),
                           wind_segments = one, max_range = 1000, units = "imperial")
  expect_equal(both$points$z, seg_fixed$points$z)
})
