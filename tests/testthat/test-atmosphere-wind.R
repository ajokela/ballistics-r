test_that("atmosphere module covers ICAO, CIPM, QNH, DA, StationAir, AtmoSock, and density_altitude_v1", {
  atmo_df <- calculate_atmosphere(c(0, 1000, 2000))
  expect_equal(nrow(atmo_df), 3)
  expect_gt(atmo_df$density_kg_m3[1], atmo_df$density_kg_m3[2])
  expect_gt(atmo_df$density_kg_m3[2], atmo_df$density_kg_m3[3])

  rho <- air_density_cipm(c(15, 30), c(1013.25, 1013.25), c(0, 80))
  expect_length(rho, 2)
  expect_equal(rho[1], 1.225, tolerance = 0.005)
  expect_lt(rho[2], rho[1])

  sos <- moist_speed_of_sound(288.15, 101325, 50)
  expect_equal(sos, 340.3, tolerance = 1.0)

  qfe <- reduce_qnh(1013.25, 1500)
  expect_lt(qfe, 900)
  expect_gt(qfe, 800)

  pa_m <- pressure_altitude(1013.25, "icao")
  expect_equal(pa_m, 0, tolerance = 1.0)

  sa <- station_air(500, 20, 955, 50)
  expect_equal(sa$altitude_m(), 500)
  expect_gt(sa$density_kg_m3(), 1.0)
  loc <- sa$air_at(500, 520)
  expect_lt(loc$density_kg_m3, sa$density_kg_m3())

  # Sensor humidity tolerance (-5..105%)
  rh <- validate_relative_humidity(102, is_fraction = FALSE)
  expect_equal(rh$percent, 100)
  expect_error(validate_relative_humidity(120, is_fraction = FALSE))

  sock <- atmo_sock(data.frame(
    temperature_c = c(15, 25),
    pressure_hpa = c(1013.25, 1000),
    humidity_percent = c(50, 60),
    until_m = c(500, 1000)
  ))
  expect_false(sock$is_empty())
  z2 <- sock$atmo_for_range(750)
  expect_equal(z2$temperature_c, 25)

  da <- density_altitude(list(
    atmosphere = list(
      temperature_k = 298.15,
      pressure_pa = 95000,
      relative_humidity = 0.5,
      altitude_m = 500
    )
  ))
  expect_gt(da$density_altitude$density_matched$m, 500)
})

test_that("wind, wind_shear, WindField, and wind_scenarios work", {
  wv <- wind_vector(5.0, pi / 2, 0.5)
  expect_length(wv, 3)
  expect_equal(wv[2], 0.5, tolerance = 1e-12)

  seg <- parse_wind_segment("10:90:500", imperial = FALSE)
  expect_equal(seg$angle_deg, 90)
  expect_equal(seg$until_m, 500)

  wd <- parse_wind_direction("3oc")
  expect_equal(wd$degrees, 90)
  expect_true(wd$was_clock)

  ws <- wind_sock(data.frame(speed_kmh = c(10, 20), angle_deg = c(90, 270), until_m = c(400, 1000)))
  expect_gt(ws$max_speed_mps(), 5.0)
  expect_length(ws$vector_for_range(600), 3)

  wf <- wind_field("log", reference_speed_mps = 5, reference_height_m = 10, roughness_m = 0.03, direction_from_deg = 90)
  wdf <- wf$wind_at_altitudes(c(1, 5, 10, 20))
  expect_equal(nrow(wdf), 4)

  ratios <- boundary_layer_speed_ratio(c(0, 5, 20), "logarithmic")
  expect_true(ratios[3] > ratios[1])

  # Robust wind scenarios
  sc <- list(
    version = 1L,
    nominal = "mild",
    scenarios = list(
      list(name = "mild", segments = data.frame(speed_kmh = 10, angle_deg = 90, until_m = 1000)),
      list(name = "gust", segments = data.frame(speed_kmh = 25, angle_deg = 90, until_m = 1000))
    )
  )
  rh <- solve_robust_hold(
    sc,
    ranges_m = c(300, 600),
    target = "rect:30x50",
    load = list(
      muzzle_velocity_mps = 807.72, bc = 0.243, drag_model = "G7",
      mass_kg = 0.010886, diameter_m = 0.0078232, zero_distance_m = 100, sight_height_m = 0.0381
    ),
    units = "metric"
  )
  expect_equal(length(rh$rows), 2)
  expect_true(rh$rows[[2]]$worst_case_miss_mil > 0)
})

test_that("every wind-shear model name the CLI takes is accepted, with R's own", {
  state <- c(0, 1.5, 0, 823, 30, 0)
  segs <- data.frame(speed_kmh = 36, angle_deg = 90, until_m = 1000)
  # 300 m up, where the Ekman wind has turned; ekman_spiral needs the latitude and
  # custom_layers its layers over calm segments.
  w <- function(m) wind_at_position(c(100, 300, 0), segs, TRUE, m, latitude_deg = 45)
  calm <- data.frame(speed_kmh = 0, angle_deg = 0, until_m = 1000)
  layers <- data.frame(altitude_m = c(0, 400), speed_mps = c(2, 6), direction_deg = 90)
  wl <- function(m) wind_at_position(c(100, 300, 0), calm, TRUE, m, wind_layers = layers)
  # The CLI's --wind-shear-model aliases, refused before.
  expect_identical(w("exponential"), w("power_law"))
  expect_identical(w("power-law"), w("power_law"))
  expect_identical(w("Power-Law"), w("power_law"))
  expect_identical(w("ekman-spiral"), w("ekman_spiral"))
  expect_identical(wl("custom-layers"), wl("custom_layers"))
  # R's own names still work.
  expect_identical(w("powerlaw"), w("power_law"))
  expect_identical(w("power"), w("power_law"))
  expect_identical(w("log"), w("logarithmic"))
  expect_identical(w("ekmanspiral"), w("ekman_spiral"))
  expect_identical(w("ekman"), w("ekman_spiral"))
  expect_identical(wl("customlayers"), wl("custom_layers"))
  expect_identical(wl("custom"), wl("custom_layers"))
  expect_false(identical(w("exponential"), w("logarithmic")))
  expect_false(identical(w("ekman_spiral"), w("logarithmic")))
  # Any other name is refused in the engine's words.
  expect_error(w("garbage"), paste0("unknown wind shear model 'garbage': the models are none, ",
                                    "logarithmic, power_law, ekman_spiral and custom_layers"),
               fixed = TRUE)

  expect_identical(boundary_layer_speed_ratio(c(10, 50), "exponential"),
                   boundary_layer_speed_ratio(c(10, 50), "power_law"))
  expect_identical(boundary_layer_speed_ratio(c(10, 50)),
                   boundary_layer_speed_ratio(c(10, 50), "logarithmic"))
  expect_identical(boundary_layer_speed_ratio(c(10, 50), "LOG"),
                   boundary_layer_speed_ratio(c(10, 50), "logarithmic"))
  # A shortened name is no name: match.arg() took "lo" and "e" before.
  expect_error(boundary_layer_speed_ratio(10, "e"), "Unknown wind shear model 'e'",
               fixed = TRUE)
  profile <- function(m) {
    wind_shear_at_altitude(list(model = m, surface_wind = list(speed_mps = 5,
                                                                direction_deg = 90),
                                latitude_deg = 45),
                           c(10, 500))
  }
  expect_identical(profile("ekman-spiral"), profile("ekman_spiral"))
  expect_identical(profile("exponential"), profile("power_law"))

  drift <- function(model, wind = wind_conditions(5, pi / 2), ...) {
    inp <- ballistic_inputs(bc_value = 0.475, bc_type = "G1", muzzle_velocity = 823,
                            bullet_mass = 0.010886, bullet_diameter = 0.0078232,
                            muzzle_height = 1.5, muzzle_angle = 0.03,
                            enable_wind_shear = TRUE, wind_shear_model = model, ...)
    tr <- solve_trajectory(inp, wind = wind, max_range = 1000)
    tr[["points"]][["z"]][nrow(tr[["points"]])]
  }
  expect_identical(drift("exponential"), drift("power_law"))
  # Every alias flies its model, given what the model needs: ekman_spiral a latitude and
  # custom_layers its layers (see test-wind-shear-models.R).
  for (m in c("ekman-spiral", "EKMAN", "ekmanspiral")) {
    expect_identical(drift(m, latitude = 45), drift("ekman_spiral", latitude = 45))
  }
  layers <- data.frame(height = c(0, 30), speed = c(5, 10), direction = pi / 2)
  for (m in c("custom-layers", "custom", "CustomLayers")) {
    expect_identical(drift(m, wind = NULL, wind_layers = layers),
                     drift("custom_layers", wind = NULL, wind_layers = layers))
  }
  fast <- function(model) {
    inp <- ballistic_inputs(bc_value = 0.475, bc_type = "G1", muzzle_velocity = 823,
                            bullet_mass = 0.010886, bullet_diameter = 0.0078232,
                            enable_wind_shear = TRUE, wind_shear_model = model)
    fast_integrate(inp, state, t_span = c(0, 1.5), horiz_m = 1000, vert_m = -100,
                   wind_segments = data.frame(speed_kmh = 16.09344, angle_deg = 90,
                                              until_m = 3000))
  }
  expect_identical(fast("exponential"), fast("power_law"))
  expect_false(identical(fast("power_law")$trajectory, fast("none")$trajectory))
  it <- function(model) {
    integrate_trajectory(state, c(0, 1.5),
                         list(mass_kg = 0.010886, bc = 0.475, drag_model = "G1",
                              enable_wind_shear = TRUE, wind_shear_model = model,
                              wind_segments = data.frame(speed_kmh = 16.09344, angle_deg = 90,
                                                         until_m = 3000)))
  }
  expect_identical(it("power-law"), it("power_law"))
})
