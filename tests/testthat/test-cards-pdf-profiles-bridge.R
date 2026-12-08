test_that("HoldCurve, adaptive_card, card_service, PDF dope card, compare, and terminal_plot work", {
  hc <- hold_curve(list(
    velocity_mps = 807.72, bc = 0.243, mass_kg = 0.010886, diameter_m = 0.0078232,
    drag_model = "G7", sight_height_m = 0.0381, zero_distance_m = 100,
    wind_speed_mps = 4.47, wind_direction_deg = 90
  ), max_range_m = 1000)
  expect_gt(hc$reach_m(), 990)
  pt500 <- hc$at_range(500)
  expect_gt(pt500$drop_mil, 1.0)
  mtr <- hc$range_for_angular_drop_mil(pt500$drop_mil)
  expect_equal(mtr$status, "reached")
  expect_equal(mtr$point$range_m, 500, tolerance = 2.0)

  ac <- hc$adaptive_card(100, 900, c(500), 0.1, 0.1, 25, "mil", "0.1mil", "0.1mil", 1.0, 1.0, 0.0)
  expect_gte(length(ac$rows), 3)

  # Direct PDF generation -> %PDF- header bytes
  rows_df <- data.frame(
    range = c(100, 200, 300, 400, 500),
    drop_adj = c(0.0, 0.5, 1.2, 2.1, 3.2),
    wind_adj = c(0.1, 0.3, 0.5, 0.8, 1.1),
    velocity = c(2500, 2350, 2200, 2060, 1920),
    energy = c(2330, 2060, 1805, 1580, 1375),
    time = c(0.12, 0.25, 0.39, 0.54, 0.70)
  )
  pdf_bytes <- generate_dope_card_pdf(
    list(rifle_name = "Test 308", bullet = "168 SMK", bc = 0.243, drag_model = "G7", velocity_fps = 2650),
    rows_df,
    range_unit = "yards"
  )
  expect_true(is.raw(pdf_bytes))
  expect_gt(length(pdf_bytes), 500)
  expect_equal(rawToChar(pdf_bytes[1:5]), "%PDF-")

  # Terminal chart
  chart <- render_terminal_chart(list(drop = data.frame(x = 1:10, y = -(1:10)^2)), 40, 10, "ascii")
  expect_true(is.character(chart) && nchar(chart) > 20)

  # Stability report & load comparison
  stab_txt <- stability_report(168, 0.308, 1.24, 11.25, 2650, units = "imperial", format = "table")
  expect_true(is.character(stab_txt) && nchar(stab_txt) > 10)

  # Card services: come_ups, range_table, pdf_card
  card_req <- list(
    units = "imperial",
    muzzle_velocity = 2650,
    ballistic_coefficient = 0.243,
    mass = 168,
    diameter = 0.308,
    drag_model = "g7",
    sight_height = 1.5,
    zero_distance = 100,
    humidity = 50,
    altitude = 0,
    wind_speed = 10,
    wind_direction_deg = 90,
    start = 100,
    end = 500,
    step = 100,
    adjustment_unit = "mil"
  )
  cu <- come_ups(card_req)
  expect_s3_class(cu, "ballistics_card")
  expect_equal(length(cu$rows), 5)

  rt <- range_table(card_req)
  expect_equal(length(rt$rows), 5)

  pc <- pdf_card(card_req)
  expect_true(is.raw(pc$pdf_bytes))
  expect_equal(rawToChar(pc$pdf_bytes[1:5]), "%PDF-")
})

test_that("profiles, .a7p round-trip, moving_target, recoil, power_factor, and bridge_call work", {
  # Unified bridge_call
  caps <- bridge_call(list(api_version = 1L, command = "meta.capabilities"))
  expect_true(caps$ok)
  expect_equal(caps$engine_version, engine_version())
  expect_true("solve" %in% caps$result$commands)
  expect_true("card.pdf" %in% caps$result$commands)
  expect_true("profile.export_a7p" %in% caps$result$commands)

  # Raw JSON mode
  raw_resp <- bridge_call('{"api_version":1,"command":"meta.version"}', raw_json = TRUE)
  expect_true(grepl(engine_version(), raw_resp, fixed = TRUE))

  # Profile validate + .a7p export -> import round-trip
  prof <- list(
    name = "Test 308",
    velocity = 2650,
    bc = 0.243,
    mass = 168,
    diameter = 0.308,
    drag_model = "g7",
    twist_rate = 11.25,
    sight_height = 1.5,
    zero_distance = 100,
    units = "imperial",
    temperature = 59,
    pressure = 29.92,
    humidity = 50,
    twist_right = TRUE,
    bullet_length = 1.24
  )
  val <- validate_profile(prof)
  expect_true(val$valid)

  exp <- export_a7p(prof)
  expect_true(is.raw(exp$bytes))
  expect_gt(length(exp$bytes), 40)

  imp <- import_a7p(exp$bytes)
  expect_equal(imp$profile$bc, 0.243, tolerance = 1e-3)
  expect_true(is.data.frame(imp$report$mapped))

  # Moving target lead
  l_tof <- lead_from_tof(speed_mps = 3.0, angle_deg = 90, tof_s = 0.75, range_m = 500)
  expect_equal(l_tof$lead_m, 2.25, tolerance = 1e-9)
  expect_equal(l_tof$lead_mil, 4.5, tolerance = 1e-9)

  inp <- ballistic_inputs(
    bc_value = 0.243, bc_type = "G7", bullet_mass = 0.010886,
    muzzle_velocity = 807.72, bullet_diameter = 0.0078232, sight_height = 0.0381
  )
  lead <- calculate_lead(inp, speed = 3.0, angle_deg = 90, range = 500)
  expect_gt(lead$lead_mil, 3.0)

  # SAAMI free recoil
  rec <- free_recoil(
    bullet_mass = 168, charge_mass = 43.5, muzzle_velocity = 2650,
    firearm_mass = 9.0, firearm_type = "rifle", units = "imperial"
  )
  expect_gt(rec$recoil_energy_ftlb, 10)
  expect_lt(rec$recoil_energy_ftlb, 30)

  # Power factor
  expect_equal(power_factor(147, 900), 132.3, tolerance = 1e-9)
  pf_df <- evaluate_power_factor(147, 900)
  expect_true(is.data.frame(pf_df))
  expect_gt(nrow(pf_df), 5)
})

test_that("a metric profile without its air flies 15 C and 1013.25 hPa", {
  mp <- list(name = "m", units = "metric", velocity = 807.72, bc = 0.262, mass = 11.34,
             diameter = 7.82, bullet_length = 31.5, twist_rate = 254, sight_height = 38,
             zero_distance = 100, drag_model = "G7")
  # 0.52.0 filled in the imperial 59 and 29.92, read as 59 C and 29.92 hPa: validate_profile()
  # refused the air and export_a7p() failed ("pressure: 29.92 hPa is outside what .a7p
  # accepts").
  v <- validate_profile(mp)
  expect_true(v$valid)
  expect_null(v$air_refusal)
  out <- export_a7p(mp)
  expect_identical(out$bytes,
                   export_a7p(utils::modifyList(mp, list(temperature = 15,
                                                         pressure = 1013.25)))$bytes)
  expect_true(any(grepl("pressure: 1013.25 hPa", out$warnings, fixed = TRUE)))
  # Imperial profiles keep 59 F and 29.92 inHg.
  ip <- list(name = "i", units = "imperial", velocity = 2650, bc = 0.262, mass = 175,
             diameter = 0.308, bullet_length = 1.24, twist_rate = 10, sight_height = 1.5,
             zero_distance = 100, drag_model = "G7")
  expect_identical(export_a7p(ip)$bytes,
                   export_a7p(utils::modifyList(ip, list(temperature = 59,
                                                         pressure = 29.92)))$bytes)
  # Each warning once: 0.52.0 reported the muzzle velocity's rounding twice.
  w <- export_a7p(ip)$warnings
  expect_equal(anyDuplicated(w), 0L)
  expect_equal(sum(grepl("^velocity: ", w)), 1L)
})

test_that("profile_optic() errors name the profile's fields, not CLI flags", {
  base <- list(name = "x", velocity = 2650, bc = 0.262, mass = 175, diameter = 0.308,
               drag_model = "G7")
  optic_error <- function(...) {
    tryCatch(profile_optic(utils::modifyList(base, list(...))), error = conditionMessage)
  }
  # 0.52.0: "--travel-up is set but --travel-down is not ...".
  expect_match(optic_error(elevation_click = "0.1mil", elevation_travel_up_mil = 25),
               "^elevation_travel_up_mil is set but elevation_travel_down_mil is not")
  expect_match(optic_error(elevation_click = "0.1mil", windage_travel_left_mil = 8),
               "^windage_travel_left_mil is set but windage_travel_right_mil is not")
  expect_match(optic_error(elevation_click = "0.1mil", turret_elevation_dialed_mil = 5),
               "^turret_elevation_dialed_mil is set but turret_windage_dialed_mil is not")
  expect_match(optic_error(elevation_click = "0.1mil", hold_bound_up_mil = 5),
               "missing hold_bound_down_mil, hold_bound_left_mil, hold_bound_right_mil",
               fixed = TRUE)
  # 0.52.0: "... supply --elevation-click, or also pass --clear-turret ...".
  no_click <- optic_error(zero_stop = TRUE)
  expect_match(no_click, "elevation_click is not", fixed = TRUE)
  for (msg in c(no_click,
                optic_error(elevation_click = "0.1mil", elevation_travel_up_mil = 25),
                optic_error(elevation_click = "0.1mil", hold_bound_up_mil = 5))) {
    expect_false(grepl("--", msg, fixed = TRUE), info = msg)
  }
})
