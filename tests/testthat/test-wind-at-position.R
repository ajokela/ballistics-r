# wind_at_position() gives the wind the trajectory solvers fly (engine 0.53.0's
# try_get_wind_at_position): ekman_spiral at a latitude, custom_layers from layers, and the
# engine's refusals.

segs <- data.frame(speed_kmh = 36, angle_deg = 90, until_m = 1000)   # 10 m/s from the right

test_that("ekman_spiral flies the latitude: the log wind low down, turned above its surface layer", {
  at <- function(h, ...) wind_at_position(c(100, h, 0), segs, TRUE, ...)
  # Below the surface layer's top the Ekman wind is the logarithmic one, at either latitude.
  expect_identical(at(100, "ekman_spiral", latitude_deg = 45), at(100, "logarithmic"))
  expect_identical(at(100, "ekman_spiral", latitude_deg = -45), at(100, "logarithmic"))
  # Pinned to 1e-9, not the last bit: these winds pass through log and exp, and each OS's
  # libm rounds those differently in the last place (Linux gave ...91489 for the 0.443 below).
  expect_equal(at(100, "logarithmic")[3], -13.989355588856867, tolerance = 1e-9)
  # 300 m up it has turned (a downrange part) and strengthened past the logarithmic wind.
  ek <- at(300, "ekman_spiral", latitude_deg = 45)
  expect_equal(ek, c(0.44334133650914553, 0, -16.477882916703013), tolerance = 1e-9)
  expect_lt(ek[3], at(300, "logarithmic")[3])
  # It turns the other way in the southern hemisphere.
  south <- at(300, "ekman_spiral", latitude_deg = -45)
  expect_equal(south[1], -ek[1], tolerance = 1e-12)
  expect_equal(south[3], ek[3], tolerance = 1e-12)
  # Shear off: no model is flown, and none needs its inputs.
  expect_identical(wind_at_position(c(100, 300, 0), segs, FALSE, "ekman_spiral"),
                   wind_at_position(c(100, 300, 0), segs, TRUE, "none"))
  expect_equal(wind_at_position(c(100, 300, 0), segs, TRUE, "none")[3], -10, tolerance = 1e-15)
})

test_that("custom_layers flies the layers over calm segments", {
  calm <- data.frame(speed_kmh = 0, angle_deg = 0, until_m = 2000)
  layers <- data.frame(altitude_m = c(0, 50), speed_mps = c(2, 6), direction_deg = 90)
  w <- function(h) {
    wind_at_position(c(300, h, 0), calm, TRUE, "custom_layers", wind_layers = layers)
  }
  # The height above the ground is y plus the assumed 1.5 m muzzle height.
  expect_equal(w(23.5)[3], -4, tolerance = 1e-15)
  expect_equal(w(48.5)[3], -6, tolerance = 1e-15)
  expect_identical(w(23.5)[2], 0)
})

test_that("a shear that cannot be flown is refused in the engine's words", {
  w <- function(...) wind_at_position(c(100, 100, 0), segs, TRUE, ...)
  layer <- data.frame(altitude_m = 0, speed_mps = 2, direction_deg = 90)
  expect_error(w("ekman_spiral"),
               "wind shear model ekman_spiral needs the latitude: the Ekman layer's depth",
               fixed = TRUE)
  expect_error(w("ekman_spiral", latitude_deg = 2),
               "needs a latitude at least 5 degrees from the equator, not 2 degrees", fixed = TRUE)
  expect_error(w("ekman_spiral", latitude_deg = 95),
               "latitude 95 is not a latitude: it must be a finite number from -90 to 90 degrees",
               fixed = TRUE)
  expect_error(w("custom_layers"),
               "wind shear model custom_layers needs at least one wind layer; set wind_layers",
               fixed = TRUE)
  expect_error(w("custom_layers", wind_layers = layer),
               "custom wind layers are the wind: give the layers or an entered wind", fixed = TRUE)
  expect_error(w("logarithmic", wind_layers = layer),
               "wind layers are given but the wind shear model is not custom_layers", fixed = TRUE)
  expect_error(wind_at_position(c(100, 100, 0), segs, FALSE, wind_layers = layer),
               "wind layers are given but the wind shear model is not custom_layers", fixed = TRUE)
  # An unknown name, with the shear on or off
  msg <- paste0("unknown wind shear model 'garbage': the models are none, logarithmic, ",
                "power_law, ekman_spiral and custom_layers")
  expect_error(w("garbage"), msg, fixed = TRUE)
  expect_error(wind_at_position(c(100, 100, 0), segs, FALSE, "garbage"), msg, fixed = TRUE)
})
