# The shot-group functions take each shot's position as `x` (sideways) and `y` (vertical). The
# old names `wind_drift` and `drop` read like a trajectory's outputs; they still work, with a
# deprecation warning naming the new ones, and give identical results.

right <- c(0.42, -0.31, 0.12, 0.65, -0.18, 0.05, -0.44, 0.29, 0.37, -0.09)
up    <- c(0.21, -0.48, 0.73, -0.12, 0.33, -0.25, 0.10, 0.56, -0.36, 0.02)

test_that("the old names wind_drift and drop warn, naming x and y, and give identical results", {
  old_new <- list(
    calculate_cep = list(function() calculate_cep(wind_drift = right, drop = up),
                         function() calculate_cep(x = right, y = up)),
    confidence_ellipse = list(function() confidence_ellipse(wind_drift = right, drop = up),
                              function() confidence_ellipse(x = right, y = up)),
    sample_points_for_viz = list(
      function() sample_points_for_viz(wind_drift = right, drop = up, max_points = 4),
      function() sample_points_for_viz(x = right, y = up, max_points = 4)))
  for (fn in names(old_new)) {
    expect_warning(old <- old_new[[fn]][[1]](),
                   sprintf("%s(): `wind_drift` is now `x` (the sideways position of each shot) and `drop` is now `y`",
                           fn), fixed = TRUE, class = "deprecatedWarning")
    expect_identical(old, expect_silent(old_new[[fn]][[2]]()))
  }
  # One old name alone warns about that one only.
  expect_warning(one <- calculate_cep(right, drop = up),
                 "calculate_cep(): `drop` is now `y` (the vertical position of each shot). The old name still works",
                 fixed = TRUE)
  expect_identical(one, calculate_cep(right, up))
})

test_that("positional calls bind x and y and do not warn", {
  expect_silent(cep <- calculate_cep(right, up))
  expect_identical(cep, calculate_cep(x = right, y = up))
  expect_silent(e <- confidence_ellipse(right, up))
  expect_identical(e, confidence_ellipse(x = right, y = up))
  expect_silent(p <- sample_points_for_viz(right, up, 4))
  expect_identical(p, sample_points_for_viz(x = right, y = up, max_points = 4))
  # The returned columns keep their names, so code that reads them is unchanged.
  expect_identical(names(p), c("wind_drift", "drop"))
  expect_identical(radial_dispersion(right, up), radial_dispersion(x = right, y = up))
})

test_that("a name and its old name together, or a missing position, are errors", {
  expect_error(calculate_cep(x = right, wind_drift = right, y = up),
               "calculate_cep(): give `x` or its old name `wind_drift`, not both.", fixed = TRUE)
  expect_error(confidence_ellipse(right, y = up, drop = up),
               "confidence_ellipse(): give `y` or its old name `drop`, not both.", fixed = TRUE)
  expect_error(calculate_cep(y = up),
               "calculate_cep() needs `x`, the sideways position of each shot.", fixed = TRUE)
  expect_error(sample_points_for_viz(right),
               "sample_points_for_viz() needs `y`, the vertical position of each shot.",
               fixed = TRUE)
})

test_that("radial_dispersion() takes x and y, never the old names, and the interval's level", {
  expect_identical(names(formals(radial_dispersion)), c("x", "y", "sigma_confidence"))
  expect_error(radial_dispersion(wind_drift = right, drop = up), "unused arguments")
  expect_error(radial_dispersion(1:3, 1:2), "`x` has 3 shots and `y` has 2", fixed = TRUE)
  expect_output(print(radial_dispersion(right, up)), "Centre: .* \\(x\\), .* \\(y\\)")
})
