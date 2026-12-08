# R's `$` on a list matches a name by its prefix when the exact name is missing: a request
# holding `sight_height_unit` but no `sight_height` answers `request$sight_height` with the
# unit. The package reads every field with `[[`, which matches exactly.

test_that("no package function reads a field with `$`, which matches a name by its prefix", {
  ns <- asNamespace("ballistics")
  # Methods of the engine's handle classes are reached with `$` by design.
  handle <- "(Handle|BallisticsSolver)$|^(handle|solver|h)$"
  found <- character()
  walk <- function(e, where) {
    if (is.call(e)) {
      if (identical(e[[1]], as.name("$")) &&
          !(is.name(e[[2]]) && grepl(handle, as.character(e[[2]])))) {
        found <<- c(found, paste0(where, ": ", paste(deparse(e), collapse = " ")))
      }
      # Index, never bind: a variable holding an empty argument (`x[, 1]`) cannot be read.
      for (i in seq_along(e)[-1]) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]], where)
    }
  }
  for (name in ls(ns, all.names = TRUE)) {
    f <- get(name, envir = ns)
    if (!is.function(f) || startsWith(name, "$.")) next
    fm <- formals(f)
    for (i in seq_along(fm)) if (!identical(fm[[i]], quote(expr = ))) walk(fm[[i]], name)
    walk(body(f), name)
  }
  expect_identical(found, character())
})

test_that("a card request with a sight-height unit but no sight height gets the CLI's height", {
  req <- list(muzzle_velocity = 2700, ballistic_coefficient = 0.475, drag_model = "g1",
              mass = 168, diameter = 0.308, zero_distance = 100, start = 600, end = 600,
              step = 100)
  expect_identical(as.data.frame(range_table(c(req, list(sight_height_unit = "inches")))),
                   as.data.frame(range_table(c(req, list(sight_height = 2)))))
  metric <- list(units = "metric", muzzle_velocity = 822.96, ballistic_coefficient = 0.475,
                 drag_model = "g1", mass = 10.886, diameter = 7.8232, zero_distance = 100,
                 start = 600, end = 600, step = 100)
  expect_identical(as.data.frame(range_table(c(metric, list(sight_height_unit = "mm")))),
                   as.data.frame(range_table(c(metric, list(sight_height = 50)))))
})

test_that("an imperial powder sensitivity without a reference temperature reads no other field", {
  mv <- function(inputs, atmosphere, units) {
    solve_trajectory(inputs, atmosphere = atmosphere, units = units)$points$velocity_magnitude[1]
  }
  imperial <- mv(ballistic_inputs(muzzle_velocity = 2700, bc_value = 0.475, bc_type = "G1",
                                  bullet_mass = 168, bullet_diameter = 0.308,
                                  use_powder_sensitivity = TRUE, powder_temp_sensitivity = 1),
                 atmospheric_conditions(temperature = 95), "imperial")
  metric <- mv(ballistic_inputs(muzzle_velocity = 822.96, bc_value = 0.475, bc_type = "G1",
                                bullet_mass = 0.010886, bullet_diameter = 0.0078232,
                                use_powder_sensitivity = TRUE, powder_temp_sensitivity = 0.54864),
               atmospheric_conditions(temperature = 35), "metric")
  # The same load in both unit systems, so the same muzzle velocity: 0.51.0.1 read the
  # sensitivity as the imperial reference temperature and gave 2794 fps.
  expect_equal(imperial * 0.3048, metric, tolerance = 1e-9)
})
