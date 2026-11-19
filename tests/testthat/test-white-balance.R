white_balance_entry <- function(balance = NULL) {
  entry <- new_registry_entry("white_test", device = "Test device")
  entry <- add_signature(entry, "raw", dim = c(20, 12),
    validated_with_libraw = NA_character_, validated_with_exiftool = NA_character_,
    rules = list(model = list(group = "IFD0", tag = "Model", label = "Model",
                             expected = "Test device")))
  entry <- add_band_spec(entry, "raw", "bands")
  entry <- add_geometry_spec(entry, "raw", "bands", "radial",
    model = "radial_projection", parameters = 2/pi,
    center_of_vision = c(10, 6), normalization_radius = 10, normalization_angle = 90)
  add_radiometry_spec(entry, "raw", "bands", "radial", "balanced",
    model = "simple_polynomial",
    parameters = list("5" = list(Cyan = .01), "8" = list(Cyan = .02)),
    white_balance = balance, notes = "Measured white reference")
}

white_balance_spec <- function(entry) {
  get_radiometry_spec(entry, "raw", "bands", "radial", "balanced")
}

test_that("white balance preserves band multipliers independently of aperture", {
  mu <- c(Green = 1416, Magenta = 2167.197, Yellow = 1661, Cyan = 1466)
  balance <- mean(mu) / mu
  entry <- white_balance_entry(balance)
  spec <- white_balance_spec(entry)
  expect_identical(spec$white_balance, balance)
  expect_identical(names(spec$parameters), c("5", "8"))
  expect_null(white_balance_spec(white_balance_entry())$white_balance)
  expect_identical(white_balance_spec(white_balance_entry(balance * 2))$white_balance,
                   balance * 2)
  # Layer order differs from the reference: application follows band names.
  caim <- set_rcaiman_geometry(terra::rast(ncols = 2, nrows = 2, nlyrs = 4))
  names(caim) <- rev(names(mu))
  terra::values(caim) <- matrix(rep(rev(mu), each = 4), ncol = 4)
  for (band in names(spec$white_balance)) {
    caim[[band]] <- caim[[band]] * spec$white_balance[[band]]
  }
  expect_equal(unname(apply(terra::values(caim), 2, median)), rep(mean(mu), 4))
  expect_output(print(entry), "White balance: Green, Magenta, Yellow, Cyan")
  expect_output(summary(entry), "White balance: Green, Magenta, Yellow, Cyan")
})

test_that("white balance validates factors and names without imposing four bands", {
  make <- function(x) .new_radiometry_spec("test", model = "lang2010",
    white_balance = x, date = Sys.Date())
  expect_identical(make(c(Blue = 2))$white_balance, c(Blue = 2))
  expect_identical(make(c(R = 1L, B = 2L))$white_balance, c(R = 1L, B = 2L))
  for (bad in list(numeric(), c(Blue = 0), c(Blue = -1), c(Blue = NA_real_),
                   c(Blue = NaN), c(Blue = Inf), c(Blue = TRUE), c(Blue = "1"),
                   matrix(1, 1, 1), list(Blue = 1), list("8" = c(Blue = 1)),
                   1, c(Blue = 1, Blue = 2), setNames(1, ""),
                   setNames(1, " "), setNames(1, NA_character_))) {
    expect_error(make(bad), "white_balance")
  }
})

test_that("snapshots preserve optional white balance and reject aperture nesting", {
  file <- tempfile(fileext = ".yaml")
  on.exit(unlink(file))
  for (balance in list(NULL, c(Cyan = 1.144429401),
                       c(Green = 1.1847, Magenta = .7741, Yellow = 1.0099, Cyan = 1.1444))) {
    entry <- white_balance_entry(balance)
    export_registry_snapshot(entry, "raw", "bands", "radial", "balanced", file)
    restored <- read_registry_snapshot(file)
    expect_equal(white_balance_spec(restored), white_balance_spec(entry), tolerance = 1e-15)
    expect_identical(names(white_balance_spec(restored)$white_balance), names(balance))
  }
  snapshot <- yaml::read_yaml(file)
  for (bad in list(list("8" = list(Cyan = 1)), list(Cyan = c(1, 2)),
                   list(Cyan = "1"), list(Cyan = 0))) {
    snapshot$registry_entry$radiometry_spec$white_balance <- bad
    yaml::write_yaml(snapshot, file)
    expect_error(read_registry_snapshot(file), "white_balance")
  }
})
