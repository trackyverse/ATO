start_test()

# TESTS START HERE ----
# ---------------------

# ------ start get_ani() tests -----
test_that("get_ani() returns the proper object when type = valid", {
  expect_equal(
    get_ani(example_ato, type = "valid"),
    example_ato@ani[example_ato@ani$valid, ]
  )
})
test_that("get_ani() returns the proper object when type = invalid", {
  expect_equal(
    get_ani(example_ato, type = "invalid"),
    example_ato@ani[!example_ato@ani$valid, ]
  )
})
# ----- end get_ani() tests -----
# ------ start get_dep() tests -----
test_that("get_dep() returns NULL when empty", {
  test_ato <- init_ato()

  expect_equal(
    get_dep(test_ato),
    NULL
  )
})
test_that("get_dep() returns the proper object when type = valid", {
  expect_equal(
    get_dep(example_ato, type = "valid"),
    example_ato@dep[example_ato@dep$valid, ]
  )
})
test_that("get_dep() returns the proper object when type = invalid", {
  expect_equal(
    get_dep(example_ato, type = "invalid"),
    example_ato@dep[!example_ato@dep$valid, ]
  )
})
# ----- end get_dep() tests -----
# ------ start get_det() tests -----
test_that("get_det() returns NULL when empty", {
  test_ato <- init_ato()

  expect_equal(
    get_det(test_ato),
    NULL
  )
})
test_that("get_det() returns the proper info when receivers are supplied", {
  rec <- unique(example_ato@det$receiver_serial)
  expect_equal(
    get_det(example_ato, receivers = rec),
    example_ato@det
  )
})

test_that("get_det() returns the proper info when transmitters are supplied", {
  trans <- unique(example_ato@det$transmitters)
  expect_equal(
    get_det(example_ato, transmitters = trans),
    example_ato@det[example_ato@det$transmitters %in% trans, ]
  )
})

test_that("get_det() returns the proper info when type = valid", {
  rec <- unique(example_ato@det$receiver_serial)
  expect_equal(
    get_det(example_ato, receivers = rec, type = "valid"),
    example_ato@det[example_ato@det$valid, ]
  )
})
test_that("get_det() returns the proper info when type = invalid", {
  rec <- unique(example_ato@det$receiver_serial)
  expect_equal(
    get_det(example_ato, receivers = rec, type = "invalid"),
    example_ato@det[!example_ato@det$valid, ]
  )
})
# ------ end get_det() tests -----
# ------ start get_det_tag() tests -----
test_that("get_det_tag() returns the proper object", {
  expect_equal(
    get_det_tag(example_ato),
    example_ato@det[
      example_ato@det$transmitter %in% example_ato@tag$transmitter,
    ]
  )
})
# ------ end get_det_tag() tests -----
# ------ start get_det_dep() tests -----
test_that("get_det_dep() returns the proper object", {
  expect_equal(
    get_det_dep(example_ato),
    example_ato@det[
      example_ato@det$transmitter %in% example_ato@dep$transmitter,
    ]
  )
})

# ------ end get_det_tag() tests -----
# ------ start get_obs() tests -----
test_that("get_obs() returns NULL when empty", {
  test_ato <- init_ato()

  expect_equal(
    get_obs(test_ato),
    NULL
  )
})
test_that("get_obs() returns the proper object when type = valid", {
  x <- make_obs(
    datetime = rep(Sys.time(), 10),
    transmitter = c(paste0(LETTERS[1:5], "-", 1:5), rep(NA, 5)),
    animal = c(rep(NA, 5), letters[6:10]),
    terminal = rep(FALSE, 10),
    valid = c(rep(TRUE, 7), rep(FALSE, 3)),
    tz = "America/Halifax"
  )

  test_ato <- init_ato(
    obs = x
  )
  expect_equal(
    get_obs(test_ato, type = "valid"),
    test_ato@obs[test_ato@obs$valid, ]
  )
})
test_that("get_dep() returns the proper object when type = invalid", {
  x <- make_obs(
    datetime = rep(Sys.time(), 10),
    transmitter = c(paste0(LETTERS[1:5], "-", 1:5), rep(NA, 5)),
    animal = c(rep(NA, 5), letters[6:10]),
    terminal = rep(FALSE, 10),
    valid = c(rep(TRUE, 7), rep(FALSE, 3)),
    tz = "America/Halifax"
  )

  test_ato <- init_ato(
    obs = x
  )
  expect_equal(
    get_obs(test_ato, type = "invalid"),
    test_ato@obs[!test_ato@obs$valid, ]
  )
})
# ----- end of get_obs() test -----
# ----- start of get_tag() test -----

test_that("get_tag() returns NULL when empty", {
  test_ato <- init_ato()

  expect_equal(
    get_tag(test_ato),
    NULL
  )
})
test_that("get_tag() returns the proper object when type = valid", {
  expect_equal(
    get_tag(example_ato, type = "valid"),
    example_ato@tag[example_ato@tag$valid, ]
  )
})
test_that("get_tag() returns the proper object when type = invalid", {
  expect_equal(
    get_tag(example_ato, type = "invalid"),
    example_ato@tag[!example_ato@tag$valid, ]
  )
})
# ----- end of get_tag() test -----
# ----- start of get_log() test -----
test_that("get_log() returns NULL when empty", {
  test_ato <- init_ato()

  expect_equal(
    get_log(test_ato),
    NULL
  )
})
test_that("get_log() returns log of ATO when debug", {
  expect_equal(
    get_log(example_ato, debug = TRUE),
    example_ato@log
  )
})
# ----- end of get_log() test -----
# ----- start of test for $ on ato object ----

test_that("$ used in selection of slot produces slot", {
  expect_equal(suppressWarnings(example_ato$ani), example_ato@ani)
})
test_that("$ used in selection of slot produces slot", {
  expect_warning(
    example_ato$ani,
    "`example_ato$ani` converted to `example_ato@ani` for convenience, please use `example_ato@ani` in the future.
  See `?slot` for more information.",
    fixed = TRUE
  )
})
# ----- end of test for $ on ato object ----
# TESTS END HERE ------
# ---------------------

end_test()
