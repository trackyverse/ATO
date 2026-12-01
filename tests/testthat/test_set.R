start_test()

# TESTS START HERE ----
# ---------------------

test_that("ani() <- properly assigns", {
  x <- make_ani(
    animal = letters[1:10],
    release_datetime = rep(Sys.time(), 10),
    tz = "America/Halifax"
  )

  blank_ato <- init_ato()
  ani(blank_ato) <- x

  test_ato <- init_ato(
    ani = x
  )
  expect_equal(get_ani(blank_ato), get_ani(test_ato))
})
test_that("dep() <- properly assigns", {
  x <- make_dep(
    deploy_datetime = rep(Sys.time(), 10),
    recover_datetime = rep(Sys.time(), 10),
    tz = "America/Halifax"
  )

  blank_ato <- init_ato()
  dep(blank_ato) <- x

  test_ato <- init_ato(
    dep = x
  )
  expect_equal(get_dep(blank_ato), get_dep(test_ato))
})

test_that("det() <- properly assigns", {
  x <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[1:10],
    transmitter = paste0(LETTERS[1:10], "-", 1:10),
    tz = "America/Halifax"
  )

  blank_ato <- init_ato()
  det(blank_ato) <- x

  test_ato <- init_ato(
    det = x
  )
  expect_equal(get_det(blank_ato), get_det(test_ato))
})
test_that("obs() <- properly assigns", {
  x <- make_obs(
    datetime = rep(Sys.time(), 10),
    transmitter = c(paste0(LETTERS[1:5], "-", 1:5), rep(NA, 5)),
    animal = c(rep(NA, 5), letters[6:10]),
    terminal = rep(FALSE, 10),
    tz = "America/Halifax"
  )

  blank_ato <- init_ato()
  obs(blank_ato) <- x

  test_ato <- init_ato(
    obs = x
  )
  expect_equal(get_obs(blank_ato), get_obs(test_ato))
})
test_that("tag() <- properly assigns", {
  x <- make_tag(
    transmitter = LETTERS[1:5],
    activation_datetime = rep(
      as.POSIXct("2026-11-30 22:23:00", tz = "America/Toronto"),
      5
    )
  )

  blank_ato <- init_ato()
  tag(blank_ato) <- x

  test_ato <- init_ato(
    tag = x
  )
  expect_equal(get_tag(blank_ato), get_tag(test_ato))
})

test_that(".set_worker errors out properly when missing needed columns and 
append = TRUE", {
  x <- make_tag(
    transmitter = LETTERS[1:5],
    activation_datetime = rep(
      as.POSIXct("2026-11-30 22:23:00", tz = "America/Toronto"),
      5
    ),
    model = "V16"
  )

  y <- make_tag(
    transmitter = LETTERS[6:10],
    activation_datetime = rep(
      as.POSIXct("2026-12-01 09:08:00", tz = "America/Toronto"),
      5
    ),
    units = "m"
  )

  blank_ato <- init_ato()
  tag(blank_ato) <- x

  expect_error(
    .set_worker(blank_ato, y, append = TRUE),
    "append is set to TRUE but column names of new detection data don't match the column names in @tag.",
    fixed = TRUE
  )
})

test_that(".set_worker appends new detections properly and appends the log", {
  x <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[1:10],
    transmitter = paste0(LETTERS[1:10], "-", 1:10),
    tz = "America/Halifax"
  )
  y <- make_det(
    datetime = rep(round(Sys.time()) + 10, 10),
    receiver_serial = letters[11:20],
    transmitter = paste0(LETTERS[11:20], "-", 11:20),
    tz = "America/Halifax",
  )

  blank_ato <- init_ato()
  det(blank_ato) <- x
  blank_ato <- .set_worker(blank_ato, y, append = TRUE)
  expect_equal(
    get_log(blank_ato)$log[2],
    "Appended 10 new detections to the @det slot."
  )
})


test_that(".set_worker overwrites and logs overwrite when appened = FALSE", {
  x <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[1:10],
    transmitter = paste0(LETTERS[1:10], "-", 1:10),
    tz = "America/Halifax"
  )
  y <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[11:20],
    transmitter = paste0(LETTERS[11:20], "-", 11:20),
    tz = "America/Halifax"
  )

  blank_ato <- init_ato()
  det(blank_ato) <- x

  blank_ato <- .set_worker(blank_ato, y)

  expect_equal(
    get_log(blank_ato)$log[2],
    "Overwrote the @det slot with 10 detections."
  )
})

# TESTS END HERE ------
# ---------------------

end_test()
