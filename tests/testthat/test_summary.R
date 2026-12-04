start_test()

# # TESTS START HERE ----
# # ---------------------
# ----- start of test for summary() for ATO_ani -----
test_that("summary() produces the right output for ATO_ani when all tags are detected", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  de <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[1:10],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen"
  )
  x <- init_ato(
    ani = an,
    tag = ta,
    det = de
  )

  test_ani <- get_ani(x)

  expect_output(
    summary(test_ani),
    " - All detected\n",
    fixed = TRUE
  )
})


test_that("summary() produces the right output for ATO_ani when one has not been observed", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  de <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[1:10],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen"
  )

  ob <- make_obs(
    datetime = rep(Sys.time(), 8),
    transmitter = tag(example_ato)$transmitter[1:4],
    animal = ani(example_ato)$animal[1:4],
    terminal = rep(FALSE, 8),
    tz = "Europe/Copenhagen"
  )

  x <- init_ato(
    ani = an,
    tag = ta,
    det = de,
    obs = ob
  )

  test_ani <- get_ani(x)

  expect_output(
    summary(test_ani),
    " - 1 with no observations\n",
    fixed = TRUE
  )
})

test_that("summary() produces the right output for ATO_ani when all observed", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  de <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[1:10],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen"
  )

  ob <- make_obs(
    datetime = rep(Sys.time(), 10),
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    terminal = rep(FALSE, 10),
    tz = "Europe/Copenhagen"
  )

  x <- init_ato(
    ani = an,
    tag = ta,
    det = de,
    obs = ob
  )

  test_ani <- get_ani(x)

  expect_output(
    summary(test_ani),
    " - All observed\n",
    fixed = TRUE
  )
})

# ------ end of test for summary() for ATO_ani() -----
# ------ end of test for summary() for ATO_dep() -----
test_that("summary() displays it hasn't matched @det slot for ATO_dep when n_det 
is missing from ATO_dep", {
  de <- make_dep(
    deploy_datetime = as.POSIXct("2000-01-01 00:00:00"),
    recover_datetime = as.POSIXct("2025-01-01 00:00:00"),
    receiver_serial = dep(example_ato)$receiver_serial[2],
    transmitter = "123454",
    tz = tzone(example_ato)
  )

  dets <- make_det(
    datetime = seq.POSIXt(
      as.POSIXct("2024-01-01 00:00:00"),
      as.POSIXct("2024-12-31 00:00:00"),
      length.out = 5
    ),
    receiver_serial = dep(example_ato)$receiver_serial[2],
    transmitter = "123454",
    tz = "Europe/Copenhagen"
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  test_ato <- init_ato(
    dep = de,
    det = dets
  )
  test_ato
  depl <- get_dep(test_ato)

  depl$n_det <- NULL

  expect_output(
    summary(depl),
    "- Not yet matched to @det",
    fixed = TRUE
  )
})

test_that("summary() displays the percentage of deployments without detections", {
  de <- make_dep(
    deploy_datetime = rep(as.POSIXct("2000-01-01 00:00:00"), 2),
    recover_datetime = rep(as.POSIXct("2025-01-01 00:00:00"), 2),
    receiver_serial = dep(example_ato)$receiver_serial[2:3],
    valid = c(TRUE, FALSE),
    tz = tzone(example_ato)
  )

  dets <- make_det(
    datetime = seq.POSIXt(
      as.POSIXct("2024-01-01 00:00:00"),
      as.POSIXct("2024-12-31 00:00:00"),
      length.out = 5
    ),
    receiver_serial = dep(example_ato)$receiver_serial[3],
    transmitter = tag(example_ato)$transmitter[1:5],
    valid = FALSE,
    tz = "Europe/Copenhagen"
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  test_ato <- init_ato(
    ani = an,
    tag = ta,
    dep = de,
    det = dets
  )

  depl <- get_dep(test_ato)

  expect_output(
    summary(depl),
    " - 1 deployment with no detections (50%)\n",
    fixed = TRUE
  )
})


# ------ start summary() tests for ATO_det ------
test_that("summary() displays it hasn't matched @tag slot for ATO_det when 
tag_match is missing from ATO_det", {
  deploy <- make_dep(
    deploy_datetime = rep(as.POSIXct("2000-01-01 00:00:00"), 2),
    recover_datetime = rep(as.POSIXct("2025-01-01 00:00:00"), 2),
    receiver_serial = dep(example_ato)$receiver_serial[2:3],
    tz = tzone(example_ato)
  )

  dets <- make_det(
    datetime = seq.POSIXt(
      as.POSIXct("2024-01-01 00:00:00"),
      as.POSIXct("2024-12-31 00:00:00"),
      length.out = 5
    ),
    receiver_serial = dep(example_ato)$receiver_serial[3],
    transmitter = tag(example_ato)$transmitter[1:5],

    tz = "Europe/Copenhagen"
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
    # n_obs = c(1:5)
  )

  # ta <- make_tag(
  #   transmitter = tag(example_ato)$transmitter[1:5],
  #   animal = ani(example_ato)$animal[1:5]
  # )

  test_ato <- init_ato(
    ani = an,
    det = dets,
    dep = deploy
  )

  de <- get_det(test_ato)
  expect_output(
    summary(de),
    " - Not yet matched to @tag\n",
    fixed = TRUE
  )
})

test_that("summary() displays it hasn't matched @dep slot for ATO_det when 
dep_match is missing from ATO_det", {
  dets <- make_det(
    datetime = seq.POSIXt(
      as.POSIXct("2024-01-01 00:00:00"),
      as.POSIXct("2024-12-31 00:00:00"),
      length.out = 5
    ),
    receiver_serial = dep(example_ato)$receiver_serial[3],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen"
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  test_ato <- init_ato(
    ani = an,
    tag = ta,
    det = dets
  )

  de <- get_det(test_ato)
  expect_output(
    summary(de),
    " - Not yet matched to @dep\n",
    fixed = TRUE
  )
})
test_that("summary() displays it hasn't matched @tag and @dep slot for ATO_det when 
dep_match and tag_match is missing from ATO_det", {
  dets <- make_det(
    datetime = seq.POSIXt(
      as.POSIXct("2024-01-01 00:00:00"),
      as.POSIXct("2024-12-31 00:00:00"),
      length.out = 5
    ),
    receiver_serial = dep(example_ato)$receiver_serial[3],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen"
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )

  test_ato <- init_ato(
    ani = an,
    det = dets
  )

  de <- get_det(test_ato)

  expect_output(
    summary(de),
    " - Not yet matched to @tag and @dep\n",
    fixed = TRUE
  )
})
test_that("summary() displays orphaned detections ATO_det when 
dep_match is NA from ATO_det", {
  deploy <- make_dep(
    deploy_datetime = rep(as.POSIXct("2000-01-01 00:00:00"), 2),
    recover_datetime = rep(as.POSIXct("2025-01-01 00:00:00"), 2),
    receiver_serial = dep(example_ato)$receiver_serial[2:3],
    tz = tzone(example_ato)
  )

  dets <- make_det(
    datetime = seq.POSIXt(
      as.POSIXct("2024-01-01 00:00:00"),
      as.POSIXct("2024-12-31 00:00:00"),
      length.out = 5
    ),
    receiver_serial = dep(example_ato)$receiver_serial[4],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen"
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  test_ato <- init_ato(
    ani = an,
    det = dets,
    tag = ta,
    dep = deploy
  )

  de <- get_det(test_ato)

  expect_output(
    summary(de),
    " - 5 orphan detections (100%)",
    fixed = TRUE
  )
})
test_that("summary() displays stray transmitter ATO_det when 
tag_match is NA from ATO_det", {
  deploy <- make_dep(
    deploy_datetime = rep(as.POSIXct("2000-01-01 00:00:00"), 2),
    recover_datetime = rep(as.POSIXct("2025-01-01 00:00:00"), 2),
    receiver_serial = dep(example_ato)$receiver_serial[2:3],
    tz = tzone(example_ato)
  )

  dets <- make_det(
    datetime = seq.POSIXt(
      as.POSIXct("2024-01-01 00:00:00"),
      as.POSIXct("2024-12-31 00:00:00"),
      length.out = 6
    ),
    receiver_serial = dep(example_ato)$receiver_serial[4],
    transmitter = c(tag(example_ato)$transmitter[1:5], "45632"),
    tz = "Europe/Copenhagen"
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:6],
    animal = ani(example_ato)$animal[1:6]
  )

  test_ato <- init_ato(
    ani = an,
    det = dets,
    tag = ta,
    dep = deploy
  )

  de <- get_det(test_ato)

  expect_output(
    summary(de),
    " - 1 stray transmitter (16.67%)",
    fixed = TRUE
  )
})


# ------ end summary() tests for ATO_det ------
# # TESTS END HERE ------
# # ---------------------

end_test()
