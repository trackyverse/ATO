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

# ------ end summary() tests for ATO_dep ------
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
  )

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
# ----- end of test for summary() for ATO_det -----
# ----- start of test for summary() for ATO_obs -----

test_that("summary() displays not matched obs message when not matched to tag", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )
  x <- make_obs(
    datetime = rep(Sys.time(), 10),
    transmitter = c(paste0(LETTERS[1:5], "-", 1:5), rep(NA, 5)),
    animal = c(rep(NA, 5), letters[6:10]),
    terminal = c(rep(FALSE, 5), rep(TRUE, 5)),
    tz = "America/Halifax"
  )

  test_ato <- init_ato(
    obs = x,
    ani = an
  )

  ob <- get_obs(test_ato)

  expect_output(
    summary(ob),
    " - Not yet matched to @tag",
    fixed = TRUE
  )
})
test_that("summary() displays not matched obs message when not matched to ani", {
  x <- make_obs(
    datetime = rep(Sys.time(), 10),
    transmitter = c(tag(example_ato)$transmitter[1:10]),
    animal = ani(example_ato)$animal[1:10],
    terminal = c(rep(FALSE, 5), rep(TRUE, 5)),
    tz = "America/Halifax"
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:11],
    animal = ani(example_ato)$animal[1:11]
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:11],
    release_datetime = ani(example_ato)$release_datetime[1:11]
  )
  test_ato <- init_ato(
    obs = x,
    tag = ta,
    ani = an
  )

  ob <- get_obs(test_ato)

  expect_output(
    summary(ob),
    " - Not yet matched to @ani",
    fixed = TRUE
  )
})

test_that("summary() displays stray obs when tag_match or ani_match has doens't match", {
  x <- make_obs(
    datetime = rep(Sys.time(), 12),
    transmitter = c(tag(example_ato)$transmitter[11:22]),
    animal = ani(example_ato)$animal[11:22],
    terminal = c(rep(FALSE, 5), rep(TRUE, 7)),
    tz = "America/Halifax"
  )

  ta <- make_tag(
    transmitter = c(tag(example_ato)$transmitter[1:10], "12323"),
    animal = c(ani(example_ato)$animal[1:10], "b")
  )
  an <- make_ani(
    animal = c(ani(example_ato)$animal[1:10], "12323"),
    release_datetime = c(ani(example_ato)$release_datetime[1:11])
  )

  test_ato <- init_ato(
    obs = x,
    tag = ta,
    ani = an
  )

  test_ato

  ob <- get_obs(test_ato)
  summary(ob)
  expect_output(
    summary(ob),
    " - 12 stray observations (100%)",
    fixed = TRUE
  )
})

test_that("summary() displays stray obs when we match tags and have no strays", {
  x <- make_obs(
    datetime = rep(Sys.time(), 10),
    transmitter = c(tag(example_ato)$transmitter[1:10]),
    animal = ani(example_ato)$animal[1:10],
    terminal = c(rep(FALSE, 5), rep(TRUE, 5)),
    tz = "America/Halifax"
  )

  ta <- make_tag(
    transmitter = c(tag(example_ato)$transmitter[1:10]),
    animal = c(ani(example_ato)$animal[1:10])
  )

  test_ato <- init_ato(
    obs = x,
    tag = ta
  )

  ob <- get_obs(test_ato)

  expect_output(
    summary(ob),
    " - No stray observations",
    fixed = TRUE
  )
})

test_that("summary() displays message when observations are terminal ", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )
  x <- make_obs(
    datetime = rep(Sys.time(), 10),
    transmitter = c(paste0(LETTERS[1:5], "-", 1:5), rep(NA, 5)),
    animal = c(rep(NA, 5), letters[6:10]),
    terminal = c(rep(FALSE, 5), rep(TRUE, 5)),
    tz = "America/Halifax"
  )

  test_ato <- init_ato(
    obs = x,
    ani = an
  )

  ob <- get_obs(test_ato)

  expect_output(
    summary(ob),
    " - 5 observations are terminal",
    fixed = TRUE
  )
})
# ------ end summary() tests for ATO_obs ------
# ------ start summary() tests for ATO_tag ------
test_that("summary() produces failed matches for ATO_tag when ani object doesn't match", {
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    activation_datetime = tag(example_ato)$activation_datetime[1:5]
  )

  an <- make_ani(
    animal = ani(example_ato)$animal[6:10],
    release_datetime = ani(example_ato)$release_datetime[6:10]
  )

  test_ato <- init_ato(
    tag = ta,
    ani = an
  )

  tags <- get_tag(test_ato)
  expect_output(
    summary(tags),
    " - 5 failed animal matches",
    fixed = TRUE
  )
})

test_that("summary() produces not yet matched to ani and det for ATO_tag", {
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    activation_datetime = tag(example_ato)$activation_datetime[1:5]
  )

  test_ato <- init_ato(
    tag = ta
  )

  tags <- get_tag(test_ato)

  expect_output(
    summary(tags),
    " - Not yet matched to @ani",
    fixed = TRUE
  )
  expect_output(
    summary(tags),
    " - Not yet matched to @det",
    fixed = TRUE
  )
})
"summary() produces all detected for ATO_tag when ATO_det matches"
test_that("summary() produces all detected for ATO_tag when ATO_det matches", {
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    activation_datetime = tag(example_ato)$activation_datetime[1:5]
  )
  dets <- make_det(
    datetime = seq.POSIXt(
      as.POSIXct("2024-01-01 00:00:00"),
      as.POSIXct("2024-12-31 00:00:00"),
      length.out = 5
    ),
    receiver_serial = dep(example_ato)$receiver_serial[4],
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    tz = "Europe/Copenhagen"
  )

  test_ato <- init_ato(
    tag = ta,
    det = dets
  )

  tags <- get_tag(test_ato)
  summary(tags)
  expect_output(
    summary(tags),
    " - All detected",
    fixed = TRUE
  )
})

test_that("summary() produces number of not observed for ATO_tag when n_obs is 0", {
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    activation_datetime = tag(example_ato)$activation_datetime[1:5]
  )
  x <- make_obs(
    datetime = rep(Sys.time(), 4),
    transmitter = tag(example_ato)$transmitter[1:4],
    animal = ani(example_ato)$animal[1:4],
    terminal = c(rep(FALSE, 4)),
    tz = "America/Halifax"
  )

  test_ato <- init_ato(
    tag = ta,
    obs = x
  )

  tags <- get_tag(test_ato)

  expect_output(
    summary(tags),
    " - 1 never observed",
    fixed = TRUE
  )
})
test_that("summary() produces all observed", {
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    activation_datetime = tag(example_ato)$activation_datetime[1:5]
  )
  x <- make_obs(
    datetime = rep(Sys.time(), 5),
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    terminal = c(rep(FALSE, 5)),
    tz = "America/Halifax"
  )

  test_ato <- init_ato(
    tag = ta,
    obs = x
  )

  tags <- get_tag(test_ato)

  expect_output(
    summary(tags),
    " - All observed",
    fixed = TRUE
  )
})
# ------ end summary() tests for ATO_tag ------
# # TESTS END HERE ------
# # ---------------------

end_test()
