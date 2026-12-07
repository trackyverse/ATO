start_test()
# # TESTS START HERE ----
# # ---------------------

test_that(".match_obs_ani returns expected values", {
  ob <- make_obs(
    datetime = Sys.time(),
    animal = ani(example_ato)$animal[2],
    terminal = TRUE,
    tz = tzone(example_ato)
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )

  x <- init_ato(
    ani = an,
    obs = ob
  )

  expect_equal(obs(x)$ani_match, 2)
  expect_equal(ani(x)$n_obs, c(0, 1, 0, 0, 0))
  expect_equal(ani(x)$terminal_datetime[1], as.POSIXct(NA_real_, tz = tzone(x)))
  expect_equal(ani(x)$terminal_datetime[2], obs(x)$datetime[1])
})

test_that(".match_obs_ani messages about stray animals", {
  ob <- make_obs(
    datetime = Sys.time(),
    animal = "someone",
    terminal = TRUE,
    tz = tzone(example_ato)
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )

  expect_message(
    x <- init_ato(
      ani = an,
      obs = ob
    ),
    "M: 1 off-target valid observation (from 1 stray animal) found",
    fixed = TRUE
  )

  expect_equal(obs(x)$ani_match, NA_integer_)
  expect_equal(ani(x)$n_obs, c(0, 0, 0, 0, 0))
  expect_equal(ani(x)$terminal_datetime[1], as.POSIXct(NA_real_, tz = tzone(x)))
  expect_equal(ani(x)$terminal_datetime[2], as.POSIXct(NA_real_, tz = tzone(x)))
})

test_that(".match_ani_tag returns expected values", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  x <- init_ato(
    ani = an,
    tag = ta
  )

  expect_equal(ani(x)$n_tag, c(1, 1, 1, 1, 1))
  expect_true(all(!is.na(tag(x)$release_datetime)))
  expect_equal(tag(x)$release_datetime, ani(x)$release_datetime)
  expect_equal(tag(x)$ani_match, 1:5)
})

test_that(".match_ani_tag messages about stray animals", {
  an <- make_ani(
    animal = ani(example_ato)$animal[2:6],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  expect_message(
    x <- init_ato(
      ani = an,
      tag = ta
    ),
    "M: 1 off-target valid tag (from 1 stray animal) found",
    fixed = TRUE
  )

  expect_equal(ani(x)$n_tag, c(1, 1, 1, 1, 0))
  expect_equal(tag(x)$ani_match, c(NA_integer_, 1:4))
  expect_equal(
    tag(x)$release_datetime[2:5],
    ani(x)$release_datetime[1:4]
  )
  expect_equal(
    tag(x)$release_datetime[1],
    as.POSIXct(NA_real_, tz = tzone(x))
  )
})

test_that(".match_ani_tag can handle two transmitters per animal", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:4],
    release_datetime = ani(example_ato)$release_datetime[1:4]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:4],
    animal = ani(example_ato)$animal[c(1, 1, 2, 2)]
  )

  expect_message(
    x <- init_ato(
      ani = an,
      tag = ta
    ),
    "M: 2 valid animals have no valid tags.",
    fixed = TRUE
  )

  expect_equal(ani(x)$n_tag, c(2, 2, 0, 0))
  expect_equal(tag(x)$ani_match, c(1, 1, 2, 2))
  expect_equal(
    tag(x)$release_datetime,
    ani(x)$release_datetime[c(1, 1, 2, 2)]
  )
})

test_that(".match_ani_tag can handle transmitter redeployment", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:4],
    release_datetime = ani(example_ato)$release_datetime[1:4]
  )
  an$release_datetime[4] <- an$release_datetime[4] + 2 * 24 * 3600

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[c(1:3, 1)],
    animal = ani(example_ato)$animal[2:5]
  )

  expect_error(
    x <- init_ato(
      ani = an,
      tag = ta
    ),
    "Duplicated transmitters found in @tag but no @ani match.",
    fixed = TRUE
  )

  an <- make_ani(
    animal = ani(example_ato)$animal[1:4],
    release_datetime = ani(example_ato)$release_datetime[1:4]
  )
  an$release_datetime[4] <- an$release_datetime[4] + 2 * 24 * 3600

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[c(1:3, 1)],
    animal = ani(example_ato)$animal[1:4]
  )

  expect_error(
    x <- init_ato(
      ani = an,
      tag = ta
    ),
    "Duplicated transmitters found in @tag but ato has no @obs",
    fixed = TRUE
  )

  ob <- make_obs(
    datetime = ani(example_ato)$release_datetime[1] + 3 * 24 * 3600,
    animal = ani(example_ato)$animal[1],
    terminal = TRUE
  )

  expect_error(
    x <- init_ato(
      ani = an,
      obs = ob,
      tag = ta
    ),
    "Transmitter R64K-4450 was used in animals 4450 and 4453 but these",
    fixed = TRUE
  )

  ob <- make_obs(
    datetime = ani(example_ato)$release_datetime[1] + 24 * 3600,
    transmitter = tag(example_ato)$transmitter[1],
    terminal = TRUE
  )

  expect_error(
    x <- init_ato(
      ani = an,
      obs = ob,
      tag = ta
    ),
    "Transmitter R64K-4450 was used in animals 4450 and 4453 but animal 4450",
    fixed = TRUE
  )

  ob <- make_obs(
    datetime = ani(example_ato)$release_datetime[1] + 24 * 3600,
    animal = ani(example_ato)$animal[1],
    terminal = TRUE
  )

  x <- init_ato(
    ani = an,
    obs = ob,
    tag = ta
  )

  expect_equal(ani(x)$n_tag, c(1, 1, 1, 1))
  expect_equal(tag(x)$ani_match, c(1, 2, 3, 4))
  expect_equal(obs(x)$ani_match, 1)
})

test_that(".match_ani_tag warns tag activation time > animal release time", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1],
    release_datetime = ani(example_ato)$release_datetime[1]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1],
    animal = ani(example_ato)$animal[1],
    activation_datetime = ani(example_ato)$release_datetime[1] + 3600
  )
  expect_warning(
    x <- init_ato(
      ani = an,
      tag = ta
    ),
    "4450 comes after the release time of the respective animal(s)",
    fixed = TRUE
  )
})

test_that(".match_ani_tag warns tag activation time > animal terminal time", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1],
    release_datetime = ani(example_ato)$release_datetime[1]
  )
  ob <- make_obs(
    datetime = ani(example_ato)$release_datetime[1] + 1800,
    animal = ani(example_ato)$animal[1],
    terminal = TRUE
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1],
    animal = ani(example_ato)$animal[1],
    activation_datetime = ani(example_ato)$release_datetime[1] + 3600
  )
  expect_warning(
    x <- init_ato(
      ani = an,
      tag = ta,
      obs = ob
    ),
    "4450 comes after the terminal time of the respective animal(s)",
    fixed = TRUE
  )
  expect_warning(
    x <- init_ato(
      ani = an,
      tag = ta,
      obs = ob
    ),
    "4450 comes after the terminal time of the respective transmitter(s)",
    fixed = TRUE
  )
})

test_that(".match_obs_tag returns expected values", {
  an <- make_ani(
    animal = ani(example_ato)$animal[2:6],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5]
  )

  expect_message(
    x <- init_ato(
      ani = an,
      tag = ta
    ),
    "M: 1 off-target valid tag (from 1 stray animal) found",
    fixed = TRUE
  )

  expect_equal(ani(x)$n_tag, c(1, 1, 1, 1, 0))
  expect_equal(tag(x)$ani_match, c(NA_integer_, 1:4))
  expect_equal(
    tag(x)$release_datetime[2:5],
    ani(x)$release_datetime[1:4]
  )
  expect_equal(
    tag(x)$release_datetime[1],
    as.POSIXct(NA_real_, tz = tzone(x))
  )

  an <- make_ani(
    animal = ani(example_ato)$animal[1:4],
    release_datetime = ani(example_ato)$release_datetime[1:4]
  )
  an$release_datetime[4] <- an$release_datetime[4] + 2 * 24 * 3600

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[c(1:3, 1)],
    animal = ani(example_ato)$animal[1:4]
  )

  ob <- make_obs(
    datetime = c(
      ani(example_ato)$release_datetime[1] + 3 * 24 * 3600,
      ani(example_ato)$release_datetime[1] + 24 * 3600
    ),
    transmitter = c(
      tag(example_ato)$transmitter[1],
      NA_character_
    ),
    animal = c(
      NA_character_,
      ani(example_ato)$animal[1]
    ),
    terminal = c(
      FALSE,
      TRUE
    )
  )

  x <- init_ato(
    obs = ob,
    ani = an,
    tag = ta
  )

  expect_equal(ani(x)$n_tag, c(1, 1, 1, 1))
  expect_equal(tag(x)$ani_match, 1:4)
  expect_equal(tag(x)$n_obs, c(0, 0, 0, 1))
  expect_equal(ani(x)$n_obs, c(1, 0, 0, 0))
  expect_equal(
    tag(x)$release_datetime,
    ani(x)$release_datetime
  )
  expect_equal(
    tag(x)$terminal_datetime[1],
    ani(example_ato)$release_datetime[1] + 24 * 3600
  )
  expect_equal(
    tag(x)$terminal_datetime[4],
    as.POSIXct(NA_real_, tz = tzone(x))
  )
})

test_that(".match_obs_tag works without ani", {
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:4],
    animal = ani(example_ato)$animal[1:4]
  )

  ob <- make_obs(
    datetime = c(
      ani(example_ato)$release_datetime[1] + 3 * 24 * 3600,
      ani(example_ato)$release_datetime[1] + 24 * 3600
    ),
    transmitter = c(
      tag(example_ato)$transmitter[1],
      NA_character_
    ),
    animal = c(
      NA_character_,
      ani(example_ato)$animal[1]
    ),
    terminal = c(
      FALSE,
      TRUE
    )
  )

  x <- init_ato(
    obs = ob,
    tag = ta
  )

  expect_equal(ani(x), NULL)
  expect_equal(obs(x)$tag_match, c(1, NA))
  expect_equal(obs(x)$ani_match, NULL)
  expect_equal(tag(x)$n_obs, c(1, 0, 0, 0))

  ob <- make_obs(
    datetime = c(
      ani(example_ato)$release_datetime[1] + 3 * 24 * 3600,
      ani(example_ato)$release_datetime[1] + 24 * 3600
    ),
    transmitter = c(
      tag(example_ato)$transmitter[1],
      NA_character_
    ),
    animal = c(
      NA_character_,
      ani(example_ato)$animal[1]
    ),
    terminal = c(
      TRUE,
      TRUE
    )
  )

  x <- init_ato(
    obs = ob,
    tag = ta
  )

  expect_equal(
    tag(x)$terminal_datetime[1],
    ani(example_ato)$release_datetime[1] + 3 * 24 * 3600
  )
})

test_that(".match_obs_tag manages tag reuse", {
  # tag is reused, there's a terminal in the middle
  an <- make_ani(
    animal = ani(example_ato)$animal[1:4],
    release_datetime = ani(example_ato)$release_datetime[1:4]
  )
  an$release_datetime[4] <- an$release_datetime[4] + 2 * 24 * 3600

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[c(1:3, 1)],
    animal = ani(example_ato)$animal[1:4]
  )

  ob <- make_obs(
    datetime = c(
      ani(example_ato)$release_datetime[1] + 3 * 24 * 3600,
      ani(example_ato)$release_datetime[1] + 24 * 3600
    ),
    transmitter = c(
      tag(example_ato)$transmitter[1],
      NA_character_
    ),
    animal = c(
      NA_character_,
      ani(example_ato)$animal[1]
    ),
    terminal = c(
      TRUE,
      TRUE
    )
  )

  x <- init_ato(
    obs = ob,
    ani = an,
    tag = ta
  )

  expect_equal(ani(x)$n_tag, c(1, 1, 1, 1))
  expect_equal(tag(x)$ani_match, 1:4)
  expect_equal(tag(x)$n_obs, c(0, 0, 0, 1))
  expect_equal(ani(x)$n_obs, c(1, 0, 0, 0))
  expect_equal(
    tag(x)$release_datetime,
    ani(x)$release_datetime
  )
  expect_equal(
    tag(x)$terminal_datetime[1],
    ani(example_ato)$release_datetime[1] + 24 * 3600
  )
  expect_equal(
    tag(x)$terminal_datetime[4],
    ani(example_ato)$release_datetime[1] + 3 * 24 * 3600
  )

  # but issues error if the first animal isn't terminated
  ob <- make_obs(
    datetime = c(
      ani(example_ato)$release_datetime[1] + 3 * 24 * 3600,
      ani(example_ato)$release_datetime[1] + 24 * 3600
    ),
    transmitter = c(
      tag(example_ato)$transmitter[2],
      NA_character_
    ),
    animal = c(
      NA_character_,
      ani(example_ato)$animal[2]
    ),
    terminal = c(
      TRUE,
      TRUE
    )
  )

  expect_error(
    init_ato(
      obs = ob,
      ani = an,
      tag = ta
    ),
    "Transmitter R64K-4450 was used in animals 4450 and 4453 but animal 4450",
    fixed = TRUE
  )
})

test_that(".match_obs_tag manages terminal in both transmitter and animal", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:4],
    release_datetime = ani(example_ato)$release_datetime[1:4]
  )
  an$release_datetime[4] <- an$release_datetime[4] + 2 * 24 * 3600

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[c(1:3, 1)],
    animal = ani(example_ato)$animal[1:4]
  )

  # both tag and animal have terminal obs.
  # tag terminal comes after animal terminal, so
  # the terminal obs for the tag is considered a stray.
  ob <- make_obs(
    datetime = c(
      ani(example_ato)$release_datetime[1] + 3 * 24 * 3600,
      ani(example_ato)$release_datetime[1] + 24 * 3600,
      ani(example_ato)$release_datetime[1] + 24 * 3600
    ),
    transmitter = c(
      tag(example_ato)$transmitter[2],
      NA_character_,
      NA_character_
    ),
    animal = c(
      NA_character_,
      ani(example_ato)$animal[1],
      ani(example_ato)$animal[2]
    ),
    terminal = c(
      TRUE,
      TRUE,
      TRUE
    )
  )

  x <- init_ato(
    obs = ob,
    ani = an,
    tag = ta
  )

  expect_equal(
    tag(x)$terminal_datetime[2],
    ani(example_ato)$release_datetime[1] + 24 * 3600
  )

  # both tag and animal have terminal obs.
  # tag terminal comes before animal terminal, so
  # the terminal obs for the tag wins over the animal.
  ob <- make_obs(
    datetime = c(
      ani(example_ato)$release_datetime[1] + 2 * 24 * 3600,
      ani(example_ato)$release_datetime[1] + 24 * 3600,
      ani(example_ato)$release_datetime[1] + 3 * 24 * 3600
    ),
    transmitter = c(
      tag(example_ato)$transmitter[2],
      NA_character_,
      NA_character_
    ),
    animal = c(
      NA_character_,
      ani(example_ato)$animal[1],
      ani(example_ato)$animal[2]
    ),
    terminal = c(
      TRUE,
      TRUE,
      TRUE
    )
  )

  x <- init_ato(
    obs = ob,
    ani = an,
    tag = ta
  )

  expect_equal(
    tag(x)$terminal_datetime[2],
    ani(example_ato)$release_datetime[1] + 2 * 24 * 3600
  )
})

test_that(".match_obs_tag picks up activation datetime", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1],
    release_datetime = ani(example_ato)$release_datetime[1]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:2],
    animal = c(ani(example_ato)$animal[1], NA),
    activation_datetime = rep(ani(example_ato)$release_datetime[1] - 3600, 2)
  )

  ob <- make_obs(
    datetime = c(
      ani(example_ato)$release_datetime[1] + 3 * 24 * 3600,
      ani(example_ato)$release_datetime[2] - 4000
    ),
    transmitter = tag(example_ato)$transmitter[1:2],
    terminal = c(
      FALSE,
      FALSE
    )
  )

  expect_message(
    x <- init_ato(
      obs = ob,
      ani = an,
      tag = ta
    ),
    "1 off-target valid observation (from 1 stray tag) found in the dataset.",
    fixed = TRUE
  )
})

test_that(".match_obs_tag stops in case of ambiguity", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1],
    release_datetime = ani(example_ato)$release_datetime[1]
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:2],
    animal = rep(ani(example_ato)$animal[1], 2),
    activation_datetime = rep(ani(example_ato)$release_datetime[1] - 3600, 2)
  )
  ta <- rbind(ta, ta[2, ])

  ob <- make_obs(
    datetime = c(
      ani(example_ato)$release_datetime[1] + 3 * 24 * 3600,
      ani(example_ato)$release_datetime[2] + 4000
    ),
    transmitter = tag(example_ato)$transmitter[1:2],
    terminal = c(
      FALSE,
      FALSE
    )
  )

  expect_error(
    expect_warning(
      init_ato(
        obs = ob,
        ani = an,
        tag = ta
      ),
      "Duplicated rows (2 and 3) detected in @tag",
      fixed = TRUE
    ),
    "@obs row 1 matches @tag rows 2 and 3. Fatal ambiguity.",
    fixed = TRUE
  )
})

test_that(".match_det_tag_base returns expected values", {
  old_force_base <- getOption("ATO_force_base", default = FALSE)
  on.exit(options(ATO_force_base = old_force_base))
  options(ATO_force_base = TRUE)

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    tz = tzone(example_ato)
  )

  expect_message(
    x <- init_ato(
      tag = ta,
      det = det(example_ato)
    ),
    "M: 13618 valid detections (from 51 transmitters) do not match",
    fixed = TRUE
  )

  check <- table(example_ato@det$transmitter)[x@tag$transmitter]
  expect_equal(x@tag$n_det, c(0, 549, 0, 231, 146))
})

test_that(".match_det_tag_base handles activation time and battery life", {
  old_force_base <- getOption("ATO_force_base", default = FALSE)
  on.exit(options(ATO_force_base = old_force_base))
  options(ATO_force_base = TRUE)

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    activation_datetime = c(
      as.POSIXct(NA),
      ani(example_ato)$release_datetime[1] - 1,
      NA,
      NA,
      NA
    ),
    battery_life = c(NA, 20, NA, NA, NA),
    animal = ani(example_ato)$animal[1:5],
    tz = tzone(example_ato)
  )

  expect_message(
    x <- init_ato(
      tag = ta,
      det = det(example_ato)
    ),
    "M: 13831 valid detections (from 52 transmitters) do not match",
    fixed = TRUE
  )

  expect_equal(x@tag$n_det, c(0, 336, 0, 231, 146))
})

test_that(".match_det_tag_base handles animal links", {
  old_force_base <- getOption("ATO_force_base", default = FALSE)
  on.exit(options(ATO_force_base = old_force_base))
  options(ATO_force_base = TRUE)

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    activation_datetime = c(
      as.POSIXct(NA),
      ani(example_ato)$release_datetime[1] - 1,
      NA,
      NA,
      NA
    ),
    battery_life = c(NA, 20, NA, NA, NA),
    animal = ani(example_ato)$animal[1:5],
    tz = tzone(example_ato)
  )

  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )

  x <- init_ato(
    tag = ta,
    det = det(example_ato),
    ani = an
  )

  expect_equal(x@ani$n_det, x@tag$n_det)

  an <- make_ani(
    animal = ani(example_ato)$animal[1],
    release_datetime = ani(example_ato)$release_datetime[1]
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  x <- init_ato(
    tag = ta,
    det = det(example_ato),
    ani = an
  )

  expect_equal(x@ani$n_det, sum(x@tag$n_det))

  an <- make_ani(
    animal = ani(example_ato)$animal[1],
    release_datetime = ani(example_ato)$release_datetime[1]
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  ob <- make_obs(
    datetime = ani(example_ato)$release_datetime[1] + 20 * 24 * 3600,
    animal = ani(example_ato)$animal[1],
    terminal = TRUE
  )

  expect_message(
    x <- init_ato(
      tag = ta,
      det = det(example_ato),
      ani = an,
      obs = ob
    ),
    "M: 13846 valid detections (from 53 transmitters) do not match",
    fixed = TRUE
  )

  expect_equal(x@ani$n_det, 698)

  ob <- make_obs(
    datetime = ani(example_ato)$release_datetime[1] + 10 * 24 * 3600,
    transmitter = tag(example_ato)$transmitter[5],
    terminal = TRUE
  )

  expect_message(
    x <- init_ato(
      tag = ta,
      det = det(example_ato),
      ani = an,
      obs = ob
    ),
    "M: 13764 valid detections (from 52 transmitters) do not match",
    fixed = TRUE
  )

  expect_equal(x@ani$n_det, 780)
})

test_that(".match_det_tag_datatable returns expected values", {
  old_force_base <- getOption("ATO_force_base", default = FALSE)
  on.exit(options(ATO_force_base = old_force_base))
  options(ATO_force_base = FALSE)

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1:5],
    tz = tzone(example_ato)
  )

  expect_message(
    x <- init_ato(
      tag = ta,
      det = det(example_ato)
    ),
    "M: 13618 valid detections (from 51 transmitters) do not match",
    fixed = TRUE
  )

  expect_equal(x@tag$n_det, c(0, 549, 0, 231, 146))
})

test_that(".match_det_tag_datatable handles activation time and battery life", {
  old_force_base <- getOption("ATO_force_base", default = FALSE)
  on.exit(options(ATO_force_base = old_force_base))
  options(ATO_force_base = FALSE)

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    activation_datetime = c(
      as.POSIXct(NA),
      ani(example_ato)$release_datetime[1] - 1,
      NA,
      NA,
      NA
    ),
    battery_life = c(NA, 20, NA, NA, NA),
    animal = ani(example_ato)$animal[1:5],
    tz = tzone(example_ato)
  )

  expect_message(
    x <- init_ato(
      tag = ta,
      det = det(example_ato)
    ),
    "M: 13831 valid detections (from 52 transmitters) do not match",
    fixed = TRUE
  )

  expect_equal(x@tag$n_det, c(0, 336, 0, 231, 146))
})

test_that(".match_det_tag_datatable handles animal links", {
  old_force_base <- getOption("ATO_force_base", default = FALSE)
  on.exit(options(ATO_force_base = old_force_base))
  options(ATO_force_base = FALSE)

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    activation_datetime = c(
      as.POSIXct(NA),
      ani(example_ato)$release_datetime[1] - 1,
      NA,
      NA,
      NA
    ),
    battery_life = c(NA, 20, NA, NA, NA),
    animal = ani(example_ato)$animal[1:5],
    tz = tzone(example_ato)
  )

  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5]
  )

  x <- init_ato(
    tag = ta,
    det = det(example_ato),
    ani = an
  )

  expect_equal(x@ani$n_det, x@tag$n_det)

  an <- make_ani(
    animal = ani(example_ato)$animal[1],
    release_datetime = ani(example_ato)$release_datetime[1]
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  x <- init_ato(
    tag = ta,
    det = det(example_ato),
    ani = an
  )

  expect_equal(x@ani$n_det, sum(x@tag$n_det))

  an <- make_ani(
    animal = ani(example_ato)$animal[1],
    release_datetime = ani(example_ato)$release_datetime[1]
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  ob <- make_obs(
    datetime = ani(example_ato)$release_datetime[1] + 20 * 24 * 3600,
    animal = ani(example_ato)$animal[1],
    terminal = TRUE
  )

  expect_message(
    x <- init_ato(
      tag = ta,
      det = det(example_ato),
      ani = an,
      obs = ob
    ),
    "M: 13846 valid detections (from 53 transmitters) do not match",
    fixed = TRUE
  )

  expect_equal(x@ani$n_det, 698)

  ob <- make_obs(
    datetime = ani(example_ato)$release_datetime[1] + 10 * 24 * 3600,
    transmitter = tag(example_ato)$transmitter[5],
    terminal = TRUE
  )

  expect_message(
    x <- init_ato(
      tag = ta,
      det = det(example_ato),
      ani = an,
      obs = ob
    ),
    "M: 13764 valid detections (from 52 transmitters) do not match",
    fixed = TRUE
  )

  expect_equal(x@ani$n_det, 780)
})

test_that(".match_det_dep_base returns expected values", {
  old_force_base <- getOption("ATO_force_base", default = FALSE)
  on.exit(options(ATO_force_base = old_force_base))
  options(ATO_force_base = TRUE)

  de <- make_dep(
    deploy_datetime = as.POSIXct("2000-01-01 00:00:00"),
    recover_datetime = as.POSIXct("2025-01-01 00:00:00"),
    receiver_serial = dep(example_ato)$receiver_serial[2],
    transmitter = tag(example_ato)$transmitter[2],
    tz = tzone(example_ato)
  )

  expect_message(
    x <- init_ato(
      dep = de,
      det = det(example_ato)[, 1:6],
      tag = tag(example_ato)[-2, ]
    ),
    "M: 13836 valid detections (from 15 receivers) do not match",
    fixed = TRUE
  )

  check <- table(example_ato@det$receiver_serial)
  expect_equal(x@dep$n_det, 708)
  expect_equal(x@dep$n_beacon_det, 549)
})

test_that(".match_det_dep_datatable returns expected values", {
  old_force_base <- getOption("ATO_force_base", default = FALSE)
  on.exit(options(ATO_force_base = old_force_base))
  options(ATO_force_base = FALSE)

  de <- make_dep(
    deploy_datetime = as.POSIXct("2000-01-01 00:00:00"),
    recover_datetime = as.POSIXct("2025-01-01 00:00:00"),
    receiver_serial = dep(example_ato)$receiver_serial[2],
    transmitter = tag(example_ato)$transmitter[2],
    tz = tzone(example_ato)
  )

  expect_message(
    x <- init_ato(
      dep = de,
      det = det(example_ato)[, 1:6],
      tag = tag(example_ato)[-2, ]
    ),
    "M: 13836 valid detections (from 15 receivers) do not match",
    fixed = TRUE
  )

  check <- table(example_ato@det$receiver_serial)
  expect_equal(x@dep$n_det, 708)
  expect_equal(x@dep$n_beacon_det, 549)
})

# ------ start of BH's tests ------
# ------ test match_update() on @obs slot -----
test_that("match_update() when ATO_debug is TRUE for @obs and @tag slot", {
  ato_debug(TRUE)

  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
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
    obs = ob
  )
  expect_message(
    match_update(x),
    "M: Matching @obs to @ani...|
      M: 1 valid animal has no valid observations.|
      M: Matching @obs to @ani took 0.001s"
  )

  # reset debug
  ato_debug(FALSE)
})

test_that("update_match() makes ani_match NULL when @ani slot isn't present but @obs is", {
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  ob <- make_obs(
    datetime = rep(Sys.time(), 8),
    transmitter = tag(example_ato)$transmitter[1:4],
    animal = ani(example_ato)$animal[1:4],
    terminal = rep(FALSE, 8),
    ani_match = c(rep(1, 4), 2, 3, 4, 5),
    tz = "Europe/Copenhagen"
  )

  x <- init_ato(
    obs = ob,
    tag = ta
  )

  x@obs$ani_match <- 1

  expect_true(
    is.null(match_update(x)@obs$ani_match)
  )
})

test_that("update_match() makes terminal_* NULL when @obs isn't present but ani is", {
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
  )

  x <- init_ato(
    ani = an,
    tag = ta
  )

  x@ani$terminal_location <- "Black Bay"
  x@ani$terminal_datetime <- as.POSIXct("2026-12-06 08:00:00")
  x@ani$terminal_lat <- 46.32332
  x@ani$terminal_lon <- -71.032302

  expect_true(
    is.null(match_update(x)@ani$terminal_location)
  )
  expect_true(
    is.null(match_update(x)@ani$terminal_datetime)
  )
  expect_true(
    is.null(match_update(x)@ani$terminal_lat)
  )
  expect_true(
    is.null(match_update(x)@ani$terminal_lon)
  )
})

# ------ test match_update() on @ani slot -----

test_that("match_update() when ATO_debug is TRUE for @tag and @ani slot", {
  ato_debug(TRUE)

  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  x <- init_ato(
    ani = an,
    tag = ta
  )
  expect_message(
    match_update(x),
    "M: Matching @ani to @tag...|
      M: 4 valid animals have no valid tags.|
      M: Matching @ani to @tag took 0.036s"
  )

  # reset debug
  ato_debug(FALSE)
})

test_that("update_match() makes n_tag NULL when @tag slot isn't present but @ani is", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
  )

  x <- init_ato(
    ani = an
  )

  x@ani$n_tag <- c(5, rep(0, 4))

  expect_true(
    is.null(match_update(x)@ani$n_tag)
  )
})
# ------ test match_update() on @tag slot -----
test_that("match_update() when ATO_debug is TRUE for @tag and @obs slot", {
  ato_debug(TRUE)

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  ob <- make_obs(
    datetime = rep(Sys.time(), 8),
    transmitter = tag(example_ato)$transmitter[1:4],
    animal = ani(example_ato)$animal[1:4],
    terminal = rep(FALSE, 8),
    ani_match = c(rep(1, 4), 2, 3, 4, 5),
    tz = "Europe/Copenhagen"
  )

  x <- init_ato(
    obs = ob,
    tag = ta
  )
  expect_message(
    match_update(x),
    "M: Matching @obs to @tag...|
      M: 1 valid tag has no valid observations.|
       M: Matching @obs to @tag took 0.031s"
  )

  # reset debug
  ato_debug(FALSE)
})

test_that("update_match() makes n_obs NULL when @obs slot isn't present but @ani is", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  x <- init_ato(
    tag = ta,
    ani = an
  )

  x@ani$n_obs <- c(5, rep(0, 4))

  expect_true(
    is.null(match_update(x)@ani$n_obs)
  )
})

test_that("update_match() makes n_obs NULL when @obs slot isn't present but @tag is", {
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1],
    activation_datetime = as.POSIXct("2026-12-06 22:00:00", tz = "UTC")
  )

  x <- init_ato(
    tag = ta
  )

  x@tag$n_obs <- c(5, rep(0, 4))

  expect_true(
    is.null(match_update(x)@tag$n_obs)
  )
})


test_that("update_match() makes n_tag NULL when @tag slot isn't present but @obs is", {
  ob <- make_obs(
    datetime = rep(Sys.time(), 8),
    transmitter = tag(example_ato)$transmitter[1:4],
    animal = ani(example_ato)$animal[1:4],
    terminal = rep(FALSE, 8),
    ani_match = c(rep(1, 4), 2, 3, 4, 5),
    tz = "Europe/Copenhagen"
  )

  x <- init_ato(
    obs = ob
  )

  x@obs$tag_match <- c(5, rep(0, 3))

  expect_true(
    is.null(match_update(x)@obs$tag_match)
  )
})

# ------ test match_update() on @det slot -----
test_that("match_update() when ATO_debug is TRUE for @tag and @det slot", {
  ato_debug(TRUE)

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )
  de <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[1:10],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen"
  )

  x <- init_ato(
    det = de,
    tag = ta
  )
  expect_message(
    match_update(x),
    "M: Matching @det to @tag...|
       M: Matching @det to @tag took 0.037s"
  )

  # reset debug
  ato_debug(FALSE)
})

test_that("update_match() makes tag, tag_match, animal, and ani_match NULL 
when @tag slot isn't present but @det is", {
  de <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[1:10],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen"
  )
  x <- init_ato(
    det = de
  )

  x@det$tag_match <- c(5, rep(0, 4))
  x@det$ani_match <- c(5, rep(0, 4))
  x@det$animal <- ani(example_ato)$animal[1]

  expect_true(
    is.null(match_update(x)@det$tag_match)
  )
  expect_true(
    is.null(match_update(x)@det$ani_match)
  )
  expect_true(
    is.null(match_update(x)@det$animal)
  )
  expect_true(
    is.null(match_update(x)@det$animal)
  )
})

test_that("update_match() makes n_det NULL when 
when @det slot isn't present but @ani and @tag is", {
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5)
  )

  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1]
  )

  x <- init_ato(
    tag = ta,
    ani = an
  )

  x@ani$n_det <- c(5, rep(0, 4))
  x@tag$n_det <- c(5, rep(0, 4))

  expect_true(
    is.null(match_update(x)@ani$n_det)
  )
  expect_true(
    is.null(match_update(x)@tag$n_det)
  )
})

test_that("match_update() when ATO_debug is TRUE for @dep and @det slot", {
  ato_debug(TRUE)

  de <- make_det(
    datetime = rep(round(Sys.time()), 10),
    receiver_serial = letters[1:10],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen"
  )

  depl <- make_dep(
    deploy_datetime = as.POSIXct("2000-01-01 00:00:00"),
    recover_datetime = as.POSIXct("2025-01-01 00:00:00"),
    receiver_serial = dep(example_ato)$receiver_serial[2],
    tz = tzone(example_ato)
  )

  x <- init_ato(
    det = de,
    dep = depl
  )
  expect_message(
    match_update(x),
    "M: Matching @dep to @det...|
      M: 10 valid detections (from 10 receivers) do not match receivers listed in @dep, or fall outside their deployment periods (orphan detections).|
      M: 10 valid detections (from 5 transmitters) do not match transmitters listed in @dep, or fall outside their active times, but @tag not yet matched.|
      M: 1 valid receiver deployment has no valid detections.| 
      M: Matching @dep to @det took 0.008s"
  )

  # reset debug
  ato_debug(FALSE)
})

test_that("match_update() makes n_det and n_beacon_det NULL when 
when @det slot isn't present but @dep is", {
  depl <- make_dep(
    deploy_datetime = as.POSIXct("2000-01-01 00:00:00"),
    recover_datetime = as.POSIXct("2025-01-01 00:00:00"),
    receiver_serial = dep(example_ato)$receiver_serial[2],
    tz = tzone(example_ato)
  )

  x <- init_ato(
    dep = depl
  )

  x@dep$n_det <- c(5)
  x@dep$n_beacon_det <- c(5)

  expect_true(
    is.null(match_update(x)@dep$n_det)
  )
  expect_true(
    is.null(match_update(x)@dep$n_beacon_det)
  )
})
# ------ end tests for match_update() -------
# ------ start tests for .match_obs_tag () ------
test_that(".match_obs_tag() error when multiple terminal datetimes provided.", {
  # make_obs() stops this from happening so we can create our make_obs and it will
  # error. We could possibly remove stop on line 675 of match_functions.R as
  # it is never touched and can't be reached as you can't make an ATO object
  # that results in this unless I make one and then manipulate it. One sec.
  expect_error(
    make_obs(
      datetime = c(
        rep(as.POSIXct("2026-12-07 08:00:00", tz = "Europe/Copenhagen"), 4),
        rep(as.POSIXct("2026-12-07 12:00:00", tz = "Europe/Copenhagen"), 4)
      ),
      transmitter = tag(example_ato)$transmitter[1:4],
      animal = ani(example_ato)$animal[1:4],
      terminal = c(TRUE, FALSE, FALSE, TRUE, rep(TRUE, 4)),
      ani_match = c(rep(1, 4), 2, 3, 4, 5),
      tz = "Europe/Copenhagen"
    ),
    "Transmitters R64K-4450 and R64K-4453 have more than one terminal observation. Transmitters and animals must be terminated only once.",
    fixed = TRUE
  )

  # here is my one sec solution :)
  ob <- make_obs(
    datetime = c(
      rep(as.POSIXct("2026-12-07 12:00:00", tz = "Europe/Copenhagen"), 8)
    ),
    transmitter = tag(example_ato)$transmitter[1:4],
    animal = ani(example_ato)$animal[1:4],
    terminal = c(rep(FALSE, 8)),
    ani_match = c(rep(1, 4), 2, 3, 4, 5),
    tz = "Europe/Copenhagen"
  )
  # split apart the example ATO
  ani <- get_ani(example_ato)
  dep <- get_dep(example_ato)
  det <- get_det(example_ato)
  tag <- get_tag(example_ato)

  # and now use the parts to build a new ato
  x <- init_ato(
    ani = ani,
    dep = dep,
    det = det,
    tag = tag,
    obs = ob
  )

  x@obs$terminal <- c(TRUE, FALSE, FALSE, TRUE, rep(TRUE, 4))

  expect_error(
    .match_obs_tag(x),
    "more than one terminal datetime found for tag R64K-4450",
    fixed = TRUE
  )
})

test_that(".match_obs_tag() errors when tag release time and terminal time are the same", {
  # split apart the example ATO
  ani <- get_ani(example_ato)
  dep <- get_dep(example_ato)
  det <- get_det(example_ato, )
  tag <- get_tag(example_ato)
  ob <- make_obs(
    datetime = c(
      rep(as.POSIXct("2026-12-06 12:00:00", tz = "Europe/Copenhagen"), 8)
    ),
    transmitter = tag(example_ato)$transmitter[1:4],
    animal = ani(example_ato)$animal[1:4],
    terminal = c(rep(FALSE, 8)),
    ani_match = c(rep(1, 4), 2, 3, 4, 5),
    tz = "Europe/Copenhagen"
  )
  # and now use the parts to build a new ato
  x <- init_ato(
    ani = ani,
    dep = dep,
    det = det,
    tag = tag,
    obs = ob
  )

  x@tag$activation_datetime <- rep(
    as.POSIXct("2026-12-07 08:00:00", tz = "Europe/Copenhagen"),
    60
  )
  x@tag$terminal_datetime <- rep(
    as.POSIXct("2026-12-07 11:00:00", tz = "Europe/Copenhagen"),
    60
  )
  x@obs$terminal <- c(TRUE, FALSE, FALSE, TRUE, rep(FALSE, 4))
  x@tag$release_datetime <- rep(
    as.POSIXct("2026-12-07 09:00:00", tz = "Europe/Copenhagen"),
    60
  )
  # BH: I don't know how to enter the stop for .match_obs_tag() on line
  # 692 and 699.
  # .match_obs_tag(x)
})
# ------- end tests for .match_obs_tag() -----
# ------- start tests for .match_dep_det_datatable() ------
test_that(".match_dep_det_datatable() grabs key from det when present", {
  ato_table_type_global("data.table")

  dets <- make_det(
    datetime = det(example_ato)$datetime[1:10],
    receiver_serial = det(example_ato)$receiver_serial[1:5],
    transmitter = tag(example_ato)$transmitter[1:5],
    tz = "Europe/Copenhagen",
    tbl = "data.table"
  )

  deploy <- make_dep(
    deploy_datetime = as.POSIXct("2000-01-01 00:00:00"),
    recover_datetime = as.POSIXct("2025-01-01 00:00:00"),
    receiver_serial = dep(example_ato)$receiver_serial[1:5],
    tz = tzone(example_ato),
    tbl = "data.table"
  )
  ta <- make_tag(
    transmitter = tag(example_ato)$transmitter[1:5],
    animal = ani(example_ato)$animal[1],
    tbl = "data.table"
  )
  an <- make_ani(
    animal = ani(example_ato)$animal[1:5],
    release_datetime = ani(example_ato)$release_datetime[1:5],
    n_obs = c(1:5),
    tbl = "data.table"
  )

  test_ato <- init_ato(
    det = dets,
    dep = deploy,
    tag = ta,
    ani = an
  )

  # I don't know how to build this to result in having a key and matching
  # data.table::haskey(x@det)
  # data.table::key(test_ato@det)

  ato_table_type_global("data.frame")
})
# ------- start of tests for ato_match_immediate() ------

test_that("ato_match_immediate() errors when value is > 1", {
  expect_error(
    ato_match_immediate(value = c(FALSE, TRUE)),
    "value must be a length of 1.",
    fixed = TRUE
  )
})

test_that("ato_match_immediate() errors when value is > 1", {
  expect_error(
    ato_match_immediate(value = "TRUE"),
    "value must be logical.",
    fixed = TRUE
  )
})

test_that("ato_match_immediate() when silent = FALSE produces correct message", {
  expect_message(
    ato_match_immediate(value = TRUE, silent = FALSE),
    "M: Automatic matching resumed.",
    fixed = TRUE
  )
})

test_that("ato_match_immediate() when silent = FALSE produces correct message", {
  expect_message(
    ato_match_immediate(value = FALSE, silent = FALSE),
    "M: Automatic matching paused. Use match_update() to force matching when desired.",
    fixed = TRUE
  )

  # need to reset this at the end of the test otherwise this cascades into
  # other tests
  ato_match_immediate(value = TRUE, silent = FALSE)
})
# ----- end tests for ato_match_immediate() ------
# # TESTS END HERE ------
# # ---------------------

end_test()
