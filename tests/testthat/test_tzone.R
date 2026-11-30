start_test()

# TESTS START HERE ----
# ---------------------

test_that("tzone() results in equal tzone from each slot ", {
  # ----- first make into a list -----
  test_list <- list(
    ani = get_ani(example_ato),
    dep = get_dep(example_ato),
    det = get_det(example_ato),
    tag = get_tag(example_ato),
    obs = make_obs(
      datetime = rep(Sys.time(), 10),
      transmitter = c(paste0(LETTERS[1:5], "-", 1:5), rep(NA, 5)),
      animal = c(rep(NA, 5), letters[6:10]),
      terminal = rep(FALSE, 10),
      tz = "Europe/Copenhagen"
    )
  )

  # ----- next run tests -----
  lapply(test_list, function(t) expect_equal(tzone(x = t), "Europe/Copenhagen"))
})


test_that("tzone <- sets properly for ATO object", {
  tzone(example_ato) <- "America/Halifax"
  expect_equal(tzone(example_ato), "America/Halifax")
})

test_that("tzone <- sets properly for each slot ", {
  # ----- first make into a list -----
  test_list <- list(
    ani = get_ani(example_ato),
    dep = get_dep(example_ato),
    det = get_det(example_ato),
    tag = get_tag(example_ato),
    obs = make_obs(
      datetime = rep(Sys.time(), 10),
      transmitter = c(paste0(LETTERS[1:5], "-", 1:5), rep(NA, 5)),
      animal = c(rep(NA, 5), letters[6:10]),
      terminal = rep(FALSE, 10),
      tz = "Europe/Copenhagen"
    )
  )

  # next set it using lapply
  test_list <- lapply(test_list, function(t) {
    tzone(t) <- "America/Halifax"
    t
  })

  # next check if they are equal
  lapply(test_list, function(t) expect_equal(tzone(x = t), "America/Halifax"))
})

# TESTS END HERE ------
# ---------------------

end_test()
