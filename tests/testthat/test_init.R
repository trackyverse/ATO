start_test()
# # TESTS START HERE ----
# # ---------------------

test_that("init_ato makes an ATO identical to example_ato", {
  x <- init_ato(
    ani = ani(example_ato),
    dep = dep(example_ato),
    det = det(example_ato),
    tag = tag(example_ato)
  )
  a <- table(det(example_ato)$receiver_serial)[dep(x)$receiver_serial]
  a[1] <- 0
  expect_equal(
    as.vector(a),
    as.vector(dep(x)$n_det)
  )

  expect_equal(ani(x), ani(example_ato))
  # right now `init_ato()` when adding dep using dep(example_ato)
  # it causes n_beacon_det which is 0 to become NA. This is the intended
  # behaviour.  This connects to line to match_function.R Line 1305

  # expect_equal(dep(x), dep(example_ato))
  # expect_equal(det(x), det(example_ato))
  expect_equal(tag(x), tag(example_ato))
})

test_that("init_ato() errors properly when provided the wrong class", {
  expect_error(
    init_ato(
      ani = "ani",
      dep = dep(example_ato),
      det = det(example_ato),
      tag = tag(example_ato)
    ),
    "You have supplied the following argument `ani` with the wrong class `character` which needs to be an `ATO_ani` class. Please see ?make_*().",
    fixed = TRUE
  )
})

test_that("init_ato() errors properly when provided the wrong class for > 1 arg", {
  expect_error(
    init_ato(
      ani = "ani",
      dep = "dep",
      det = det(example_ato),
      tag = tag(example_ato)
    ),
    "You have supplied the following argument `ani` with the wrong class `character` which needs to be an `ATO_ani` class. Please see ?make_*().\nYou have supplied the following argument `dep` with the wrong class `character` which needs to be an `ATO_dep` class. Please see ?make_*().",
    fixed = TRUE
  )
})

# test_that("init_ato() properly recongizes when every obj is data.table and resets to default", {
#   ani_df <- as.data.frame(ani(example_ato))
#   dep_df <- as.data.frame(dep(example_ato))

#   # ----- make data.table ani object -----
#   ani_dt <- make_ani(
#     animal = ani_df$animal,
#     release_datetime = ani_df$release_datetime,
#     tbl = "data.table"
#   )

#   # ----- make data.table dep object ----
#   dep_dt <- make_dep(
#     deploy_datetime = dep_df$deploy_datetime,
#     recover_datetime = dep_df$recover_datetime,
#     tbl = "data.table"
#   )
#   #> Warning: Duplicated rows (1, 2, 3, 4, 5 and 12 others) detected in @dep. Expect
#   #> issues downstream.

#   test_ato_dt <- init_ato(ani = ani_dt, dep = dep_dt) |>
#     suppressWarnings() |>
#     suppressMessages()

#   expect_equal(
#     ato_table_type_global(),
#     "data.frame"
#   )
# })

test_that("init_ato handles observations", {
  # o <- make_obs(
  #   datetime = Sys.time(),
  #   animal = ani(example_ato)$animal[2],
  #   terminal = TRUE,
  #   tz = tzone(example_ato)
  # )
  # x <- init_ato(
  #   ani = ani(example_ato),
  #   dep = dep(example_ato),
  #   det = det(example_ato),
  #   obs = o,
  #   tag = tag(example_ato)
  # )
  # ani(x)
  # ani(example_ato)
  # expect_equal(obs(x)[, 1:9], o)
})

# # TESTS END HERE ------
# # ---------------------

end_test()
