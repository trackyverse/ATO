start_test()

# # TESTS START HERE ----
# # --------------------
# ------- start of test for table_type() ------
test_that("table_type() error when ATO object contains slots
with mixed table types", {
  table_type(example_ato@ani) <- "tibble"
  expect_error(
    table_type(example_ato),
    "More than one table type detected in this ATO. This ATO is corrupted. You can reset the ATO's table type with e.g. table_type(example_ato) <- 'data.frame'",
    fixed = TRUE
  )
})
test_that("table_type() error when ATO is empty and expect is given", {
  test_ato <- init_ato()
  expect_error(
    table_type(test_ato, expect = "data.frame"),
    "This ATO is still empty and therefore has no associated table type. See ?set_ani for ways to add data to this ATO.",
    fixed = TRUE
  )
})

test_that("table_type() error when the table type of ani slot doesn't match expect
argument.", {
  table_type(example_ato) <- "tibble"
  expect_error(
    table_type(example_ato, expect = "data.frame"),
    "ATO (tibble) is not of expected table type (data.frame).",
    fixed = TRUE
  )
})

test_that("table_type() error when the table type of ani slot doesn't match expect
argument.", {
  table_type(example_ato@ani) <- "tibble"
  expect_error(
    table_type(example_ato@ani, expect = "data.frame"),
    "@ani slot (tibble) is not of expected table type (data.frame).",
    fixed = TRUE
  )
})

test_that("table_type() error when the table type of dep slot doesn't match expect
argument.", {
  table_type(example_ato@dep) <- "tibble"
  expect_error(
    table_type(example_ato@dep, expect = "data.frame"),
    "@dep slot (tibble) is not of expected table type (data.frame).",
    fixed = TRUE
  )
})
test_that("table_type() error when the table type of det slot doesn't match expect
argument.", {
  table_type(example_ato@det) <- "tibble"
  expect_error(
    table_type(example_ato@det, expect = "data.frame"),
    "@det slot (tibble) is not of expected table type (data.frame).",
    fixed = TRUE
  )
})
test_that("table_type() error when the table type of obs slot doesn't match expect
argument.", {
  table_type(example_ato@obs) <- "tibble"
  expect_error(
    table_type(example_ato@obs, expect = "data.frame"),
    "@obs slot (tibble) is not of expected table type (data.frame).",
    fixed = TRUE
  )
})
test_that("table_type() error when the table type of tag slot doesn't match expect
argument.", {
  table_type(example_ato@tag) <- "tibble"
  expect_error(
    table_type(example_ato@tag, expect = "data.frame"),
    "@tag slot (tibble) is not of expected table type (data.frame).",
    fixed = TRUE
  )
})

# ----- test for assign with table_type ----
test_that("table_type() <- makes into class data.frame for ani", {
  table_type(example_ato@ani) <- "data.frame"

  expect_equal(
    class(example_ato@ani),
    c("ATO_ani", "data.frame")
  )
})

test_that("table_type() <- makes into class data.table ani", {
  table_type(example_ato@ani) <- "data.table"

  expect_equal(
    class(example_ato@ani),
    c("ATO_ani", "data.table", "data.frame")
  )
})
test_that("table_type() <- makes into class data.frame for dep", {
  table_type(example_ato@dep) <- "data.frame"

  expect_equal(
    class(example_ato@dep),
    c("ATO_dep", "data.frame")
  )
})

test_that("table_type() <- makes into class data.table dep", {
  table_type(example_ato@dep) <- "data.table"

  expect_equal(
    class(example_ato@dep),
    c("ATO_dep", "data.table", "data.frame")
  )
})

test_that("table_type() <- makes into class data.frame for det", {
  table_type(example_ato@det) <- "data.frame"

  expect_equal(
    class(example_ato@det),
    c("ATO_det", "data.frame")
  )
})

test_that("table_type() <- makes into class data.table det", {
  table_type(example_ato@det) <- "data.table"

  expect_equal(
    class(example_ato@det),
    c("ATO_det", "data.table", "data.frame")
  )
})

test_that("table_type() <- makes into class data.frame for obs", {
  table_type(example_ato@obs) <- "data.frame"

  expect_equal(
    class(example_ato@obs),
    c("ATO_obs", "data.frame")
  )
})

test_that("table_type() <- makes into class data.table obs", {
  table_type(example_ato@obs) <- "data.table"

  expect_equal(
    class(example_ato@obs),
    c("ATO_obs", "data.table", "data.frame")
  )
})
test_that("table_type() <- makes into class data.frame for tag", {
  table_type(example_ato@tag) <- "data.frame"

  expect_equal(
    class(example_ato@tag),
    c("ATO_tag", "data.frame")
  )
})

test_that("table_type() <- makes into class data.table tag", {
  table_type(example_ato@tag) <- "data.table"

  expect_equal(
    class(example_ato@tag),
    c("ATO_tag", "data.table", "data.frame")
  )
})

# ------- end of test for table_type() ------
# ------- start of test for ato_table_test_global() -----
# built by MOB
test_that("global table types are set", {
  initial_table_type <- options()$ATO_table_type

  # ATO object is created as data.frame
  ato_table_type_global("data.frame") |>
    expect_message("M: Newly created ATO objects will be of type data.frame")

  ato_df <- init_ato()

  expect_type(ato_df, "S4")
  expect_s4_class(ato_df, "ATO")

  expect_s3_class(ato_df@det, c("ATO_det", "data.frame"), exact = TRUE)

  # ATO object is created as data.table
  ato_table_type_global("data.table") |>
    expect_message("M: Newly created ATO objects will be of type data.table")

  ato_dt <- init_ato()

  expect_type(ato_dt, "S4")
  expect_s4_class(ato_dt, "ATO")

  expect_s3_class(
    ato_dt@det,
    c("ATO_det", "data.table", "data.frame"),
    exact = TRUE
  )

  # ATO object is created as tibble
  ato_table_type_global("tibble") |>
    expect_message("M: Newly created ATO objects will be of type tibble")
  ato_tbl <- init_ato()

  expect_type(ato_tbl, "S4")
  expect_s4_class(ato_tbl, "ATO")

  expect_s3_class(
    ato_tbl@det,
    c("ATO_det", "tbl_df", "tbl", "data.frame"),
    exact = TRUE
  )
  # Reset current option
  options("ATO_table_type" = initial_table_type)
})


test_that("throws error if not data.frame, data.table, or tibble", {
  ato_table_type_global("tso") |>
    expect_error(
      "\'arg\' should be one of .data.frame., .data.table., .tibble."
    )
})
test_that("ato_table_type_global() when type is missing and default has changed
to something that isn't `data.table`, `tibble`, or `data.frame` then error", {
  options("ATO_table_type" = "tbl")
  expect_error(
    ato_table_type_global(),
    "Option ATO_table_type has been modified to a value not recognized. Please change it back to one of 'data.frame', 'data.table', or 'tibble' to continue creating new ATO data. See ?ato_table_type_global().",
    fixed = TRUE
  )
})
# ----- end of ato_table_test_global() ----

# # TESTS END HERE ------
# # ---------------------

end_test()
