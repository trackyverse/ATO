start_test()

# ----- helper for system calls -----

needed_funs <- function(fn, calls) {
  env <- list2env(
    list(
      sys.calls = function() calls,
      sys.nframe = function() length(calls)
    ),
    parent = environment(fn)
  )
  environment(fn) <- env
  fn
}
# TESTS START HERE ----
# ---------------------
test_that("log_event() returns ato object when gobal options ATO_log_events is FALSE", {
  options("ATO_log_events" = FALSE)
  x <- log_event(example_ato, type = "msg", "M: a test")
  expect_equal(x, example_ato)
  # reset this otherwise this has downstream effects
  # ugh this took me awhile to realize.....
  options("ATO_log_events" = TRUE)
})

test_that("type = 'msg' is recorded as 'message'", {
  out <- log_event(example_ato, "msg", "M: a test")
  log <- out@log
  n <- nrow(out@log)
  expect_equal(nrow(log), n)
  expect_equal(log$type[n], "message")
  expect_equal(log$log[n], "M: a test")
})


test_that("log_event() when supplied with msg as type results in message", {
  x <- log_event(example_ato, "msg", "M: a test")
  y <- log_event(example_ato, "message", "M: a test")

  expect_equal(x@log[, c("type", "log")], y@log[, c("type", "log")])
})


test_that("log_event() when argument type = 'msg' emits a message", {
  expect_message(
    log_event(example_ato, "msg", "M: a test"),
    "M: a test",
    fixed = TRUE
  )
})
test_that("log_event() when type = 'msg' pastes string together", {
  out <- suppressMessages(log_event(example_ato, "msg", "M: ", "fish ", 1))
  n <- nrow(out@log)
  expect_equal(out@log$log[n], "M: fish 1")
})


test_that("log_event() when type = 'warning' we get a warning", {
  expect_warning(
    log_event(example_ato, "warning", "M: @det slot has unmatched detections"),
    "M: @det slot has unmatched detections",
    fixed = TRUE
  )
})

test_that("log_event() handles direct function calls using '::'", {
  func_call <- needed_funs(log_event, list(quote(testpkg::test_fun(1))))
  out <- func_call(example_ato, "msg", "M: a test")
  n <- nrow(out@log)
  expect_equal(out@log$fun[n], "testpkg::test_fun")
  expect_equal(out@log$call[n], "testpkg::test_fun(1)")
})

test_that("log_event skips unknown functions from unknown pkgs", {
  func_call <- needed_funs(
    log_event,
    list(quote(unknown_fun(1)), quote(testpkg::test_fun(1)))
  )
  out <- func_call(example_ato, "msg", "M: a test")
  n <- nrow(out@log)

  expect_equal(out@log$fun[n], "testpkg::test_fun")
})

test_that("log_event() skips base functions and advances i", {
  func_call <- needed_funs(
    log_event,
    list(quote(paste("a")), quote(testpkg::test_fun(1)))
  )
  out <- func_call(example_ato, "msg", "M: a test")
  n <- nrow(out@log)
  expect_equal(out@log$fun[n], "testpkg::test_fun")
})

# ----- end tests log_event -----
# ----- start tests log_comment -----

test_that("log_comment() returns an ato object", {
  y <- log_comment(example_ato, "test two")
  y@log$call <- NULL
  log <- get_log(y)
  expect_equal(y@log, log)
})

# TESTS END HERE ------

# ---------------------

end_test()
