#' Set an ATO slot
#'
#' The family of set functions (set_ani, set_dep, set_det, set_tag, and set_obs)
#' brings already-formatted ATO data into an ATO object.
#'
#' @param x an ATO
#' @param value The data to be included. Use one of the make functions to
#'  prepare it. See \code{\link{make_ani}}, \code{\link{make_dep}},
#' \code{\link{make_det}}, \code{\link{make_tag}}, and \code{\link{make_obs}}.
#' @param append Logical: Should the new data be appended to the
#'   data already present in the ATO?
#' @param silent Logical: Supress summary messages
#'
#' @return The updated ATO
#'
#' @examples
#' # split away parts of the example ATO for the example
#' x <- get_ani(example_ato)
#' y <- get_dep(example_ato)
#'
#' # add them to the ATO object using the set methods
#' new_ato <- set_ani(example_ato, x)
#' new_ato <- set_dep(new_ato, y)
#'
#' # short form
#' ani(new_ato) <- x
#' dep(new_ato) <- y
#'
#' # clean up
#' rm(x, y, new_ato)
#'
#' @seealso \code{\link{make_ani}}, \code{\link{make_dep}},
#' \code{\link{make_det}}, \code{\link{make_tag}}, \code{\link{make_obs}}
#'
#' @name set
NULL

#' @rdname set
#' @export
setGeneric(
  "set_ani",
  function(x, value, append = FALSE, silent = FALSE) {
    standardGeneric("set_ani")
  }
)

#' @rdname set
#' @export
setMethod(
  "set_ani",
  c(x = "ATO", value = "ATO_ani"),
  function(x, value, append, silent) {
    x <- .set_worker(x, value, append, silent)
    return(x)
  }
)

#' @rdname set
#' @export
setGeneric(
  "ani<-",
  function(x, value) {
    standardGeneric("ani<-")
  }
)

#' @rdname set
#' @export
setMethod(
  "ani<-",
  c(x = "ATO", value = "ATO_ani"),
  function(x, value) {
    x <- .set_worker(x, value, append = FALSE, silent = FALSE)
    return(x)
  }
)

#' @rdname set
#' @export
setGeneric(
  "set_dep",
  function(x, value, append = FALSE, silent = FALSE) {
    standardGeneric("set_dep")
  }
)

#' @rdname set
#' @export
setMethod(
  "set_dep",
  c(x = "ATO", value = "ATO_dep"),
  function(x, value, append, silent) {
    x <- .set_worker(x, value, append, silent)
    return(x)
  }
)

#' @rdname set
#' @export
setGeneric(
  "dep<-",
  function(x, value) {
    standardGeneric("dep<-")
  }
)

#' @rdname set
#' @export
setMethod(
  "dep<-",
  c(x = "ATO", value = "ATO_dep"),
  function(x, value) {
    x <- .set_worker(x, value, append = FALSE, silent = FALSE)
    return(x)
  }
)

#' @rdname set
#' @export
setGeneric(
  "set_det",
  function(x, value, append = FALSE, silent = FALSE) {
    standardGeneric("set_det")
  }
)

#' @rdname set
#' @export
setMethod(
  "set_det",
  c(x = "ATO", value = "ATO_det"),
  function(x, value, append, silent) {
    x <- .set_worker(x, value, append, silent)
    return(x)
  }
)

#' @rdname set
#' @export
setGeneric(
  "det<-",
  function(x, value) {
    standardGeneric("det<-")
  }
)

#' @rdname set
#' @export
setMethod(
  "det<-",
  c(x = "ATO", value = "ATO_det"),
  function(x, value) {
    x <- .set_worker(x, value, append = FALSE, silent = FALSE)
    return(x)
  }
)

#' @rdname set
#' @export
setGeneric(
  "set_obs",
  function(x, value, append = FALSE, silent = FALSE) {
    standardGeneric("set_obs")
  }
)

#' @rdname set
#' @export
setMethod(
  "set_obs",
  c(x = "ATO", value = "ATO_obs"),
  function(x, value, append, silent) {
    x <- .set_worker(x, value, append, silent)
    return(x)
  }
)

#' @rdname set
#' @export
setGeneric(
  "obs<-",
  function(x, value) {
    standardGeneric("obs<-")
  }
)

#' @rdname set
#' @export
setMethod(
  "obs<-",
  c(x = "ATO", value = "ATO_obs"),
  function(x, value) {
    x <- .set_worker(x, value, append = FALSE, silent = FALSE)
    return(x)
  }
)

#' @rdname set
#' @export
setGeneric(
  "set_tag",
  function(x, value, append = FALSE, silent = FALSE) {
    standardGeneric("set_tag")
  }
)

#' @rdname set
#' @export
setMethod(
  "set_tag",
  c(x = "ATO", value = "ATO_tag"),
  function(x, value, append, silent) {
    x <- .set_worker(x, value, append, silent)
    return(x)
  }
)

#' @rdname set
#' @export
setGeneric(
  "tag<-",
  function(x, value) {
    standardGeneric("tag<-")
  }
)

#' @rdname set
#' @export
setMethod(
  "tag<-",
  c(x = "ATO", value = "ATO_tag"),
  function(x, value) {
    x <- .set_worker(x, value, append = FALSE, silent = FALSE)
    return(x)
  }
)

#' @rdname set
#' @keywords internal
.set_worker <- function(x, value, append = FALSE, silent = FALSE) {
  target <- sub("ATO_", "", class(value)[1])

  if (!is.null(table_type(x))) {
    table_type(value, table_type(x))
  }

  value <- .check_column_tzones(value, tzone(x))
  n <- nrow(value)
  if (append) {
    check1 <- !all(colnames(value) %in% colnames(slot(x, target)))
    check2 <- !all(colnames(slot(x, target)) %in% colnames(value))
    if (check1 | check2) {
      stop(
        "append is set to TRUE but column names of new detection data",
        " don't match the column names in @",
        target,
        ".",
        call. = FALSE
      )
    }

    to_set <- rbind(slot(x, target), value) # this can probably be sped up?
    class(to_set) <- class(slot(x, target))
    slot(x, target) <- to_set
    x <- log_event(
      x,
      "log",
      "Appended ",
      n,
      " new ",
      "record",
      .s(n),
      " to the @",
      target,
      " slot."
    )
  } else {
    if (has(x, target)) {
      x <- log_event(
        x,
        "log",
        "Overwrote the @",
        target,
        " slot with ",
        n,
        " record",
        .s(n),
        "."
      )
    } else {
      x <- log_event(
        x,
        "log",
        "Set a new @",
        target,
        " slot with ",
        n,
        " record",
        .s(n),
        "."
      )
    }
    slot(x, target) <- value
  }

  validObject(x)
  if (getOption("ATO_match_immediate", default = TRUE)) {
    x <- match_update(x, silent = silent)
  }

  return(x)
}
