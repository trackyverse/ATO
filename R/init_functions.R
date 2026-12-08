#' Initiate an \code{\link{ATO}}
#'
#' This is a wrapper around the usual way of creating S4 objects through new().
#' The main purpose of this function is to ensure the ATO is created with the
#' right table type. See \code{\link{table_type}} for more details.
#'
#' @param ani an object of class ATO_ani. See \code{\link{make_ani}}.
#' @param dep an object of class ATO_dep. See \code{\link{make_dep}}.
#' @param det an object of class ATO_det. See \code{\link{make_det}}.
#' @param obs an object of class ATO_obs. See \code{\link{make_obs}}.
#' @param tag an object of class ATO_tag. See \code{\link{make_tag}}.
#' @param silent Supresses summary messages
#'
#' @examples
#' # split apart the example ATO
#' ani <- get_ani(example_ato)
#' dep <- get_dep(example_ato)
#' det <- get_det(example_ato)
#' tag <- get_tag(example_ato)
#'
#' # and now use the parts to build a new ato
#' x <- init_ato(ani = ani,
#'               dep = dep,
#'               det = det,
#'               tag = tag)
#'
#' # clean up
#' rm(ani, dep, det, tag, x)
#'
#' @return an \code{\link{ATO}}
#'
#' @export
#'
init_ato <- function(ani, dep, det, obs, tag, silent = FALSE) {
  ato <- new(
    "ATO",
    ani = .ATO_ani,
    dep = .ATO_dep,
    det = .ATO_det,
    obs = .ATO_obs,
    tag = .ATO_tag,
    log = .ATO_log,
    pkg = list()
  )

  supplied_args <- intersect(
    names(match.call()),
    c(
      "ani",
      "dep",
      "det",
      "obs",
      "tag"
    )
  )

  errs <- character()

  for (ar in supplied_args) {
    val <- get(ar)
    cls <- class(val)

    if (!any(grepl("^ATO_", cls))) {
      errs <- c(
        errs,
        paste0(
          "You have supplied the following argument `",
          ar,
          "` with the wrong class `",
          cls[1],
          "` which needs to be an `ATO_",
          ar,
          "` class. Please see ?make_*()."
        )
      )
    }
  }
  if (length(errs)) {
    stop(paste(errs, collapse = "\n"), call. = FALSE)
  }

  # grab previous table table
  previous_table_type <- ato_table_type_global()

  # grab the table type of every single argument
  supplied_table_types <- lapply(supplied_args, function(arg) {
    table_type(get(arg))
  })
  # if stament if supplied args is greater than 0 and all are data.ftable
  # then set
  if (
    length(supplied_args) > 0 &&
      all(unlist(supplied_table_types) %in% "data.table")
  ) {
    ato_table_type_global("data.table")
  }
  # if stament if supplied args is greater than 0 and all are tibble
  # then set
  if (
    length(supplied_args) > 0 && all(unlist(supplied_table_types) %in% "tibble")
  ) {
    ato_table_type_global("tibble")
  }

  table_type(ato) <- ato_table_type_global()

  old_match_immediate <- ato_match_immediate(silent = TRUE)
  on.exit(ato_match_immediate(old_match_immediate, silent = TRUE))
  ato_match_immediate(FALSE, silent = TRUE)

  if (!missing(ani)) {
    ato <- set_ani(ato, ani, silent = silent)
  }
  if (!missing(dep)) {
    ato <- set_dep(ato, dep, silent = silent)
  }
  if (!missing(det)) {
    ato <- set_det(ato, det, silent = silent)
  }
  if (!missing(obs)) {
    ato <- set_obs(ato, obs, silent = silent)
  }
  if (!missing(tag)) {
    ato <- set_tag(ato, tag, silent = silent)
  }

  if (old_match_immediate) {
    ato <- match_update(ato, silent = silent)
  }
  # reset before returning back to data.frame - but this is kind of annoying
  # because if you set this globally then it will always return back to data.frame
  if (
    length(table_type(ato)) > 0 && !(table_type(ato) %in% previous_table_type)
  ) {
    on.exit(ato_table_type_global(previous_table_type))
  }

  return(ato)
}
