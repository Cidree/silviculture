#' @param dmin Numeric scalar. Minimum diameter at breast height (DBH, `d`)
#'   threshold in `cm` (default: `7.5`).
#' @param dmax Numeric scalar. Maximum DBH (`d`) threshold in `cm`. Values
#'   greater than `dmax` are included in the upper class.
#' @param class_length Numeric scalar. Diameter class width in `cm` (default: `5`).
#' @param include_lowest Logical. If `TRUE` (the default), class intervals are
#'   left-closed `[d1, d2)`. If `FALSE`, intervals are right-closed `(d1, d2]`.
