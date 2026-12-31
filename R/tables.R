#' Deselect NA columns
#'
#' Remove NA columns from a data frame while allowing to retain specific columns
#' in the same position
#'
#' @param dat Data frame
#' @param keep Names of columns to keep despite them being entirely `NA`
#' @export
#' @examples
#' dat <- tibble::tibble(
#'   var = letters[1:5],
#'   value1 = 1:5,
#'   value2 = rep(NA, 5)
#' )
deselect_na <- function(dat, keep = NULL) {
  if (!is.data.frame(dat)) {
    cli::cli_abort(c(
      "!" = "{.arg dat} must be a data frame.",
      "x" = "You supplied {.type dat}."
    ))
  }
  if (!is.null(keep) && length(intersect(keep, colnames(dat))) == 0) {
    cli::cli_abort(c(
      "!" = "Can't extract columns that don't exist.",
      "x" = "{.var {keep}} can't be found."
    ))
  }

  dat_columns <- dat |>
    dplyr::select(
      tidyselect::where(~ !all(is.na(.x))),
      tidyselect::all_of(keep)
    )
  dat_order <- dat_columns |>
    dplyr::select(intersect(colnames(dat), colnames(dat_columns)))
  return(dat_order)
}

#' Unite multiple sets of columns
#'
#' This function accepts multiple sets of columns to be processed using
#' [tidyr::unite()].
#'
#' @param dat (data.frame) Table containing columns which are to be united
#' @param sets (list) Named list of character vectors defining which columns
#' are to be united with names defining the resulting columns.
#' @param remove If TRUE, remove input columns from output data frame.
#' Columns are removed at the end, allowing the same input column to be used
#' in multiple unite operations.
#' @inheritParams tidyr::unite sep remove na.rm
#' @return Tibble
#' @seealso [tidyr::unite()]
#' @examples
#' dat <- tibble::tibble(
#'   x = letters[1:3],
#'   y = letters[4:6],
#'   z = letters[7:9]
#' )
#' unites(dat, sets = list("xy" = c("x", "y"), "xz" = c("x", "z")))
#'
#' @export
unites <- function(dat, sets, remove = FALSE, sep = "_", na.rm = TRUE) {
  col_names <- colnames(dat)
  idx_united <- min(which(col_names %in% unique(purrr::list_c(sets))))

  dat_united <- sets |>
    purrr::imap(\(cols, name) {
      dat |>
        tidyr::unite(
          col = {{ name }},
          tidyselect::all_of(cols),
          sep = sep,
          remove = FALSE,
          na.rm = na.rm
        )
    }) |>
    purrr::reduce(\(x, y) {
      dplyr::full_join(x = x, y = y, by = dplyr::join_by(!!!col_names))
    }) |>
    dplyr::relocate(
      tidyselect::all_of(names(sets)),
      .before = tidyselect::all_of(idx_united)
    )

  if (remove) {
    cols_remove <- unique(purrr::list_c(sets))
    dat_united <- dat_united |>
      dplyr::select(-tidyselect::all_of(cols_remove))
  }

  return(dat_united)
}
