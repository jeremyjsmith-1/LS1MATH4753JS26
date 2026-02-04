#' Compute the Mode of a Vector
#'
#' Computes the statistical mode(s) of a vector. If multiple values share
#' the highest frequency, all are returned.
#'
#' @param x A vector (numeric, character, or factor).
#' @param na.rm Logical; should missing values be removed? Default is \code{TRUE}.
#'
#' @return A vector of the most frequent value(s) in \code{x}.
#'
#' @details
#' If \code{x} has no repeated values, all values are returned, since
#' each value is equally frequent.
#'
#' @examples
#' mode_stat(c(1, 2, 2, 3))
#' mode_stat(c("a", "b", "b", "c", "c"))
#' mode_stat(c(1, 2, 3))
#' mode_stat(c(1, 2, 2, NA))
#'
#' @export
mode_stat <- function(x, na.rm = TRUE) {
  if (na.rm) {
    x <- x[!is.na(x)]
  }

  if (length(x) == 0L) {
    return(x)
  }

  tab <- table(x)
  max_freq <- max(tab)

  names(tab)[tab == max_freq]
}
