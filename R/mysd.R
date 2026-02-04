#' Compute the standard deviation of a vector
#'
#' @param x Numeric vector.
#' @param na.rm Logical indicating whether to remove NA values before computing
#' @importFrom stats var
#'
#' @returns Standard deviation of the numeric vector.
#' @export
#'
#' @examples
#' mysd(c(1, 2, 3, 4, 5))
mysd <- function(x, na.rm = TRUE) {
  if(na.rm) {
    x <- x[!is.na(x)]
  }
  sqrt(var(x))
}
