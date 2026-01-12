#' Plot a Normal Probability Density with Comb Intervals
#'
#' This function plots a normal density with mean \code{meanval} and
#' standard deviation \code{sdval}, overlays a comb of vertical intervals,
#' and computes a numerical Riemann-sum approximation of the integral.
#'
#' @param meanval Numeric. Mean of the normal distribution.
#' @param sdval Numeric (>0). Standard deviation of the normal distribution.
#' @param xrange_mult Numeric. Number of SDs to extend the x-axis.
#' @param dx Numeric. Width of comb intervals.
#'
#' @importFrom graphics plot lines text
#'
#' @return Invisibly returns the numerical integral approximation.
#' @export
integralBayes <- function(
    meanval = 0,
    sdval = 1,
    xrange_mult = 2,
    dx = sdval / 10
) {
  # Compute x-range
  xlow  <- meanval - xrange_mult * sdval
  xhigh <- meanval + xrange_mult * sdval

  # Comb of x-values
  x <- seq(from = xlow, to = xhigh, by = dx)

  # Normal density
  y <- (1 / (sdval * sqrt(2 * pi))) *
    exp(-0.5 * ((x - meanval) / sdval)^2)

  # Plot comb
  plot(
    x, y,
    type = "h",
    lwd = 1,
    cex.axis = 1.3,
    xlab = "x",
    ylab = "p(x)",
    cex.lab = 1.4,
    main = "Normal Probability Density",
    cex.main = 1.5
  )

  # Smooth curve
  lines(x, y, lwd = 3, col = "skyblue")

  # Numerical integral
  area <- sum(dx * y)

  # Annotate
  text(meanval - sdval, 0.90 * max(y),
       bquote(mu == .(meanval)), adj = c(1, .5), cex = 1.3)

  text(meanval - sdval, 0.75 * max(y),
       bquote(sigma == .(sdval)), adj = c(1, .5), cex = 1.3)

  text(meanval + sdval, 0.90 * max(y),
       bquote(Delta * x == .(dx)), adj = c(0, .5), cex = 1.3)

  text(meanval + 0.5 * sdval, 0.75 * max(y),
       bquote(sum(Delta * x * p(x)) == .(signif(area, 3))),
       adj = c(0, .5), cex = 1.3)

  invisible(area)
}
