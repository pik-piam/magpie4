#' @title forestryTimePeriods
#' @description Length of the time steps for annualising forestry flows. The first step, which has no
#' predecessor, takes the length of the second (5 years if the gdx has one step only).
#'
#' @param gdx GDX file
#' @return MAgPIE object with the length of each time step in years
#' @author Florian Humpenoeder
#' @noRd
forestryTimePeriods <- function(gdx) {
  periods <- timePeriods(gdx)
  if (dim(periods)[2] >= 2) {
    periods[, 1, ] <- as.vector(periods[1, 2, 1])
  } else {
    periods[, 1, ] <- 5
  }
  return(periods)
}
