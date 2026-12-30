calc_weighted_last_5 <- function(places) {
  if(length(places) > 0) {
    weights <- seq(length(places), 1)
    return(weighted.mean(places, weights, na.rm = TRUE))
  } else {
    return(NA_real_)
  }
}
