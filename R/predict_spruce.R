#' Predict Spruce Height
#'
#' This function predicts the height of a spruce tree
#' using a quadratic regression model based on BHDiameter.
#'
#' @param diameter Numeric value of BHDiameter
#'
#' @return Predicted height
#' @export
predict_spruce <- function(diameter) {

  0.86089580 + 1.46959217 * diameter - 0.02745726 * diameter^2

}
