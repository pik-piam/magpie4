#' @title forestryCarbonDensity
#' @description Carbon density of the forestry pools by age class. In gdx files with a stocking degree of the
#' harvestable pools, the vegetation carbon is scaled from the start-of-step to the end-of-step stocking degree
#' and then, per cell, to the model's forestry carbon stock.
#'
#' @param gdx GDX file
#' @return MAgPIE object with carbon density (tC per ha) by type32, ac and ag_pools, NULL if the gdx has none
#' @author Florian Humpenoeder
#' @noRd
forestryCarbonDensity <- function(gdx) {
  density <- readGDX(gdx, "p32_carbon_density_ac", react = "silent")
  stockingStart <- readGDX(gdx, "p32_stocking", react = "silent")
  stockingPost <- readGDX(gdx, "x32_stocking_post", react = "silent")
  if (is.null(density) || is.null(stockingStart) || is.null(stockingPost)) {
    return(density)
  }
  years <- getYears(density)
  pools <- getItems(stockingPost, dim = 3.1)
  stockingRatio <- stockingPost[, years, ] / stockingStart[, years, ]
  stockingRatio[is.na(stockingRatio)] <- 1
  vegc <- collapseDim(density[, , "vegc"], dim = "ag_pools")
  vegc[, , pools] <- vegc[, , pools] * stockingRatio[, , getItems(vegc[, , pools], dim = 3)]
  # the model adds the stocking gain per pool, so the harvestable pools are scaled to its forestry stock
  land <- readGDX(gdx, "ov32_land", select = list(type = "level"))
  stockModel <- readGDX(gdx, "ov_carbon_stock", select = list(type = "level"))[, , "forestry"][, , "vegc"]
  if (length(getDim("actual", stockModel)) > 0) {
    stockModel <- stockModel[, , "actual"]
  }
  yearsLand <- intersect(getYears(land), years)
  stockByType <- dimSums(land[, yearsLand, ] * vegc[, yearsLand, ], dim = "ac")
  stockPools <- dimSums(stockByType[, , pools], dim = 3)
  stockRest <- dimSums(stockByType, dim = 3) - stockPools
  poolScale <- (collapseNames(stockModel)[, yearsLand, ] - stockRest) / stockPools
  poolScale[!is.finite(poolScale) | stockPools < 1e-6] <- 1
  poolScale[poolScale < 0] <- 0
  vegc[, yearsLand, pools] <- vegc[, yearsLand, pools] * poolScale
  mbind(density[, , "vegc", invert = TRUE], add_dimension(vegc, dim = 3.3, add = "ag_pools", nm = "vegc"))
}
