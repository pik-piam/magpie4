#' @title reportharvested_area_timber
#' @description reports MAgPIE harvested area for timber.
#'
#' @export
#'
#' @param gdx GDX file
#' @param level aggregation level of returned data ("regglo" by default)
#' @return Area harvested for timber production
#' @author Abhijeet Mishra
#' @examples
#'
#'   \dontrun{
#'     x <- reportharvested_area_timber(gdx)
#'   }
#'
#'
#' @section Timber harvested area variables:
#' Name | Unit | Meta
#' ---|---|---
#' Resources\|Timber operations\|Harvested area for timber\|Forestry | Mha per yr | Area harvested from managed forests
#' Resources\|Timber operations\|Harvested area for timber\|Primary forest | Mha per yr | Area harvested from primary forests
#' Resources\|Timber operations\|Harvested area for timber\|Secondary forest | Mha per yr | Area harvested from secondary forests
#' Resources\|Timber operations\|Selectively logged area | Mha per yr | Secondary forest selectively logged
#' Resources\|Timber operations\|Thinned area | Mha | Forest area thinned in the time step (not annualized)
#' Resources\|Timber operations\|Thinned area\|+\|Secondary forest | Mha | Secondary forest thinned
#' Resources\|Timber operations\|Thinned area\|+\|Other planted forest | Mha | Other planted forest thinned
#' Resources\|Timber operations\|Thinned area\|+\|Plantations | Mha | Timber plantations thinned
#' @md


reportharvested_area_timber <- function(gdx, level = "regglo") {
  harvestedArea <- NULL

  timber <- !is.null(readGDX(gdx, "s32_hvarea")) && !is.null(readGDX(gdx, "s35_hvarea"))

  if (timber) {
    harvestedArea <- harvested_area_timber(gdx, level = level)
    getNames(harvestedArea) <- paste0("Resources|Timber operations|Harvested area for timber|",
                                      getNames(harvestedArea))
    getNames(harvestedArea) <- paste0(getNames(harvestedArea), " (Mha per yr)")
    # standing area thinned in the time step (gdx files with thinning); not annualized
    thinnedPrefix <- "Resources|Timber operations|Thinned area"
    thinnedArea <- function(area, name) {
      if (is.null(area)) {
        return(NULL)
      }
      setNames(dimSums(area, dim = 3), paste0(thinnedPrefix, "|+|", name, " (Mha)"))
    }
    thinForestry <- readGDX(gdx, "p32_thin_forestry", react = "silent")
    thinned <- mbind(thinnedArea(readGDX(gdx, "p35_thin_secdforest", react = "silent"), "Secondary forest"),
                     thinnedArea(thinForestry[, , "other_planted"], "Other planted forest"),
                     thinnedArea(thinForestry[, , "plant"], "Plantations"))
    if (!is.null(thinned)) {
      thinned <- mbind(thinned, setNames(dimSums(thinned, dim = 3), paste0(thinnedPrefix, " (Mha)")))
    }
    # secondary forest selectively logged per year (gdx files with selective logging)
    logged <- readGDX(gdx, "ov35_log_secdforest", select = list(type = "level"), react = "silent")
    if (!is.null(logged)) {
      logged <- setNames(dimSums(logged, dim = 3) / forestryTimePeriods(gdx),
                         "Resources|Timber operations|Selectively logged area (Mha per yr)")
    }
    thinnedAndLogged <- mbind(thinned, logged)
    if (!is.null(thinnedAndLogged) && level != "cell") {
      thinnedAndLogged <- superAggregateX(thinnedAndLogged, aggr_type = "sum", level = level)
    }
    harvestedArea <- mbind(harvestedArea, thinnedAndLogged)
  } else {
    message("Disabled (no timber) ", appendLF = FALSE)
  }

  return(harvestedArea)
}
