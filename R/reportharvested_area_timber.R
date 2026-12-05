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
    # thinning per cell: the area per age class is a postsolve parameter; older gdx files carry it as a variable
    thinSecd <- readGDX(gdx, "p35_thin_secdforest", react = "silent")
    thinOpl <- readGDX(gdx, "o32_thin_forestry", react = "silent")
    if (is.null(thinSecd) || is.null(thinOpl)) {
      thinSecd <- readGDX(gdx, "ov35_thin_secdforest", select = list(type = "level"), react = "silent")
      thinOpl <- readGDX(gdx, "ov32_thin_forestry", select = list(type = "level"), react = "silent")
    }
    if (!is.null(thinSecd) && !is.null(thinOpl)) {
      thinned <- mbind(setNames(dimSums(thinSecd, dim = 3), "Secondary forest"),
                       setNames(dimSums(thinOpl, dim = 3), "Other planted forest"))
      thinned <- mbind(thinned, setNames(dimSums(thinned, dim = 3), "Total"))
      if (level != "cell") {
        thinned <- superAggregateX(thinned, aggr_type = "sum", level = level)
      }
      getNames(thinned) <- paste0("Resources|Timber operations|Thinned area",
                                  c("|+|Secondary forest", "|+|Other planted forest", ""), " (Mha)")
      harvestedArea <- mbind(harvestedArea, thinned)
    }
    # secondary forest selectively logged per year (gdx files with selective logging)
    logged <- readGDX(gdx, "ov35_log_secdforest", select = list(type = "level"), react = "silent")
    if (!is.null(logged)) {
      periods <- timePeriods(gdx)
      periods[, 1, ] <- 5 # forestry time step of the first year in MAgPIE
      logged <- dimSums(logged, dim = 3) / periods
      if (level != "cell") {
        logged <- superAggregateX(logged, aggr_type = "sum", level = level)
      }
      harvestedArea <- mbind(harvestedArea,
                             setNames(logged, "Resources|Timber operations|Selectively logged area (Mha per yr)"))
    }
  } else {
    message("Disabled (no timber) ", appendLF = FALSE)
  }

  return(harvestedArea)
}
