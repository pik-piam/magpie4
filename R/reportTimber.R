#' @title reportTimber
#' @description reports MAgPIE demand for timber.
#'
#' @export
#'
#' @param gdx GDX file
#' @param level aggregation level of returned data ("regglo" by default)
#' @return Timber demand
#' @author Abhijeet Mishra
#' @examples
#'
#'   \dontrun{
#'     x <- reportTimber(gdx)
#'   }
#'
#'
#' @section Timber demand variables:
#' Name | Unit | Meta
#' ---|---|---
#' Timber\|Volumetric\|Demand\|+\|Roundwood | Mm3/yr | Total roundwood demand
#' Timber\|Volumetric\|Demand\|Roundwood\|+\|Industrial roundwood | Mm3/yr | Demand for industrial roundwood
#' Timber\|Volumetric\|Demand\|Roundwood\|+\|Wood fuel | Mm3/yr | Demand for wood fuel
#' Timber\|Volumetric\|Demand\|Roundwood\|+\|Timber for construction | Mm3/yr | Demand for timber used in construction
#'
#' @section Timber production variables:
#' Name | Unit | Meta
#' ---|---|---
#' Timber\|Volumetric\|Production\|+\|Roundwood | Mm3/yr | Total roundwood production
#' Timber\|Volumetric\|Production\|Roundwood\|+\|Industrial roundwood | Mm3/yr | Production of industrial roundwood
#' Timber\|Volumetric\|Production\|Roundwood\|+\|Wood fuel | Mm3/yr | Production of wood fuel
#' Timber\|Volumetric\|Production\|Roundwood\|+\|Timber for construction | Mm3/yr | Production of timber for construction
#' Timber\|Volumetric\|Production\|Roundwood\|Selective logging | Mm3/yr | Felled stem volume, selective logging
#' Timber\|Volumetric\|Production\|Roundwood\|++\|Planted forest | Mm3/yr | Wood harvested in planted forest
#' Timber\|Volumetric\|Production\|Roundwood\|++\|Secondary forest | Mm3/yr | Wood harvested in secondary forest
#' Timber\|Volumetric\|Production\|Roundwood\|++\|Primary forest | Mm3/yr | Wood harvested in primary forest
#' Timber\|Volumetric\|Production\|Roundwood\|++\|Other land | Mm3/yr | Wood harvested on other land
#' Timber\|Volumetric\|Production\|Roundwood\|++\|Outside forest stocks | Mm3/yr | Wood from outside forests
#' Timber\|Volumetric\|Production\|Roundwood\|++\|Harvest residues | Mm3/yr | Wood from harvest residues
#' Timber\|Volumetric\|Production\|Roundwood\|Thinning | Mm3/yr | Thinning wood, part of the sources
#' Timber\|Volumetric\|Production\|Roundwood\|Thinning\|+\|Secondary forest | Mm3/yr | Thinning wood
#' Timber\|Volumetric\|Production\|Roundwood\|Thinning\|+\|Other planted forest | Mm3/yr | Thinning wood
#' Timber\|Volumetric\|Production\|Roundwood\|Thinning\|+\|Plantations | Mm3/yr | Thinning wood
#' Timber\|Volumetric\|Production\|Roundwood\|Sawlog-grade potential | Mm3/yr | Max. sawlog-grade industrial roundwood
#' Timber\|Volumetric\|Production\|Roundwood\|Sawlog-grade potential\|+\|Natural vegetation | Mm3/yr | Natural forest
#' Timber\|Volumetric\|Production\|Roundwood\|Sawlog-grade potential\|+\|Planted forest | Mm3/yr | Planted forest
#'
#' @section Timber trade variables:
#' Name | Unit | Meta
#' ---|---|---
#' Timber\|Volumetric\|Net-Trade\|+\|Roundwood | Mm3/yr | Net export of roundwood
#' Timber\|Volumetric\|Net-Trade\|Roundwood\|+\|Industrial roundwood | Mm3/yr | Net export of industrial roundwood
#' Timber\|Volumetric\|Net-Trade\|Roundwood\|+\|Wood fuel | Mm3/yr | Net export of wood fuel
#' Timber\|Volumetric\|Net-Trade\|Roundwood\|+\|Timber for construction | Mm3/yr | Net export of timber for construction
#' Timber\|Volumetric\|Exports\|+\|Roundwood | Mm3/yr | Gross exports of roundwood
#' Timber\|Volumetric\|Exports\|Roundwood\|+\|Industrial roundwood | Mm3/yr | Gross exports of industrial roundwood
#' Timber\|Volumetric\|Exports\|Roundwood\|+\|Wood fuel | Mm3/yr | Gross exports of wood fuel
#' Timber\|Volumetric\|Exports\|Roundwood\|+\|Timber for construction | Mm3/yr | Gross exports of timber for construction
#' Timber\|Volumetric\|Imports\|+\|Roundwood | Mm3/yr | Gross imports of roundwood
#' Timber\|Volumetric\|Imports\|Roundwood\|+\|Industrial roundwood | Mm3/yr | Gross imports of industrial roundwood
#' Timber\|Volumetric\|Imports\|Roundwood\|+\|Wood fuel | Mm3/yr | Gross imports of wood fuel
#' Timber\|Volumetric\|Imports\|Roundwood\|+\|Timber for construction | Mm3/yr | Gross imports of timber for construction
#' @md


reportTimber <- function(gdx, level = "regglo") {
  if (suppressWarnings(!is.null(readGDX(gdx, "fcostsALL")))) {
    a <- Timber(gdx, level = level)
    getNames(a, dim = 2) <- reportingnames(getNames(a, dim = 2))

    dem <- collapseNames(a[, , "Demand"])
    getNames(dem) <- paste0("Timber|Volumetric|Demand|Roundwood|+|", getNames(dem))
    dem <- mbind(setNames(dimSums(dem, dim = 3), "Timber|Volumetric|Demand|+|Roundwood"),
                 dem)
    getNames(dem) <- paste0(getNames(dem), " (Mm3/yr)")

    prod <- collapseNames(a[, , "Production"])
    getNames(prod) <- paste0("Timber|Volumetric|Production|Roundwood|+|", getNames(prod))
    prod <- mbind(setNames(dimSums(prod, dim = 3), "Timber|Volumetric|Production|+|Roundwood"),
                  prod)
    getNames(prod) <- paste0(getNames(prod), " (Mm3/yr)")

    # production by source, thinning wood and sawlog-grade wood; older gdx files lack the thinning and sawlog variables
    selectLevel <- list(type = "level")
    density <- readGDX(gdx, "im_vol_conv", "f73_volumetric_conversion", react = "silent", format = "first_found")
    toVol <- function(x, name, product = NULL) {
      if (is.null(x)) {
        return(NULL)
      }
      # per product: older gdx files carry the density by kforestry; wood without a product dimension uses `product`
      productDensity <- density
      if (!is.null(product) && product %in% getItems(density, dim = 3)) {
        productDensity <- density[, , product]
      }
      x <- gdxAggregate(gdx, dimSums(x / productDensity, dim = 3), to = level, absolute = TRUE)
      setNames(x, paste0(name, " (Mm3/yr)"))
    }
    # a parent with its children; NULL if the gdx has none of them
    withTotal <- function(children, name) {
      if (is.null(children)) {
        return(NULL)
      }
      mbind(setNames(dimSums(children, dim = 3), paste0(name, " (Mm3/yr)")), children)
    }
    natveg <- readGDX(gdx, "ov_prod_natveg", "ov73_prod_natveg", select = selectLevel, react = "silent")
    planted <- readGDX(gdx, "ov_prod_forestry", "ov73_prod_forestry", select = selectLevel, react = "silent")
    sourcePrefix <- "Timber|Volumetric|Production|Roundwood|++|"
    bySource <- mbind(toVol(planted, paste0(sourcePrefix, "Planted forest")),
                      toVol(natveg[, , "secdforest"], paste0(sourcePrefix, "Secondary forest")),
                      toVol(natveg[, , "primforest"], paste0(sourcePrefix, "Primary forest")),
                      toVol(natveg[, , "other"], paste0(sourcePrefix, "Other land")),
                      toVol(readGDX(gdx, "ov73_prod_nonforest", select = selectLevel, react = "silent"),
                            paste0(sourcePrefix, "Outside forest stocks"), product = "woodfuel"),
                      toVol(readGDX(gdx, "ov73_prod_residues", select = selectLevel, react = "silent"),
                            paste0(sourcePrefix, "Harvest residues"), product = "woodfuel"))
    thinName <- "Timber|Volumetric|Production|Roundwood|Thinning"
    thinPlanted <- readGDX(gdx, "ov32_prod_thin", select = selectLevel, react = "silent")
    thinning <- mbind(toVol(readGDX(gdx, "ov35_prod_thin_secdforest", select = selectLevel, react = "silent"),
                            paste0(thinName, "|+|Secondary forest")),
                      toVol(thinPlanted[, , "other_planted"], paste0(thinName, "|+|Other planted forest")),
                      toVol(thinPlanted[, , "plant"], paste0(thinName, "|+|Plantations")))
    thinning <- withTotal(thinning, thinName)
    # felled stem of selectively logged stands, part of the secondary-forest source (gdx files with selective logging)
    logging <- NULL
    logArea <- readGDX(gdx, "ov35_log_secdforest", select = selectLevel, react = "silent")
    logStem <- readGDX(gdx, "p35_log_stem", react = "silent")
    if (!is.null(logArea) && !is.null(logStem)) {
      logging <- toVol(logArea * logStem[, getYears(logArea), ] / forestryTimePeriods(gdx),
                       "Timber|Volumetric|Production|Roundwood|Selective logging")
    }
    # sawlog-grade wood within industrial roundwood: level plus the smaller slack of the two upper-bound rows per cell
    sawlogMax <- function(variable, rowNames) {
      sawlogLevel <- readGDX(gdx, variable, select = selectLevel, react = "silent")
      boundRows <- lapply(rowNames, function(row) readGDX(gdx, row, react = "silent"))
      if (is.null(sawlogLevel) || any(vapply(boundRows, is.null, logical(1)))) {
        return(sawlogLevel)
      }
      rowSlack <- lapply(boundRows, function(row) {
        rowUpper <- 0
        if ("upper" %in% getNames(row)) {
          rowUpper <- collapseNames(row[, , "upper"])
        }
        rowUpper - collapseNames(row[, , "level"])
      })
      headroom <- pmin(rowSlack[[1]], rowSlack[[2]])
      headroom[!is.finite(headroom) | headroom < 0] <- 0
      collapseNames(sawlogLevel) + headroom
    }
    sawlogName <- "Timber|Volumetric|Production|Roundwood|Sawlog-grade potential"
    sawlog <- mbind(toVol(sawlogMax("ov_prod_sawlog_natveg", c("oq35_prod_sawlog", "oq35_sawlog_wood")),
                          paste0(sawlogName, "|+|Natural vegetation")),
                    toVol(sawlogMax("ov_prod_sawlog_forestry", c("oq32_prod_sawlog", "oq32_sawlog_wood")),
                          paste0(sawlogName, "|+|Planted forest")))
    sawlog <- withTotal(sawlog, sawlogName)

    netTrade <- collapseNames(a[, , "Net-Trade"])
    getNames(netTrade) <- paste0("Timber|Volumetric|Net-Trade|Roundwood|+|", getNames(netTrade))
    netTrade <- mbind(setNames(dimSums(netTrade, dim = 3), "Timber|Volumetric|Net-Trade|+|Roundwood"),
                      netTrade)
    getNames(netTrade) <- paste0(getNames(netTrade), " (Mm3/yr)")

    exports <- collapseNames(a[, , "Exports"])
    getNames(exports) <- paste0("Timber|Volumetric|Exports|Roundwood|+|", getNames(exports))
    exports <- mbind(setNames(dimSums(exports, dim = 3), "Timber|Volumetric|Exports|+|Roundwood"),
                     exports)
    getNames(exports) <- paste0(getNames(exports), " (Mm3/yr)")

    imports <- collapseNames(a[, , "Imports"])
    getNames(imports) <- paste0("Timber|Volumetric|Imports|Roundwood|+|", getNames(imports))
    imports <- mbind(setNames(dimSums(imports, dim = 3), "Timber|Volumetric|Imports|+|Roundwood"),
                     imports)
    getNames(imports) <- paste0(getNames(imports), " (Mm3/yr)")

    out <- mbind(dem, prod, bySource, thinning, logging, sawlog, netTrade, exports, imports)
  } else {
    message("Disabled (no timber) ", appendLF = FALSE)
  }

  return(out)
}
