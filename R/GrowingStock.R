#' @title GrowingStock
#' @description reads woody growing stock out of a MAgPIE gdx file
#'
#' @export
#'
#' @param gdx GDX file
#' @param file a file name the output should be written to using write.magpie
#' @param level Level of regional aggregation; "cell", "reg" (regional), "glo" (global), "regglo" (regional and global) or any secdforest aggregation level defined in superAggregate
#' @param indicator If the reported numbers are relative (mio m3/ha) or absolute (mio. m3). Default is relative.
#' @details Growing stock for producing woody materials consist of growing stock from plantations (forestry), secondary and primary forest as well as other land (natveg)
#'
#' Items: forest, forest_excl_aff, forest_excl_plantations, natfor, plantations, aff, ndc, secdforest, primforest,
#' other and, in gdx files with the pool, other_planted; a stocking degree in the gdx scales the thinned pools.
#' @return Growing stock in m3 per ha (relative) or mio. m3 (absolute)
#' @author Abhijeet Mishra
#' @importFrom magclass clean_magpie dimSums collapseNames setYears write.magpie
#' @examples
#'
#' \dontrun{
#' x <- GrowingStock(gdx)
#' }
#'
GrowingStock <- function(gdx, file = NULL, level = "regglo", indicator = "relative") {
  if (level %in% c("reg", "glo", "regglo") || isCustomAggregation(level)) {
    ac_sub <- readGDX(gdx, "ac")

    wood_density <- readGDX(gdx, "im_vol_conv", "f73_volumetric_conversion", react = "silent", format = "first_found")

    ## Read timber yield and convert from tDM/ha to m3/ha
    im_growing_stock <- readGDX(gdx, "im_growing_stock", "pm_timber_yield", react = "silent", format = "first_found") / wood_density

    ## Land information - cluster level
    land_forestry          <- readGDX(gdx, "ov32_land", "ov_land_fore", select = list(type = "level"), react = "silent")
    land_plantations       <- collapseNames(land_forestry[, , "plant"][, , ac_sub])
    # some gdx files carry the harvestable other planted forest pool with its own growing stock
    otherPlantedPool       <- intersect("other_planted", getNames(land_forestry, dim = 1))
    land_other_planted     <- NULL
    if (length(otherPlantedPool) > 0) {
      land_other_planted   <- collapseNames(land_forestry[, , otherPlantedPool][, , ac_sub])
      gs_other_planted     <- readGDX(gdx, "im_growing_stock_oplant", react = "silent")
      if (is.null(gs_other_planted)) {
        gs_other_planted   <- im_growing_stock[, , "secdforest"]
      } else {
        gs_other_planted   <- gs_other_planted / wood_density
      }
      gs_other_planted     <- collapseNames(gs_other_planted[, , ac_sub])
    }
    # afforestation: CO2-price AR ("aff") and NPI/NDC AR (every other type besides plantations and other planted forest)
    affTypes               <- setdiff(getNames(land_forestry, dim = 1), c("plant", otherPlantedPool))
    land_aff               <- collapseNames(dimSums(land_forestry[, , intersect("aff", affTypes)][, , ac_sub],
                                                    dim = "type32"))
    land_ndc               <- collapseNames(dimSums(land_forestry[, , setdiff(affTypes, "aff")][, , ac_sub],
                                                    dim = "type32"))
    land_afforest          <- land_aff + land_ndc
    land_secdforest        <- collapseNames(readGDX(gdx, "ov35_secdforest", select = list(type = "level"))[, , ac_sub])
    land_primforest        <- setNames(collapseNames(readGDX(gdx, "ov_land", select = list(type = "level"))[, , "primforest"]), "acx")
    land_other             <- collapseNames(readGDX(gdx, "ov_land_other", "ov35_other", select = list(type = "level"),
                                                    format = "first_found")[, , ac_sub])
    if (getSets(land_other, fulldim = FALSE)[[3]] == "othertype35.ac") land_other <- dimSums(land_other, dim = "othertype35")
    land_natfor            <- land_secdforest
    land_natfor[, , "acx"] <- land_natfor[, , "acx"] + land_primforest
    land_forest_total      <- land_plantations + land_afforest + land_natfor
    if (!is.null(land_other_planted)) {
      land_forest_total    <- land_forest_total + land_other_planted
    }

    ## Only use ac_sub
    land_plantations       <- land_plantations[, , ac_sub]
    land_secdforest        <- land_secdforest[, , ac_sub]
    land_natfor            <- land_natfor[, , ac_sub]
    land_other             <- land_other[, , ac_sub]
    land_forest_total      <- land_forest_total[, , ac_sub]
    im_growing_stock        <- im_growing_stock[, , ac_sub]
    # stocking degree at the end of the step (gdx files with thinning): stock relative to the thinned stand
    gs_secdforest <- collapseNames(im_growing_stock[, , "secdforest"])
    gs_plantations <- collapseNames(im_growing_stock[, , "forestry"])
    stockingSecd <- readGDX(gdx, "x35_stocking_post", react = "silent")
    if (!is.null(stockingSecd)) {
      gs_secdforest <- gs_secdforest * stockingSecd[, getYears(gs_secdforest), getItems(gs_secdforest, dim = 3)]
    }
    stockingForestry <- readGDX(gdx, "x32_stocking_post", react = "silent")
    if (!is.null(stockingForestry)) {
      stockingOf <- function(pool, gs) {
        collapseNames(stockingForestry[, getYears(gs), pool][, , getItems(gs, dim = 3)])
      }
      gs_plantations <- gs_plantations * stockingOf("plant", gs_plantations)
      if (!is.null(land_other_planted)) {
        gs_other_planted <- gs_other_planted * stockingOf("other_planted", gs_other_planted)
      }
    }

    ## Yields x land = standing growing stocks (mio. m3)

    growing_stock_main <- superAggregateX(
      data = mbind(
        setNames(dimSums(land_plantations * gs_plantations,                                dim = 3), "plantations"),
        setNames(dimSums(land_aff         * im_growing_stock[, , "secdforest"],            dim = 3), "aff"),
        setNames(dimSums(land_ndc         * im_growing_stock[, , "secdforest"],            dim = 3), "ndc"),
        setNames(dimSums(land_secdforest  * gs_secdforest,                                 dim = 3), "secdforest"),
        setNames(dimSums(land_primforest  * im_growing_stock[, , "primforest"][, , "acx"], dim = 3), "primforest"),
        setNames(dimSums(land_other       * im_growing_stock[, , "other"],                 dim = 3), "other")
      ),
      aggr_type = "sum", level = level
    )
    if (!is.null(land_other_planted)) {
      stockOtherPlanted <- setNames(dimSums(land_other_planted * gs_other_planted, dim = 3), "other_planted")
      growing_stock_main <- mbind(growing_stock_main,
                                  superAggregateX(data = stockOtherPlanted, aggr_type = "sum", level = level))
    }

    ## Create GS for natural and total forests, as this is absolute amount still it can be added up
    growing_stock_natfor <- setNames(growing_stock_main[, , "secdforest"] + growing_stock_main[, , "primforest"], "natfor")

    growing_stock_forest_total <- setNames(growing_stock_natfor + growing_stock_main[, , "plantations"] +
                                             growing_stock_main[, , "aff"] + growing_stock_main[, , "ndc"], "forest")
    if (!is.null(land_other_planted)) {
      growing_stock_forest_total <- setNames(growing_stock_forest_total + growing_stock_main[, , "other_planted"],
                                             "forest")
    }
    # FRA forest holds no carbon-price afforestation: the total without it is the one to compare with FRA
    stockForestExclAff <- setNames(growing_stock_forest_total - growing_stock_main[, , "aff"], "forest_excl_aff")
    # FRA reports this sum where its split into natural and other planted forest is missing
    stockForestExclPlantations <- setNames(stockForestExclAff - growing_stock_main[, , "plantations"],
                                           "forest_excl_plantations")

    growingStock <- mbind(growing_stock_forest_total, stockForestExclAff, stockForestExclPlantations,
                          growing_stock_natfor, growing_stock_main)

    ## In case relative numbers are needed, divide by aggregated land information

    if (indicator == "relative") {
      area <- mbind(
        setNames(dimSums(land_forest_total, dim = "ac"), "forest"),
        setNames(dimSums(land_forest_total - land_aff, dim = "ac"), "forest_excl_aff"),
        setNames(dimSums(land_forest_total - land_aff - land_plantations, dim = "ac"), "forest_excl_plantations"),
        setNames(dimSums(land_natfor, dim = "ac"), "natfor"),
        setNames(dimSums(land_plantations, dim = "ac"), "plantations"),
        setNames(dimSums(land_aff, dim = "ac"), "aff"),
        setNames(dimSums(land_ndc, dim = "ac"), "ndc"),
        setNames(dimSums(land_secdforest, dim = "ac"), "secdforest"),
        setNames(dimSums(land_primforest, dim = 3), "primforest"),
        setNames(dimSums(land_other, dim = "ac"), "other")
      )
      if (!is.null(land_other_planted)) {
        area <- mbind(area, setNames(dimSums(land_other_planted, dim = "ac"), "other_planted"))
      }
      area <- superAggregateX(data = area, aggr_type = "sum", level = level)[, , getNames(growingStock)]
      stopifnot(identical(getNames(area), getNames(growingStock)))
      # stock per hectare; a pool with (numerically) no area reports 0
      growingStock <- growingStock / area
      growingStock[area < 1e-6] <- 0
    }
  } else {
    message("ERROR - aggregation level not supported")
    growingStock <- NULL
  }

  out(growingStock, file)
}
