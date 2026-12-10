#' @title reportPBbiosphere
#' @description reports biosphere planetary boundary:
#'              Share of intact land relative to total land area (unitless)
#'              Share of intact land covered by areas within Global Safety Net (unitless)
#'              Share of cropland area that satisfies landscape target (unitless)
#'              Share of land area that satisfies landscape target (unitless)
#' @export
#' @param gdx GDX file
#' @param level level of aggregation (regglo: regions and global)
#' @param intactnessRule rule for intact land can be based on percentage of potential carbon
#'                       density reached or on age classes for secondary forests,
#'                       planted forest and other natural land.
#'                       The argument is split into two components:
#'                       rule: carbon or ageclass
#'                       threshold: share of carbon density reached to be classified as intact
#'                                  or threshold in years can be set via this argument
#'                       Example: "carbon:0.95" or "ageclass:70"
#'
#' @return MAgPIE object
#' @author Patrick von Jeetze, Felicitas Beier
#' @import magclass
#' @importFrom mstools toolHoldConstantBeyondEnd
#' @examples
#' \dontrun{
#' x <- reportPBbiosphere(gdx)
#' }
#'
#' @section Biosphere planetary boundary variables:
#' Name | Unit | Meta
#' ---|---|---
#' Planetary Boundary\|Biosphere\|Share of intact land relative to total land area | unitless | Fraction of intact land (primary forest, mature secondary forest, other natural land)
#' Planetary Boundary\|Biosphere\|Share of intact land covered by areas within Global Safety Net | unitless | Share of intact land in priority conservation areas
#' Planetary Boundary\|Biosphere\|Share of cropland area that satisfies landscape target | unitless | Share of land where cropland does not exceed 80% of available cropland
#' Planetary Boundary\|Biosphere\|Share of land area that satisfies landscape target | unitless | Share of land where human-managed land (cropland, pasture, urban, managed planted forest) does not exceed 80% of total land area
#' @md
#'
reportPBbiosphere <- function(gdx, level = "regglo",
                              intactnessRule = "carbon:0.95") {

  # -------------------------------------------------
  # Largely intact land relative to total land
  # -------------------------------------------------

  # land area by land cover type
  land <- read.magpie(file.path(dirname(normalizePath(gdx)), "cell.land_0.5.mz"))
  if (length(getCells(land)) == "59199") {
    mapfile <- system.file("extdata", "mapping_grid_iso.rds", package = "magpie4")
    map_grid_iso <- readRDS(mapfile)
    land <- setCells(land, map_grid_iso$grid)
  }
  land <- land[, setdiff(getYears(land), "y1985"), ]

  # extract age-class-specific areas of secondary forest, planted forest and other land:
  p35_secdforest <- collapseNames(readGDX(gdx, "p35_secdforest"))
  forestry       <- dimSums(readGDX(gdx, "ov32_land", "ov_land_fore", react = "silent",
                                    select = list(type = "level"))[, , c("aff", "ndc")],
                            dim = "type32")
  p35_land_other <- readGDX(gdx, c("p35_land_other", "p35_other"), format = "first_found")

  cmYrs <- intersect(getItems(p35_secdforest, dim = 2), getItems(land, dim = 2))

  # Depending on intactness rule, different areas are excluded as they are not yet intact
  if (strsplit(intactnessRule, split = ":")[[1]][1] == "ageclass") {

    # potential forest area
    if (file.exists(file.path(dirname(normalizePath(gdx)), "pot_forest_area_0.5.mz"))) {
      potForest <- read.magpie(file.path(dirname(normalizePath(gdx)), "pot_forest_area_0.5.mz"))
      potForest <- mstools::toolHoldConstantBeyondEnd(potForest)[, getItems(land, dim = 2), ]
      potForest[potForest != 0] <- 1
    } else {
      potForest <- new.magpie(cells_and_regions = getItems(land, dim = 1),
                              years = getItems(land, dim = 2),
                              names = NULL,
                              fill = 0)
      warning("For calculation of Biosphere Planetary Boundary file `pot_forest_area_0.5.mz` is required.
            This file exists from magpie v.4.8.2 onwards.
            For earlier versions, this warning can be ignored.
            For later versions, please ensure that the file is returned in files2export.")
    }

    # extract argument
    intactnessThreshold <- as.numeric(strsplit(intactnessRule, split = ":")[[1]][2])

    # other natural land consisting of young secondary forest and other land
    if (any(grepl("othernat", getItems(p35_land_other, dim = 3)))) {
      p35_land_other <- dimSums(p35_land_other, dim = "othertype35")
    }

    # age classes below certain threshold are classified as not yet intact
    ageclasses <- getItems(forestry, dim = "ac")
    ageclasses <- c(ageclasses[as.integer(gsub("ac", "", ageclasses[-length(ageclasses)])) >= intactnessThreshold], tail(ageclasses, 1))

    # calculate share of land classes that are intact
    shrIntactOther <- ifelse(dimSums(p35_land_other, dim = "ac") > 0,
                             dimSums(p35_land_other[, , ageclasses], dim = "ac") / dimSums(p35_land_other, dim = "ac"),
                             1)
    shrIntactSecdf <- ifelse(dimSums(p35_secdforest, dim = "ac") > 0,
                             dimSums(p35_secdforest[, , ageclasses], dim = "ac") / dimSums(p35_secdforest, dim = "ac"),
                             1)
    shrIntactForestry <- ifelse(dimSums(forestry, dim = "ac") > 0,
                                dimSums(forestry[, , ageclasses], dim = "ac") / dimSums(forestry, dim = "ac"),
                                1)

  } else if (strsplit(intactnessRule, split = ":")[[1]][1] == "carbon") {

    if (!any(grepl("othernat", getItems(p35_land_other, dim = 3)))) {
      stop("The carbon method of reportPBbiosphere can only be calculated for MAgPIE versions >4.8.0")
    }

    # extract argument
    intactnessThreshold <- as.numeric(strsplit(intactnessRule, split = ":")[[1]][2])

    # Helper: create binary intactness mask (1 = intact, 0 = not yet intact).
    # An age class is "intact" if its vegc density exceeds intactnessThreshold * acx density.
    .intactMask <- function(cd) {
      cd[cd <= intactnessThreshold * cd[, , "acx"]] <- 0
      cd[cd != 0] <- 1
      return(cd)
    }

    # Carbon density per age class (vegetation carbon only) for secdforest and other land.
    # These are calibrated (FRA-adjusted) growth curves used in module 35_natveg.
    pm_carbon_density_secdforest_ac <- readGDX(gdx, "pm_carbon_density_secdforest_ac")[, , "vegc"]
    pm_carbon_density_other_ac      <- readGDX(gdx, "pm_carbon_density_other_ac")[, , "vegc"]

    maskSecdforest <- .intactMask(pm_carbon_density_secdforest_ac)
    maskOther      <- .intactMask(pm_carbon_density_other_ac)

    # Forestry intactness (aff + ndc):
    # Aff and ndc use default (uncalibrated) growth curves, not calibrated plantation curves.
    # Depending on s32_aff_plantation, aff uses either default secdforest or default plantation
    # curves, while ndc always uses default secdforest curves.
    # p32_carbon_density_ac stores the correct per-type carbon densities assigned in
    # module 32 presolve. We loop over aff and ndc separately to account for potentially
    # different growth curves and compute an area-weighted intactness share.
    p32_carbon_density_ac <- readGDX(gdx, "p32_carbon_density_ac", react = "silent")
    if (!is.null(p32_carbon_density_ac)) {
      ov32_land <- readGDX(gdx, "ov32_land", "ov_land_fore", react = "silent",
                            select = list(type = "level"))
      intactForestryArea <- 0
      totalForestryArea  <- 0
      for (ft in c("aff", "ndc")) {
        ftArea <- collapseNames(ov32_land[, , ft])
        ftMask <- .intactMask(collapseNames(p32_carbon_density_ac[, , ft][, , "vegc"]))
        intactForestryArea <- intactForestryArea +
          dimSums(ftArea * ftMask[, cmYrs, ], dim = "ac")
        totalForestryArea  <- totalForestryArea + dimSums(ftArea, dim = "ac")
      }
      shrIntactForestry <- ifelse(totalForestryArea > 0,
                                   intactForestryArea / totalForestryArea, 1)
    } else {
      # Backward compatibility: old GDX files without p32_carbon_density_ac.
      # Fall back to pm_carbon_density_plantation_ac applied uniformly to all forestry land.
      pm_carbon_density_plantation_ac <- readGDX(gdx, "pm_carbon_density_plantation_ac")[, , "vegc"]
      maskPlantation <- .intactMask(pm_carbon_density_plantation_ac)
      shrIntactForestry <- ifelse(dimSums(forestry, dim = "ac") > 0,
                                   dimSums(forestry * maskPlantation[, cmYrs, ], dim = "ac") /
                                     dimSums(forestry, dim = "ac"),
                                  1)
    }

    # other natural land without young secondary forest
    p35_land_other <- readGDX(gdx, "p35_land_other")
    ratioRealOther <- ifelse(dimSums(p35_land_other[, , "othernat"], dim = c("ac", "othertype35")) > 0,
                                 dimSums(p35_land_other[, , "othernat"], dim = "ac") / dimSums(p35_land_other[, , "othernat"], dim = c("ac", "othertype35")),
                             1)
    # disaggregate from cluster to 0.5 degree
    ratioRealOther <- gdxAggregate(gdx = gdx, x = ratioRealOther, weight = NULL,
                                   to = "grid", absolute = FALSE)
    p35_land_other <- dimSums(p35_land_other[, , "othernat"], dim = "othertype35")

    # calculate share of land classes that are intact
    shrIntactOther <- ifelse(dimSums(p35_land_other, dim = "ac") > 0,
                              dimSums(p35_land_other * maskOther[, cmYrs, ], dim = "ac") / dimSums(p35_land_other, dim = "ac"),
                             1)
    shrIntactSecdf <- ifelse(dimSums(p35_secdforest, dim = "ac") > 0,
                              dimSums(p35_secdforest * maskSecdforest[, cmYrs, ], dim = "ac") / dimSums(p35_secdforest, dim = "ac"),
                             1)
  } else {
    stop("Please set intactnessRule argument in reportPBbiosphere.")
  }

  # disaggregate from cluster to 0.5 degree
  shrIntactOther <- gdxAggregate(gdx = gdx, x = shrIntactOther, weight = NULL,
                                 to = "grid", absolute = FALSE)
  shrIntactSecdf <- gdxAggregate(gdx = gdx, x = shrIntactSecdf, weight = NULL,
                                 to = "grid", absolute = FALSE)
  shrIntactForestry <- gdxAggregate(gdx = gdx, x = shrIntactForestry, weight = NULL,
                                    to = "grid", absolute = FALSE)

  # Largely intact land contains all of primary forest, parts of secondary forest,
  # parts of other natural land (and parts of planted forests (added below))
  if (strsplit(intactnessRule, split = ":")[[1]][1] == "ageclass") {
    intactLand <- collapseNames(land[, cmYrs, "primforest"] +
                                 land[, cmYrs, "secdforest"] * shrIntactSecdf[, cmYrs, ] +
                                 land[, cmYrs, "other"] * (1 - potForest[, cmYrs, ]) * shrIntactOther[, cmYrs, ])
  } else if (strsplit(intactnessRule, split = ":")[[1]][1] == "carbon") {
    intactLand <- collapseNames(land[, cmYrs, "primforest"] +
                                 land[, cmYrs, "secdforest"] * shrIntactSecdf[, cmYrs, ] +
                                 land[, cmYrs, "other"] * shrIntactOther[, cmYrs, ] * ratioRealOther[, cmYrs, ])
  }

  # total land area
  totLand <- setYears(dimSums(land[, "y1995", ], dim = 3), NULL)

  landSplit <- read.magpie(file.path(dirname(normalizePath(gdx)), "cell.land_split_0.5.mz"))
  if (length(getCells(landSplit)) == "59199") {
    mapfile <- system.file("extdata", "mapping_grid_iso.rds", package = "magpie4")
    map_grid_iso <- readRDS(mapfile)
    landSplit <- setCells(landSplit, map_grid_iso$grid)
  }
  landSplit <- landSplit[, setdiff(getYears(landSplit), "y1985"), ]

  plantation <- readGDX(gdx, "s32_aff_plantation")

  # If forestry realization is activated, parts of planted forest (NPiNDC and
  # CO2-price driven afforested area) are counted towards largely intact land.
  # Other planted forest is harvested and replanted (like timber plantations) and is
  # therefore not counted towards intact land.
  if (plantation) {
    naturalPlantedForest <- collapseNames(landSplit[, cmYrs, "PlantedForest_NPiNDC"])
  } else {
    naturalPlantedForest <- dimSums(
      landSplit[, cmYrs, c("PlantedForest_NPiNDC", "PlantedForest_Afforestation")],
      dim = 3
    )
  }
  intactPlantedForest <- naturalPlantedForest * shrIntactForestry[, cmYrs, ]

  intactLand <- collapseNames(intactLand + intactPlantedForest)

  x1 <- intactLand / totLand
  x1[is.na(x1)] <- 0

  if (!is.null(x1)) {
    if (level == "grid") {
      getNames(x1) <- "Planetary Boundary|Biosphere|Share of intact land relative to total land area (unitless)"
    } else {
      x1 <- gdxAggregate(gdx, x1, to = level, weight = totLand, absolute = FALSE)
      getNames(x1) <- "Planetary Boundary|Biosphere|Share of intact land relative to total land area (unitless)"
    }
    message("Finished calculating share of intact land relative to total land area")
  }
  # -------------------------------------------------
  # Intact land covered by the Global Safety Net
  # -------------------------------------------------

  consvPrio <- c(
    file.path(dirname(normalizePath(gdx)), "consv_prio_areas_0.5.mz"),
    "input/consv_prio_areas_0.5.mz",
    "modules/22_land_conservation/input/consv_prio_areas_0.5.mz",
    "../input/consv_prio_areas_0.5.mz",
    "../modules/22_land_conservation/input/consv_prio_areas_0.5.mz",
    "../../input/consv_prio_areas_0.5.mz",
    "../../modules/22_land_conservation/input/consv_prio_areas_0.5.mz"
  )
  consvPrio <- suppressWarnings(consvPrio[min(which(file.exists(consvPrio)))])
  if (!is.na(consvPrio)) {
    # Global saftey net areas
    areaGSN <- dimSums(read.magpie(consvPrio)[, , "GSN_HalfEarth"], dim = 3)

    x2 <- intactLand / areaGSN
    # share cannot be higher than 1
    x2[x2 > 1] <- 1
    x2[areaGSN == 0] <- 0

    if (!is.null(x2)) {
      if (level == "grid") {
        getNames(x2) <- "Planetary Boundary|Biosphere|Share of intact land covered by areas within Global Safety Net (unitless)"
      } else {
        x2 <- gdxAggregate(gdx, x2, to = level, weight = areaGSN, absolute = FALSE)
        getNames(x2) <- "Planetary Boundary|Biosphere|Share of intact land covered by areas within Global Safety Net (unitless)"
      }
      message("Finished calculating share of intact land covered by areas within Global Safety Net")
    }
  } else {
    cat("No reporting of share of intact land covered by areas within Global Safety Net possible")
  }


  # -------------------------------------------------
  # Cropland landscape target
  # -------------------------------------------------

  avlCropland <- read.magpie(file.path(dirname(normalizePath(gdx)), "avl_cropland_0.5.mz")) # available cropland (at high resolution)
  cfg <- gms::loadConfig(file.path(dirname(normalizePath(gdx)), "config.yml"))
  marginalLand <- cfg$gms$c29_marginal_land # marginal land scenario
  avlCropland <- avlCropland[, , marginalLand]

  # The landscape boundary is defined by the available cropland.
  # Actual cropland cannot be larger than 80 % of the potential
  # cropland so that 20 % remains under (semi-)natural vegetation.
  landscapeBoundary <- avlCropland * (1 - 0.2)

  boundaryCheck <- collapseNames(land[, , "crop"]) / landscapeBoundary
  boundaryCheck <- round(boundaryCheck, 6)
  boundaryCheck[boundaryCheck < 1] <- 1
  boundaryCheck[boundaryCheck > 1] <- 0
  boundaryCheck[is.na(boundaryCheck)] <- 1

  x3 <- boundaryCheck
  x3[is.na(x3)] <- 0

  if (!is.null(x3)) {
    if (level == "grid") {
      getItems(x3, dim = 3) <- "Planetary Boundary|Biosphere|Share of cropland area that satisfies landscape target (unitless)"
    } else {
      x3 <- gdxAggregate(gdx, x3, to = level, weight = totLand, absolute = FALSE)
      getItems(x3, dim = 3) <- "Planetary Boundary|Biosphere|Share of cropland area that satisfies landscape target (unitless)"
    }
    message("Finished calculating share of cropland area that satisfies landscape target (unitless)")
  }

  # -------------------------------------------------
  # Land landscape target (functional integrity)
  # -------------------------------------------------

  # Human-managed land: cropland, pasture, urban land and managed planted forest.
  # Planted forest that counts towards intact land (NPiNDC and, depending on
  # s32_aff_plantation, CO2-price driven afforestation) is treated as
  # functional integrity area like primary forest, secondary forest and other land.
  managedForestry <- collapseNames(land[, cmYrs, "forestry"]) - naturalPlantedForest
  managedForestry[managedForestry < 0] <- 0
  managedLand <- dimSums(land[, cmYrs, c("crop", "past", "urban")], dim = 3) + managedForestry

  # Share of human-managed land must not exceed 80 % of the total land area
  # so that at least 20 % remains as functional integrity area.
  shrManaged <- round(managedLand / totLand, 6)
  x4 <- shrManaged
  x4[] <- 0
  x4[!is.na(shrManaged) & shrManaged <= 0.8] <- 1

  if (!is.null(x4)) {
    if (level == "grid") {
      getItems(x4, dim = 3) <- "Planetary Boundary|Biosphere|Share of land area that satisfies landscape target (unitless)"
    } else {
      x4 <- gdxAggregate(gdx, x4, to = level, weight = totLand, absolute = FALSE)
      getItems(x4, dim = 3) <- "Planetary Boundary|Biosphere|Share of land area that satisfies landscape target (unitless)"
    }
    message("Finished calculating share of land area that satisfies landscape target (unitless)")
  }

  out <- mbind(x1[, cmYrs, ], x2[, cmYrs, ], x3[, cmYrs, ], x4[, cmYrs, ])
  return(out)
}
