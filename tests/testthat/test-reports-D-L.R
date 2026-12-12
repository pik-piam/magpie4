test_that("reportDemand works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportDemand,
                                         detail = FALSE, level = "regglo"))
  expectValidReport(expectReportSucceeds(reportDemand,
                                         detail = TRUE, level = "regglo"))
})


test_that("reportDemandBioenergy works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportDemandBioenergy, detail = FALSE))
  expectValidReport(expectReportSucceeds(reportDemandBioenergy, detail = TRUE))
})


test_that("reportEmissions works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportEmissions))
})


test_that("reportEmissions legacy clearing is additive", {
  run_only_if_full_tests_requested()
  # legacyEmis = TRUE folds a legacy-clearing correction into Land-use Change.
  # expectReportSucceeds wraps in expect_no_warning, so a broken additivity check fails here too.
  x <- expectValidReport(expectReportSucceeds(reportEmissions, legacyEmis = TRUE))

  net <- "Emissions|CO2|Land|Land-use Change|+|Legacy clearing (Mt CO2/yr)"
  sto <- "Emissions|CO2|Land|Land-use Change|Legacy clearing|+|Storage (Mt CO2/yr)"
  rel <- "Emissions|CO2|Land|Land-use Change|Legacy clearing|+|Release (Mt CO2/yr)"
  expect_true(net %in% getNames(x))
  # net = storage + release, by construction
  expect_lt(max(abs(x[, , net] - (x[, , sto] + x[, , rel])), na.rm = TRUE), 1e-6)

  # Land-use Change closes over its + children including the new legacy clearing child
  children <- paste0("Emissions|CO2|Land|Land-use Change|+|",
                     c("Deforestation", "Forest degradation", "Other land conversion", "Regrowth",
                       "Peatland", "Soil", "Residual", "Timber", "Wood Harvest",
                       "Legacy clearing"), " (Mt CO2/yr)")
  luc <- x[, , "Emissions|CO2|Land|+|Land-use Change (Mt CO2/yr)"]
  expect_lt(max(abs(luc - dimSums(x[, , children], dim = 3)), na.rm = TRUE), 1e-3)
})


test_that("reportEmissions legacy yearly integrates to the cumulative series", {
  run_only_if_full_tests_requested()
  # The cumulative legacy series is the timestep-weighted integral of the yearly one (both at the model
  # timesteps), so integrating the yearly Legacy clearing lines reproduces the reported cumulative variables.
  gdx <- fullDataGdxPath("magpie-default")
  skip_if_not(file.exists(gdx), "gdx file not available")
  x   <- reportEmissions(gdx, legacyEmis = TRUE)
  reg <- if ("GLO" %in% getItems(x, dim = 1)) "GLO" else getItems(x, dim = 1)[1]
  w   <- as.numeric(m_yeardiff(gdx)[, getYears(x), ])   # model timestep widths (the weights the report itself uses)
  for (child in c("+|Legacy clearing", "Legacy clearing|+|Storage", "Legacy clearing|+|Release")) {
    y  <- as.numeric(x[reg, , paste0("Emissions|CO2|Land|Land-use Change|", child, " (Mt CO2/yr)")])
    cc <- as.numeric(x[reg, , paste0("Emissions|CO2|Land|Cumulative|Land-use Change|", child, " (Gt CO2)")])
    y[1] <- 0
    expect_lt(max(abs(cumsum(y * w) / 1000 - cc)), 1e-6)
  }
})


test_that("reportEmissions splits secondary forest and other land regrowth by origin", {
  run_only_if_full_tests_requested()
  gdx <- fullDataGdxPath("magpie-default")
  skip_if_not(file.exists(gdx), "gdx file not available")
  x <- reportEmissions(gdx)
  prefix <- "Emissions|CO2|Land|Land-use Change|Regrowth|"
  children <- list("Secondary Forest" = c("Abandoned Land", "Other"),
                   "Other Land" = c("Young Secondary Forest", "Other Natural Land"))
  for (parent in names(children)) {
    childVars <- paste0(prefix, parent, "|+|", children[[parent]], " (Mt CO2/yr)")
    expect_true(all(childVars %in% getNames(x)))
    expect_lt(max(abs(x[, , paste0(prefix, "+|", parent, " (Mt CO2/yr)")] - dimSums(x[, , childVars], dim = 3)),
                  na.rm = TRUE), 1e-6)
  }
  # regrowth on abandoned land: the carbon moved at maturation cancels in the sum, which is never a net source
  abandoned <- x[, , paste0(prefix, "Secondary Forest|+|Abandoned Land (Mt CO2/yr)")] +
    x[, , paste0(prefix, "Other Land|+|Young Secondary Forest (Mt CO2/yr)")]
  expect_lt(max(abandoned, na.rm = TRUE), 1e-6)
})


test_that("reportEmissions wood product pools add up to storage and release in HWP", {
  run_only_if_full_tests_requested()
  gdx <- fullDataGdxPath("magpie-default")
  skip_if_not(file.exists(gdx), "gdx file not available")
  pools <- c("Sawlogs and Veneer Logs", "Pulpwood", "Other Industrial Roundwood", "Buildings")
  for (storageWood in c(TRUE, FALSE)) {
    x <- reportEmissions(gdx, storageWood = storageWood)
    for (flow in c("Storage in HWP", "Release from HWP")) {
      for (prefix in c("Emissions|CO2|Land|Land-use Change|Timber|",
                       "Emissions|CO2|Land|Cumulative|Land-use Change|Timber|")) {
        unit <- if (grepl("Cumulative", prefix, fixed = TRUE)) " (Gt CO2)" else " (Mt CO2/yr)"
        parent <- x[, , paste0(prefix, "+|", flow, unit)]
        children <- x[, , paste0(prefix, flow, "|+|", pools, unit)]
        expect_lt(max(abs(parent - dimSums(children, dim = 3)), na.rm = TRUE), 1e-6)
        if (!storageWood) {
          expect_lt(max(abs(children), na.rm = TRUE), 1e-9)
        }
      }
    }
  }
  # the yearly pools integrate to the cumulative ones
  x <- reportEmissions(gdx)
  region <- if ("GLO" %in% getItems(x, dim = 1)) "GLO" else getItems(x, dim = 1)[1]
  timestep <- as.numeric(m_yeardiff(gdx)[, getYears(x), ])
  for (child in paste0(rep(c("Storage in HWP", "Release from HWP"), each = 4), "|+|", pools)) {
    yearly <- as.numeric(x[region, , paste0("Emissions|CO2|Land|Land-use Change|Timber|", child, " (Mt CO2/yr)")])
    cumulative <- as.numeric(x[region, , paste0("Emissions|CO2|Land|Cumulative|Land-use Change|Timber|", child,
                                                " (Gt CO2)")])
    yearly[1] <- 0
    expect_lt(max(abs(cumsum(yearly * timestep) / 1000 - cumulative)), 1e-6)
  }
})


test_that("reportEmissions children add up to the common-definitions identity", {
  run_only_if_full_tests_requested()
  # Emissions|CO2|AFOLU = Gross Emissions|CO2|AFOLU - Carbon Removal + Net Carbon Cycling|AFOLU, see
  # https://github.com/IAMconsortium/common-definitions/blob/e7111de/definitions/variable/emissions/emissions.yaml#L57
  # children grouped as in piamInterfaces mapping_ScenarioMIP.csv (MAgPIE sign: removals negative)
  for (legacy in c(TRUE, FALSE)) {
    x <- expectValidReport(expectReportSucceeds(reportEmissions, legacyEmis = legacy))
    .sum <- function(vars) {
      dimSums(x[, , paste0("Emissions|CO2|Land|Land-use Change|", vars, " (Mt CO2/yr)")], dim = 3)
    }
    grossEmissions <- .sum(c("+|Deforestation", "Forest degradation|+|Primary forests", "+|Other land conversion",
                             "Peatland|+|Positive", "Soil|Land Conversion|+|Emissions",
                             "Soil|Soil Carbon Management|+|Emissions", "+|Legacy clearing"))
    carbonRemoval <- .sum(c("Regrowth|+|CO2-price AR", "Regrowth|+|NPI_NDC AR", "Regrowth|+|Cropland Tree Cover",
                            "Soil|Soil Carbon Management|+|Withdrawals", "Peatland|+|Negative",
                            "Timber|Storage in HWP|+|Buildings", "Timber|Storage in HWP|+|Sawlogs and Veneer Logs",
                            "Regrowth|Secondary Forest|+|Abandoned Land",
                            "Regrowth|Other Land|+|Young Secondary Forest"))
    netCarbonCycling <- .sum(c("+|Wood Harvest", "Timber|+|Release from HWP", "Timber|Storage in HWP|+|Pulpwood",
                               "Timber|Storage in HWP|+|Other Industrial Roundwood",
                               "Regrowth|Secondary Forest|+|Other",
                               "Regrowth|+|Timber Plantations", "Regrowth|+|Other Planted Forest",
                               "Forest degradation|+|Secondary forests", "Regrowth|Other Land|+|Other Natural Land",
                               "Soil|+|Cropland management", "Soil|Land Conversion|+|Withdrawals", "+|Residual"))
    net <- x[, , "Emissions|CO2|Land|+|Land-use Change (Mt CO2/yr)"]
    expect_lt(max(abs(grossEmissions + carbonRemoval + netCarbonCycling - net), na.rm = TRUE), 1e-6)
    expect_gte(min(grossEmissions, na.rm = TRUE), -1e-6)
    expect_lte(max(carbonRemoval, na.rm = TRUE), 1e-6)
  }
})


test_that("reportEmissions sign splits add up over regions and integrate to their cumulative values", {
  run_only_if_full_tests_requested()
  # Sign splits are taken per region on the fluxes (Mt CO2/yr): World is the sum of the regions, and each
  # cumulative half integrates the split flux over time
  gdx <- fullDataGdxPath("magpie-default")
  skip_if_not(file.exists(gdx), "gdx file not available")
  x <- reportEmissions(gdx)
  timestep <- as.numeric(m_yeardiff(gdx)[, getYears(x), ])
  for (child in c("Soil|++|Emissions", "Soil|++|Withdrawals",
                  "Soil|Land Conversion|+|Emissions", "Soil|Land Conversion|+|Withdrawals",
                  "Soil|Cropland management|+|Emissions", "Soil|Cropland management|+|Withdrawals",
                  "Soil|Soil Carbon Management|+|Emissions", "Soil|Soil Carbon Management|+|Withdrawals",
                  "Residual|+|Positive", "Residual|+|Negative", "Peatland|+|Positive", "Peatland|+|Negative")) {
    # cropland management is "+" for the flux and "++" for the cumulative value
    childCumulative <- sub("Cropland management|+|", "Cropland management|++|", child, fixed = TRUE)
    flux <- as.array(x[, , paste0("Emissions|CO2|Land|Land-use Change|", child, " (Mt CO2/yr)")])[, , 1]
    cumulative <- as.array(x[, , paste0("Emissions|CO2|Land|Cumulative|Land-use Change|", childCumulative,
                                        " (Gt CO2)")])[, , 1]
    flux[, 1] <- 0
    regions <- setdiff(rownames(flux), "GLO")
    expect_lt(max(abs(flux["GLO", ] - colSums(flux[regions, ]))), 1e-6, label = child)
    expect_lt(max(abs(t(apply(sweep(flux, 2, timestep, "*"), 1, cumsum)) / 1000 - cumulative)), 1e-6,
              label = child)
  }
})


test_that("reportEmissions legacyEmis=FALSE emits a zero legacy reframe", {
  run_only_if_full_tests_requested()
  # Backward-compat: with legacyEmis=FALSE the reframe is off (raw instantaneous accounting). The legacy
  # net/Storage/Release lines are still emitted - exactly zero - so downstream mappings never break on a
  # missing variable, and the Land-use Change total is unchanged (the zero legacy child does not move it).
  x <- expectValidReport(expectReportSucceeds(reportEmissions, legacyEmis = FALSE))

  # (a) legacy-clearing net/Storage/Release lines are present but exactly zero (yearly and cumulative);
  # the "Excl Legacy clearing" memo stays gated off, so exclude it from this check.
  legacyVars <- grep("Legacy clearing", getNames(x), fixed = TRUE, value = TRUE)
  legacyVars <- legacyVars[!grepl("Excl Legacy clearing", legacyVars, fixed = TRUE)]
  expect_gt(length(legacyVars), 0)
  expect_lt(max(abs(x[, , legacyVars]), na.rm = TRUE), 1e-9)

  # (b) Land-use Change closes over its original (pre-legacy) children
  children <- paste0("Emissions|CO2|Land|Land-use Change|+|",
                     c("Deforestation", "Forest degradation", "Other land conversion", "Regrowth",
                       "Peatland", "Soil", "Residual", "Timber", "Wood Harvest"), " (Mt CO2/yr)")
  luc <- x[, , "Emissions|CO2|Land|+|Land-use Change (Mt CO2/yr)"]
  expect_lt(max(abs(luc - dimSums(x[, , children], dim = 3)), na.rm = TRUE), 1e-3)
})


test_that("legacyEmissions net flux reconciles with the pool stock", {
  run_only_if_full_tests_requested()
  # emission/stock consistency (Jan's review): the legacy net correction equals minus the change in the
  # slash-pool carbon stock, so the pool reported by reportCarbonstock reconciles the reframed emissions.
  gdx <- fullDataGdxPath("magpie-default")
  skip_if_not(file.exists(gdx), "gdx file not available")
  le  <- legacyEmissions(gdx, level = "glo", unit = "element")
  expect_true(all(c("legacy_net", "legacy_storage", "legacy_release", "legacy_stock") %in% getNames(le)))

  net   <- le[, , "legacy_net"]
  stock <- le[, , "legacy_stock"]
  # Restrict to the reported window: pre-firstYear priming years have net zeroed on purpose while the pool
  # keeps its primed build-up (the documented non-mass-conserving legacy credit), so the identity only holds
  # from the first reported clearing year onward.
  allYr     <- getYears(net, as.integer = TRUE)
  firstYear <- min(allYr[as.vector(dimSums(abs(net), dim = c(1, 3))) > 0])
  yr <- allYr[allYr >= firstYear]
  n  <- length(yr)
  # net[t] == stock[t] - stock[t+1] (forward change) at the returned annual temporal resolution, across the Koeppen sum
  lhs <- net[, yr[-n], ]
  rhs <- stock[, yr[-n], ] - setYears(stock[, yr[-1], ], yr[-n])
  expect_lt(max(abs(lhs - rhs)), 1e-6 * (max(abs(stock)) + 1))
  # net = storage + release, by construction
  expect_lt(max(abs(net - (le[, , "legacy_storage"] + le[, , "legacy_release"]))), 1e-6)
})


test_that("reportEmissionsBeforeTechnicalMitigation works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportEmissionsBeforeTechnicalMitigation))
})


test_that("reportExpenditureFoodIndex works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportExpenditureFoodIndex))
})


test_that("reportExtraResidueEmissions works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportExtraResidueEmissions,
                                         level = "regglo"))
})


test_that("reportFactorCostShares works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportFactorCostShares,
                                         type = "requirements"))
  expectValidReport(expectReportSucceeds(reportFactorCostShares,
                                         type = "optimization"))
  expectValidReport(expectReportSucceeds(reportFactorCostShares,
                                         type = "accounting"))
})


test_that("reportFeed works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportFeed, detail = FALSE))
  expectValidReport(expectReportSucceeds(reportFeed, detail = TRUE))
})


test_that("reportFeedConversion works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportFeedConversion))
})


test_that("reportFireEmissions works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportFireEmissions, level = "regglo"))
})


test_that("reportFit works", {
  run_only_if_full_tests_requested()
  for (type in c("R2", "MAE", "MPE", "MAPE")) {
    for (level in c("grid", "cell")) {
      expectValidReport(expectReportSucceeds(reportFit, type = !!type, level = !!level))
    }
  }
})


test_that("reportFoodExpenditure works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportFoodExpenditure))
})


test_that("reportEmissions permanent land conversion and the rest add up to the net without peat", {
  run_only_if_full_tests_requested()
  x <- expectValidReport(expectReportSucceeds(reportEmissions))
  .sum <- function(vars) {
    dimSums(x[, , paste0("Emissions|CO2|Land|Land-use Change|", vars, " (Mt CO2/yr)")], dim = 3)
  }
  permanent <- .sum("Permanent land conversion")
  expect_lt(max(abs(permanent + .sum("Harvest, regrowth and shifting cultivation") - .sum("Excl Peatland")),
                na.rm = TRUE), 1e-6)
  expect_lt(max(abs(permanent - .sum(c("+|Deforestation", "+|Other land conversion", "Soil|+|Land Conversion",
                                       "+|Legacy clearing"))), na.rm = TRUE), 1e-6)
})


test_that("reportForestYield works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportForestYield))
})


test_that("reportGrowingStock works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportGrowingStock, indicator = "relative"))
  expectValidReport(expectReportSucceeds(reportGrowingStock, indicator = "absolute"))
})


test_that("reportGrowingStock forest totals add up", {
  run_only_if_full_tests_requested()
  x <- expectValidReport(expectReportSucceeds(reportGrowingStock, indicator = "absolute"))
  prefix <- "Resources|Growing Stock|absolute|"
  .stock <- function(vars) {
    dimSums(x[, , paste0(prefix, vars, " (Mm3)")], dim = 3)
  }
  pools <- intersect(paste0(prefix, "+|", c("Secondary Forest", "Primary Forest", "Plantations", "CO2-price AR",
                                            "NPI_NDC AR", "Other Planted Forest"), " (Mm3)"), getNames(x))
  expect_lt(max(abs(.stock("+|Forest") - dimSums(x[, , pools], dim = 3))), 1e-6)
  expect_lt(max(abs(.stock("+|Natural Forest") - .stock(c("+|Secondary Forest", "+|Primary Forest")))), 1e-6)
  expect_lt(max(abs(.stock("Forest excl CO2-price AR") - (.stock("+|Forest") - .stock("+|CO2-price AR")))), 1e-6)
  expect_lt(max(abs(.stock("Forest excl Plantations") -
                      (.stock("Forest excl CO2-price AR") - .stock("+|Plantations")))), 1e-6)
})


test_that("reportharvested_area_timber works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportharvested_area_timber))
})


test_that("reportharvested_area_timber thinned area equals its pools", {
  run_only_if_full_tests_requested()
  x <- expectValidReport(expectReportSucceeds(reportharvested_area_timber))
  parent <- "Resources|Timber operations|Thinned area (Mha)"
  skip_if_not(parent %in% getNames(x), "gdx file without thinning")
  children <- grep("Resources|Timber operations|Thinned area|+|", getNames(x), fixed = TRUE, value = TRUE)
  expect_lt(max(abs(x[, , parent] - dimSums(x[, , children], dim = 3))), 1e-6)
})


test_that("reportHourlyLaborCosts works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportHourlyLaborCosts))
})


test_that("reportIncome works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportIncome, type = "ppp"))
  expectValidReport(expectReportSucceeds(reportIncome, type = "mer"))

})

test_that("reportIntakeDetailed works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportIntakeDetailed, detail = FALSE))
  expectValidReport(expectReportSucceeds(reportIntakeDetailed, detail = TRUE))
})


test_that("reportKcal works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportKcal, detail = FALSE))
  expectValidReport(expectReportSucceeds(reportKcal, detail = TRUE))
})


test_that("reportLaborCostsEmpl works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportLaborCostsEmpl))
})


test_that("reportLaborProductivity works", {
  run_only_if_full_tests_requested()
  expectEmptyOrValidReport(expectReportSucceeds(reportLaborProductivity))
})


test_that("reportLandConservation works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportLandConservation))
})


test_that("reportLandUse works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportLandUse, level = "regglo"))
})


test_that("reportLandUseChange works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportLandUseChange))
})


test_that("reportLivestockDemStructure works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportLivestockDemStructure))
})


test_that("reportLivestockShare works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportLivestockShare))
})
