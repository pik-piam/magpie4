test_that("reportRelativeHourlyLaborCosts works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportRelativeHourlyLaborCosts))
})


test_that("reportRotationLength works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportRotationLength))
})


test_that("reportRuralDemandShares works", {
  run_only_if_full_tests_requested()
  expectEmptyOrValidReport(expectReportSucceeds(reportRuralDemandShares,
                                                type = "tradOnly"))
})


test_that("reportSDG1 works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportSDG1))
})


test_that("reportSDG12 works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportSDG12))
})


test_that("reportSDG15 works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportSDG15))
})


test_that("reportSDG2 works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportSDG2))
})


test_that("reportSDG3 works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportSDG3))
})


test_that("reportSDG6 works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportSDG6))
})


test_that("reportSOM works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportSOM))
})


test_that("reportTau works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportTau))
})


test_that("reportTc works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportTc, level = "regglo"))
})


test_that("reportTimber works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportTimber))
})


test_that("reportTimber sources, thinning and sawlog-grade potential add up", {
  run_only_if_full_tests_requested()
  x <- expectValidReport(expectReportSucceeds(reportTimber))
  roundwood <- "Timber|Volumetric|Production|Roundwood|"
  sources <- grep(paste0(roundwood, "++|"), getNames(x), fixed = TRUE, value = TRUE)
  expect_gte(length(sources), 4)
  # the sources add up to production while the model's slack variable for timber is zero
  expect_lt(max(abs(x[, , "Timber|Volumetric|Production|+|Roundwood (Mm3/yr)"] - dimSums(x[, , sources], dim = 3))),
            1e-3)
  for (group in c("Thinning", "Sawlog-grade potential")) {
    parent <- paste0(roundwood, group, " (Mm3/yr)")
    if (parent %in% getNames(x)) {
      children <- grep(paste0(roundwood, group, "|+|"), getNames(x), fixed = TRUE, value = TRUE)
      expect_lt(max(abs(x[, , parent] - dimSums(x[, , children], dim = 3))), 1e-6)
    }
  }
})


test_that("reportTotalHoursWorked works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportTotalHoursWorked))
})


test_that("reportTrade works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportTrade, detail = FALSE))
  expectValidReport(expectReportSucceeds(reportTrade, detail = TRUE))
})


test_that("reportValueMaterialDemand works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportValueMaterialDemand))
})


test_that("reportValueTrade works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportValueTrade))
})


test_that("reportVegfruitShare works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportVegfruitShare))
})


test_that("reportWageDevelopment works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportWageDevelopment,  baseYear = 2000))
  expectValidReport(expectReportSucceeds(reportWageDevelopment,  baseYear = 2010))
  expectValidReport(expectReportSucceeds(reportWageDevelopment,  baseYear = 2020))
})


test_that("reportWaterAvailability works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportWaterAvailability))
})


test_that("reportWaterIndicators works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportWaterIndicators))
})


test_that("reportWaterUsage works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportWaterUsage, detail = FALSE))
  expectValidReport(expectReportSucceeds(reportWaterUsage, detail = TRUE))
})


test_that("reportWoodFuel works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportWoodFuel))
})


test_that("reportWorkingAgePopulation works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportWorkingAgePopulation))
})


test_that("reportYields works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportYields,
                                         detail = FALSE, physical = TRUE))
  expectValidReport(expectReportSucceeds(reportYields,
                                         detail = FALSE, physical = FALSE))
  expectValidReport(expectReportSucceeds(reportYields,
                                         detail = TRUE, physical = TRUE))
  expectValidReport(expectReportSucceeds(reportYields,
                                         detail = TRUE, physical = FALSE))
})


test_that("reportYieldsCropCalib works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportYieldsCropCalib, detail = FALSE))
  expectValidReport(expectReportSucceeds(reportYieldsCropCalib, detail = TRUE))
})


test_that("reportYieldsCropRaw works", {
  run_only_if_full_tests_requested()
  expectValidReport(expectReportSucceeds(reportYieldsCropRaw, detail = FALSE))
  expectValidReport(expectReportSucceeds(reportYieldsCropRaw, detail = TRUE))
})
