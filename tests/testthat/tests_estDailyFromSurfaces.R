context("testing estDailyFromSurfaces")

test_that("estDailyFromSurfaces returns expected values", {
  testthat::skip_on_ci()
  testthat::skip_on_cran()

  # Uses original and "stale" versions of Choptank data created in `tests/helper-originaldata.R`

  # everything but daily has been modeled/altered in modelEstimation
  eList_Ch_estsurf <- mergeReport(
    info_stale_Ch,
    daily_orig_Ch,
    sample_stale_Ch,
    surfaces_stale_Ch
  )
  daily_est <- estDailyFromSurfaces(eList_Ch_estsurf)

  # estDailyFromSurfaces adds six columns to Daily
  new_daily_cols <- setdiff(names(daily_est), names(daily_orig_Ch))
  expect_equal(
    sort(new_daily_cols),
    sort(c("yHat", "SE", "ConcDay", "FluxDay", "FNConc", "FNFlux"))
  )

  # test that no original columns were lost in estDailyFromSurfaces
  expect_true(all(names(daily_orig_Ch) %in% names(daily_est)))

  # verify that values of new columns are what they should be
  expect_equal(mean(daily_est$yHat), 0.1203179856)
  expect_equal(mean(daily_est$SE), 0.2689238161)
  expect_equal(mean(daily_est$ConcDay), 1.1977873668)
  expect_equal(mean(daily_est$FluxDay), 366.0845349588)
  expect_equal(mean(daily_est$FNConc), 1.2004191122)
  expect_equal(mean(daily_est$FNFlux), 362.7069812715)
})

test_that("estDailyFromSurfaces matches ConcDay and FluxDay for one non-leap year", {
  eList <- Choptank_eList
  daily_1yr <- eList$Daily[format(eList$Daily$Date, "%Y") == "1985", ]

  daily_est <- estDailyFromSurfaces(eList, localDaily = daily_1yr)

  expect_equal(daily_est$FNConc, daily_est$ConcDay)
  expect_equal(daily_est$FNFlux, daily_est$FluxDay)
})

test_that("estDailyFromSurfaces matches ConcDay and FluxDay for a sub-year without Feb", {
  eList <- Choptank_eList
  daily_sub <- eList$Daily[
    eList$Daily$Date >= as.Date("1985-03-01") &
      eList$Daily$Date <= as.Date("1985-05-31"),
  ]

  daily_est <- estDailyFromSurfaces(eList, localDaily = daily_sub)

  expect_equal(daily_est$FNConc, daily_est$ConcDay)
  expect_equal(daily_est$FNFlux, daily_est$FluxDay)
})

test_that("getConcFluxFromSurface aligns named day bins when Day 60 is absent", {
  eList <- Choptank_eList
  daily_1yr <- eList$Daily[format(eList$Daily$Date, "%Y") == "1985", ]
  raw_bins <- split(daily_1yr$LogQ, daily_1yr$Day)

  cf <- getConcFluxFromSurface(eList, raw_bins, localDaily = daily_1yr)
  fn_conc <- as.numeric(tapply(cf$allConcReplicated, cf$allDatesReplicated, mean))
  fn_flux <- as.numeric(tapply(cf$allFluxReplicated, cf$allDatesReplicated, mean))

  expect_equal(fn_conc, daily_1yr$ConcDay)
  expect_equal(fn_flux, daily_1yr$FluxDay)
})
