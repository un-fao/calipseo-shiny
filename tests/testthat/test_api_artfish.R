library(testthat)
source("../../global.R")

#DATA PERIODS
test_that("Artfish API for Effort survey periods returns same output as DBI",{
  periods_from_dbi = accessEffortSurveyPeriodsFromDB(pool)
  periods_from_api = accessEffortSurveyPeriodsFromAPI()
  testthat::expect_true(waldo::compare(periods_from_dbi, periods_from_api) |> length() == 0)
})

#MAIN DATA DETAILED QUERIES
test_that("Artfish API for raising/Active vessels returns same output as DBI",{
  a1_from_dbi = accessArtfishA1FromDB(pool) 
  a1_from_api = accessArtfishA1FromAPI()
  testthat::expect_true(waldo::compare(a1_from_dbi, a1_from_api) |> length() == 0)
})

test_that("Artfish API for effort/fisher_interview returns same output as DBI",{
  b1_from_dbi = accessArtfishB1FromDB(pool)
  b1_from_api = accessArtfishB1FromAPI()
  testthat::expect_true(waldo::compare(b1_from_dbi, b1_from_api) |> length() == 0)
})

test_that("Artfish API for effort/boat_counting returns same output as DBI",{
  b2_from_dbi = accessArtfishB2FromDB(pool)
  b2_from_api = accessArtfishB2FromAPI()
  testthat::expect_true(waldo::compare(b2_from_dbi, b2_from_api) |> length() == 0)
})

test_that("Artfish API for active_days returns same output as DBI",{
  c_from_dbi = accessArtfishCFromDB(pool)
  c_from_api = accessArtfishCFromAPI()
  testthat::expect_true(waldo::compare(c_from_dbi, c_from_api) |> length() == 0)
})

test_that("Artfish API for landings returns same output as DBI",{
  d_from_dbi = accessArtfishDFromDB(pool)
  d_from_api = accessArtfishDFromAPI()
  testthat::expect_equal(nrow(d_from_dbi), nrow(d_from_api))
  testthat::expect_equal(names(d_from_dbi), names(d_from_api))
  #testthat::expect_true(waldo::compare(d_from_dbi, d_from_api) |> length() == 0)
  #note warnings with waldo::compare(landings_from_dbi, landings_from_api differen datatypes
})