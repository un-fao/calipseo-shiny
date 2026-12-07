library(testthat)
source("../../global.R")

test_that("Artfish API for country params returns same output as DBI",{
  params_from_dbi = accessCountryParamsFromDB(pool)
  params_from_api = accessCountryParamsFromAPI()
  #testthat::expect_true(waldo::compare(params_from_dbi, params_from_api) |> length() == 0) #TODO check data types
})
test_that("Artfish API to fetch a country param returns same output as DBI",{
  param_from_dbi = getCountryParamFromDB(pool, "EFFSURVTYPE")
  param_from_api = getCountryParamFromAPI("EFFSURVTYPE")
  testthat::expect_true(waldo::compare(param_from_dbi, param_from_api) |> length() == 0)
})