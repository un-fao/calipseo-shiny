library(testthat)
source("../../global.R")

test_that("Codelist API for species",{
  cl_from_dbi = accessRefSpeciesFromDB(pool)
  cl_from_api = accessCodelistFromAPI("cl_fish_species")
  cl_from_api = cl_from_api[,names(cl_from_dbi)]
  testthat::expect_true(waldo::compare(
    cl_from_dbi[,c("ID", "CODE", "NAME")] |> dplyr::arrange(NAME), 
    cl_from_api[,c("ID", "CODE", "NAME")]
  ) |> length() == 0)
})
test_that("Codelist API for fishing units",{
  cl_from_dbi = accessRefFishingUnitsFromDB(pool)
  cl_from_api = accessCodelistFromAPI("cl_fish_fishing_units")
  cl_from_api = cl_from_api[,names(cl_from_dbi)]
  testthat::expect_true(waldo::compare(
    cl_from_dbi[,c("ID", "CODE", "NAME")] |> dplyr::arrange(NAME), 
    cl_from_api[,c("ID", "CODE", "NAME")]
  ) |> length() == 0)
})
test_that("Codelist API for landing sites",{
  cl_from_dbi = accessLandingSitesFromDB(pool, sf = F)
  cl_from_api = accessCodelistFromAPI("cl_fish_landing_sites")
  cl_from_api = cl_from_api[,names(cl_from_dbi)]
  testthat::expect_true(waldo::compare(
    cl_from_dbi[,c("ID", "CODE", "NAME")] |> dplyr::arrange(NAME), 
    cl_from_api[,c("ID", "CODE", "NAME")]
  ) |> length() == 0)
})