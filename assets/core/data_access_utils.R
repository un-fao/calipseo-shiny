#SQL UTILS
#-----------------------------------------------------------------------------------------------------
#readSQL
readSQL <- function(sqlfile, 
                          key = NULL, value = NULL,
                          add_filter_on_year = NULL, datetime_field = NULL,language = NULL
){
  sql <- paste(suppressWarnings(readLines(sqlfile)), collapse="")
  sql <- gsub("\\s+"," ",sql)
  
  
  if(!is.null(key) && !is.null(value)){
    sql <- sprintf("%s %s %s = %s", sql, ifelse(regexpr("WHERE", sql)>0, "AND", "WHERE"), key, value)
  }
  
  
  if(!is.null(add_filter_on_year)){
    if(is.null(datetime_field)){
      stop("Specify a datetime field in your sql statement to filter on year")
    }
    sql <- sprintf("%s %s year(%s) = %s", 
                   sql, ifelse(regexpr("WHERE", sql)>0, "AND", "WHERE"), datetime_field, add_filter_on_year)
  }
  
  
  if(is.null(language)){
    return(sql)
    
  }else{
    
    sql <- gsub("I18n_DEFAULT", sprintf("I18N_%s", toupper(language)), sql)
    return(sql)
  }
  
  return(sql)
}

#getFromSQL
getFromSQL <- function(con, sql, name){
  start <- Sys.time()
  sql_data <- suppressWarnings(dbGetQuery(con, sql))
  end <- Sys.time()
  time = end-start
  DEBUG("\u23F3 Calipseo DBI Query '%s' processing time: %s %s", name, as(time, "numeric"), attr(time, "units"))
  return(sql_data)
}

#SF utils
#-----------------------------------------------------------------------------------------------------
#move to FDI
spatializeTable<- function(data, lon_field = "LONGITUDE", lat_field = "LATITUDE", crs = 4326){
  sfdata <- data[!is.na(data[,lon_field]) & !is.na(data[,lat_field]),]
  sfdata <- data[data[,lon_field] != "" & data[,lat_field] != "",]
  sfdata <- sf::st_as_sf(data, coords = c(lon_field, lat_field), crs = crs)
  return(sfdata)
}


#Country profile
#-----------------------------------------------------------------------------------------------------
loadCountryProfile <- function(appConfig, con){
  if(is.null(appConfig$country_profile$iso3)){
    stop("Missing country ISO3 code in configuration file!")
  }
  country_data <- DBI::dbGetQuery(con, sprintf("select * from cl_ref_countries where ISO_3_CODE = '%s'", appConfig$country_profile$iso3))
  appConfig$country_profile$data <- country_data[1L,]
  return(appConfig)
}


#Local data accessors
#-----------------------------------------------------------------------------------------------------

#loadLocalDataset
loadLocalDataset <- function(filename){
  filesplits <- unlist(strsplit(filename, "/"))
  objectname <- unlist(strsplit(filesplits[length(filesplits)], "\\."))[1]
  data <- switch(mime::guess_type(filename),
                 "application/json" = jsonlite::read_json(filename),
                 "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet" = as.data.frame(readxl::read_xlsx(filename))
  )
  assign(objectname, data, envir = CALIPSEO_SHINY_ENV)
}

#loadLocalCountryDatasets
loadLocalCountryDatasets <- function(config){
  country_dir <- sprintf("../calipseo-data/country/%s", config$country_profile$iso3)
  if(dir.exists(country_dir)){
    files <- list.files(path = country_dir, full.names = TRUE, recursive = T)
    files = files[grepl("\\.(xlsx|csv)$", files, ignore.case = TRUE)]
    for(file in files){
      INFO("Loading local dataset '%s'", file)
      loadLocalDataset(file)
    }
  }
}

#getLocalCountryDataset
getLocalCountryDataset <- function(config,filename){
  local_dir <- "../calipseo-data"
  country_dir <- sprintf("%s/country/%s", local_dir, config$country_profile$iso3)
  filename <- file.path(country_dir, filename)
  data <- switch(mime::guess_type(filename),
                 "application/json" = jsonlite::read_json(filename),
                 "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet" = as.data.frame(readxl::read_xlsx(filename)),
                 "application/geopackage+sqlite3" = sf::st_read(filename),
                 "application/vnd.shp" = sf::st_read(filename)
  )
  return(data)
}

#Remote data accessors
#-----------------------------------------------------------------------------------------------------

#loadRemoteReferenceDataset
loadRemoteReferenceDataset <- function(objectname,filename){
  data <- as.data.frame(readr::read_csv(filename))
  assign(objectname, data, envir = CALIPSEO_SHINY_ENV)
}

#getRemoteReferenceDataset
getRemoteReferenceDataset <- function(name){
  get(name, envir = CALIPSEO_SHINY_ENV)
}

#-----------------------------------------------------------------------------------------------------
#-----------------------------------------------------------------------------------------------------
#DB ACCESSORS
#-----------------------------------------------------------------------------------------------------
#-----------------------------------------------------------------------------------------------------
#<COMMON>
#accessAvailableYearsFromDB
accessAvailableYearsFromDB <- function(con){
  fishing_trip_years_sql <- readSQL("data/core/sql/fishing_trip_years.sql")
  fishing_trip_years <- getFromSQL(con, fishing_trip_years_sql, "fishing_trip_years")
  return(fishing_trip_years)
}
#accessLandingSitesFromDB
accessLandingSitesFromDB <- function(con, sf = TRUE){
  landingsites_sql <- readSQL("data/core/sql/landing_sites.sql",
                              language = appConfig$language)
  landing_sites <- getFromSQL(con, landingsites_sql, "landing_sites")
  landing_sites$ID <- as.character(landing_sites$ID)
  if(sf) landing_sites <- spatializeTable(landing_sites)
  return(landing_sites)
}  
#accessRefSpeciesFromDB
accessRefSpeciesFromDB <- function(con, year = NULL){
  ref_species_sql <- readSQL("data/core/sql/ref_species.sql", language = appConfig$language)
  ref_species <- getFromSQL(con, ref_species_sql, "species")
  ref_species$ID <- as.character(ref_species$ID)
  return(ref_species)
}  
#accessRefFishingUnitsFromDB
accessRefFishingUnitsFromDB <- function(con){
  ref_fishing_units_sql <- readSQL("data/core/sql/ref_fishing_units.sql", language = appConfig$language)
  ref_fishing_units <- getFromSQL(con, ref_fishing_units_sql, "fishing_units")
  ref_fishing_units$ID <- as.character(ref_fishing_units$ID)
  return(ref_fishing_units)
}

#accessProcessingTypesFromDB


#<COUNTRY PARAMETERS>
#accessCountryProfileFromDB 
#(only caveat for the DBI access method is the absence of timezone that needs to be inherited from appConfig)
accessCountryProfileFromDB <- function(con){
  #cnt id
  cnt_id = getCountryParamFromDB(con, "ISOCODE")
  cnt_data <- DBI::dbGetQuery(con, sprintf("select * from cl_ref_countries where ID = %s", cnt_id)) |> as.list()
  cnt_data = list(
    country = cnt_data[!names(cnt_data) %in% c("UPDATER_ID", "COMMENT", "CREATED_AT", "UPDATED_AT")]
  )
  return(cnt_data)
}
#accessCountryParamsFromDB
accessCountryParamsFromDB <- function(con){
  country_param_sql <- readSQL("data/core/sql/country_param.sql")
  country_param <- getFromSQL(con, country_param_sql, "country_params")
  return(country_param)
}

#getCountryParamFromDB
getCountryParamFromDB <- function(con, param, filter_enabled = TRUE){
  country_param_sql <- readSQL("data/core/sql/country_param.sql")
  country_param_sql <- paste0(
    country_param_sql,
    sprintf(" WHERE CODE = '%s'", param)
  )
  
  if(filter_enabled){
    country_param_sql <- paste0(country_param_sql, " AND ENABLED = 1")
  }
  
  country_param <- getFromSQL(con, country_param_sql, sprintf("country_param [%s]", param))
  
  if(nrow(country_param) == 0){
    return(NULL)
  }
  
  if(!is.na(country_param$CL_CODE_TABLE)){
    
    query2 <- paste0(
      "SELECT CODE FROM ",
      country_param$CL_CODE_TABLE,
      " WHERE ID = ",
      country_param$CL_CODE_ID
    )
    value <- dbGetQuery(con, query2)$CODE
  } else if(!is.na(country_param$TEXT)){
    value <- country_param$TEXT
  } else if(!is.na(country_param$BOOLEAN)){
    value <- country_param$BOOLEAN
  } else if(!is.na(country_param$VALUE_NO_UNIT)){
    value <- country_param$VALUE_NO_UNIT
  } else {
    value <- NULL
  }
  
  return(value)
}

#<MODULE:HOME>
#countVesselsFromDB
countVesselsFromDB <- function(con){
  sql <- readSQL("data/core/sql/count_vessels.sql")
  count <- getFromSQL(con, sql, "count_vessels")
  return(count$COUNT)
}
#countVesselOwnersFromDB
countVesselOwnersFromDB <- function(con){
  sql <- readSQL("data/core/sql/count_vessels_owners.sql")
  count <- getFromSQL(con, sql, "count_vessels_owners")$COUNT
  return(count)
} 
#countVesselCaptainsFromDB
countVesselCaptainsFromDB <- function(con){
  sql <- readSQL("data/core/sql/count_vessels_captains.sql")
  count <- getFromSQL(con, sql, "count_vessels_captains")$COUNT
  return(count)
} 
#countFishingTripsFromDB
countFishingTripsFromDB <- function(con){
  sql <- readSQL("data/core/sql/count_fishing_trips.sql")
  count <- getFromSQL(con, sql, "count_fishing_trips")$COUNT
}
#countLandingSitesFromDB
countLandingSitesFromDB <- function(con){
  sql <- readSQL("data/core/sql/count_landing_sites.sql")
  count <- getFromSQL(con, sql, "count_landing_sites")$COUNT
}

#<COMMON:VESSELS>
#accessVesselsFromDB
accessVesselsFromDB <- function(con){
  vessels_sql <- readSQL("data/core/sql/vessels.sql", language = appConfig$language)
  vessels <- getFromSQL(con, vessels_sql, "vessels")
  return(vessels)
}
#accessVesselLicensePermitsFromDB
accessVesselLicensePermitsFromDB <- function(con, id = NULL){
  
  if(!is.null(id)){
    licensePermit_sql <- readSQL("data/core/sql/vessel_license_permits.sql", 
                                 key = "vlp.PERMIT_NUMBER != '' AND v.REGISTRATION_NUMBER", value = id,
                                 language = appConfig$language)
    licensePermit <- getFromSQL(con, licensePermit_sql, sprintf("vessel_license_permits [%s]", id))
  }else{
    licensePermit_sql <- readSQL("data/core/sql/vessel_license_permits.sql",
                                 language = appConfig$language)
    licensePermit <- getFromSQL(con, licensePermit_sql, "vessel_license_permits")
    
  }
  return(licensePermit)
}

#<MODULE:VESSEL_LIST>
#accessVesselsFromDB - see <COMMON:VESSELS>
#accessVesselLicensePermitsFromDB - see <COMMON:VESSELS>

#<MODULE:VESSEL_INFO>
#accessVesselFromDB
accessVesselFromDB <- function(con, id){
  vessel_sql <- readSQL("data/core/sql/vessels.sql", 
                        key = "v.ID", value = id, 
                        language = appConfig$language)
  vessel <- getFromSQL(con, vessel_sql, sprintf("vessels [%s]", id))
  return(vessel)
}
#accessVesselHistoricalCharacteristicsFromDB
accessVesselHistoricalCharacteristicsFromDB <- function(con, id){
  vessel_historical_char_sql <- readSQL("data/core/sql/vessel_historical_characteristics.sql", 
                                        key = "v.ID", value = id,
                                        language = appConfig$language)
  vessel_historical_char <- getFromSQL(con, vessel_historical_char_sql,
                                       sprintf("vessel_historical_characteristics [%s]", id))
  return(vessel_historical_char)
}

#accessVesselOwnersFromDB
accessVesselOwnersFromDB <- function(con, id = NULL){
  vessel_owners_sql <- readSQL("data/core/sql/vessels_owners.sql",
                               key = "v.ID", value = id
  )
  vessel_owners <- getFromSQL(con, vessel_owners_sql, "vessels_owners")
  return(vessel_owners)
}  

#accessVesselCatchesFromDB
accessVesselCatchesFromDB <- function(con, id){
  landing_forms_sql <- readSQL("data/core/sql/fishing_activities.sql", 
                               key = "v.ID", value = id,
                               language = appConfig$language)
  landing_forms <- getFromSQL(con, landing_forms_sql, sprintf("vessel_catches [%s]", id))
  return(landing_forms)
}

#accessVesselCatchesByYearSpeciesFromDB
accessVesselCatchesByYearSpeciesFromDB <- function(con, id){
  species_catches_year_sql <- readSQL("data/core/sql/fish_species_catches_totalbyyear.sql",
                                      key = "v.ID", value = id,
                                      language = appConfig$language)
  
  species_catches_year <- getFromSQL(con,species_catches_year_sql,
                                     sprintf("vessel_catches_by_year [%s]", id))
  return(species_catches_year)
}
#accessVesselLicensePermitsFromDB -> see <COMMON:VESSELS>

#countVesselOwnersPerVesselFromDB
countVesselOwnersPerVesselFromDB <- function(con, id){
  vessel_Owners_Per_vessel_sql <- readSQL("data/core/sql/count_vessel_owner_per_vessel.sql", 
                                          key = "v.ID", value = id)
  vessel_Owners_Per_vessel <- getFromSQL(con, vessel_Owners_Per_vessel_sql,
                                         sprintf("count_vessel_owner_per_vessel [%s]", id))
  return(vessel_Owners_Per_vessel)
}

#countVesselDaysAtSeaFromDB
countVesselDaysAtSeaFromDB <- function(con, id){
  vessel_days_at_sea_sql <- readSQL("data/core/sql/count_vessel_daysatsea.sql", 
                                    key = "v.ID", value = id)
  vessel_days_at_sea <- getFromSQL(con, vessel_days_at_sea_sql,
                                   sprintf("count_vessel_daysatsea [%s]", id))
  return(vessel_days_at_sea)
}
#countFishingTripsPerVesselFromDB
countFishingTripsPerVesselFromDB <- function(con, id){
  fishingTripsPerVessel_sql <- readSQL("data/core/sql/count_fishing_trip_per_vessel.sql", 
                                       key = "v.ID", value = id)
  
  if(!is.null(id)){
    fishingTripsPerVessel_sql <- paste0(fishingTripsPerVessel_sql, " GROUP BY year(ft.DATE_TO);")
  }
  
  fishingTripsPerVessel_sql <- getFromSQL(con, fishingTripsPerVessel_sql,
                                          sprintf("count_fishing_trip_per_vessel [%s]", id))
  return(fishingTripsPerVessel_sql)
}

#countVesselFishingGearsFromDB
countVesselFishingGearsFromDB <- function(con, id){
  vessel_fishing_gears_sql <- readSQL("data/core/sql/count_vessel_fishing_gears.sql", 
                                      key = "v.ID", value = id)
  vessel_fishing_gears <- getFromSQL(con, vessel_fishing_gears_sql,
                                     sprintf("count_vessel_fishing_gears [%s]", id))
  return(vessel_fishing_gears)
} 

#countVesselLicensePermitFromDB
countVesselLicensePermitFromDB <- function(con, id){
  vessel_license_permit_sql <- readSQL("data/core/sql/count_vessel_license_permits.sql", 
                                       key = "v.ID", value = id)
  vessel_license_permit <- getFromSQL(con, vessel_license_permit_sql,
                                      sprintf("count_vessel_license_permits [%s]", id))
  return(vessel_license_permit)
}



#<MODULE:VESSEL_OVERVIEW>
#accessVesselInfoFromDB
accessVesselInfoFromDB <- function(con){
  vessel_info_sql <- readSQL("data/core/sql/vessel_info.sql", language = appConfig$language)
  vessel_info <- getFromSQL(con, vessel_info_sql, "vessel_info")
  return(vessel_info)
}
#countVesselsByLandingSiteFromDB
countVesselsByLandingSiteFromDB <- function(con, sf = FALSE){
  vesselsites_count_sql <- readSQL("data/core/sql/vessels_landing_sites_count.sql",
                                   language = appConfig$language)
  sites <- getFromSQL(con,  vesselsites_count_sql, "vessels_landing_sites_count")
  if(sf){
    sites <- sites[!is.na(sites$LONGITUDE) & !is.na(sites$LATITUDE),]
    sites <- sites[sites$LONGITUDE != "" & sites$LATITUDE != "",]
    sites <- sf::st_as_sf(sites, coords = c("LONGITUDE", "LATITUDE"), crs = 4326)
  }
  return(sites)
}
#countVesselTypesByLandingSiteFromDB
countVesselTypesByLandingSiteFromDB <- function(con, sf = FALSE){
  vesselsitesvesseltype_count_sql <- readSQL("data/core/sql/vessels_landing_sites_vessel_types_count.sql",
                                             language = appConfig$language)
  sites <- getFromSQL(con, vesselsitesvesseltype_count_sql,
                      "vessels_landing_sites_vessel_types_count")
  if(sf){
    sites <- sites[!is.na(sites$LONGITUDE) & !is.na(sites$LATITUDE),]
    sites <- sites[sites$LONGITUDE != "" & sites$LATITUDE != "",]
    sites.sf <- sf::st_as_sf(sites, coords = c("LONGITUDE", "LATITUDE"), crs = 4326)
    sites = cbind(sites.sf, LONGITUDE = sites$LONGITUDE, LATITUDE = sites$LATITUDE)
  }
  return(sites)
}


#<MODULE:VESSEL_QA>
#accessVesselQaNamesFromDB
accessVesselQaNamesFromDB <- function(con){
  vessel_qa_names_sql <- readSQL("data/core/sql/vessel_qa_names.sql")
  vessel_qa_names <- getFromSQL(con, vessel_qa_names_sql, "vessel_qa_names")
  return(vessel_qa_names)
}
#accessVesselQPortsFromDB
accessVesselQaPortsFromDB <- function(con){
  vessel_qa_ports_sql <- readSQL("data/core/sql/vessel_qa_ports.sql")
  vessel_qa_ports <- getFromSQL(con, vessel_qa_ports_sql, "vessel_qa_ports")
  return(vessel_qa_ports)
} 
#accessVesselQaCharacteristicsFromDB
accessVesselQaCharacteristicsFromDB <- function(con){
  vessel_qa_characteristics_sql <- readSQL("data/core/sql/vessel_qa_characteristics.sql")
  vessel_qa_characteristics <- getFromSQL(con, vessel_qa_characteristics_sql, "vessel_qa_characteristics")
  return(vessel_qa_characteristics)
}
#accessVesselsWithFishingTripsFromDB
accessVesselsWithFishingTripsFromDB <- function(con, year = NULL){
  sql <- readSQL("data/core/sql/vessels_with_fishing_trips.sql")
  if(!is.null(year)){
    sql <- paste0(sql, " WHERE year(ft.DATE_FROM) = '", year, "'") 
  }
  vessel_with_fishing_trips <- getFromSQL(con, sql, "vessels_with_fishing_trips")
  return(vessel_with_fishing_trips)
}
#accessVesselLicensePermitsFromDB -> see <COMMON:VESSELS>


#<MODULE:INDIVIDUAL_LIST>
#accessIndividualFromDB
accessIndividualsFromDB <- function(con){
  individuals_sql <- readSQL("data/core/sql/individuals.sql",
                            language = appConfig$language)
  individuals <- getFromSQL(con, individuals_sql, "individuals")
  return(individuals)
}

#<MODULE:INDIVIDUAL_INFO>
#accessIndividualFromDB
accessIndividualFromDB <- function(con, individualNumber){
  individual_sql <- readSQL("data/core/sql/individuals.sql", 
                            key = "ind.REG_ENTITY_ID", value = paste0("'", individualNumber, "'"), 
                            language = appConfig$language)
  individual <- getFromSQL(con, individual_sql, sprintf("individuals [%s]",individualNumber))
  return(individual)
}

#<MODULE:INDIVIDUAL_OVERVIEW>
#accessIndividualInfoFromDB
accessIndividualInfoFromDB <- function(con){
  individual_info_sql <- readSQL("data/core/sql/individual_info.sql")
  individual_info <- getFromSQL(con, individual_info_sql, "individual_info")
  return(individual_info)
}

#<MODULE:INDIVIDUAL_QA>
#accessIndividualQaDOBFromDB
accessIndividualQaDOBFromDB <- function(con){
  individual_qa_dob_sql <- readSQL("data/core/sql/individual_qa_dob.sql")
  individual_qa_dob_sql <- getFromSQL(con, individual_qa_dob_sql, "individual_qa_dob")
  return(individual_qa_dob_sql)
}

#<COMMON:LOGBOOKS>
#accessFishingActivitiesFromDB
accessFishingActivitiesFromDB <- function(con, year, 
                                          vessel_stat_type = NULL, vesselId = NULL,
                                          entityOwner = NULL){
  fa_sql <- readSQL("data/core/sql/fishing_activities.sql",
                    add_filter_on_year = year, datetime_field = "ft.DATE_TO",
                    language = appConfig$language)
  if(!is.null(vessel_stat_type)){
    fa_sql <- paste0(fa_sql, " AND v.CL_APP_VESSEL_STAT_TYPE_ID = ", vessel_stat_type)
  }
  if(!is.null(vesselId)){
    fa_sql <- paste0(fa_sql, " AND v.REGISTRATION_NUMBER = '", vesselId, "'")
  }
  if(!is.null(entityOwner)){
    fa_sql <- paste0(fa_sql, " AND ent.NAME = '", entityOwner, "'")
  }
  fa <- getFromSQL(con, fa_sql, "fishing_activities")
  return(fa)
}
#accessLandingFormsFromDB
accessLandingFormsFromDB <- function(con, year, vesselId = NULL, entityOwner = NULL){
  accessFishingActivitiesFromDB(con, year, vessel_stat_type = 1, vesselId = vesselId, entityOwner = entityOwner)
}
#accessLogBooksFromDB
accessLogBooksFromDB <- function(con, year, vesselId = NULL, entityOwner = NULL){
  accessFishingActivitiesFromDB(con, year, vessel_stat_type = 2, vesselId = vesselId, entityOwner = entityOwner)
}

#<MODULE:LOGBOOKS_DETAILS>
#accessVesselsWithLogBooksFromDB
accessVesselsWithLogBooksFromDB <- function(con){
  sql <- readSQL("data/core/sql/vessels_reporting_logbooks.sql")
  out <- getFromSQL(con, sql, "vessels_reporting_logbooks")
  outids <- out$REGISTRATION_NUMBER
  names(outids) <- out$NAME
  return(outids) 
} 

#accessVesselsOwnersWithLogBooksFromDB
accessVesselsOwnersWithLogBooksFromDB <- function(con){
  sql <- readSQL("data/core/sql/vessels_owners_reporting_logbooks.sql")
  out <- getFromSQL(con, sql, "vessels_owners_reporting_logbooks")
  return(out$NAME)
}

#<MODULE:LOGBOOKS_OVERVIEW>
#accessFishingActivitiesMultiyearFromDB
accessFishingActivitiesMultiyearFromDB <- function(con,vessel_stat_type = NULL){
  fa_sql <- readSQL("data/core/sql/fishing_activities_multiyear.sql",
                    language = appConfig$language)
  if(!is.null(vessel_stat_type)){
    fa_sql <- paste0(fa_sql, " WHERE v.CL_APP_VESSEL_STAT_TYPE_ID = ", vessel_stat_type)
  }
  fa <- getFromSQL(con, fa_sql, "fishing_activities_multiyear")
  return(fa)
} 
#accessLogBooksMultiyearFromDB
accessLogBooksMultiyearFromDB <- function(con){
  accessFishingActivitiesMultiyearFromDB(con,vessel_stat_type = 2)
}

#<MODULE:COMPUTATION>
#accessSurveyPeriodsFromDB
accessSurveyPeriodsFromDB <- function(con){
  sql <- readSQL("data/core/sql/survey_periods.sql")
  out <- getFromSQL(con, sql, "frame_survey_periods")
  return(out)
}

#accessEffortSurveyPeriodsFromDB
accessEffortSurveyPeriodsFromDB <- function(con){
  sql <- readSQL("data/core/sql/effort_survey_periods.sql")
  out <- getFromSQL(con, sql, "effort_survey_periods")
  return(out)
}
#accessActivityPeriodsFromDB
accessActivityPeriodsFromDB <- function(con){
  sql <- readSQL("data/core/sql/activity_periods.sql")
  out <- getFromSQL(con, sql, "activity_periods")
  return(out)
}
#accessors for Artfish methodology
#accessArtfishA1FromDB
accessArtfishA1FromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_A1_active_vessels.sql")
  fa <- getFromSQL(con, fa_sql, "artfish_A1_active_vessels")
  return(fa)
}
#accessArtfishA1FromDB
accessArtfishA1EffortSurveyFromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_A1_active_vessels_by_effort_survey.sql")
  fa <- getFromSQL(con, fa_sql, "artfish_A1_active_vessels_by_effort_survey")
  return(fa)
}
#accessArtfishA2FromDB
accessArtfishA2FromDB <- function(con,year = NULL, month = NULL){
  fa_sql <- readSQL("data/core/sql/artfish_A2_census_typology.sql")
  fa <- getFromSQL(con, fa_sql, "artfish_A2_census_typology")
  return(fa)
}
#accessArtfishB1FromDB
accessArtfishB1FromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_B1_effort.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE s.YEAR = %s AND s.CL_APP_MONTH_ID = %s ",year,month))
  }
  fa <- getFromSQL(con, fa_sql, "artfish_B1_effort")
  return(fa)
}
#accessArtfishB2FromDB
accessArtfishB2FromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_B2_effort.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE s.YEAR = %s AND s.CL_APP_MONTH_ID = %s ",year,month))
  }
  fa <- getFromSQL(con, fa_sql, "artfish_B2_effort")
  if(any(is.na(fa$fleet_engagement_max))){
    fa[is.na(fa$fleet_engagement_max),]$fleet_engagement_max = fa[is.na(fa$fleet_engagement_max),]$fleet_engagement_number
  }
  return(fa)
}
#accessArtfishB2EffortSurveyFromDB
accessArtfishB2EffortSurveyFromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_B2_effort_by_effort_survey.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE s.YEAR = %s AND s.CL_APP_MONTH_ID = %s ",year,month))
  }
  fa <- getFromSQL(con, fa_sql, "artfish_B2_effort_by_effort_survey")
  return(fa)
}
#accessArtfishB3FromDB
accessArtfishB3FromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_B3_effort.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE rec.YEAR = %s AND rec.CL_APP_MONTH_ID = %s ",year,month))
  }
  fa <- getFromSQL(con, fa_sql, "artfish_B3_effort")
  return(fa)
}
#accessArtfishCFromDB
accessArtfishCFromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_C_active_days.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE YEAR = %s AND CL_APP_MONTH_ID = %s ",year,month))
  }
  fa_sql <- paste(fa_sql, "GROUP BY YEAR, CL_APP_MONTH_ID, CL_STAT_STRATA_ID, CL_FISH_LANDING_SITE_ID, CL_FISH_FISHING_UNIT_ID")
  fa <- getFromSQL(con, fa_sql, "artfish_C_active_days")
  return(fa)
}
#accessArtfishCEffortSurveyFromDB
accessArtfishCEffortSurveyFromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_C_active_days_by_effort_survey.sql")
  if(!is.null(month) & !is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE year = %s AND month = %s ",year, month))
  }
  fa <- getFromSQL(con, fa_sql, "artfish_C_active_days_by_effort_survey")
  return(fa)
}
#accessArtfishDFromDB
accessArtfishDFromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_D_landings.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE year = %s AND month = %s ",year,month))
  }
  fa <- getFromSQL(con, fa_sql, "artfish_D_landings")
  return(fa)
}
#accessArtfishARegionFromDB
accessArtfishARegionFromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_A1_active_vessels_region.sql")
  fa <- getFromSQL(con, fa_sql, "artfish_A1_active_vessels_region")
  return(fa)
}
#accessArtfishAFleetSegmentFromDB
accessArtfishAFleetSegmentFromDB <- function(con,year = NULL, month=NULL){
  fa_sql <- readSQL("data/core/sql/artfish_A1_active_vessels_fleet_segment.sql")
  fa <- getFromSQL(con, fa_sql, "artfish_A1_active_vessels_fleet_segment")
  return(fa)
}

#<MODULE:OBSERVER_OVERVIEW>
#accessObserverReportSummaryFromDB
accessObserverReportsSummaryFromDB <- function(con,report_id = NULL){
  query_sql <- readSQL("data/core/sql/observer_reports_summary.sql")
  where_clause <- ""
  if (!is.null(report_id)) {
    where_clause <- paste0(
      " WHERE r.ID IN (",
      paste(report_id, collapse = ","),
      ") "
    )
  }
  
  query_sql <- gsub("/\\*__WHERE__\\*/", where_clause, query_sql)
  query <- suppressWarnings(dbGetQuery(con, query_sql))
  return(query)
} 

#accessFishingTripsCatchFromDB
accessFishingTripsCatchFromDB <- function(con,trip_type = NULL){
  fa_sql <- readSQL("data/core/sql/fishing_trips_catch.sql",language = appConfig$language)
  if(!is.null(trip_type)){
    fa_sql <- paste0(fa_sql, " WHERE ft.CL_FISH_FISHING_TRIP_TYPE_ID = ", trip_type)
  }
  fa_sql <- paste0(fa_sql, " GROUP BY ft.ID, ft.CL_FISH_FISHING_TRIP_TYPE_ID, ft.DATE_FROM, ft.DATE_TO ORDER BY ft.DATE_FROM;")
  fa <- getFromSQL(con, fa_sql, "fishing_trips_catch")
  return(fa)
}

#<MODULE:OBSERVER_REPORT>
#accessObserverVesselsDetailsFromDB
accessObserverVesselsDetailsFromDB <- function(con,report_id = NULL){
  query_sql <- readSQL("data/core/sql/observer_vessels_details.sql")
  if(!is.null(report_id)){
    query_sql <- paste0(query_sql, " WHERE rvi.DT_OBSERVER_REPORT_ID IN ( ", paste(report_id,collapse = ","), ")")
  }
  query <- suppressWarnings(dbGetQuery(con, query_sql))
  return(query)
} 

#TODO Review SQL query is broken due to OBSERVER_PRESENT field removed
#Cf. https://github.com/un-fao/calipseo-model/commit/7fd3698fbce9e33bd715f2227d382560f1b5626b
accessObserverTripsDetailsFromDB <- function(con,report_id = NULL){
  query_sql <- readSQL("data/core/sql/observer_trips_details.sql")
  if(!is.null(report_id)){
    query_sql <- paste0(query_sql, " WHERE r.ID IN ( ", paste(report_id,collapse = ","), ")")
  }
  query <- suppressWarnings(dbGetQuery(con, query_sql))
  return(query)
} 

accessObserverReportsHasLogbookFromDB <- function(con,report_id = NULL){
  query_sql <- readSQL("data/core/sql/observer_report_has_logbook.sql")
  if(!is.null(report_id)){
    query_sql <- paste0(query_sql, " WHERE r.ID IN ( ", paste(report_id,collapse = ","), ")")
  }
  query <- suppressWarnings(dbGetQuery(con, query_sql))
  return(query)
} 


#<MODULE:MARKET_TRADE_DATA_EXPORTER>
#accessMarketTradeExporterFromDB
accessMarketTradeExporterFromDB <- function(con){
  sql <- readSQL("data/core/sql/market_trade_exporter.sql")
  data <- getFromSQL(con, sql, "market_trade_exporter")
  return(data)
}

#multireporting
accessFDIFishingActivitiesFromDB <- function(con, year = NULL, month = NULL, receiver, exclude_landing_forms = FALSE){
  DEBUG("Query FDI nominal catches for year %s - tailored to %s reporting", year, receiver)
  fa_sql <- readSQL("data/core/sql/fdi_reporting_nominal_catch.sql")
  fa_sql = sprintf("%s AND gearct.CODE = '%s' AND fzct.CODE = '%s' AND dsct.CODE = '%s'",
                   fa_sql, receiver, receiver, receiver) #, receiver)
  if(!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" AND year(ft.DATE_TO) = %s", year))
  }
  if(exclude_landing_forms){
    fa_sql <- paste0(fa_sql, sprintf(" AND ft.CL_FISH_FISHING_TRIP_TYPE_ID <> 5"))
  }
  fa <- getFromSQL(con, fa_sql, "fdi_reporting_nominal_catch")
}

accessFDIFishingCEFromDB <- function(con, year = NULL, month = NULL, receiver, exclude_landing_forms = FALSE){
  DEBUG("Query FDI catch & effort for year %s - tailored to %s reporting", year, receiver)
  fa_sql <- readSQL("data/core/sql/fdi_reporting_catch_effort.sql") #AMA CHANGED TO NEW SQL QUERY
  fa_sql = sprintf("%s AND gearct.CODE = '%s' AND fzct.CODE = '%s' AND dsct.CODE = '%s' AND fmct.CODE = '%s' AND ptct.CODE = '%s' AND (gcht.CODE = '%s' OR gcht.CODE IS NULL) AND fdt.CODE = '%s'", #ADDED PROCESSING TYPE AND EFFORT TYPE FILTERS
                   fa_sql, receiver, receiver, receiver, receiver, receiver, receiver, receiver)
  if(!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" AND year(ft.DATE_TO) = %s", year))
  }
  if(exclude_landing_forms){
    fa_sql <- paste0(fa_sql, sprintf(" AND ft.CL_FISH_FISHING_TRIP_TYPE_ID <> 5"))
  }
  fa <- getFromSQL(con, fa_sql, "fdi_reporting_catch_effort")
}


#GENERIC SERVER FUNCTIONS
#<TRIP_GANTT_SERVER>
#accessFishingTripsFromDB
accessFishingTripsFromDB <- function(con,vessel_stat_type = NULL,vesselId = NULL){
  fa_sql <- readSQL("data/core/sql/fishing_trips.sql",language = appConfig$language)
  if(!is.null(vessel_stat_type)){
    fa_sql <- paste0(fa_sql, " WHERE v.CL_APP_VESSEL_STAT_TYPE_ID = ", vessel_stat_type)
  }
  if(!is.null(vesselId)){
    fa_sql <- paste0(fa_sql, " WHERE v.REGISTRATION_NUMBER = '", vesselId, "'")
  }
  fa <- getFromSQL(con, fa_sql, "fishing_trips")
  return(fa)
}

#accessFishingTripDetailFromDB
accessFishingTripDetailFromDB <- function(con,trip_id = NULL){
  fa_sql <- readSQL("data/core/sql/fishing_trip_details.sql", 
                    language = appConfig$language)
  if(!is.null(trip_id)){
    fa_sql <- paste0(fa_sql, " WHERE ft.ID = ", trip_id)
  }
  fa <- getFromSQL(con, fa_sql, "fishing_trip_details")
  return(fa)
}


#<MISCS>
#-> SUR/logbooks_export
#accessFishingActivitiesWecafcFromDB
accessFishingActivitiesWecafcFromDB <- function(con,year,vessel_stat_type = NULL){
  fa_sql <- readSQL("data/core/sql/fishing_activities_wecafc.sql",
                    language = appConfig$language)
  if(!is.null(vessel_stat_type)){
    fa_sql <- paste0(fa_sql, " AND t.CL_APP_VESSEL_STAT_TYPE_ID = ", vessel_stat_type)
  }
  if(!is.null(year)){
    fa_sql <- paste0(fa_sql, " AND t.year = ", year)
  }
  fa <- getFromSQL(con, fa_sql, "fishing_activities_wecafc")
  return(fa)
}
#accessLogBooksWecafcFromDB
accessLogBooksWecafcFromDB <- function(con, year){
  accessFishingActivitiesWecafcFromDB(con, year, vessel_stat_type = 2)
}


#-> LBN/Old method for artfish estimates by fleet segment
#accessEffortDataByFleetSegmentFromDB
accessEffortDataByFleetSegmentFromDB <- function(con,year = NULL,month=NULL,fishing_unit = NULL){
  fa_sql <- readSQL("data/core/sql/effort_by_fleet_segment_data.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE s.YEAR = %s AND s.CL_APP_MONTH_ID = %s ",year,month))
  }
  if(!is.null(fishing_unit)){
    fa_sql <- paste0(fa_sql, sprintf(" AND s.CL_FISH_FISHING_UNIT_ID = %s",fishing_unit ))
  }
  fa <- getFromSQL(con, fa_sql, "effort_by_fleet_segment_data")
  return(fa)
}
#accessLandingDataByFleetSegmentFromDB
accessLandingDataByFleetSegmentFromDB <- function(con,year = NULL,month=NULL,fishing_unit = NULL){
  fa_sql <- readSQL("data/core/sql/landing_by_fleet_segment_data.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE l.year = %s AND l.month = %s ",year,month))
  }
  if(!is.null(fishing_unit)){
    fa_sql <- paste0(fa_sql, sprintf(" AND l.fishing_unit = %s",fishing_unit ))
  }
  fa <- getFromSQL(con, fa_sql, "landing_by_fleet_segment_data")
  return(fa)
}  

#-> LCA/Artfish-like computation
#accessLandingDataFromDB
accessLandingDataFromDB <- function(con,year = NULL,month=NULL,fishing_unit = NULL){
  fa_sql <- readSQL("data/core/sql/landing_data.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE l.year = %s AND l.month = %s ",year,month))
  }
  if(!is.null(fishing_unit)){
    fa_sql <- paste0(fa_sql, sprintf(" AND l.fishing_unit = %s",fishing_unit ))
  }
  fa <- getFromSQL(con, fa_sql, "landing_data [LCA]")
  return(fa)
}
#accessEffortDataFromDB
accessEffortDataFromDB <- function(con,year = NULL,month=NULL,fishing_unit = NULL){
  fa_sql <- readSQL("data/core/sql/effort_data.sql")
  if(!is.null(month)&!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE s.YEAR = %s AND s.CL_APP_MONTH_ID = %s ",year,month))
  }
  if(!is.null(fishing_unit)){
    fa_sql <- paste0(fa_sql, sprintf(" AND s.CL_FISH_FISHING_UNIT_ID = %s",fishing_unit ))
  }
  fa <- getFromSQL(con, fa_sql, "effort_data [LCA]")
  return(fa)
}
#accessFishingDaysPerMonthFromDB
accessFishingDaysPerMonthFromDB <- function(con){
  fa_sql <- readSQL("data/core/sql/dt_fishing_days_per_month.sql")
  fa <- getFromSQL(con, fa_sql, "dt_fishing_days_per_month")
  return(fa)
}

#accessEffortSurveyFromDB
accessEffortSurveyFromDB <- function(con){
  fa_sql <- readSQL("data/core/sql/dt_effort_survey.sql")
  fa <- getFromSQL(con, fa_sql, "dt_effort_survey")
  return(fa)
}

#accessTripDetailByFleetSegmentFromDB
accessTripDetailByFleetSegmentFromDB <- function(con,year = NULL,month=NULL){
  fa_sql <- readSQL("data/core/sql/species_trip_detail_by_fleet_segment.sql")
  if(!is.null(year)){
    fa_sql <- paste0(fa_sql, sprintf(" WHERE year(ft.DATE_TO) = %s",year))
  }
  fa <- getFromSQL(con, fa_sql, "species_trip_detail_by_fleet_segment")
  return(fa)
}

#-> GFCM/Task III
#accessVesselsLandingSiteFromDB
accessVesselsLandingSiteFromDB <- function(con){
  vesselsites_sql <- readSQL("data/core/sql/vessels_landing_sites_list.sql",
                             language = appConfig$language)
  sites <- getFromSQL(con,  vesselsites_sql, "vessels_landing_sites_list")
  return(sites)
}

#-----------------------------------------------------------------------------------------------------
#-----------------------------------------------------------------------------------------------------
#GENERIC DATA ACCESSORS (considering this needs to be replaced later by API calls)
#-----------------------------------------------------------------------------------------------------
#-----------------------------------------------------------------------------------------------------
#<COMMON>
accessAvailableYears <- function(con){ accessAvailableYearsFromDB(con) }
accessLandingSites <- function(con, sf = TRUE){
  if(useCalipseoAPI()) {
    ls = accessCodelistFromAPI("cl_fish_landing_sites")
    if(sf) ls = spatializeTable(ls)
    ls
  }else{
    accessLandingSitesFromDB(con, sf = sf)
  }
}
accessRefSpecies <- function(con){ if(useCalipseoAPI()) accessCodelistFromAPI("cl_fish_species") else accessRefSpeciesFromDB(con) }
accessRefFishingUnits = function(con){ if(useCalipseoAPI()) accessCodelistFromAPI("cl_fish_fishing_units") else accessRefFishingUnitsFromDB(con) }

#<COUNTRY PARAMETERS>
accessCountryProfile <- function(con){ if(useCalipseoAPI()) accessCountryProfileFromAPI() else accessCountryProfileFromDB(con)}
accessCountryParams <- function(con){ if(useCalipseoAPI()) accessCountryParamsFromAPI() else accessCountryParamsFromDB(con) }
getCountryParam <- function(con, param, filter_enabled = TRUE){ if(useCalipseoAPI()) getCountryParamFromAPI(param) else getCountryParamFromDB(con,param,filter_enabled)}

#<MODULE:HOME>
#with the Calipseo API (see calipseo_api_utils.R), the counters only count what the user may see (data silo);
#owners and captains are then people, each counted once even if linked to several vessels
countVessels <- function(con){ if(useCalipseoAPI()) countFromAPI("vessels") else countVesselsFromDB(con) }
countVesselOwners <- function(con){ if(useCalipseoAPI()) countFromAPI("vessel_owners") else countVesselOwnersFromDB(con) }
countVesselCaptains <- function(con){ if(useCalipseoAPI()) countFromAPI("vessel_captains") else countVesselCaptainsFromDB(con) }
countFishingTrips <- function(con){ if(useCalipseoAPI()) countFromAPI("fishing_trips") else countFishingTripsFromDB(con) }
countYears <- function(con){ if(useCalipseoAPI()) countFromAPI("years") else nrow(accessAvailableYears(con)) }
countLandingSites <- function(con){ if(useCalipseoAPI()) countFromAPI("landing_sites") else countLandingSitesFromDB(con) }

#<COMMON:VESSELS>
accessVessels <- function(con){ accessVesselsFromDB(con) }
accessVesselLicensePermits <- function(con, id){ accessVesselLicensePermitsFromDB(con, id) }

#<MODULE:VESSEL_LIST>
#accessVessels - see <COMMON:VESSELS>
#accessVesselLicensePermits - see <COMMON:VESSELS>

#<MODULE:VESSEL_INFO>
accessVessel <- function(con, id){ accessVesselFromDB(con, id) }
accessVesselHistoricalCharacteristics <- function(con, id){ accessVesselHistoricalCharacteristicsFromDB(con, id) }
accessVesselOwners <- function(con, id){ accessVesselOwnersFromDB(con, id) }
accessVesselCatches <- function(con, id){ accessVesselCatchesFromDB(con, id) }
accessVesselCatchesByYearSpecies <- function(con, id) { accessVesselCatchesByYearSpeciesFromDB(con, id) }
countVesselOwnersPerVessel <- function(con, id) { countVesselOwnersPerVesselFromDB(con, id)}
countVesselDaysAtSea <- function(con, id) { countVesselDaysAtSeaFromDB(con, id) }
countFishingTripsPerVessel <- function(con, id){ countFishingTripsPerVesselFromDB(con, id) }
countVesselFishingGears <- function(con, id) { countVesselFishingGearsFromDB(con, id) }
countVesselLicensePermit <- function(con, id) { countVesselLicensePermitFromDB(con, id) }
#accessVesselLicensePermits - see <COMMON:VESSELS>


#<MODULE:VESSEL_OVERVIEW>
accessVesselInfo <- function(con){ accessVesselInfoFromDB(con) }
countVesselsByLandingSite <- function(con, sf = FALSE){ countVesselsByLandingSiteFromDB(con, sf) }
countVesselTypesByLandingSite <- function(con, sf = FALSE){ countVesselTypesByLandingSiteFromDB(con, sf = sf) }

#<MODULE:VESSEL_QA>
accessVesselQaNames <- function(con){ accessVesselQaNamesFromDB(con) }
accessVesselQaPorts <- function(con){ accessVesselQaPortsFromDB(con) }
accessVesselQaCharacteristics <- function(con){ accessVesselQaCharacteristicsFromDB(con) }
accessVesselsWithFishingTrips <- function(con, year){ accessVesselsWithFishingTripsFromDB(con, year) }


#<MODULE:INDIVIDUAL_LIST>
#accessIndividuals
accessIndividuals <- function(con){ accessIndividualsFromDB(con) }

#<MODULE:INDIVIDUAL_OVERVIEW>
accessIndividualInfo <- function(con){ accessIndividualInfoFromDB(con) }

#<MODULE:INDIVIDUAL_INFO>
#accessIndividual
accessIndividual <- function(con, individualNumber){ accessIndividualFromDB(con, individualNumber) }

#<MODULE:INDIVIDUAL_QA>
#accessIndividualQaDOBFromDB
accessIndividualQaDOB <- function(con){ accessIndividualQaDOBFromDB(con) }

#<COMMON:LOGBOOKS>
accessLandingForms <- function(con, year, vesselId = NULL, entityOwner = NULL){ accessLandingFormsFromDB(con, year, vesselId = vesselId, entityOwner = entityOwner) }
accessLogBooks <- function(con, year, vesselId = NULL, entityOwner = NULL){ accessLogBooksFromDB(con, year, vesselId = vesselId, entityOwner = entityOwner) }

#<MODULE:LOGBOOKS_OVERVIEW>
accessLogBooksMultiyear <- function(con){ accessLogBooksMultiyearFromDB(con) }

#<MODULE:LOGBOOKS_DETAILS>
accessVesselsWithLogBooks <- function(con){ accessVesselsWithLogBooksFromDB(con) }
accessVesselsOwnersWithLogBooks <- function(con){ accessVesselsOwnersWithLogBooksFromDB(con) }

#<MODULE:COMPUTATION>
accessSurveyPeriods <- function(con){ accessSurveyPeriodsFromDB(con) } #TODO API
accessEffortSurveyPeriods <- function(con){ if(useCalipseoAPI()) accessEffortSurveyPeriodsFromAPI() else accessEffortSurveyPeriodsFromDB(con)}
accessActivityPeriods <- function(con){ accessActivityPeriodsFromDB(con) } #TODO API
#accessors for Artfish methodology
accessArtfishA1 <- function(con,year=NULL,month=NULL){
  if(useCalipseoAPI()){
    accessArtfishA1FromAPI(year=year,month=month)
  }else{
    switch(getCountryParam(pool, "ARTFISH_A_SOURCE"),
      "frame_survey" = accessArtfishA1FromDB(con,year=year,month=month),
      "effort_survey" = accessArtfishA1EffortSurveyFromDB(con, year=year, month=month)
    )
  }
}
accessArtfishA2 <- function(con,year=NULL,month=NULL){ accessArtfishA2FromDB(con,year=year,month=month) } #TODO API
accessArtfishA <- function(con,year=NULL,month=NULL){ accessArtfishA1(con,year=year,month=month) } #keep accessArtfishA as identity of accessArtfishA1
accessArtfishB1 <- function(con,year=NULL,month=NULL){ if(useCalipseoAPI()) accessArtfishB1FromAPI(year=year,month=month) else accessArtfishB1FromDB(con,year=year,month=month) }
accessArtfishB2 <- function(con,year=NULL,month=NULL){
  if(useCalipseoAPI()){
    accessArtfishB1FromAPI(year=year,month=month)
  }else{
    switch(getCountryParam(pool, "ARTFISH_B_SOURCE"),
      "frame_survey" = accessArtfishB2FromDB(con,year=year,month=month),
      "effort_survey" = accessArtfishB2EffortSurveyFromDB(con, year=year,month=month)
    )
  }
}
accessArtfishB3 <- function(con,year=NULL,month=NULL){ accessArtfishB3FromDB(con,year=year,month=month) } #TODO API
accessArtfishC <- function(con,year=NULL,month=NULL){
  source = "frame_survey"
  cnt_iso3 = accessCountryProfile(con) |> _$country$ISO_3_CODE
  if(cnt_iso3 %in% c("BHR") & year < 2026)
  if(useCalipseoAPI()){
    accessArtfishCFromAPI(year=year,month=month,source=source)
  }else{
    switch(source,
      "frame_survey" = accessArtfishCFromDB(con,year=year,month=month),
      "effort_survey" = accessArtfishCEffortSurveyFromDB(con, year=year, month=month)
    )
  }
}
accessArtfishD <- function(con,year=NULL,month=NULL){ if(useCalipseoAPI()) accessArtfishDFromAPI(year=year,month=month) else accessArtfishDFromDB(con,year=year,month=month) }
accessArtfishARegion <- function(con,year=NULL,month=NULL){ accessArtfishARegionFromDB(con,year=year,month=month) } #TODO API
accessArtfishAFleetSegment <- function(con,year=NULL,month=NULL){ accessArtfishAFleetSegmentFromDB(con,year=year,month=month) } #TODO API
#multireporting
accessFDIFishingActivities <- function(con,year=NULL,month=NULL,receiver,exclude_landing_forms=NULL){ accessFDIFishingActivitiesFromDB(con,year=year,month=month,receiver=receiver,exclude_landing_forms=exclude_landing_forms) }
accessFDIFishingCE <- function(con,year=NULL,month=NULL,receiver,exclude_landing_forms=NULL){ accessFDIFishingCEFromDB(con,year=year,month=month,receiver=receiver,exclude_landing_forms=exclude_landing_forms) }

#<MODULE:OBSERVER_OVERVIEW>
accessObserverReportsSummary <- function(con,report_id=NULL){ accessObserverReportsSummaryFromDB(con,report_id)}
accessFishingTripsCatch <- function(con,trip_type = NULL){accessFishingTripsCatchFromDB(con,trip_type=trip_type)}

#<MODULE:OBSERVER_REPORT>
accessObserverVesselsDetails <- function(con,report_id){ accessObserverVesselsDetailsFromDB(con,report_id)}
accessObserverTripsDetails <- function(con,report_id){ accessObserverTripsDetailsFromDB(con,report_id)}
accessObserverReportsHasLogbook <- function(con,report_id){ accessObserverReportsHasLogbookFromDB(con,report_id)}

#<MODULE:MARKET_TRADE_DATA_EXPORTER>
#accessMarketTradeExporter
accessMarketTradeExporter <- function(con,report_id){ accessMarketTradeExporterFromDB(con)}

#GENERIC SERVER FUNCTIONS
#<TRIP_GANTT_SERVER>
accessFishingTrips <- function(con,vessel_stat_type,vesselId = NULL) { accessFishingTripsFromDB(con,vessel_stat_type,vesselId) }
accessFishingTripDetails <- function(con,trip_id){ accessFishingTripDetailFromDB(con,trip_id) }

#<MISCS>
#-> SUR/logbooks_export
accessLogBooksWecafc <- function(con, year){ accessLogBooksWecafcFromDB(con, year) }

#-> LBN/Old method for artfish estimates by fleet segment
accessLandingDataByFleetSegment <- function(con,year=NULL,month=NULL,fishing_unit=NULL){accessLandingDataByFleetSegmentFromDB(con,year=year,month=month,fishing_unit=fishing_unit) }
accessEffortDataByFleetSegment <- function(con,year=NULL,month=NULL,fishing_unit = NULL){ accessEffortDataByFleetSegmentFromDB(con,year=year,month=month,fishing_unit=fishing_unit) }

#-> LCA/Artfish-like computation
accessLandingData <- function(con,year=NULL,month=NULL,fishing_unit=NULL){ accessLandingDataFromDB(con,year=year,month=month,fishing_unit=fishing_unit) }
accessEffortData <- function(con,year=NULL,month=NULL,fishing_unit=NULL){ accessEffortDataFromDB(con,year=year,month=month,fishing_unit=fishing_unit) }
accessVesselsLandingSite <- function(con){ accessVesselsLandingSiteFromDB(con) }
accessFishingDaysPerMonth <- function(con){ accessFishingDaysPerMonthFromDB(con) }
accessEffortSurvey <- function(con){ accessEffortSurveyFromDB(con) }

#-> GFCM/Task III 
accessTripDetailByFleetSegment <- function(con,year=NULL,month=NULL){ accessTripDetailByFleetSegmentFromDB(con,year=year,month=month) }


