#NEW FUNCTION: COMPUTE CATCH & EFFORT NEEDED
#With fdi_reporting_catch_and_effort (as fdi_reporting_fishing_activities but with more entries/left joins)
#3 more tables needed for catch and effort (fishing mode, fishing products, **effort type** and others) to standardize (i.e., different Free School codes of ICCAT, WECAFC, IOTC)
#dt_fishing_activites and dt_fishing_trips are the main tables
#jt (join table) is for connect different codes and standardize

#compute_nominal_catches
compute_nominal_catches <- function(con, year = NULL, month = NULL, raised_artisanal_data = NULL){
  
  reporting_flow = repfishr::reporting_flow$new(
    sender = accessCountryProfileFromDB(con) |> _$country$ISO_3_CODE, 
    sender_type = "country"
  )
  
  #condition to exclude or not landings forms
  #if nominal catches computation include a reference to raised artisanal_data
  exclude_landing_forms = if(is.null(raised_artisanal_data)) FALSE else TRUE
  
  #pull data with mapping to different receivers
  data = do.call("rbind", lapply(reporting_flow$getReceiverIds(), function(receiver){
    fdi_data = accessFDIFishingActivities(con, year = year, receiver = receiver, exclude_landing_forms = exclude_landing_forms)
    fdi_data = cbind(
      receiver = if(nrow(fdi_data)>0) receiver else character(0),
      fdi_data
    )
    #TODO duplicate by fishing_trip_type / fishing_trip_type_priority
    if(nrow(fdi_data)>0) fdi_data = fdi_data |> dplyr::select(-c(fishing_trip, fishing_trip_type, fishing_trip_type_priority))
    
    #TODO managed raised_artisanal data
    
    if(!is.null(raised_artisanal_data)){
      #we align output of raised artisanal data (assuming Artfish?) to the FDI max data requirements for NC
      #TODO some interrogations how to map raised artisnala data to maximum data requirements for NC
      raised_data = raised_artisanal_data |> dplyr::mutate(
        time_start = lubridate::make_date(year, month, 1),
        time_end   = lubridate::ceiling_date(time_start, unit = "month") - days(1)
      )
      
      raised_fdi_data = data.frame(
        receiver = receiver,
        vessel = NA,
        time_start = raised_data$time_start,
        time_end = raised_data$time_end,
        time_spent = "", #Added by AMA, might be calculated as days between time_end and time_start
        data_source = "",#TODO get data_source mapping name for LANDFORM (fishing_trip_type id = 2)
        fishing_activity = NA,
        fishing_zone = "",#TODO artisanal fisheries -> 
        longitude_start = NA,
        latitude_start = NA,
        longitude_end = NA,
        latitude_end = NA,
        species = raised_data$species,
        gear_type = "", #TODO reverse mapping from fishing units
        fishing_mode = "", #TODO reverse mapping from fishing units, ADDED BY AMA
        measurement = "catch",
        measurement_type = "NL",
        measurement_value = raised_data$catch_nominal_landed,
        measurement_unit = getCountryParam(con, "PREFUNITWEIGHT") |> tolower()
      )
      fdi_data <- rbind(fdi_data, raised_fdi_data)
    }
    
    return(fdi_data)
  }))

  return(data)
}

  
#compute_catch_and_effort
compute_catch_and_effort <- function(con, year = NULL, month = NULL, raised_artisanal_data = NULL){
  
  reporting_flow = repfishr::reporting_flow$new(
    sender = accessCountryProfileFromDB(con) |> _$country$ISO_3_CODE, 
    sender_type = "country"
  )
  
  #condition to exclude or not landings forms
  #if nominal catches computation include a reference to raised artisanal_data
  exclude_landing_forms = if(is.null(raised_artisanal_data)) FALSE else TRUE
  
  #pull data with mapping to different receivers
  data = do.call("rbind", lapply(reporting_flow$getReceiverIds(), function(receiver){
    fdi_data = accessFDIFishingCE(con, year = year, receiver = receiver, exclude_landing_forms = exclude_landing_forms)
    fdi_data = cbind(
      receiver = if(nrow(fdi_data)>0) receiver else character(0),
      fdi_data
    )
    #TODO duplicate by fishing_trip_type / fishing_trip_type_priority
    if(nrow(fdi_data)>0) fdi_data = fdi_data |> dplyr::select(-c(fishing_trip, fishing_trip_type, fishing_trip_type_priority))
    
    #TODO managed raised_artisanal data
    
    if(!is.null(raised_artisanal_data)){
      #we align output of raised artisanal data (assuming Artfish?) to the FDI max data requirements for NC
      #TODO some interrogations how to map raised artisnala data to maximum data requirements for NC
      raised_data = raised_artisanal_data |> dplyr::mutate(
        time_start = lubridate::make_date(year, month, 1),
        time_end   = lubridate::ceiling_date(time_start, unit = "month") - days(1)
      )
      
      raised_fdi_data = data.frame(
        receiver = receiver,
        vessel = NA,
        time_start = raised_data$time_start,
        time_end = raised_data$time_end,
        data_source = "",#TODO get data_source mapping name for LANDFORM (fishing_trip_type id = 2)
        fishing_activity = NA,
        fishing_zone = "",#TODO artisanal fisheries -> 
        longitude_start = NA,
        latitude_start = NA,
        longitude_end = NA,
        latitude_end = NA,
        species = raised_data$species,
        gear_type = "", #TODO reverse mapping from fishing units
        fishing_mode = "", #TODO reverse mapping from fishing units, ADDED BY AMA
        measurement = "catch",
        measurement_type = "NL",
        measurement_value = raised_data$catch_nominal_landed,
        measurement_unit = getCountryParam(con, "PREFUNITWEIGHT") |> tolower()
        #WE WOULD NEED TO ADD THE PROCESSING TYPES AND ALL OTHERS IF APPLICABLE
      )
      fdi_data <- rbind(fdi_data, raised_fdi_data)
    }
    
    #HERE WE WOULD MODIFY THE FDI_DATA FOR GETTING THE DEFAULT_CONVERSION_FACTOR
    
    return(fdi_data)
  }))
  
  
  
  return(data)
}


#fao_ns1
fao_ns1 <- function(con, data, metadata, file){
  
  data_for_unfao = data[data$receiver == "UN-FAO",]
  data_for_unfao$receiver = NULL
  reporting_flow = repfishr::reporting_flow$new(
    sender = accessCountryProfileFromDB(con) |> _$country$ISO_3_CODE, 
    sender_type = "country"
  )
  task = reporting_flow$getReceiver("UN-FAO")$getTaskDefinitionById("unfao_task_ns1")
  out = task$report(data = data_for_unfao, metadata = metadata, path = file)
  out_md = task$report_metadata
  return(task)
}

#iccat_t1nc
iccat_t1nc <- function(con, data, metadata, file){
  
  data_for_iccat = data[data$receiver == "ICCAT",]
  data_for_iccat$receiver = NULL
  reporting_flow = repfishr::reporting_flow$new(
    sender = accessCountryProfileFromDB(con) |> _$country$ISO_3_CODE, 
    sender_type = "country"
  )
  task = reporting_flow$getReceiver("ICCAT")$getTaskDefinitionById("iccat_task_t1nc")
  out = task$report(data = data_for_iccat, metadata = metadata, path = file)
  print(out)
  return(task)
}

#iccat_t2ce
iccat_t2ce <- function(con, data, metadata, file){
  
  data_for_iccat = data[data$receiver == "ICCAT",]
  data_for_iccat$receiver = NULL
  reporting_flow = repfishr::reporting_flow$new(
    sender = accessCountryProfileFromDB(con) |> _$country$ISO_3_CODE, 
    sender_type = "country"
  )
  task = reporting_flow$getReceiver("ICCAT")$getTaskDefinitionById("iccat_task_t2ce")
  
  extra_params = list(
    fishing_zones = {
      country_dir <- sprintf("../calipseo-data/country/%s", reporting_flow$sender$id)
      filename <- file.path(country_dir, "data/fishing_zones.gpkg")
      sf::st_read(filename)
    }
  )
  
  out = task$report(data = data_for_iccat, metadata = metadata, params = extra_params, path = file)
  print(out)
  return(task)
}

#wecafc_t1nc
wecafc_t1nc <- function(con, data, metadata, file){
  
  data_for_wecafc = data[data$receiver == "WECAFC",]
  data_for_wecafc$receiver = NULL
  reporting_flow = repfishr::reporting_flow$new(
    sender = accessCountryProfileFromDB(con) |> _$country$ISO_3_CODE, 
    sender_type = "country"
  )
  task = reporting_flow$getReceiver("WECAFC")$getTaskDefinitionById("dcrf_task_I.2")
  out = task$report(data = data_for_wecafc, metadata = metadata, path = file)
  return(task)
}

#iotc_f1rc
iotc_f1rc <- function(con, data, metadata, file){
  
  data_for_iotc = data[data$receiver == "IOTC",]
  data_for_iotc$receiver = NULL
  reporting_flow = repfishr::reporting_flow$new(
    sender = accessCountryProfileFromDB(con) |> _$country$ISO_3_CODE, 
    sender_type = "country"
  )
  task = reporting_flow$getReceiver("IOTC")$getTaskDefinitionById("iotc_form_f1rc")
  out = task$report(data = data_for_iotc, metadata = metadata, path = file)
  print(out)
  return(task)
}

#iotc_f3ce
iotc_f3ce <- function(con, data, metadata, file){
  
  data_for_iotc = data[data$receiver == "IOTC",]
  data_for_iotc$receiver = NULL
  reporting_flow = repfishr::reporting_flow$new(
    sender = accessCountryProfileFromDB(con) |> _$country$ISO_3_CODE, 
    sender_type = "country"
  )
  task = reporting_flow$getReceiver("IOTC")$getTaskDefinitionById("iotc_form_f3ce")
  
  extra_params = list(
    fishing_zones = {
      country_dir <- sprintf("../calipseo-data/country/%s", reporting_flow$sender$id)
      filename <- file.path(country_dir, "data/fishing_zones.gpkg")
      sf::st_read(filename)
    }
  )
  
  out = task$report(data = data_for_iotc, metadata = metadata, params = extra_params, path = file)
  print(out)
  return(task)
}
