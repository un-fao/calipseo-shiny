###Artfish estimates
artfish_estimates <- function(con,
                            year = NULL, month = NULL,
                            effort = NULL, effort_source = c("fisher_interview", "boat_counting", "household_interview"),
                            active_vessels = NULL, active_vessels_strategy = NULL, 
                            active_days = NULL,
                            landings = NULL, 
                            census_typology = NULL,
                            minor_strata = NULL, progress_fn = NULL){
  
  effort_source = match.arg(effort_source)
  if(is.null(active_vessels)) active_vessels=accessArtfishA(con,year,month)
  if(is.null(census_typology)) census_typology=accessArtfishA2(con,year,month)
  if(is.null(effort)) effort = switch(effort_source,
    "fisher_interview" = accessArtfishB1(con,year,month),
    "boat_counting" = accessArtfishB2(con,year,month),
    "household_interview" = accessArtfishB3(con,year,month)
  )
  if(is.null(active_days))active_days=accessArtfishC(con,year,month)
  if(is.null(landings))landings=accessArtfishD(con,year,month)
  
  estimate <- artfishr::compute_report(
    effort = effort,
    effort_source = effort_source,
    active_vessels = active_vessels,
    active_vessels_strategy = active_vessels_strategy,
    census_typology = census_typology,
    active_days = active_days,
    landings = landings,
    minor_strata = minor_strata,
    progress_fn = progress_fn
  )
  
  return(estimate)
  
}

###artfish_estimates_explorer
artfish_estimates_explorer <- function(pool, refresh, progress_fn = NULL){
  
  ref_effort_survey_type <- reactive({
    refresh() #ensure we fetch DB data only on refresh
    getCountryParam(pool, "EFFSURVTYPE")
  })
  minor_strata <- reactive({
    refresh() #ensure we fetch DB data only on refresh
    getCountryParam(pool, "FDI_MINORSTRATA")
  })
  
  effort_source<-NULL
  if(startsWith(ref_effort_survey_type(),"INTERVIEW")) effort_source <- "fisher_interview"
  if(ref_effort_survey_type()=="VESSELCOUNT") effort_source <- "boat_counting"
  if(ref_effort_survey_type()=="HHINTERVIEW") effort_source<- "household_interview"
  
  
  #active_vessels
  active_vessels_strategy <-"latest"
  active_vessels = reactive({
    refresh() #ensure we fetch DB data only on refresh
    accessArtfishA(pool)
  })
  #census_typology
  census_typology = NULL
  if(effort_source == "household_interview") census_typology = reactive({
    refresh() #ensure we fetch DB data only on refresh
    accessArtfishA2(pool)
  })
  #effort
  effort <- NULL
  if(effort_source=="fisher_interview") effort <- reactive({
    refresh() #ensure we fetch DB data only on refresh
    accessArtfishB1(pool)
  })
  if(effort_source=="boat_counting") effort <- reactive({
    refresh() #ensure we fetch DB data only on refresh
    accessArtfishB2(pool)
  })
  if(effort_source=="household_interview") effort <- reactive({
    refresh() #ensure we fetch DB data only on refresh
    accessArtfishB3(pool)
  })
  #active days
  active_days = reactive({
    refresh() #ensure we fetch DB data only on refresh
    periods = accessEffortSurveyPeriods(pool)
    do.call(rbind,lapply(1:nrow(periods), function(i){
      accessArtfishC(pool, year = periods[i,]$year, month = periods[i,]$month)
    }))
  })
  #landings
  landings = reactive({
    refresh() #ensure we fetch DB data only on refresh
    accessArtfishD(pool)
  })
  
  #compute artfish estimates
  compute_srv <- artfishr::artfish_shiny_computation_server(
    "compute_artfish",
    refresh = refresh,
    effort = effort,
    effort_source = reactive({ effort_source }),
    active_vessels = active_vessels,
    active_vessels_strategy = reactive({ active_vessels_strategy }),
    census_typology = reactive({ census_typology }),
    active_days = active_days,
    landings = landings,
    minor_strata = minor_strata,
    progress_fn = progress_fn
  )
  
  return(compute_srv)
  
}

###Artfish year summary
artfish_year_summary<-function(data,target_year=NULL,variable,value, value_fun = sum, levels=NULL){
  
  if(!is.null(target_year)){
    data<-subset(data,year==target_year)
  }
  
  accuracy<-mean(data$overall_accuracy,na.rm=T)

  summary<-data
  
  if(!is.null(levels)){
    summary<-summary |>filter(!!sym(variable)%in%levels)
  }
  
  summary<-summary |>
    select(!!sym(variable),month,!!sym(value)) |>
    group_by(!!sym(variable),month) |>
    dplyr::summarise(!!value:=value_fun(!!sym(value),na.rm=T)) |>
    dplyr::mutate(month=sprintf('%02d',month),
           !!variable:= as.character(!!sym(variable))) |>
    ungroup() |> 
    complete(nesting(!!sym(variable)),month=c("01","02","03","04","05","06","07","08","09","10","11","12")) |>
   bind_rows(group_by(.,!!sym(variable)) |>
               dplyr::summarise(!!value:=sum(!!sym(value),na.rm=T)) |>
               dplyr::mutate(month='Total')) |>
   bind_rows(group_by(.,month) |>
               dplyr::summarise(!!value:=sum(!!sym(value),na.rm=T)) |>
               dplyr::mutate(!!variable:='Total')) |>
   pivot_wider(names_from = month, values_from = !!sym(value)) |>
   select(!!sym(variable),`01`,`02`,`03`,`04`,`05`,`06`,`07`,`08`,`09`,`10`,`11`,`12`,"Total")
             
  rank<-summary |>
    select(!!sym(variable),Total) |>
    filter(!!sym(variable)!="Total") |>
    dplyr::mutate(rank=rank(-Total)) |>
    dplyr::mutate(percent=Total/sum(Total)) |>
    arrange(-percent) |>
    dplyr::mutate(cum_percent=cumsum(percent)) |>
    select(!!sym(variable),rank,Total,percent,cum_percent)
             
  return(list(accuracy=accuracy,summary=summary,rank=rank))
             
}

