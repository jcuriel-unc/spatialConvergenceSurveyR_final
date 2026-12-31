#' Spatial survey dataframe percentiler
#' 
#' This function merges survey data with the appropriately named ZIP code and state onto master ZIP code data by 
#' state with elections returns data (from the Redistricting Data Hub) for the years 2020 and 2024. 
#' 
#' @param dfM The survey data frame, which ought to include unique observations and a string padded zip code field
#' @param state_field The state postal code (or US for the nation at large), all upper case 
#' @param weight_field The string/text name of the field of the weight field from the survey data. 
#' @param srvy_geog_field The string/text name of the column with the ZIP code, string padded data for the 
#' survey data. Defaults to inputzip
#' @param census_geog_field The string/text name for the five digit zip code field within the Census data 
#' (now auto read in). Defaults to zcta. 
#' @param census_pop_field The string/text name for the weighted percentile field to compare teh survey data 
#' against. Note, given updates, should remain "value". 
#' @param year A numeric field (2020 or 2024) from which to subset data to compare against election results, using
#' RDH data. Note, as of package upload, California 2024 data is missing. 
#' @param poptype A string of one of the following: "dem","gop","turnout","genpop". By specifying, will subset
#' the spatial data to one of the following populations to compare the survey data against. Note, the survey data 
#' should be subsetted to the appropriate data of interest already, before feeding into the function. 
#' @return A list with two data frame objects:'census_merge2','census_merge1'. These comprise a simplified/rounded
#' merged data frame of survey data onto the database (census_merge2) and the non-simplified/unrounded merged data
#' (census_merge1). These in turn will be used to feed into the functions of auc_spatial, gini_plotR, geog_slicR, 
#' etc. 
#' }
#' 
#' @export
#' @examples 
#' dfM <- spatialConvergenceSurveyR::ces20oh
#' coverage_oh_turnout <- spatial_percentilR(dfM = dfM, state_field ="OH", weight_field = "vvweight_post",
#' srvy_geog_field = "inputzip", census_geog_field = "zcta", census_pop_field = "value", year=2020,  
#' poptype="turnout")
#'
#'

spatial_percentilR <- function(dfM = dfM, state_field ="", weight_field = "psweight",
                               srvy_geog_field = "inputzip", census_geog_field = "zcta", 
                               census_pop_field = "value", year=2020,  poptype=c("dem","gop","turnout","genpop") ){
  colnames(dfM)[colnames(dfM)==srvy_geog_field] <- "inputzip" #ensure easy to use name
  
  if(state_field==""){
    stop("State postal code not specified.")
  }
  
  if(state_field != "US"){
    census_table <- spatialConvergenceSurveyR::stacked_state_ptile
    census_table <- census_table[census_table$state_po %in% state_field,]
  }else if(state_field=="US"){
    census_table <- spatialConvergenceSurveyR::total_us_ptile_20_24
  }
  
  ### Also, will need to allow the subset based on pop here.
  name_field = paste0("wtd_ptile_",poptype, substr(year,3,4))
  
  ### now subset based upon this 
  census_table <- subset(census_table, field == name_field)
  colnames(census_table)[colnames(census_table)=="zcta_total_pop"] <- "zcta_pop_orig"
  
  ## reanme fields 
  colnames(dfM)[colnames(dfM)==weight_field] <- "psweight"
  colnames(dfM)[colnames(dfM)==srvy_geog_field] <- "inputzip"
  
  
  ## set index 
  dfM$person_id = seq.int(1,to=nrow(dfM), by=1)

  # subset the fields of interest 
  # dfM_sub <- dfM[,c("person_id","inputzip","psweight" )]
  dfM_sub <- subset(dfM, select=c(person_id, inputzip, psweight) )
  #print(head(dfM_sub$psweight,10))
  
  # print(head(dfM_sub,10))
  ### get the indicator for raw number 
  dfM_sub$raw_n <- 1
  
  
  
  ### now let's collapse the dm by weight ; do period followed by double brackets to call the field of interest
  dfM_sub_col <- dfM_sub %>% 
    group_by(inputzip) %>% 
    dplyr::summarise(survey_pop = sum(psweight, na.rm=T), raw_pop=sum(raw_n))
  # as of right here, get the weighted pop by zip codes PRESENT, and the raw number present. This in turn 
  # will be merged onto the census data. 
  
  ### now merge 
  census_merge1 <- merge(census_table, dfM_sub_col, by.x=census_geog_field, by.y="inputzip", all.x=T)
  # now rename the field 
  colnames(census_merge1)[colnames(census_merge1)==census_pop_field] <- "zcta_total_pop"
  
  # sort by pop specified. 
  census_merge1 <- census_merge1 %>% 
    arrange(zcta_total_pop)
  
  ### now assign 0 to empty obs for the survey data. Therefore, where there are technically people, they will not
  # be assigned as having sampled no one there. 
  census_merge1$survey_pop[is.na(census_merge1$survey_pop)==T]<-0
  census_merge1$raw_pop[is.na(census_merge1$raw_pop)==T]<-0
  
  ### ensure that the field is used for the round 
  
  ### round the ptiles 
  census_merge1$wtd_ptile_r <- round(census_merge1[['zcta_total_pop']], 2)
  
  
  #### Change: let's just do all of this with the uncollapsed numbers 
  # get running cumulative ; the key indices for the plotting 
  ## census pop
  census_merge1$cumul_zcta_pop = cumsum(census_merge1$zcta_total_pop)
  
  # weighted survey pop
  census_merge1$cumul_surv_pop = cumsum(census_merge1$survey_pop)
  
  # raw unweighted survey pop
  census_merge1$cumul_raw_pop = cumsum(census_merge1$raw_pop)
  
  
  ## now find the y-axis prop; this will give us the pct for a given point 
  census_merge1$survey_state_prop = (census_merge1$cumul_surv_pop/sum(census_merge1$survey_pop))
  census_merge1$census_state_prop = (census_merge1$cumul_zcta_pop/sum(census_merge1$zcta_total_pop))
  census_merge1$raw_state_prop = (census_merge1$cumul_raw_pop/sum(census_merge1$raw_pop))
  
  # so the summary of summary(census_merge1$diff_surv_w) with neg values suggests that the most will be over 
  # the line. Why? 
  # note 2026-10-27: So I think the issue is that we ought to not be plotting the cumulative, but the proportion 
  # that ought to be in an individual cell; that ought to allow us to find the expected v actual, and allow for more 
  # to go under. 
  # do the above under the "duo" components 
  
  # so I think we will want to keep most of this the same, but we will add in a new field that is unbound, 
  # and then the ; actually, it is survey_state_prop and raw_state_prop that's plotted 
  
  ### ok, so here let's find the diff, which we will plot ; 
  census_merge1$diff_surv_w <- census_merge1$census_state_prop - census_merge1$survey_state_prop
  print(paste0("Median of diff field is: ",round(median(census_merge1$diff_surv_w), 4)))
  census_merge1$diff_surv_w[census_merge1$diff_surv_w < 0] <- 0
  
  # now for unweighted 
  census_merge1$diff_surv_uw <- census_merge1$census_state_prop - census_merge1$raw_state_prop
  census_merge1$diff_surv_uw[census_merge1$diff_surv_uw < 0] <- 0
  
  ### create indicator variable for purpose of plotting the gap as a shaded area 
  census_merge1$area_under <- 0
  census_merge1$area_under[(census_merge1$census_state_prop >= census_merge1$survey_state_prop)] <- 1
  
  # now raw 
  census_merge1$area_under_raw <- 0
  census_merge1$area_under_raw[(census_merge1$census_state_prop >= census_merge1$raw_state_prop)] <- 1
  
  ##### edit on 2026-12-08: adding in absolute value; should make it easier to calculate as per the gini coef 
  # for the weighted data 
  census_merge1$diff_surv_w_abs <- abs(census_merge1$census_state_prop - census_merge1$survey_state_prop)
  
  # for the raw data 
  census_merge1$diff_surv_uw_abs <- abs(census_merge1$census_state_prop - census_merge1$raw_state_prop)
  
  
  ############# Edit on 2026-09-03: adding in area over curve. 
  ### ok, so here let's find the diff, which we will plot 
  census_merge1$diff_surv_wo <- census_merge1$survey_state_prop - census_merge1$census_state_prop
  census_merge1$diff_surv_wo[census_merge1$diff_surv_wo < 0] <- 0
  
  # now for unweighted 
  census_merge1$diff_surv_uwo <- census_merge1$raw_state_prop - census_merge1$census_state_prop
  census_merge1$diff_surv_uwo[census_merge1$diff_surv_uwo < 0] <- 0
  
  ### create indicator variable for purpose of plotting the gap as a shaded area 
  census_merge1$area_over <- 0
  census_merge1$area_over[(census_merge1$census_state_prop <= census_merge1$survey_state_prop)] <- 1
  
  # now raw 
  census_merge1$area_over_raw <- 0
  census_merge1$area_over_raw[(census_merge1$census_state_prop <= census_merge1$raw_state_prop)] <- 1
  
  ### Let's add in a duo field; just allow it to vary across. 
  census_merge1$diff_surv_wo_duo <- census_merge1$survey_state_prop - census_merge1$census_state_prop
  census_merge1$diff_surv_uwo_duo <- census_merge1$raw_state_prop - census_merge1$census_state_prop
  
  # so the benefit is that with the above and below, we will be able to show how these relate to the stat of the 
  # AUC, above and over the line. Let's add these into the plot, as of 2026-10-27
  
  census_merge1$diff_surv_wo_ind = (census_merge1$survey_pop/sum(census_merge1$survey_pop)) - 
    (census_merge1$zcta_total_pop/sum(census_merge1$zcta_total_pop))
  # now the unweighted 
  census_merge1$diff_surv_uwo_ind = (census_merge1$raw_pop/sum(census_merge1$survey_pop)) - 
    (census_merge1$zcta_total_pop/sum(census_merge1$zcta_total_pop))
  
  
  ### ok, so we probably want to collapse here. That way, we can have more obs of interest. Won't have it by 
  # zcta, but will for percentile; why don't we also consider just grouping by the empirical version? Standardize? 
  census_merge2 <- census_merge1 %>%
    arrange(zcta_total_pop) %>% 
    group_by(wtd_ptile_r) %>% 
    summarize(zcta_total_pop=sum(zcta_total_pop, na.rm=T), 
              survey_pop = sum(survey_pop, na.rm=T),
              raw_pop=sum(raw_pop))
  
  # get running cumulative ; the key indices for the plotting 
  ## census pop
  census_merge2$cumul_zcta_pop = cumsum(census_merge2$zcta_total_pop)
  
  # weighted survey pop
  census_merge2$cumul_surv_pop = cumsum(census_merge2$survey_pop)
  
  # raw unweighted survey pop
  census_merge2$cumul_raw_pop = cumsum(census_merge2$raw_pop)
  
  
  ## now find the y-axis prop
  census_merge2$survey_state_prop = (census_merge2$cumul_surv_pop/sum(census_merge2$survey_pop))
  census_merge2$census_state_prop = (census_merge2$cumul_zcta_pop/sum(census_merge2$zcta_total_pop))
  census_merge2$raw_state_prop = (census_merge2$cumul_raw_pop/sum(census_merge2$raw_pop))
  
  # so the summary of summary(census_merge2$diff_surv_w) with neg values suggests that the most will be over 
  # the line. Why? 
  
  # so I think we will want to keep most of this the same, but we will add in a new field that is unbound, 
  # and then the ; actually, it is survey_state_prop and raw_state_prop that's plotted 
  
  ### ok, so here let's find the diff, which we will plot ; 
  census_merge2$diff_surv_w <- census_merge2$census_state_prop - census_merge2$survey_state_prop
  census_merge2$diff_surv_w[census_merge2$diff_surv_w < 0] <- 0
  
  # now for unweighted 
  census_merge2$diff_surv_uw <- census_merge2$census_state_prop - census_merge2$raw_state_prop
  census_merge2$diff_surv_uw[census_merge2$diff_surv_uw < 0] <- 0
  
  ### create indicator variable for purpose of plotting the gap as a shaded area 
  census_merge2$area_under <- 0
  census_merge2$area_under[(census_merge2$census_state_prop >= census_merge2$survey_state_prop)] <- 1
  
  # now raw 
  census_merge2$area_under_raw <- 0
  census_merge2$area_under_raw[(census_merge2$census_state_prop >= census_merge2$raw_state_prop)] <- 1
  
  
  ############# Edit on 2026-09-03: adding in area over curve. 
  ### ok, so here let's find the diff, which we will plot 
  census_merge2$diff_surv_wo <- census_merge2$survey_state_prop - census_merge2$census_state_prop
  census_merge2$diff_surv_wo[census_merge2$diff_surv_wo < 0] <- 0
  
  # now for unweighted 
  census_merge2$diff_surv_uwo <- census_merge2$raw_state_prop - census_merge2$census_state_prop
  census_merge2$diff_surv_uwo[census_merge2$diff_surv_uwo < 0] <- 0
  
  ### create indicator variable for purpose of plotting the gap as a shaded area 
  census_merge2$area_over <- 0
  census_merge2$area_over[(census_merge2$census_state_prop <= census_merge2$survey_state_prop)] <- 1
  
  # now raw 
  census_merge2$area_over_raw <- 0
  census_merge2$area_over_raw[(census_merge2$census_state_prop <= census_merge2$raw_state_prop)] <- 1
  
  ## Edit on 2026-10-27: adding in the ind duo version to census merge 2 
  census_merge2$diff_surv_wo_ind = (census_merge2$survey_pop/sum(census_merge2$survey_pop)) - 
    (census_merge2$zcta_total_pop/sum(census_merge2$zcta_total_pop))
  # now the unweighted 
  census_merge2$diff_surv_uwo_ind = (census_merge2$raw_pop/sum(census_merge2$survey_pop)) - 
    (census_merge2$zcta_total_pop/sum(census_merge2$zcta_total_pop))
  
  ### adding in the abs diff here
  # for the weighted data 
  census_merge2$diff_surv_w_abs <- abs(census_merge2$census_state_prop - census_merge2$survey_state_prop)
  
  # for the raw data 
  census_merge2$diff_surv_uw_abs <- abs(census_merge2$census_state_prop - census_merge2$raw_state_prop)
  
  
  ### now return the object 
  both_obj = list(census_merge2,census_merge1)
  names(both_obj) <- c('census_merge2','census_merge1')
  return(both_obj)
  
  
}

