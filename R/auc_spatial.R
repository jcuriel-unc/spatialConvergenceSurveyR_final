#' Spatial convergence scorer
#' 
#' This function takes the output of the spatial_percentilR function (the non-simplified/unrounded merged data)
#' and creates a 0 - 1 score on how well the data converges with the expected population. 1 is the best, 
#' 0 is the worst 
#' 
#' @param dataset The output of the spatial_percentilR (the non-simplified/unrounded merged data). Will check to 
#' ensure that the following fields are present: wtd_ptile_r, diff_surv_w_abs, diff_surv_uw_abs, 
#' diff_surv_wo, diff_surv_uwo. 
#' @return A vector with the weighted and unweighted spatial convergence scores of the survey data. The first 
#' value is derived from the weighted data, and the second from the unweighted. Also an input in the gini ploters 
#' }
#' 
#' @export
#' @examples 
#' dfM <- spatialConvergenceSurveyR::ces20oh
#' coverage_oh_turnout <- spatial_percentilR(dfM = dfM, state_field ="OH", weight_field = "vvweight_post",
#' srvy_geog_field = "inputzip", census_geog_field = "zcta", census_pop_field = "value", year=2020,  
#' poptype="turnout")
#' 
#' census_complete_data <- coverage_oh_turnout[[2]]
#' auc_vec_oh_turnout = auc_spatial(census_complete_data) # DescTools is supporting pkg
#'
#'

auc_spatial <- function(dataset){
  if("wtd_ptile_r" %in% colnames(dataset)){
    print("percentile field present; proceeding")
  }else{
    stop("wtd_ptile_r not in data set")
  }
  if("diff_surv_w_abs" %in% colnames(dataset)){
    print("difference from weighted data detected; proceeding")
  }else{
    stop("diff_surv_w_abs not in data set")
  }
  if("diff_surv_uw_abs" %in% colnames(dataset)){
    print("difference from unweighted data detected; proceeding")
  }else{
    stop("diff_surv_uw_abs not in data set")
    
  }
  ### check for the area over
  if("diff_surv_wo" %in% colnames(dataset)){
    print("difference from weighted data detected; proceeding")
  }else{
    stop("diff_surv_wo not in data set")
  }
  if("diff_surv_uwo" %in% colnames(dataset)){
    print("difference from unweighted data detected; proceeding")
  }else{
    stop("diff_surv_uwo not in data set")
    
  }
  
  # So let's do the area of each 
  surv_area_under <- AUC(x=dataset$census_state_prop,
                         y=dataset$diff_surv_w,method="trapezoid")
  
  ## raw area under 
  raw_area_under <- AUC(x=dataset$census_state_prop,
                        y=dataset$diff_surv_uw,
                        method="trapezoid")
  
  ### apply the abs survey here 
  survey_area_abs <- AUC(x=dataset$census_state_prop,
                         y=dataset$diff_surv_w_abs,
                         method="trapezoid")
  
  ### apply the abs val here
  raw_area_abs <- AUC(x=dataset$census_state_prop,
                      y=dataset$diff_surv_uw_abs,
                      method="trapezoid")
  
  ### ok, now lets do the area for the empirical 
  emp_area_under <- AUC(x=dataset$census_state_prop,
                        y=dataset$census_state_prop,method="trapezoid") # this is greater, good. 
  
  t_coverage=1 - round(surv_area_under/emp_area_under,3) # rescale so values close to 1 indicate near complete overlap
  t_coverage_raw=1 - round(raw_area_under/emp_area_under,3) #
  
  #### Edit: adding in area over 
  surv_area_over <- AUC(x=dataset$census_state_prop,
                        y=dataset$diff_surv_wo,method="trapezoid")
  
  ## raw area under 
  raw_area_over <- AUC(x=dataset$census_state_prop,
                       y=dataset$diff_surv_uwo,
                       method="trapezoid")
  
  ### ok, now lets do the area for the empirical 
  emp_area_over <- AUC(x=dataset$census_state_prop,
                       y=dataset$census_state_prop,method="trapezoid") 
  ## over stats 
  # t_coverage_over=1 - round(surv_area_over/emp_area_over,3) # rescale so values close to 1 indicate near complete overlap
  # t_coverage_raw_over=1 - round(raw_area_over/emp_area_over,3) #
  
  
  ### Let's do subtraction for oveall 
  # t_coverage=1 - round(surv_area_under/emp_area_under,3) - round(surv_area_over/emp_area_over,3) # rescale so values close to 1 indicate near complete overlap
  # t_coverage_raw=1 - round(raw_area_under/emp_area_under,3) - round(raw_area_over/emp_area_over,3)#
  
  t_coverage = 1 - round(survey_area_abs/emp_area_over,3)
  t_coverage_raw= 1 - round(raw_area_abs/emp_area_over,3)
  
  ### create vector of 
  coverage_vec = c(t_coverage,t_coverage_raw)
  return(coverage_vec)
  
}
