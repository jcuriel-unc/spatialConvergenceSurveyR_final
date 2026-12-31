#' Geography/zip code slicer
#' 
#' This function takes the outputs of the spatial_percentilR function and pulls the ZIP codes within a certain range 
#' of percentile scores for comparison 
#' 
#' @param simp_df The output of the spatial_percentilR, simplified. 
#' @param complex_df The output of the spatial_percentilR, the non-simplified/unrounded merged data. 
#' @param pct_low The lower bound for the percentile to pull
#' @param pct_high The upper bound of the percentile to pull
#' @return A data frame subsetted to the ZIP codes of interest 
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
#' census_complete_data_simp <- coverage_oh_turnout[[1]]
#' zip_sub <- geog_slicR(census_complete_data_simp,census_complete_data, pct_low=0.25, pct_high=0.3)
#'
#'

geog_slicR <- function(simp_df, complex_df, pct_low=0.75, pct_high=1){
  # creating the range fields of interest 
  diff_quant = quantile(simp_df$diff_surv_w, seq(pct_low,pct_high,by=0.01))
  pct75 = round(diff_quant[1],3)
  pct100 = round(diff_quant[length(diff_quant)],3)
  # get min and max vals 
  big_diff = subset(simp_df, diff_surv_w >= pct75)
  min_val = min(big_diff$wtd_ptile_r)
  max_val = max(big_diff$wtd_ptile_r)
  # now subset the data from the complex df 
  zctas_undersampled <- subset(complex_df, wtd_ptile_r >= min_val & wtd_ptile_r <= max_val) 
  return(zctas_undersampled)
  
}