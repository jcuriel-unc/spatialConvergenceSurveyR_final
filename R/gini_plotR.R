#' Spatial convergence Gini ploter
#' 
#' This function takes the output of the spatial_percentilR function (the non-simplified/unrounded merged data)
#' and AUC spatial score and produces a directional plot of the deviation between the true distribution 
#' (the 45 degree line) and the actual. Output is a ggplot. 
#' 
#' @param dataset The output of the spatial_percentilR (the non-simplified/unrounded merged data). Will check to 
#' ensure that the following fields are present: wtd_ptile_r, diff_surv_w_abs, diff_surv_uw_abs, 
#' diff_surv_wo, diff_surv_uwo. 
#' @param coverage_vec the output of the auc_spatial function of the weighted and unweighted spatial 
#' convergence scores. 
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
#' gini_plotR(census_complete_data, auc_vec_oh_turnout)
#'


gini_plotR <- function(dataset, coverage_vec){
  df_under = subset(dataset, area_under == 1)
  df_under_raw = subset(dataset, area_under_raw == 1)
  ### over area 
  df_over = subset(dataset, area_over == 1)
  df_over_raw = subset(dataset, area_over_raw == 1)
  
  ### now lets do the plot with geom_ribbon of the areas subtracted 
  cols <- c("Census"="darkred","Weighted"="darkgreen", "Unweighted"="magenta", "Diff. from weighted"="grey30",
            "Diff. from unweighted"="grey80")
  gini_plot = ggplot() + 
    geom_line(dataset, mapping= aes(x=census_state_prop, y=census_state_prop,color="Census"), lwd=1.1) +
    geom_ribbon(df_under,mapping= aes(ymin=survey_state_prop,ymax=census_state_prop,
                                      xmin=min(census_state_prop),xmax=max(census_state_prop),
                                      x=census_state_prop,y=census_state_prop,fill="Diff. from weighted"), alpha=0.4) +
    geom_ribbon(df_under_raw,mapping= aes(ymin=raw_state_prop,ymax=census_state_prop,
                                          xmin=min(census_state_prop),xmax=max(census_state_prop),
                                          x=census_state_prop,y=census_state_prop,fill="Diff. from unweighted"), alpha=0.4) +
    ##area over 
    geom_ribbon(df_over,mapping= aes(ymin=census_state_prop,ymax=survey_state_prop,
                                     xmin=min(census_state_prop),xmax=max(census_state_prop),
                                     x=census_state_prop,y=survey_state_prop,fill="Diff. from weighted, over"), alpha=0.4) +
    geom_ribbon(df_over_raw,mapping= aes(ymin=census_state_prop,ymax=raw_state_prop,
                                         xmin=min(census_state_prop),xmax=max(census_state_prop),
                                         x=census_state_prop,y=raw_state_prop,fill="Diff. from unweighted, over"), alpha=0.4) + 
    
    geom_line(dataset, mapping=aes(x=census_state_prop, y=survey_state_prop,color="Weighted"), lwd=1.1) + 
    geom_line(dataset, mapping=aes(x=census_state_prop, y=raw_state_prop,color="Unweighted"), lwd=1.1) + 
    theme_minimal() +
    labs(title="Equitability in geographic sampling", x="Population percentile",
         y="Population percentile", 
         color="Year",fill="Year") + 
    scale_color_manual(name="Legend",values=cols) + 
    scale_fill_manual(name="Legend", values=cols) +
    geom_text(mapping=aes(x=0.15, y=0.8), label=paste0("Overlap w/weighted = ", sep="\n",round(coverage_vec[1],3))) +
    geom_text(mapping=aes(x=0.15, y=0.5), label=paste0("Overlap w/unweighted = ", sep="\n",round(coverage_vec[2],3))) 
  
  # return 
  return(gini_plot)
}
