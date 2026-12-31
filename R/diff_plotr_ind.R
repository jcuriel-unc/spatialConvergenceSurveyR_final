#' Spatial convergence Gini ploter, horizontal
#' 
#' This function takes the output of the spatial_percentilR function (the non-simplified/unrounded merged data)
#' and AUC spatial score and produces a directional plot of the deviation between the true distribution 
#' (the x-axis at 0) and the actual. Output is a ggplot. 
#' 
#' @param dataset The output of the spatial_percentilR (the non-simplified/unrounded merged data). Will check to 
#' ensure that the following fields are present: wtd_ptile_r, diff_surv_w_abs, diff_surv_uw_abs, 
#' diff_surv_wo, diff_surv_uwo. 
#' @param coverage_vec the output of the auc_spatial function of the weighted and unweighted spatial 
#' convergence scores. 
#' @param x_lim1 The range of the x-axis; defaults to 0 and 1
#' @param y_lim1 The range of the y-axis; defaults to -02 to 0.2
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


diff_plotr <- function(dataset, coverage_vec, x_lim1=c(0,1), y_lim1=c(-0.2,0.2)){
  cols <- c("Weighted"="darkgreen", "Unweighted"="magenta") 
  
  diff_plot = ggplot(dataset, aes(x=census_state_prop)) +
    geom_line(mapping=aes( y=diff_surv_wo_duo,color="Weighted"), lwd=1.1) + 
    geom_line(mapping=aes( y=diff_surv_uwo_duo,color="Unweighted"), lwd=1.1) +
    theme_minimal()  +
    labs(title="Difference from equitable geographic sampling", x="Population percentile",
         y="Population percentile", caption = "Positive values = oversampled, negative values under-sampled") +
    scale_color_manual(name="Legend",values=cols) + 
    geom_text(mapping=aes(x=0.15, y=0.19), label=paste0("Overlap w/weighted = ", sep="\n",round(coverage_vec[1],3))) +
    geom_text(mapping=aes(x=0.15, y=0.14), label=paste0("Overlap w/unweighted = ", sep="\n",round(coverage_vec[2],3))) +
    coord_cartesian(xlim = x_lim1, ylim = y_lim1) +
    geom_hline(yintercept = 0, color = "darkred") + 
    theme(plot.caption = element_text(hjust = 0, size=8))
  
  
  
  
}