#' @title Stacked state ZIP code data set
#' @description A long data set with all of the ZIP codes in the U.S. - aggregated to the state level - 
#'  with percentile scores for the populations of interest.  
#' @format A data frame with 619651 rows and 12 variables:
#' \describe{
#'   \item{\code{zcta}}{character 5-digit ZIP code}
#'   \item{\code{ruccName}}{character Name of the rural-urban designation for a given ZIP code}
#'   \item{\code{ZIPName}}{character General name of the ZIP code}
#'   \item{\code{pop20}}{double Census population for the ZIP code}
#'   \item{\code{afact}}{double Overlap between the ZIP code and the metro designation; pluralistic assignment}
#'   \item{\code{state_po}}{character State postal code, upper case}
#'   \item{\code{rucc23}}{double Numeric metro designation code}
#'   \item{\code{zcta_total_pop}}{double ZIP code population}
#'   \item{\code{field}}{character Type of data stacked within the data set. Includes some of the raw data, 
#'   along with percentile. Within the spatial percentiler function, these will be subsetted to the percentiles 
#'   of interest. The fields are as follows: 
#'   "VAP_MOD20" - voting age pop for 2020; "gop20" - Republican presvote, 2020; "dem20" - Democratic presvote 2020;
#'   "other20" - other presvote 2020; "VAP_MOD24" - voting age pop for 2024;         
#'  "gop24" - Republican presvote, 2024; "dem24" - Democratic presvote 2024; "other24"  - other presvote 2024; 
#'  "pres_turnout20" - total presidential turnout, 2020;      "dem20_pct" - Democratic 2020 vote share; 
#'    "pres_turnout24"  - total presidential turnout, 2024; "dem24_pct"  - Democratic 2020 vote share;
#'   "wtd_ptile_genpop" - percentile score for general total population; 
#'   "wtd_ptile_turnout20" - percentile score for general total turnout 2020; 
#'    "wtd_ptile_dem20"  -   percentile score for Democratic vote total, 2020;
#' "wtd_ptile_gop20" -  percentile score for Republican vote total, 2020; 
#'    "wtd_ptile_turnout24" -  percentile score for general total turnout 2024;
#'     "wtd_ptile_dem24" -   percentile score for Democratic vote total, 2024; 
#'    "wtd_ptile_gop24" - -  percentile score for Republican vote total, 2020; }
#'   \item{\code{value}}{double The statistic/value of interest for a given field}
#'   \item{\code{year}}{double Year of interest, 2020 or 2024}
#'   \item{\code{type_field}}{character Indicator for type of field, either supporting or percentile} 
#'}
#' @details DETAILS
"total_us_ptile_20_24"