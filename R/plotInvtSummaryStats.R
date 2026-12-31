#' @include getInvtSummaryStats.R
#'
#' @title plotInvtSummaryStats: Plot invertebrate summary stats for annual reports.
#'
#' @import ggplot2
#' @importFrom tidyr pivot_longer
#' @importFrom dplyr mutate n_distinct
#'
#' @description This function produces a 3x3 faceted plot for the six metrics for
#' the invertebrate summary stats filtered on park, site, season.
#'
#' @param data The dataset for plotting.
#'
#' @param park Filter on park code. Can select more than one. Valid inputs:
#' \itemize{
#' \item{"all":}{Includes all parks in the network}
#' \item{"ARPO":}{Arkansas Post NM only}
#' \item{"BUFF":}{Buffalo NR only}
#' \item{"CUVA":}{Guyahoga Valley NP only}
#' \item{"EFMO":}{Effigy Mounds NM only}
#' \item{"GWCA":}{George Washington Carver NM only}
#' \item{"HEHO":}{Herbert Hoover NHS only}
#' \item{"HOME":}{Homestead NHP only}
#' \item{"HOCU":}{Hopewell Culture NHP}
#' \item{"HOSP":}{Hot Springs NP only}
#' \item{"LIBO":}{Lincoln Boyhood NM only}
#' \item{"OZAR":}{Ozark NSR only}
#' \item{"OZRS":}{Dont know?}
#' \item{"PERI":}{Pea Ridge NMP only}
#' \item{"PIPE":}{Pipestone NM only}
#' \item{"TAPR":}{Tallgrass Prairie NP only}
#' \item{"WICR":}{Wilson's Creek NB only}
#' }
#'
#' @param site Filter on LocationID. Can select more than one. Valid inputs match
#' sites sampled at Invt sampling locations (e.g. BUFFRMINVEBM01)
#'
#' @param season Numeric. Filter on years based on Season. Default is all years.
#'
#' @param facet_scales Specify whether facet axes should be fixed (all the same)
#' or "free_y" (default), "free_x" or "free" (both).
#'
#' @examples
#' \dontrun{
#'
#' # RUN IMPORT AND GET COUNT DATA FIRST:
#' importData(instance = "local", path = db_path, name = "HTLNInvert3.9.5.accdb")
#' data <- getInvtCounts()
#'
#' # This function can be run on data from getInvtCounts() or getInvtSummaryStats()
#'
#' # Plot data for BUFFMINVEBM01 at BUFF for all years
#' plotInvtSummaryStats(park = "BUFF", site = "BUFFMINVEBM01")
#'
#' # Plot data for WICARAQUBUG01 at WICR for 2010-2020
#' plotInvtSummaryStats(park = "WICR", site = "WICARAQUBUG01", season = 2010:2020)
#'
#' }
#'
#' @return Returns a panel of plots for the invertebrate metrics collected each year
#' in the data frame.
#'
#' @export
#'
plotInvertSummaryStats <- function(data, park = "all", site = "all",
                                   season = 2007:format(Sys.Date(), "%Y"),
                                   facet_scales = "free_y"){

  # Bug handling ----

  ## is dataframe
  stopifnot(is.data.frame(data) == TRUE)

  ## park handling
  park_list <-  c("ARPO", "BUFF", "CUVA", "EFMO",
                  "GWCA", "HEHO", "HOME", "HOCU",
                  "HOSP", "LIBO", "OZAR", "OZRS",
                  "PERI", "PIPE", "TAPR", "WICR")

  if(identical(park, "all")){park <- park_list} else {park <- match.arg(park,
                                                                        choices = park_list,
                                                                        several.ok = TRUE)}

  ## season handling
  stopifnot(class(season) %in% c("numeric", "integer"), season >= 2007)

  ## facet_scales
  facet_scales <- match.arg(facet_scales, c("fixed", "free", "free_y", "free_x"))

  # Compiling data for plotting ----

  # Checking which dataset was given

  ## columns needed
  cols_stats <- c("ept_ratio_mean", "ept_ratio_sd", "ept_richness_mean",
                  "ept_richness_sd", "H_mean", "H_sd", "J_mean", "J_sd",
                  "taxa_richness_sd", "taxa_richness_mean", "hbi_mean", "hbi_sd")

  if(!any(names(data) %in% cols_stats)) {
    # if count data was used
    sum_stats <- getInvtSummaryStats(data = data)
  } else {
    # if summary stats were already calculated
    sum_stats <- data
  }

 # Filtering ----

  ## park
  sum_stats1 <- sum_stats[sum_stats$Park %in% park,]

  ## plot name
  ## site handling
  site_list <- sort(unique(sum_stats1$LocationID))

  if(identical(site, "all")){site <- site_list} else {site <- match.arg(site,
                                                                        choices = site_list,
                                                                        several.ok = TRUE)}

  sum_stats2 <- sum_stats1[sum_stats1$LocationID %in% site,]

  ## season
  sum_stats3 <- sum_stats2[sum_stats2$Season %in% season,]

  if(nrow(sum_stats3) == 0){
    stop("Combination of sites and years returned a data frame with no records.")}

  ## pivoting data
  sum_stats_long <- sum_stats3 |>
    # pivoting
    tidyr::pivot_longer(cols = c(ept_ratio_mean:hbi_sd),
                        names_to = c("param",
                                     ".value"),
                        names_pattern = "(.*)_(mean|sd)$") |>
    dplyr::mutate(param = forcats::fct_relevel(param,
                                               c("taxa_richness",
                                                 "ept_richness",
                                                 "H",
                                                 "hbi",
                                                 "ept_ratio",
                                                 "J")))

  # Setting up plots
  y_lab <- "Site Mean"
  x_lab <- "Year"

  site <- unique(sum_stats_long$LocationID)

  # Create plot ----
  plot <- ggplot(data = sum_stats_long,
                 aes(x = Season,
                     y = mean,
                     color = if(dplyr::n_distinct(LocationID) > 1) LocationID)) +
    geom_point() +
    geom_line() +
    labs(x = x_lab,
         y = y_lab,
         color = "Site",
         alt = paste("The EPT ratio and richness, shannon diversity and evenness, HBI, and taxa richness for ",
                     site)) +
    facet_wrap(~param,
               scales = facet_scales,
               labeller = as_labeller(c("ept_ratio" = "EPT Ratio",
                                        "ept_richness" = "EPT Richness",
                                        "H" = "Shannon Diversity",
                                        "hbi" = "HBI",
                                        "J" = "Shannon Evenness",
                                        "taxa_richness" = "Taxa Richness"))) +
    geom_errorbar(aes(ymin = mean - sd,
                      ymax = mean + sd)) +
    theme_bw()

  plot
}
