#' @title getHigherTaxon: applies the higher taxon rule to the output from getInvtCounts function.
#'
#' @importFrom dplyr setdiff filter n
#' @importFrom tidyselect all_of
#'
#' @description This function applies the higher taxon rule to the output of getInvtCounts. That is, it checks for missing data in either genus or family for samples that were not able to be identified fully.
#'
#' @param data The dataframe for applying the higher taxon rule.
#'
#' @examples
#' \dontrun{
#'
#' library(HTLNaquatics)
#'
#' data <- getInvtCounts()
#'
#' getHigherTaxon(data)
#'
#' }
#'
#' @returns Returns a data frame where the higher taxon rule has been applied.
#'

getHigherTaxon <- function(data){

  # Bug handling

  ## Checking data structure
  col_names <- c("LocationID",
                 "Park",
                 "Season",
                 "RiffleNo",
                 "Replicate",
                 "Order",
                 "Family",
                 "Genus",
                 "TaxonCode")

  df_cols <- colnames(data)

  missing_cols <- setdiff(col_names, df_cols)

  if(length(missing_cols) > 0) {
    stop("Missing the following columns for higher taxon rule corrections: ",
         paste0(missing_cols,
                collapse = ", "))
  }

  ## grouping columns
  cols <- c("LocationID",
            "Season",
            "RiffleNo",
            "Replicate")

  # genus check
  data1 <- data |>
    dplyr::filter(!(dplyr::n() > 1 & is.na(Genus) & any(!is.na(Genus))),
                  .by = dplyr::all_of(c(cols,
                                        "Family")))

  # family check
  data2 <- data1 |>
    dplyr::filter(!(dplyr::n() > 1 & is.na(Family) & any(!is.na(Family))),
                  .by = dplyr::all_of(c(cols,
                                        "Order")))

  return(data2)

}
