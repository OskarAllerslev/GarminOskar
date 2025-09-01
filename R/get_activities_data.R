#' get_activities_data
#'
#' @param activity which activity filter wanted
#'
#' @return data
#' @export
#'
get_activities_data <- function(
    activity = NULL
    )
{
  data <- Activities <- read_csv("data/Activities.csv",
                                    col_types = cols(`Avg HR` = col_double(),
                                                               `Max HR` = col_double(), `Aerobic TE` = col_double(),
                                                               `Avg Bike Cadence` = col_double(),
                                                               `Moving Time` = col_double()))

  if (!is.null(activity)) {
    data <- data %>%
      dplyr::filter(data$`Activity Type` == activity)
  } else {
    return(data)
  }
  return(data)
}
