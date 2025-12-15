#' descriptive stats by group
#'
#' @param data a dataframe containing the variables to be summarized
#' @param group its a column by which the data is grouped
#' @param vars its a continuous variables on which the stats is calculated
#'
#' @return a dataframe with descriptive stats
#'
#'
#' @importFrom dplyr group_by summarise n tibble
#' @importFrom magrittr %>%
#' @importFrom rlang syms
#' @importFrom purrr map_df
#'
#' @examples
#' descriptive_stats(data.frame(subject=c(1,2,3,4), ARM=c('PLB','HIGH','LOW','LOW'), AGE=c(20,30,40,50)), group=c('ARM'), vars=c('AGE'))
#'
#' @export
descriptive_stats <-  function(data, group=NULL, vars=NULL) {
  # browser()
  group <- rlang::syms(group)

  df <- purrr::map_df(vars, function(.x) {
    data %>% group_by(!!!group) %>%
      summarise(n=n(),
                mean=round(mean(.data[[.x]], na.rm=TRUE),0),
                std=round(sd(.data[[.x]], na.rm=TRUE),1),
                median=median(.data[[.x]], na.rm=TRUE),
                min=min(.data[[.x]], na.rm=TRUE),
                max=max(.data[[.x]], na.rm=TRUE),
                param=.x,
                .groups = "drop"
      )
  }
  )

  if (nrow(df)>0) {
    message('successful')
  }

  return(df)

}
