#' Prepare metrics-statistics dataframe for reactable table
#'
#' @param regional_data data for all zones
#' @param basin_id the basin id (defaults to NULL)
#' @param region_id the region id (defaults to NULL)
#' @param axis_data the axis data (defaults to NULL)
#' @import dplyr
prepare_zonal_table <- function(regional_data,
                                basin_id = NULL,
                                region_id = NULL,
                                axis_data = NULL) {
  # Define geographical levels ----------------------------------------
  level_types <- c("France (total)", "France")
  level_names <- c("France", "France")
  if (!is.null(basin_id)) {
    level_types <- c(level_types, "Basin (total)", "Basin")
    level_names <- c(level_names, rep(as.character(basin_id), 2))
  }
  if (!is.null(region_id)) {
    level_types <- c(level_types, "Région (total)", "Région")
    level_names <- c(level_names, rep(as.character(region_id), 2))
  }
  selected_scales <- paste(level_types, level_names, sep = "_")

  # Retrieve and select statistics ------------------------------------

  df <- data_get_zonal_distr(
    regional_data,
    level_type = level_types,
    level_name = level_names
  ) |>
    tidyr::unite(
      scale,
      c(level_type, level_name),
      sep = "_"
    ) |>
    dplyr::filter(scale %in% selected_scales) |>
    dplyr::arrange(match(scale, selected_scales))

  # Simplify scale names -----------------------------------------------
  df <- df |>
    dplyr::mutate(
      name = dplyr::case_when(
        grepl("^France", scale) ~ "France",
        grepl("^Basin", scale) ~ "Bassin",
        grepl("^Région", scale) ~ "Région",
        scale == "Axe" ~ "Axe",
        .default = scale
      )
    ) |>
    dplyr::select(-scale)

  return(df)
}

#' #' Compute quantiles for a numeric vector
#' #' @param x numeric vector for which quantiles are to be computed
#' #' @return a list of quantiles (0%, 2.5%, 25%, 50%, 75%, 97.5%, 100%) rounded to 2 decimal places
#' compute_quantiles <- function(x) {
#'   quantiles <- quantile(x, probs = c(0, 0.025, 0.25, 0.5, 0.75, 0.975, 1), na.rm = TRUE)
#'   as.list(round(as.numeric(quantiles), 2))  # Return only the values, rounded to 2 decimals
#' }


#' Compute the quantiles and average for each numeric column in a data frame
#' @param datanum data with only numeric columns
#  @return data with 8 columns for each metric in the input table (average and 7 quantiles)
turn_to_quantiles <- function(data){
  quantile_names <- c("min", "025", "25", "50", "75", "975", "max")
  purrr::map_dfc(names(data), \(metric) {
    x <- data[[metric]]
    quantiles <- stats::quantile(
      x,
      probs = c(0, 0.025, 0.25, 0.5, 0.75, 0.975, 1),
      na.rm = TRUE,
      names = FALSE
    )
    tibble::as_tibble_row(
      stats::setNames(
        c(round(mean(x, na.rm = TRUE), 2), quantiles),
        paste0(metric, "_", c("avg", quantile_names))
      )
    )
  })
}

#' Compute data with average and distribution-list columns
#' @param datanum data with only numeric columns
#  @return data with average and distribution-list columns
turn_to_distr <- function(datanum){
  metrics <- unique(sub("_avg$", "", grep("_avg$", names(datanum), value = TRUE)))
  purrr::map_dfc(metrics, \(metric) {
    distr_cols <- paste0(metric,
                         c("_min", "_025", "_25", "_50","_75", "_975", "_max"))
    tibble::tibble(
      !!paste0(metric, "_avg") := datanum[[paste0(metric, "_avg")]],
      !!paste0(metric, "_distr") := purrr::map(
        seq_len(nrow(datanum)),
        \(i) as.numeric(datanum[i, distr_cols])
      )
    )
  })
}


#' Summarise axis data
#' @param axis_data the axis data (all segments)
#' @export
summarise_axis_data=function(axis_data) {
  descriptive_vars <- axis_data |>
    sf::st_drop_geometry() |>
    dplyr::mutate(level_type="Axe",
                  strahler=max(strahler))|>
    dplyr::select(level_type,
                  level_name=toponyme,
                  strahler=strahler,
                  toponyme=toponyme,
                  axis=axis,
                  gid_region)  |>
    unique()
  data(metric_info)
  numeric_vars <- axis_data %>%
    dplyr::select(contains("measure"),
                  any_of(metric_info$metric_name)) %>%
    unique() |>
    sf::st_drop_geometry() %>%
    na.omit()
  # Compute the average and quantiles for each numeric variable
  axis_stats <- numeric_vars |>
    turn_to_quantiles() |>
    turn_to_distr()
  summarised_axis_data=cbind(descriptive_vars |> select(name=level_name),
                             descriptive_vars,
                             axis_stats)
  return(summarised_axis_data)
}

#' Summarise axis data
#' @param axis_data the axis data (all segments)
#' @export
summarise_regional_data=function(regional_data) {
  descriptive_vars <- regional_data |>
    dplyr::select(name,level_type, level_name, strahler)
  summarised_regional_data=regional_data |>
    dplyr::select(ends_with("avg"),
                  ends_with("_min"),
                  ends_with("_025"),
                  ends_with("_25"),
                  ends_with("_50"),
                  ends_with("_75"),
                  ends_with("_975"),
                  ends_with("_max")) |>
    turn_to_distr()
  summarised_regional_data=cbind(descriptive_vars,
                                 summarised_regional_data)
  return(summarised_regional_data)
}

#' Create reactable table for metrics-statistics
#' @param summary_axis_data the summarised (to 1 row) axis data
#' @param summary_regional_data the summarised regional_data (avg,distr)
#' @param vars metric names to be included in table
#' @param strahler_sel selected Strahler order, default is 0 which represents an aggregate of the whole entity
#' @param scale_name can be either "region" or "selection". Defaults to "selection"
#' @importFrom reactable colDef reactable
#' @importFrom sparkline sparkline
#'
#' @return reactable table with variables and sparklines
#'
#' @examples
#' create_analysis_table(df, vars = c("crops_pc", "dense_urban_pc", "dense_urban"))
create_analysis_table <- function(summary_axis_data, summary_regional_data, vars, scale_name = "selection") {
    # Calculate axis descriptors
    df_all=dplyr::bind_rows(summary_axis_data|>
                              dplyr::select(any_of(colnames(summary_regional_data))),
                            summary_regional_data)
  # if(scale_name=="selection"){
  #   df=df |>
  #     dplyr::mutate(condition=level_type=="Axe"|r)
  #     dplyr::filter(level_type %in%)
  # }

  # # default and only France-scale stats
  # if (is.null(basin_id) & is.null(region_id) & is.null(axis_data)) {
  #   filter <- c("France (total)_France", "France_France")
  # }
  columns_list <- list(
    name = colDef(name = scale_name,
                  width = 130,
                  style = list(fontWeight = "bold"),
                  sticky = "left"),
    strahler = colDef(name = "Ordre Strahler",
                      width = 85,
                      align = "right",
                      style = list(fontWeight = "italic"),
                      sticky = "left")
  )

  # deactivate showing of column when only whole region-aggregated values are selected (strahler==0)
  if (length(unique(df_all[df_all$name != "Axe",]$strahler)) == 1 && unique(df_all[df_all$name != "Axe",]$strahler) == 0) {
      columns_list$strahler$show = FALSE
  }

  # rename strahler column, filter metrics
  # dfvars <- df[c("name","strahler", paste0(vars,"_avg"), paste0(vars,"_distr"))] |>
  #   mutate(strahler = if_else(strahler == 0, "tous", as.character(strahler)))

  # get names of metrics
  data(metric_info)
  metric_names <- setNames(metric_info$metric_title, metric_info$metric_name)

  # Add column definitions dynamically based on the selected metrics (vars)
  df_show=df_all |>
    dplyr::select(name,strahler)
  for (i in 1:length(vars)) {
    namevar=vars[i]
    # Define the _avg column
    avg_col_name <- paste0(namevar, "_avg")
    distr_col_name <- paste0(namevar, "_distr")
    df_show=dplyr::bind_cols(df_show,df_all[c(avg_col_name,distr_col_name)])
    columns_list[[avg_col_name]] <- colDef(
      name = metric_names[[namevar]],  # replace column names
      minWidth = 100
    )
    columns_list[[distr_col_name]] <- colDef(
      name = "",  # No name for the sparkline column
      minWidth = 75,
      cell = function(value, index, distr_col_name) {
        sparkline(df_all[[distr_col_name]][[index]], type = "box",
                  chartRangeMin = range(df_all[[distr_col_name]], na.rm = TRUE)[1],
                  chartRangeMax = range(df_all[[distr_col_name]], na.rm = TRUE)[2],
                  raw = TRUE)
      }
    )
  }
  table <- reactable(
    data = df_show ,
    columns = columns_list,
    height = "auto",
    defaultPageSize = 9,
    highlight = TRUE,  # highlight rows on hover
    compact = TRUE,
    pagination = FALSE,
    striped = TRUE
  )
  return(table)
}
