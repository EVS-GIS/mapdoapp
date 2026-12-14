devtools::load_all()
con=db_con(type="dev")
axis_data=data_get_axis_dgos(2000788975, aggregated=FALSE, con)
summarised_axis_data=summarise_axis_data(axis_data)
summarised_regional_data=dplyr::tbl(con,"regional_stats") |>
  dplyr::collect() |>
   summarise_regional_data()

create_analysis_table(
  summary_axis_data=summarised_axis_data,
  summary_regional_data=summarise_regional_data(regional_data),
  vars = c("crops_pc", "dense_urban_pc", "dense_urban"),
  scale_name = "Région")
