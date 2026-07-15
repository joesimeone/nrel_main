#' PURPOSE: Join NREL / NLR ResStock indoor simulations to 
#' outdoor weather in Pennsylvania. Results stored in the 
#' clean table schema: 
#' 
#'    Access by dplyr::tbl(con_source, clean.pa_daily_time_series)
#' ==========================================================

library(tidyverse)
library(duckdb)

shared_path <- 'C:/Users/js5466/OneDrive - Drexel University/heat_study_resstock'
con_source <- dbConnect(duckdb(), glue::glue('{shared_path}/resstock_src.duckdb'))

dbExecute(con_source, "CREATE SCHEMA IF NOT EXISTS clean")


dbListTables(con_source)

pa_outdoor <-
  tbl(con_source, 'pa.pa_amy_outdoor_weath')

pa_indoor_sim <-
  tbl(con_source, 'pa.pa_v0_indoor_env') 

pa_bld_info <-
  tbl(con_source, 'clean.pa_housing_metadata') |> 
  select(bldg_id, in.county, in.county_name)


#' ==================================================================
#' Join indoor daily simulation data & outdoor county weather -------
#' ==================================================================

join_query <- 
pa_indoor_sim |> 
mutate(
    date = make_date(year, month, day)
  ) |>
left_join(
  pa_bld_info, by = join_by(bldg_id)
) |> 
left_join(
  pa_outdoor,
  by = join_by(date, in.county == county_id)
) |> 
mutate(
    dow = wday(date),
    astro_season = case_when(
      (month == 1) | (month == 2) | (month == 3 & day <= 19) ~ "WINTER",
      (month == 12 & day >= 21) ~ "WINTER",
      (month == 3 & day >= 20) |
        (month == 4) |
        (month == 5) |
        (month == 6 & day <= 19) ~
        "SPRING",
      (month == 6 & day >= 20) |
        (month == 7) |
        (month == 8) |
        (month == 9 & day <= 21) ~
        "SUMMER",
      (month == 9 & day >= 22) |
        (month == 10) |
        (month == 11) |
        (month == 12 & day <= 20) ~
        "FALL"
    )
  ) |> 
  dbplyr::sql_render()



# Execute Query ----------------------------------------------------------

join_query_fin <-
  str_glue('CREATE table clean.pa_daily_time_series AS {join_query}')


dbExecute(con_source, join_query_fin)
  

