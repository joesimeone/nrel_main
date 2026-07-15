
#' Purpose:
#'    Pull down indoor and outdoor ResStock data from NREL / NLR's
#'    s3 bucket and store into shared duckdb file on one drive for 
#'    heat study team.
#' 
#'   Code provides function build file paths to connect to different 
#'   parts of the hive partition at 
#'    #"s3://oedi-data-lake/nrel-pds-building-stock/end-use-load-profiles-for-us-building-stock/2025/resstock_amy2018_release_1/timeseries_individual_buildings/by_state/"

#'   Code pulls Pennsylvania data and stores it into pa table:
#'     1. Annual metadata for a specific simulation upgrade - this code pulls version 0 base case
#'          Table name: "pa.pa_annual"
#'     2. Actual weather files used in the energyPlus simulations - this code pulls PA Counties,
#'        2018
#'          Table name: "pa.pa_amy_outdoor_weath"
#'     3. Indoor simulation time series - Pulls a variety of simulated values related to indoor 
#'        temperature 
#'          Table name: pa.pa_v0_indoor_env
#' =====================================================================

library(duckdb)
library(tidyverse)
library(glue)

shared_path <- 'C:/Users/js5466/OneDrive - Drexel University/heat_study_resstock'
con <- dbConnect(duckdb(), glue('{shared_path}/resstock_src.duckdb'))

dbExecute(con, "CREATE SCHEMA IF NOT EXISTS pa")

# Enable HTTP filesystem and S3 support
dbExecute(con, "INSTALL httpfs")
dbExecute(con, "LOAD httpfs")

# Public bucket — anonymous access
dbExecute(con, "SET s3_region = 'us-west-2'")
dbExecute(con, "SET s3_access_key_id = ''")
dbExecute(con, "SET s3_secret_access_key = ''")


 #"s3://oedi-data-lake/nrel-pds-building-stock/end-use-load-profiles-for-us-building-stock/2025/resstock_amy2018_release_1/timeseries_individual_buildings/by_state/"

#' Build Paths to the NREL bucket for a specific state and data version
build_nrel_paths <- function(ver = NULL, state, nrel_path, extension = '*.parquet'){

 
  if (!is.null(ver)){
  ver_string <- paste0('upgrade=', ver, '/')} else{

    ver_string <- NULL

  }
  
  st_string <- paste0('state=', state, '/')


  base_path <- nrel_path

 parquet_path <- 
  paste0(base_path, ver_string, st_string, extension)


  return(parquet_path)

}


metadata_path <-
  "s3://oedi-data-lake/nrel-pds-building-stock/end-use-load-profiles-for-us-building-stock/2025/resstock_amy2018_release_1/metadata_and_annual_results/national/full/parquet/upgrade0.parquet"


build_ts_path <- 
"s3://oedi-data-lake/nrel-pds-building-stock/end-use-load-profiles-for-us-building-stock/2025/resstock_amy2018_release_1/timeseries_individual_buildings/by_state/"

amy_weath_path <-
  "s3://oedi-data-lake/nrel-pds-building-stock/end-use-load-profiles-for-us-building-stock/2025/resstock_amy2018_release_1/weather/"




pa_building_series_path <-
build_nrel_paths(
  state = 'PA',
  ver = '0',
  nrel_path =  build_ts_path

)

pa_weath_path <-
  build_nrel_paths(
    state = 'PA',
    nrel_path = amy_weath_path,
    extension = "*.csv"
  )



#' If we want the schema
# schema <- dbGetQuery(con, sprintf(
#   "DESCRIBE SELECT * FROM read_parquet('%s') LIMIT 0",
#   pa_path
# ))



## =======================================================================
# Get Annual metadata table  -----
## =======================================================================

#' Pulls the national annual metadata parquet (upgrade 0 / base case) and
#' filters to Pennsylvania buildings only.
dbExecute(con, glue("CREATE TABLE pa.pa_annual AS SELECT * FROM '{metadata_path}' WHERE \"in.state\" = 'PA'"))



## =======================================================================
# Get Weather results  -----
## =======================================================================

#' Reads the AMY (Actual Meteorological Year) 2018 weather CSVs for PA counties,
#' aggregates hourly observations to daily summaries of outdoor dry bulb
#' temperature and relative humidity (mean, min, max, range) by county.
pa_sample_weath_query <-
   glue("
CREATE TABLE pa.pa_amy_outdoor_weath AS
SELECT
  CAST(date_time AS DATE) AS date,
  regexp_extract(filename, 'G[0-9]+') AS county_id,

  ---- Outdoor dry bulb
  AVG(\"Dry Bulb Temperature [°C]\") AS daily_mean_outdoor_drybuld_temp,
  MIN(\"Dry Bulb Temperature [°C]\") AS daily_min_outdoor_drybuld_temp,
  MAX(\"Dry Bulb Temperature [°C]\") AS daily_max_outdoor_drybuld_temp,
  MAX(\"Dry Bulb Temperature [°C]\") - MIN(\"Dry Bulb Temperature [°C]\") AS daily_range_outdoor_drybuld_temp,

  ---- Rel Humidity (%)
  AVG(\"Relative Humidity [%]\") AS daily_mean_rel_humidity,
  MIN(\"Relative Humidity [%]\") AS daily_min_rel_humidity,
  MAX(\"Relative Humidity [%]\") AS daily_max_rel_humidity,
  MAX(\"Relative Humidity [%]\") - MIN(\"Relative Humidity [%]\") AS daily_range_rel_humidity

FROM read_csv('{pa_weath_path}', filename = true)
GROUP BY date, county_id
ORDER BY county_id, date
")


tictoc::tic()
dbExecute(con, pa_sample_weath_query)
tictoc::toc()

## =======================================================================
# Daily Indoor Temperature variables -----
## =======================================================================
#' For the state chosen in the URL, derive daily values of indoor and modeled 
#' outdoor temperature 


#' Reads the hourly indoor environment time series for PA buildings (upgrade 0)
#' and aggregates to daily summaries per building. Includes indoor temperature,
#' operative temperature, dewpoint, relative humidity, modeled outdoor drybulb/
#' wetbulb/RH, and cooling/heating loads (mean, min, max, range for each).
pa_sample_query <- glue("
CREATE TABLE pa.pa_v0_indoor_env AS
SELECT
  bldg_id,
  day(timestamp) AS day,
  MONTH(timestamp) AS month,
  YEAR(timestamp)  AS year,
  -- indoor temperature
AVG(\"out.indoor_temperature.conditioned_space..c\")                    AS mean_daily_indoor_temp,
MIN(\"out.indoor_temperature.conditioned_space..c\")                    AS min_daily_indoor_temp,
MAX(\"out.indoor_temperature.conditioned_space..c\")                    AS max_daily_indoor_temp,
MAX(\"out.indoor_temperature.conditioned_space..c\") - MIN(\"out.indoor_temperature.conditioned_space..c\") AS range_daily_indoor_temp,


AVG(\"out.indoor_operative_temperature.conditioned_space..c\")                    AS mean_daily_op_indoor_temp,
MIN(\"out.indoor_operative_temperature.conditioned_space..c\")                    AS min_daily_op_indoor_temp,
MAX(\"out.indoor_operative_temperature.conditioned_space..c\")                    AS max_daily_op_indoor_temp,
MAX(\"out.indoor_operative_temperature.conditioned_space..c\") - MIN(\"out.indoor_operative_temperature.conditioned_space..c\") AS range_daily_op_indoor_temp,

-- indoor dewpoint
AVG(\"out.indoor_dewpoint_temperature.conditioned_space..c\")           AS mean_daily_indoor_dewpoint,
MIN(\"out.indoor_dewpoint_temperature.conditioned_space..c\")           AS min_daily_indoor_dewpoint,
MAX(\"out.indoor_dewpoint_temperature.conditioned_space..c\")           AS max_daily_indoor_dewpoint,
MAX(\"out.indoor_dewpoint_temperature.conditioned_space..c\") - MIN(\"out.indoor_dewpoint_temperature.conditioned_space..c\") AS range_daily_indoor_dewpoint,

-- indoor relative humidity
AVG(\"out.indoor_relative_humidity.conditioned_space..percentage\")     AS mean_daily_indoor_rh,
MIN(\"out.indoor_relative_humidity.conditioned_space..percentage\")     AS min_daily_indoor_rh,
MAX(\"out.indoor_relative_humidity.conditioned_space..percentage\")     AS max_daily_indoor_rh,
MAX(\"out.indoor_relative_humidity.conditioned_space..percentage\") - MIN(\"out.indoor_relative_humidity.conditioned_space..percentage\") AS range_daily_indoor_rh,

-- outdoor drybulb
AVG(\"out.outdoor_air_drybulb_temp..c\")                                AS mean_daily_outdoor_drybulb_temp_m,
MIN(\"out.outdoor_air_drybulb_temp..c\")                                AS min_daily_outdoor_drybulb_temp_m,
MAX(\"out.outdoor_air_drybulb_temp..c\")                                AS max_daily_outdoor_drybulb_temp_m,
MAX(\"out.outdoor_air_drybulb_temp..c\") - MIN(\"out.outdoor_air_drybulb_temp..c\") AS range_daily_outdoor_drybulb_temp_m,

-- outdoor wetbulb
AVG(\"out.outdoor_air_wetbulb_temp..c\")                                AS mean_daily_outdoor_wetbulb_temp_m,
MIN(\"out.outdoor_air_wetbulb_temp..c\")                                AS min_daily_outdoor_wetbulb_temp_m,
MAX(\"out.outdoor_air_wetbulb_temp..c\")                                AS max_daily_outdoor_wetbulb_temp_m,
MAX(\"out.outdoor_air_wetbulb_temp..c\") - MIN(\"out.outdoor_air_wetbulb_temp..c\") AS range_daily_outdoor_wetbulb_temp_m,

-- outdoor relative humidity
AVG(\"out.outdoor_air_relative_humidity..percentage\")                  AS mean_daily_outdoor_rh_m,
MIN(\"out.outdoor_air_relative_humidity..percentage\")                  AS min_daily_outdoor_rh_m,
MAX(\"out.outdoor_air_relative_humidity..percentage\")                  AS max_daily_outdoor_rh_m,
MAX(\"out.outdoor_air_relative_humidity..percentage\") - MIN(\"out.outdoor_air_relative_humidity..percentage\") AS range_daily_outdoor_rh_m,

-- Cooling & Heating Loads 
AVG(\"out.load.cooling.energy_delivered..kbtu\")                  AS mean_daily_cool_load,
MIN(\"out.load.cooling.energy_delivered..kbtu\")                  AS min_daily_cool_load,
MAX(\"out.load.cooling.energy_delivered..kbtu\")                  AS max_daily_cool_load,
MAX(\"out.load.cooling.energy_delivered..kbtu\") - MIN(\"out.load.cooling.energy_delivered..kbtu\") AS range_daily_cool_load,

AVG(\"out.load.cooling.energy_delivered..kbtu\")                  AS mean_daily_cool_load,
MIN(\"out.load.cooling.energy_delivered..kbtu\")                  AS min_daily_cool_load,
MAX(\"out.load.cooling.energy_delivered..kbtu\")                  AS max_daily_cool_load,
MAX(\"out.load.cooling.energy_delivered..kbtu\") - MIN(\"out.load.cooling.energy_delivered..kbtu\") AS range_daily_cool_load





FROM '{pa_building_series_path}'
GROUP BY bldg_id, day, month, year")




tictoc::tic()
dbExecute(con, pa_sample_query)
tictoc::toc()

dbDisconnect(con, shutdown = TRUE)
