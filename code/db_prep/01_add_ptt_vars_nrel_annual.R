#' Purpose:
#'   This code creates a set of additional variables from NREL / NLR's 
#'   ResStock data to match up with Chima's housing prototype variables. 
#'   These variables were selected as the most relevant to indoor temperature 
#'   to be used in his simulations. 
#' 
#'   Stores table in a table schema called clean:
#'   Access like:
#' 
#'   dplyr::tbl(con, "clean.pa_housing_metadata")
#' =============================================================

library(tidyverse)
library(duckdb)

shared_path <- 'C:/Users/js5466/OneDrive - Drexel University/heat_study_resstock'
con_source <- dbConnect(duckdb(), glue::glue('{shared_path}/resstock_src.duckdb'))

dbExecute(con_source, "CREATE SCHEMA IF NOT EXISTS clean")

nrel_dat <- tbl(con_source, sql("SELECT * FROM pa.pa_annual"))


## ----------------------------------------------------------------------------=
# Derived Variables ----
## ----------------------------------------------------------------------------=
nrel_cleaning <-
  nrel_dat %>%
  collect() %>%
  mutate(
    x_year_broad = case_when(
      `in.vintage_acs` == '<1940' ~ 'Before 1940',
      `in.vintage_acs` %in% c('1940-59', '1960-79') ~ '1940 - 1980',
      TRUE ~ 'After 1980'
    ),
    x_hhtype = case_when(
      `in.geometry_building_type_acs` == 'Single-Family Detached' ~
        'single family detached',
      `in.geometry_building_type_acs` == 'Single-Family Attached' ~
        'single family attached',
      TRUE ~ 'apartment in building with 5+ units'
    ),
    x_hhincome = case_when(
      `in.income` == "<10000" ~ "less than $10,000",

      `in.income` == "10000-14999" ~ "$10,000 to $19,999",
      `in.income` == "15000-19999" ~ "$10,000 to $19,999",

      `in.income` == "20000-24999" ~ "$20,000 to $29,999",
      `in.income` == "25000-29999" ~ "$20,000 to $29,999",

      `in.income` == "30000-34999" ~ "$30,000 to $39,999",
      `in.income` == "35000-39999" ~ "$30,000 to $39,999",

      `in.income` == "40000-44999" ~ "$40,000 to $49,999",
      `in.income` == "45000-49999" ~ "$40,000 to $49,999",

      `in.income` == "50000-59999" ~ "$50,000 to $59,999",
      `in.income` == "60000-69999" ~ "$60,000 to $69,999",
      `in.income` == "70000-79999" ~ "$70,000 to $79,999",

      `in.income` == "80000-99999" ~ "$80,000 to $89,999",

      `in.income` == "100000-119999" ~ "$100,000 to $119,999",

      `in.income` %in%
        c(
          "120000-139999",
          "140000-159999",
          "160000-179999",
          "180000-199999",
          "200000+"
        ) ~
        "$120,000 or more",

      TRUE ~ NA_character_
    ),
    clim_reg = case_when(
      `in.building_america_climate_zone` %in% c('Very Cold', 'Cold') ~
        'Very Cold & Cold',
      `in.building_america_climate_zone` %in% c('Hot-Dry', 'Mixed-Dry') ~
        'Hot-dry & mixed-dry',
      TRUE ~ `in.building_america_climate_zone`
    ),
    x_heatfuel = case_when(
      `in.heating_fuel` %in% c('Other Fuel', 'Propane', "Wood") ~ 'other fuel',
      `in.heating_fuel` == 'None' ~ 'none',
      `in.heating_fuel` == 'Electricity' ~ 'electricity',
      `in.heating_fuel` == 'Natural Gas' ~ 'natural gas'
    )
  ) %>%
  mutate(
    `in.bedrooms` = as.numeric(`in.bedrooms`),
    `in.occupants` = parse_number(`in.occupants`)
  )


## ----------------------------------------------------------------------------=
# Targets ----
## ----------------------------------------------------------------------------=
nrel_cleaning <-
  nrel_cleaning %>%
  mutate(
    wall_r_values = case_when(
      str_detect(`in.insulation_wall`, 'R-') ~
        str_extract(`in.insulation_wall`, 'R-\\d{1,2}'),
      str_detect(`in.insulation_wall`, 'Uninsulated') ~ 'Uninsulated'
    ),
    roof_r_values = case_when(
      str_detect(`in.insulation_roof`, 'R-') ~
        str_extract(`in.insulation_roof`, 'R-\\d{1,2}'),
      str_detect(`in.insulation_roof`, 'Uninsulated') ~ 'Uninsulated'
    ),
    window_panes = case_when(
      str_detect(`in.windows`, 'Double') ~ 'double-pane',
      str_detect(`in.windows`, 'Single') ~ 'single-pane',
      str_detect(`in.windows`, 'Triple') ~ 'triple_pane'
    ),
    infiltration_cats = case_when(
      `in.infiltration` %in% c('10 ACH50', '15 ACH50') ~ '10 or 15 AHC',
      `in.infiltration` %in% c('15 ACH50', '20 ACH50', '25 ACH5O') ~
        '15, 20, 25 AHC',
      `in.infiltration` %in% c('30 ACH50', '40 ACH50') ~ '30 or 40 AHC',
      `in.infiltration` == '50 ACH50' ~ '50 ACH',
      TRUE ~ 'Less than 10'
    ),
    roof_albedo = case_when(
      `in.roof_material` %in% c('Tile, Clay or Ceramic', 'Tile, Concrete') ~
        'High',
      TRUE ~ 'Low'
    ),
    wall_albedo = case_when(
      str_detect(`in.geometry_wall_exterior_finish`, 'Light') ~ 'High',
      str_detect(`in.geometry_wall_exterior_finish`, 'Dark|Medium') ~ 'Low',
      TRUE ~ 'NONE'
    ),
    infiltration_numeric = parse_number(`in.infiltration`),
    cool_setpoint_numeric = parse_number(`in.cooling_setpoint`),
    heat_setpoint_numeric = parse_number(`in.heating_setpoint`),
    r_wall = case_when(
      is.na(`in.insulation_wall`) ~ NA_real_,
      str_detect(`in.insulation_wall`, "Uninsulated") ~ 1,
      TRUE ~ as.numeric(str_extract(`in.insulation_wall`, "(?<=R-)[0-9]+"))
    ),
    r_roof_assembly = case_when(
      is.na(`in.insulation_roof`) ~ NA_real_,
      str_detect(`in.insulation_roof`, "Uninsulated") ~ 0.5,
      str_detect(`in.insulation_roof`, "R-7") ~ 7,
      str_detect(`in.insulation_roof`, "R-13") ~ 13,
      str_detect(`in.insulation_roof`, "R-19") ~ 19,
      str_detect(`in.insulation_roof`, "R-30") ~ 30,
      str_detect(`in.insulation_roof`, "R-38") ~ 38,
      str_detect(`in.insulation_roof`, "R-49") ~ 49,
      TRUE ~ NA_real_
    ),
    r_ceiling = case_when(
      is.na(`in.insulation_ceiling`) ~ NA_real_,
      `in.insulation_ceiling` %in% c("None", "Uninsulated") ~ 0.5,
      str_detect(`in.insulation_ceiling`, "R-7") ~ 7,
      str_detect(`in.insulation_ceiling`, "R-13") ~ 13,
      str_detect(`in.insulation_ceiling`, "R-19") ~ 19,
      str_detect(`in.insulation_ceiling`, "R-30") ~ 30,
      str_detect(`in.insulation_ceiling`, "R-38") ~ 38,
      str_detect(`in.insulation_ceiling`, "R-49") ~ 49,
      TRUE ~ NA_real_
    ),
    attic_type = factor(`in.geometry_attic_type`),
    r_roof_ceiling = case_when(
      attic_type == "Vented Attic" ~ r_ceiling,
      attic_type %in%
        c("Unvented Attic", "Finished Attic or Cathedral Ceilings") ~
        r_roof_assembly,
      attic_type == "None" ~ r_roof_assembly,
      TRUE ~ r_roof_assembly
    )
  )


window_map <- tibble(
  `in.windows` = c(
    "Double, Low-E, Non-metal, Air, M-Gain",
    "Double, Clear, Metal, Air",
    "Double, Clear, Non-metal, Air",
    "Single, Clear, Non-metal",
    "Single, Clear, Metal",
    "Double, Clear, Non-metal, Air, Exterior Clear Storm",
    "Triple, Low-E, Non-metal, Air, L-Gain",
    "Double, Clear, Metal, Air, Exterior Clear Storm",
    "Single, Clear, Non-metal, Exterior Clear Storm",
    "Single, Clear, Metal, Exterior Clear Storm"
  ),
  u_window_ip = c(0.30, 0.50, 0.50, 1.00, 1.00, 0.40, 0.30, 0.40, 0.60, 0.60),
  shgc = c(0.40, 0.65, 0.65, 0.75, 0.75, 0.55, 0.35, 0.55, 0.60, 0.60)
)

nrel_cleaning <-
  nrel_cleaning |>
  left_join(window_map, by = 'in.windows') |>
  mutate(
    wall_alb = case_when(
      str_detect(`in.geometry_wall_exterior_finish`, "Light") ~ 0.60,
      str_detect(`in.geometry_wall_exterior_finish`, "Medium/Dark") ~ 0.30,
      TRUE ~ 0.40
    ),
    roof_alb = case_when(
      str_detect(`in.roof_material`, "Metal") ~ 0.35,
      str_detect(`in.roof_material`, "Tile") ~ 0.40,
      str_detect(`in.roof_material`, "Slate") ~ 0.30,
      str_detect(`in.roof_material`, "Wood Shingles") ~ 0.25,
      str_detect(`in.roof_material`, "Asphalt") ~ 0.20,
      str_detect(`in.roof_material`, "Composition") ~ 0.20,
      TRUE ~ 0.25
    )
  )


## ----------------------------------------------------------------------------=
# Write to DuckDB ----
## ----------------------------------------------------------------------------=
dbWriteTable(
  con_source,
  DBI::Id(schema = 'clean', table = 'pa_housing_metadata'),
  nrel_cleaning,
  overwrite = TRUE
)

dbDisconnect(con_source, shutdown = TRUE)
