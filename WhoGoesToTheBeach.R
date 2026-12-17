# this file is for the code that generates the data for the Who Goes to the Beach project and figures
#
# Configuration (environment variables; see README.md):
#   WGTB_INPUT_DIR   directory containing the input data files (default: "data")
#   WGTB_OUTPUT_DIR  directory where timestamped results folders are written (default: "output")
#   CENSUS_API_KEY   your own Census API key (required)

#Load libraries
library(dplyr)
library(readr)
library(ggplot2)
library(sf)
library(tidycensus)
library(tidyr)
library(matrixStats)

# Toggle GIS export work on or off for each run
export_gis_work <- FALSE

#load data
# Input and output locations are configurable via environment variables
input_dir <- normalizePath(Sys.getenv("WGTB_INPUT_DIR", unset = "data"), mustWork = TRUE)
output_dir <- Sys.getenv("WGTB_OUTPUT_DIR", unset = "output")

# Create a fresh timestamped results folder for each run
run_timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
run_output_dir <- file.path(output_dir, paste0("results_", run_timestamp))
dir.create(run_output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(run_output_dir, "Tables"), recursive = TRUE, showWarnings = FALSE)

message("Reading inputs from: ", input_dir)
message("Writing outputs to: ", normalizePath(run_output_dir))

data=read_csv(file.path(input_dir, "combined_origins_withCountygroups_March2026.csv"))

# Check for rows with invalid or non-numeric year values
invalid_year_rows <- data %>% filter(is.na(as.numeric(year)))

if (nrow(invalid_year_rows) > 0) {
    print("Rows with invalid year values:")
    print(invalid_year_rows)
} else {
    print("No invalid year values found.")
}

#get dataframe of just those invalid rows from data
invaliddata=data %>% filter(is.na(as.numeric(year)))

test=data[1:100,]

#get unique beach names
beaches=unique(data$POI)


#keep only needed Entity_name for project
counties=c(
    "Del_Norte_County_Beaches",
    "Humboldt_County_Beach_Segment",
    "Los_Angeles_County_Beaches",
    "Marin_County_Beaches",
    "Mendocino_County_Beach_Segment",
    "Monterey_County_Beaches",
    "Orange_County_Beaches",
    "San_Francisco_County_Beaches",
    "San_Luis_Obispo_County_Beaches",
    "San_Mateo_County_Beaches",
    "Santa_Barbara_County_Beaches",
    "Santa_Cruz_County_Beaches",
    "Sonoma_County_Beaches",
    "Ventura_County_Beaches",
    "San_Diego_County_Beaches"
)

data2=data %>%
    filter(POI %in% counties)

#see list of counties in data2
unique(data2$POI)

#remove "Beaches" and "Beach_Segment" from countygroup to get county name
data2=data2 %>%
    mutate(county_name = gsub("( Beaches| Beach Segment)", "", POI))

#keep only needed columns
cols=c("cbg","year", "quarter", "foottraffic","county_name")

data3=data2 %>%
    select(all_of(cols))

#collapse to only years not quarters

data4=data3 %>%
    group_by(cbg, year, county_name) %>%
    summarise(foottraffic = sum(foottraffic))

#save as project analysis data
write_csv(data4, file.path(run_output_dir, "data_project_analysis.csv"))

test=data4[1:100,]

#check yearly foot traffic by county
county_foot_traffic=data4 %>%
    group_by(county_name, year) %>%
    summarise(foot_traffic = sum(foottraffic))

#check yearly foot traffic by year
yearly_foot_traffic=data4 %>%
    group_by(year) %>%
    summarise(foot_traffic = sum(foottraffic))

#### Summaries and Figures####

# Overall yearly visit summary will be created below once origin classifications are available.

#mean visits per quarter plot summed across all counties
quarterly_foot_traffic <- data3 %>%
    group_by(quarter,year) %>%
    summarise(foot_traffic = sum(foottraffic))

average_quarterly_foot_traffic <- quarterly_foot_traffic %>%
    group_by(quarter) %>%
    summarise(
        average_foot_traffic = mean(foot_traffic, na.rm = TRUE),
        sd_foot_traffic = sd(foot_traffic, na.rm = TRUE),
        .groups = "drop"
    ) %>%
    mutate(
        average_foot_traffic_millions = round(average_foot_traffic / 1e6, 2),
        sd_foot_traffic_millions = round(sd_foot_traffic / 1e6, 2)
    )


print(average_quarterly_foot_traffic)

write_csv(average_quarterly_foot_traffic, file.path(run_output_dir, "Tables", "average_quarterly_foot_traffic.csv"))


##map for origins#

#create data that sums foot traffic by cbg and year
foot_traffic_by_cbg_year <- data3 %>%
    group_by(cbg, year) %>%
    summarise(foot_traffic = sum(foottraffic), .groups = "drop")

n_years <- foot_traffic_by_cbg_year %>%
  summarise(n_years = n_distinct(year[!is.na(year)])) %>%
  pull(n_years)

if (n_years == 0) {
  stop("No valid years found in foot_traffic_by_cbg_year.")
}

#average foot traffic by cbg across all years
average_foot_traffic_by_cbg <- foot_traffic_by_cbg_year %>%
    group_by(cbg) %>%
    summarise(average_foot_traffic = sum(foot_traffic) / n_years)

#check yealy total from average_foot_traffic_by_cbg 
yearly_total_from_cbg <- average_foot_traffic_by_cbg %>%
    summarise(total_foot_traffic = sum(average_foot_traffic, na.rm = TRUE))

#export as dataset for Kiki
write_csv(average_foot_traffic_by_cbg, file.path(run_output_dir, "average_foot_traffic_by_cbg_2018_2024.csv"))


if (export_gis_work) {
  #bring in cbg GIS data
  cbg_gis <- st_read(file.path(input_dir, "tl_2024_06_bg", "tl_2024_06_bg.shp"))
  test=cbg_gis[1:100,]
  #keep only needed columns
  cbg_gis <- cbg_gis %>%
      select(GEOID, COUNTYFP,geometry)

  #merge foot traffic data with cbg GIS data
  average_foot_traffic_cbg_gis <- cbg_gis %>%
      left_join(average_foot_traffic_by_cbg, by = c("GEOID" = "cbg"))

  #turn geometry to points for mapping
  average_foot_traffic_cbg_gis <- average_foot_traffic_cbg_gis %>%
      st_centroid()

  test=average_foot_traffic_cbg_gis[1:100,]

  #create a about 20km hex grid for California to use as a base for mapping
  # cbg_gis is in NAD83 (degrees); reproject to CA Albers (meters) so cellsize = 20000m works
  cbg_gis_projected <- st_transform(cbg_gis, crs = 3310)
  hex_geom <- st_make_grid(st_as_sfc(st_bbox(cbg_gis_projected)), cellsize = 10000, square = FALSE)
  california_hex_grid <- st_sf(
      hex_id = seq_len(length(hex_geom)),
      geometry = hex_geom
  )
  # reproject hex grid back to match cbg_gis CRS
  california_hex_grid <- st_transform(california_hex_grid, crs = st_crs(cbg_gis))
  #check hex grid how many hexes
  nrow(california_hex_grid)

  #connect foot traffic data to hex grid by spatial join (result has CBG point geometry)
  average_foot_traffic_hex_grid <- st_join(average_foot_traffic_cbg_gis, california_hex_grid, join = st_intersects)
  test=average_foot_traffic_hex_grid[1:100,]

  #sum foot traffic by hex grid cell and year (drop geometry - summarise on plain df)
  average_foot_traffic_hex_grid_summary <- st_drop_geometry(average_foot_traffic_hex_grid) %>%
      group_by(hex_id) %>%
      summarise(foot_traffic = sum(average_foot_traffic, na.rm = TRUE), .groups = "drop")

  #join back to hex grid polygons to get hex geometry for export
  # left_join y must not be sf; use as.data.frame to strip sf class
  average_foot_traffic_hex_grid <- california_hex_grid %>%
      left_join(as.data.frame(average_foot_traffic_hex_grid), by = "hex_id") %>%
      mutate(average_foot_traffic = coalesce(average_foot_traffic, 0))

  #export to see in QGIS as geojson
  st_write(average_foot_traffic_hex_grid, file.path(run_output_dir, "average_foot_traffic_hex_grid.geojson"), delete_dsn = TRUE)
} else {
  message("Skipping GIS export work because export_gis_work = FALSE.")
}

#mean county-level foot traffic
county_yearly_foot_traffic <- data4 %>%
    group_by(county_name, year) %>%
    summarise(foot_traffic = sum(foottraffic, na.rm = TRUE), .groups = "drop")  

mean_county_yearly_foot_traffic <- county_yearly_foot_traffic %>%
    group_by(county_name) %>%
    summarise(mean_foot_traffic = mean(foot_traffic, na.rm = TRUE), .groups = "drop") %>%
    mutate(mean_foot_traffic_millions = round(mean_foot_traffic / 1e6, 2)) %>%
    arrange(desc(mean_foot_traffic_millions))

#arrange North to south
county_order <- c(
    "Del Norte County",
    "Humboldt County",
    "Mendocino County",
    "Sonoma County",
    "Marin County",
    "San Francisco County",
    "San Mateo County",
    "Santa Cruz County",
    "Monterey County",
    "San Luis Obispo County",
    "Santa Barbara County",
    "Ventura County",
    "Los Angeles County",
    "Orange County",
    "San Diego County"
)

mean_county_yearly_foot_traffic <- mean_county_yearly_foot_traffic %>%
    mutate(county_name = factor(county_name, levels = county_order)) %>%
    arrange(county_name)

#bring in county GIS data
county_gis <- st_read(file.path(input_dir, "tl_2024_us_county", "tl_2024_us_county.shp"))
test=county_gis[1:100,]

#cut to CA only
county_gis_ca <- county_gis %>%
    filter(STATEFP == "06") %>%
    select(COUNTYFP,STATEFP,NAMELSAD,GEOID)

#merge foot traffic  data4 with county GIS data

#get COUNTYFP from cbg in data4 by taking first 5 characters of cbg
data4 <- data4 %>%
    mutate(county_fips = substr(cbg, 1, 5))
test=data4[1:100,]

data_county_origins <- data4 %>%
    left_join(county_gis_ca, by = c("county_fips" = "GEOID"))

test=data_county_origins[1:100,]

#get unique STATEFP values in data_county_origins
unique(data_county_origins$STATEFP)
unique(data_county_origins$NAMELSAD)

#save county origins data for later use
#drop any geometry columns if they exist before saving as CSV
data_county_origins <- data_county_origins %>%
    select(-geometry)
write_csv(data_county_origins, file.path(run_output_dir, "data_county_origins.csv"))

#if NAMELSAD is NA, replace with Out of State
data_county_origins <- data_county_origins %>%
    mutate(NAMELSAD = ifelse(is.na(NAMELSAD), "Out of State", NAMELSAD))
test=data_county_origins[1:100,]
unique(data_county_origins$NAMELSAD)

#get rid of cbg dimension 
data_county_origins_yearly <- data_county_origins %>%
    group_by(county_name,NAMELSAD, year) %>%
    summarise(foot_traffic = sum(foottraffic, na.rm = TRUE), .groups = "drop")

unique(data_county_origins_yearly$NAMELSAD)
unique(data_county_origins_yearly$county_name)

#save
write_csv(data_county_origins_yearly, file.path(run_output_dir, "yearly_foot_traffic_county_origin_2018_2024.csv"))

# Restrict downstream demographic and DAC analyses to California-origin visitation only
ca_origin_cbg_lookup <- data_county_origins %>%
    filter(STATEFP == "06", NAMELSAD != "Out of State") %>%
    distinct(cbg)

if (nrow(ca_origin_cbg_lookup) == 0) {
    stop("No California-origin block groups were identified for demographic and DAC analyses.")
}

ca_foot_traffic_by_cbg_year <- foot_traffic_by_cbg_year %>%
    filter(cbg %in% ca_origin_cbg_lookup$cbg)

average_foot_traffic_by_cbg <- average_foot_traffic_by_cbg %>%
    filter(cbg %in% ca_origin_cbg_lookup$cbg)

if (nrow(average_foot_traffic_by_cbg) == 0) {
  stop("No California-origin visitor block groups remained after filtering.")
}

# Create an overall yearly summary with total visits, visits from California, and visits from outside California
visits_per_year_overall_table <- data_county_origins_yearly %>%
    filter(!is.na(suppressWarnings(as.numeric(year)))) %>%
    mutate(year = as.integer(suppressWarnings(as.numeric(year)))) %>%
    group_by(year) %>%
    summarise(
        visit_total = sum(foot_traffic, na.rm = TRUE),
        visits_from_ca = sum(foot_traffic[NAMELSAD != "Out of State"], na.rm = TRUE),
        visits_from_outside_ca = sum(foot_traffic[NAMELSAD == "Out of State"], na.rm = TRUE),
        .groups = "drop"
    ) %>%
    arrange(year) %>%
    mutate(
        visit_total = as.integer(visit_total),
        visits_from_ca = as.integer(visits_from_ca),
        visits_from_outside_ca = as.integer(visits_from_outside_ca)
    )

average_row <- visits_per_year_overall_table %>%
    summarise(
        year = "Average",
        visit_total = mean(visit_total, na.rm = TRUE),
        visits_from_ca = mean(visits_from_ca, na.rm = TRUE),
        visits_from_outside_ca = mean(visits_from_outside_ca, na.rm = TRUE)
    ) %>%
    mutate(
        across(c(visit_total, visits_from_ca, visits_from_outside_ca), ~ round(.x, 1))
    )

visits_per_year_overall_table <- visits_per_year_overall_table %>%
    mutate(year = as.character(year)) %>%
    bind_rows(average_row)

print(visits_per_year_overall_table)

write_csv(visits_per_year_overall_table, file.path(run_output_dir, "Tables", "visits_per_year_overall.csv"))

### --- County Visitation Summary Table --- ###
# Calculate mean and sd for each county, in millions
#remove _ from county_name and "Beaches" and "Segment" and "Beach"
county_yearly_foot_traffic <- data_county_origins_yearly %>%
    mutate(county_name = gsub("_", " ", county_name),
           county_name = gsub(" Beaches", "", county_name),
           county_name = gsub(" Segment", "", county_name),
           county_name = gsub(" Beach", "", county_name))

county_totals <- county_yearly_foot_traffic %>%
    group_by(county_name,year) %>%
    summarise(
        visits_millions = sum(foot_traffic, na.rm = TRUE) / 1e6
    )

county_stats= county_totals %>%
    group_by(county_name) %>%
    summarise(
        mean_visits_millions = round(mean(visits_millions, na.rm = TRUE), 2),
        sd_visits_millions = round(sd(visits_millions, na.rm = TRUE), 2)
    )
    
# Calculate proportions and visitor breakdowns by origin
proportion_table <- county_yearly_foot_traffic %>%
    group_by(county_name) %>%
    summarise(
        total = sum(foot_traffic, na.rm = TRUE),
        within_county = sum(foot_traffic[NAMELSAD == county_name], na.rm = TRUE),
        other_ca = sum(foot_traffic[NAMELSAD != county_name & NAMELSAD != "Out of State"], na.rm = TRUE),
        out_of_state = sum(foot_traffic[NAMELSAD == "Out of State"], na.rm = TRUE),
        visits_from_ca = sum(foot_traffic[NAMELSAD != "Out of State"], na.rm = TRUE),
        visits_from_outside_ca = sum(foot_traffic[NAMELSAD == "Out of State"], na.rm = TRUE)
    ) %>%
    mutate(
        prop_within_county = within_county / total,
        prop_other_ca = other_ca / total,
        prop_out_of_state = out_of_state / total,
        prop_visits_from_ca = visits_from_ca / total,
        prop_visits_from_outside_ca = visits_from_outside_ca / total
    )


# Arrange counties north to south using county_order
final_table <- county_stats %>%
    left_join(proportion_table, by = "county_name") %>%
    mutate(county_name = factor(county_name, levels = county_order)) %>%
    arrange(county_name) %>%
    select(
        County = county_name,
        `Total Visits per Year (mean, millions)` = mean_visits_millions,
        `SD (millions)` = sd_visits_millions,
        `Visits from CA` = visits_from_ca,
        `Visits from Outside CA` = visits_from_outside_ca,
        `Proportion Within County` = prop_within_county,
        `Proportion Other CA County` = prop_other_ca,
        `Proportion Outside California` = prop_out_of_state,
        `Proportion Visits from CA` = prop_visits_from_ca,
        `Proportion Visits from Outside CA` = prop_visits_from_outside_ca
    )


# Print and save
print(final_table)
write_csv(final_table, file.path(run_output_dir, "Tables", "county_visitation_summary.csv"))

# --- Sankey Diagram ---
# Prepare the county-origin flow data used for the Sankey plot
sankey_data <- data_county_origins_yearly %>%
    group_by(county_name, NAMELSAD) %>%
    summarise(
        average_foot_traffic_millions = mean(foot_traffic, na.rm = TRUE) / 1e6,
        .groups = "drop"
    ) %>%
    filter(!is.na(county_name), !is.na(NAMELSAD))

# Install and load networkD3 if not already installed
if (!require(networkD3)) install.packages("networkD3")
library(networkD3)

# Prepare nodes and links for Sankey
# Source: county of origin (NAMELSAD), Target: beach county (county_name)


# Sankey: all counties on both sides (origins and destinations), but only keep destination counties with >0 incoming flow
incoming_totals <- sankey_data %>%
    group_by(county_name) %>%
    summarise(total_incoming = sum(average_foot_traffic_millions, na.rm = TRUE)) %>%
    filter(total_incoming > 0)
valid_dest_counties <- sort(unique(incoming_totals$county_name))
valid_origin_counties <- sort(unique(sankey_data$NAMELSAD))
all_counties <- sort(unique(c(valid_origin_counties, valid_dest_counties)))
format_label <- function(x) gsub(" ", "\n", x) # add line breaks for more space
nodes <- data.frame(
    name = c(
        format_label(paste0(valid_origin_counties, " (Origin)")),
        format_label(paste0(valid_dest_counties, " (Beach)"))
    ),
    group = c(rep("Origin", length(valid_origin_counties)), rep("Beach", length(valid_dest_counties))),
    stringsAsFactors = FALSE
)


# Map names to node indices for new node list, using the same formatting as in nodes
get_node_id <- function(x, suffix) {
    formatted <- format_label(paste0(x, suffix))
    match(formatted, nodes$name) - 1
}

# Only keep links where the destination county is valid (has >0 incoming)
links <- sankey_data %>%
    filter(county_name %in% valid_dest_counties) %>%
    mutate(
        source = get_node_id(NAMELSAD, " (Origin)"),
        target = get_node_id(county_name, " (Beach)")
    ) %>%
    select(source, target, value = average_foot_traffic_millions, group = county_name)

# Create Sankey diagram
library(htmlwidgets)
colorJS <- 'd3.scaleOrdinal(["#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf"]);'


sankey <- sankeyNetwork(
    Links = links,
    Nodes = nodes,
    Source = "source",
    Target = "target",
    Value = "value",
    NodeID = "name",
    fontSize = 18, # larger font for more space
    nodeWidth = 50, # wider nodes for clarity
    sinksRight = TRUE,
    LinkGroup = "group",
    NodeGroup = "group",
    colourScale = colorJS
)

# Save as HTML for interactive viewing
saveWidget(sankey, file = file.path(run_output_dir, "Tables", "sankey_county_origins.html"), selfcontained = TRUE)

# Also print to viewer if in RStudio or compatible environment
print(sankey)

#save for Sanky
#read back in for Sanky
#average_foot_traffic_county_origin <- read_csv(file.path(run_output_dir, "Tables", "average_foot_traffic_county_origin.csv"))

#save.image(file.path(output_dir, "who_goes_to_the_beach_workspace.RData"))
#load(file.path(output_dir, "who_goes_to_the_beach_workspace.RData"))


#demographics 

## ---------------------------------------------------------------------------
## fetch ACS block group counts so we can weight each visitor by their origin demography to create coast-wide beach visitor demographics
## ---------------------------------------------------------------------------
census_key <- Sys.getenv("CENSUS_API_KEY")

if (census_key == "") {
  stop("Set the CENSUS_API_KEY environment variable to your Census API key before running this script (see README.md).")
}
tidycensus::census_api_key(census_key, install = FALSE, overwrite = TRUE)

acs_variables <- c(
  total_pop = "B03002_001",
  hispanic = "B03002_012",
  white_nonh = "B03002_003",
  black_nonh = "B03002_004",
  american_indian_nonh = "B03002_005",
  asian_nonh = "B03002_006",
  pacific_islander_nonh = "B03002_007",
  other_nonh = "B03002_008",
  multiracial_nonh = "B03002_009"
)

test=average_foot_traffic_by_cbg[1:10,]

average_foot_traffic_by_cbg <- average_foot_traffic_by_cbg %>%
  mutate(cbg = sprintf("%012.0f", as.numeric(cbg)))

state_codes <- unique(na.omit(substr(average_foot_traffic_by_cbg$cbg, 1, 2)))
if (length(state_codes) == 0) {
  stop("Could not find any state FIPS codes in FIPS_2020.")
}

census_bg <- bind_rows(lapply(state_codes, function(state_code) {
  message("Fetching ACS block group data for state FIPS ", state_code)
  get_acs(
    geography = "block group",
    variables = acs_variables,
    year = 2022,
    survey = "acs5",
    state = state_code,
    geometry = FALSE,
    output = "wide"
  )
}))

estimate_cols_alias <- paste0(names(acs_variables), "E")
estimate_cols_raw <- paste0(unname(acs_variables), "E")

selected_estimate_cols <- if (all(estimate_cols_alias %in% names(census_bg))) {
  estimate_cols_alias
} else if (all(estimate_cols_raw %in% names(census_bg))) {
  estimate_cols_raw
} else {
  stop(
    "Could not find expected ACS estimate columns in census_bg. Found columns: ",
    paste(names(census_bg), collapse = ", ")
  )
}

census_bg <- census_bg %>%
  select(GEOID, all_of(selected_estimate_cols)) %>%
  rename(!!!setNames(selected_estimate_cols, names(acs_variables))) %>%
  filter(GEOID %in% average_foot_traffic_by_cbg$cbg)

test=census_bg[1:10,]

missing_bg <- setdiff(unique(average_foot_traffic_by_cbg$cbg), census_bg$GEOID)
if (length(missing_bg) > 0) {
  warning(
    "No ACS counts were retrieved for the following block groups (they will be treated as zero population): ",
    paste(sort(missing_bg), collapse = ", ")
  )
}

data_bg <- average_foot_traffic_by_cbg %>%
  left_join(census_bg, by = c("cbg" = "GEOID"), suffix = c("", "_acs"))

demo_fields <- setdiff(names(acs_variables), "total_pop")

## If source data already contains similarly named fields, prioritize ACS values.
for (field in c("total_pop", demo_fields)) {
  acs_field <- paste0(field, "_acs")
  if (acs_field %in% names(data_bg)) {
    data_bg[[field]] <- data_bg[[acs_field]]
  }
}


# Make sure demographic columns exist even if no ACS data came back for them.
numeric_fields <- c("total_pop", demo_fields)
missing_numeric_fields <- setdiff(numeric_fields, names(data_bg))
if (length(missing_numeric_fields) > 0) {
  for (field in missing_numeric_fields) {
    data[[field]] <- 0
  }
}

test=data_bg[1:10,]

data_bg <- data_bg %>%
  mutate(
    total_pop = replace_na(total_pop, 0),
    across(all_of(demo_fields), ~ replace_na(.x, 0))
  ) %>%
  mutate(
    across(
      all_of(demo_fields),
      ~ if_else(total_pop > 0, .x / total_pop, 0),
      .names = "{.col}_prop"
    )
  )

test=data_bg[1:10,]

prop_fields <- paste0(demo_fields, "_prop")

coast_demographics <- data_bg %>%
  summarize(
    total_visitors = sum(average_foot_traffic, na.rm = TRUE),
    across(
      all_of(prop_fields),
      ~ sum(.x * average_foot_traffic, na.rm = TRUE),
      .names = "{.col}_weighted"
    )
  ) %>%
  mutate(
    across(
      ends_with("_weighted"),
      ~ if_else(total_visitors > 0, (.x / total_visitors) * 100, NA_real_),
      .names = "{.col}_pct"
    )
  ) %>%
  select(-ends_with("_weighted")) %>%
  rename_with(~ sub("_prop_weighted_pct$", "_pct", .x), ends_with("_pct"))

#need a statewide demographics % breakdown in these same groupings
race_order <- c(
  "White, non-Hispanic",
  "Hispanic",
  "Black, non-Hispanic",
  "American Indian, non-Hispanic",
  "Asian, non-Hispanic",
  "Pacific Islander, non-Hispanic",
  "Other + Multiracial, non-Hispanic"
)

race_label_map <- c(
  hispanic = "Hispanic",
  white_nonh = "White, non-Hispanic",
  black_nonh = "Black, non-Hispanic",
  american_indian_nonh = "American Indian, non-Hispanic",
  asian_nonh = "Asian, non-Hispanic",
  pacific_islander_nonh = "Pacific Islander, non-Hispanic",
  other_nonh = "Other + Multiracial, non-Hispanic",
  multiracial_nonh = "Other + Multiracial, non-Hispanic"
)

statewide_demographics <- get_acs(
  geography = "state",
  variables = acs_variables,
  year = 2022,
  survey = "acs5",
  geometry = FALSE,
  output = "wide"
) %>%
  filter(GEOID == "06") %>%
  select(GEOID, NAME, all_of(selected_estimate_cols)) %>%
  rename(!!!setNames(selected_estimate_cols, names(acs_variables)))

statewide_demographics_breakdown <- statewide_demographics %>%
  transmute(
    geography = NAME,
    total_population = total_pop,
    across(all_of(demo_fields))
  ) %>%
  pivot_longer(
    cols = all_of(demo_fields),
    names_to = "race_category",
    values_to = "population_count"
  ) %>%
  mutate(
    race_category = recode(race_category, !!!race_label_map)
  ) %>%
  group_by(geography, total_population, race_category) %>%
  summarise(
    population_count = sum(population_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    race_category = factor(race_category, levels = race_order),
    percent_population = if_else(total_population > 0, (population_count / total_population) * 100, NA_real_)
  ) %>%
  arrange(race_category) %>%
  select(geography, race_category, total_population, population_count, percent_population)

print(statewide_demographics_breakdown)
write_csv(statewide_demographics_breakdown, file.path(run_output_dir, "statewide_demographics_breakdown.csv"))

#make dataframe splitting total_visitors into racial categories by multiplying total_visitors by the proportions for each category
coast_demographics_breakdown <- coast_demographics %>%
  pivot_longer(
    cols = ends_with("_pct"),
    names_to = "race_category",
    values_to = "percent_visitors"
  ) %>%
  mutate(
    race_category = sub("_pct$", "", race_category),
    race_category = recode(race_category, !!!race_label_map)
  ) %>%
  group_by(race_category) %>%
  summarise(
    total_visitors = first(total_visitors),
    percent_visitors = sum(percent_visitors, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(race_category = as.character(race_category)) %>%
  left_join(
    statewide_demographics_breakdown %>%
      mutate(race_category = as.character(race_category)) %>%
      select(race_category, state_percent = percent_population),
    by = "race_category"
  ) %>%
  mutate(
    race_category = factor(race_category, levels = race_order),
    proportion = percent_visitors / 100,
    estimated_visitors = total_visitors * proportion
  ) %>%
  arrange(race_category) %>%
  select(race_category, total_visitors, percent_visitors, state_percent, estimated_visitors)

print(coast_demographics_breakdown)

write_csv(coast_demographics_breakdown, file.path(run_output_dir, "coast_demographics_breakdown.csv"))

## ---------------------------------------------------------------------------
## additional figure-ready tables for visitor origin socioeconomic distributions
## ---------------------------------------------------------------------------
profile_acs_variables <- c(
  median_age = "B01002_001",
  median_household_income = "B19013_001",
  median_home_value = "B25077_001"
)

census_bg_profiles <- bind_rows(lapply(state_codes, function(state_code) {
  message("Fetching ACS socioeconomic block group data for state FIPS ", state_code)
  get_acs(
    geography = "block group",
    variables = profile_acs_variables,
    year = 2022,
    survey = "acs5",
    state = state_code,
    geometry = FALSE,
    output = "wide"
  )
}))

profile_cols_alias <- paste0(names(profile_acs_variables), "E")
profile_cols_raw <- paste0(unname(profile_acs_variables), "E")
profile_cols_clean <- names(profile_acs_variables)

selected_profile_cols <- if (all(profile_cols_alias %in% names(census_bg_profiles))) {
  profile_cols_alias
} else if (all(profile_cols_raw %in% names(census_bg_profiles))) {
  profile_cols_raw
} else if (all(profile_cols_clean %in% names(census_bg_profiles))) {
  profile_cols_clean
} else {
  stop(
    "Could not find expected socioeconomic ACS columns in census_bg_profiles. Found columns: ",
    paste(names(census_bg_profiles), collapse = ", ")
  )
}

census_bg_profiles <- census_bg_profiles %>%
  select(GEOID, all_of(selected_profile_cols)) %>%
  rename(!!!setNames(selected_profile_cols, names(profile_acs_variables))) %>%
  filter(GEOID %in% average_foot_traffic_by_cbg$cbg)

statewide_profile <- get_acs(
  geography = "state",
  variables = profile_acs_variables,
  year = 2022,
  survey = "acs5",
  geometry = FALSE,
  output = "wide"
)

statewide_profile_cols_alias <- paste0(names(profile_acs_variables), "E")
statewide_profile_cols_raw <- paste0(unname(profile_acs_variables), "E")
statewide_profile_cols_clean <- names(profile_acs_variables)

selected_statewide_profile_cols <- if (all(statewide_profile_cols_alias %in% names(statewide_profile))) {
  statewide_profile_cols_alias
} else if (all(statewide_profile_cols_raw %in% names(statewide_profile))) {
  statewide_profile_cols_raw
} else if (all(statewide_profile_cols_clean %in% names(statewide_profile))) {
  statewide_profile_cols_clean
} else {
  stop(
    "Could not find expected socioeconomic ACS columns in statewide_profile. Found columns: ",
    paste(names(statewide_profile), collapse = ", ")
  )
}

statewide_profile <- statewide_profile %>%
  filter(GEOID == "06") %>%
  select(GEOID, NAME, all_of(selected_statewide_profile_cols)) %>%
  rename(!!!setNames(selected_statewide_profile_cols, names(profile_acs_variables)))

visitor_profile_by_cbg <- data_bg %>%
  left_join(census_bg_profiles, by = c("cbg" = "GEOID")) %>%
  mutate(
    tract_fips = substr(cbg, 1, 11),
    across(all_of(names(profile_acs_variables)), ~ suppressWarnings(as.numeric(.x))),
    across(all_of(names(profile_acs_variables)), ~ if_else(.x < 0, NA_real_, .x))
  )

write_csv(visitor_profile_by_cbg, file.path(run_output_dir, "Tables", "visitor_origin_profile_by_cbg.csv"))
#visitor_profile_by_cbg=read_csv(file.path(run_output_dir, "Tables", "visitor_origin_profile_by_cbg.csv"))

statewide_socioeconomic_medians <- statewide_profile %>%
  transmute(
    geography = NAME,
    state_median_age = median_age,
    state_median_household_income = median_household_income,
    state_median_home_value = median_home_value
  )

# Calculate visitor-weighted medians
visitor_socioeconomic_medians <- visitor_profile_by_cbg %>%
  filter(!is.na(median_age) | !is.na(median_household_income) | !is.na(median_home_value)) %>%
  summarise(
    geography = "Beach Visitors (Weighted)",
    visitor_median_age = weightedMedian(median_age, w = average_foot_traffic, na.rm = TRUE),
    visitor_median_household_income = weightedMedian(median_household_income, w = average_foot_traffic, na.rm = TRUE),
    visitor_median_home_value = weightedMedian(median_home_value, w = average_foot_traffic, na.rm = TRUE)
  )

# Calculate visit-weighted means of block-group median values
visitor_socioeconomic_means <- visitor_profile_by_cbg %>%
  filter(!is.na(median_age) | !is.na(median_household_income) | !is.na(median_home_value)) %>%
  summarise(
    geography = "Beach Visitors (Weighted Mean of BG Medians)",
    visitor_mean_age = weighted.mean(median_age, w = average_foot_traffic, na.rm = TRUE),
    visitor_mean_household_income = weighted.mean(median_household_income, w = average_foot_traffic, na.rm = TRUE),
    visitor_mean_home_value = weighted.mean(median_home_value, w = average_foot_traffic, na.rm = TRUE)
  )

# Combine into single comparison table
socioeconomic_medians_comparison <- statewide_socioeconomic_medians %>%
  bind_rows(
    visitor_socioeconomic_medians %>%
      rename(
        state_median_age = visitor_median_age,
        state_median_household_income = visitor_median_household_income,
        state_median_home_value = visitor_median_home_value
      ),
    visitor_socioeconomic_means %>%
      rename(
        state_median_age = visitor_mean_age,
        state_median_household_income = visitor_mean_household_income,
        state_median_home_value = visitor_mean_home_value
      )
  )

print(socioeconomic_medians_comparison)
write_csv(socioeconomic_medians_comparison, file.path(run_output_dir, "Tables", "statewide_socioeconomic_medians.csv"))

make_weighted_histogram_data <- function(values, weights, bin_width, state_median) {
  tibble(value = values, weight = weights) %>%
    filter(!is.na(value), !is.na(weight), value > 0, weight > 0) %>%
    mutate(
      bin_start = floor(value / bin_width) * bin_width,
      bin_end = bin_start + bin_width
    ) %>%
    group_by(bin_start, bin_end) %>%
    summarise(visitor_count = sum(weight, na.rm = TRUE), .groups = "drop") %>%
    mutate(
      visitor_share = visitor_count / sum(visitor_count),
      state_median = state_median,
      bin_label = paste0(bin_start, " to <", bin_end)
    ) %>%
    select(bin_label, bin_start, bin_end, visitor_count, visitor_share, state_median) %>%
    arrange(bin_start)
}

visitor_age_histogram_data <- make_weighted_histogram_data(
  values = visitor_profile_by_cbg$median_age,
  weights = visitor_profile_by_cbg$average_foot_traffic,
  bin_width = 5,
  state_median = statewide_profile$median_age[1]
)
write_csv(visitor_age_histogram_data, file.path(run_output_dir, "Tables", "visitor_age_histogram_data.csv"))

#make basic histogram figure of this
visitor_age_histogram_figure <- ggplot(visitor_age_histogram_data, aes(x = bin_start, y = visitor_count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_vline(xintercept = statewide_profile$median_age[1], color = "red", linetype = "dashed") +
  labs(
    title = "Estimated Distribution of Median Age of Beach Visitors",
    x = "Median Age Bin",
    y = "Estimated Number of Visitors"
  ) +
  theme_minimal()
print(visitor_age_histogram_figure)

visitor_home_value_histogram_data <- make_weighted_histogram_data(
  values = visitor_profile_by_cbg$median_home_value,
  weights = visitor_profile_by_cbg$average_foot_traffic,
  bin_width = 50000,
  state_median = statewide_profile$median_home_value[1]
)
write_csv(visitor_home_value_histogram_data, file.path(run_output_dir, "Tables", "visitor_home_value_histogram_data.csv"))

visitor_home_value_histogram_figure <- ggplot(visitor_home_value_histogram_data, aes(x = bin_start, y = visitor_count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_vline(xintercept = statewide_profile$median_home_value[1], color = "red", linetype = "dashed") +
  labs(
    title = "Estimated Distribution of Median Home Value of Beach Visitors",
    x = "Median Home Value Bin",
    y = "Estimated Number of Visitors"
  ) +
  theme_minimal()
print(visitor_home_value_histogram_figure)


visitor_income_histogram_data <- make_weighted_histogram_data(
  values = visitor_profile_by_cbg$median_household_income,
  weights = visitor_profile_by_cbg$average_foot_traffic,
  bin_width = 25000,
  state_median = statewide_profile$median_household_income[1]
)
write_csv(visitor_income_histogram_data, file.path(run_output_dir, "Tables", "visitor_income_histogram_data.csv"))

visitor_income_histogram_figure <- ggplot(visitor_income_histogram_data, aes(x = bin_start, y = visitor_count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_vline(xintercept = statewide_profile$median_household_income[1], color = "red", linetype = "dashed") +
  labs(
    title = "Estimated Distribution of Median Household Income of Beach Visitors",
    x = "Median Household Income Bin",
    y = "Estimated Number of Visitors"
  ) +
  theme_minimal()
print(visitor_income_histogram_figure)


ces_tract_data <- read_csv(
  file.path(input_dir, "SB_535_Disadvantaged_Communities_2022_(Census_Tracts).csv"),
  show_col_types = FALSE
) %>%
  transmute(
    tract_fips = sprintf("%011.0f", as.numeric(Tract)),
    ces_percentile = suppressWarnings(as.numeric(CIscoreP)),
    ces_quartile = case_when(
      is.na(ces_percentile) ~ NA_character_,
      ces_percentile < 25 ~ "CES 1",
      ces_percentile < 50 ~ "CES 2",
      ces_percentile < 75 ~ "CES 3",
      TRUE ~ "CES 4"
    )
  )

dac_tracts <- unique(na.omit(ces_tract_data$tract_fips))

ca_tract_population <- get_acs(
  geography = "tract",
  variables = c(total_pop = "B01003_001"),
  year = 2022,
  survey = "acs5",
  state = "06",
  geometry = FALSE,
  output = "wide"
) %>%
  transmute(
    tract_fips = GEOID,
    total_pop = suppressWarnings(as.numeric(total_popE)),
    is_dac = tract_fips %in% dac_tracts
  )

ca_dac_population_summary <- ca_tract_population %>%
  summarise(
    total_population_ca = sum(total_pop, na.rm = TRUE),
    population_in_dac = sum(total_pop[is_dac], na.rm = TRUE)
  ) %>%
  mutate(
    pct_population_in_dac = if_else(total_population_ca > 0, 100 * population_in_dac / total_population_ca, NA_real_)
  )

write_csv(ca_dac_population_summary, file.path(run_output_dir, "Tables", "ca_population_share_in_dac_tracts.csv"))
print(ca_dac_population_summary)

yearly_dac_visit_share <- ca_foot_traffic_by_cbg_year %>%
  mutate(
    tract_fips = substr(cbg, 1, 11),
    is_dac = tract_fips %in% dac_tracts,
    year_num = suppressWarnings(as.integer(year))
  ) %>%
  filter(!is.na(year_num)) %>%
  group_by(year_num) %>%
  summarise(
    dac_visits = sum(foot_traffic[is_dac], na.rm = TRUE),
    non_dac_visits = sum(foot_traffic[!is_dac], na.rm = TRUE),
    total_visits = sum(foot_traffic, na.rm = TRUE),
    pct_visits_from_dac = if_else(total_visits > 0, 100 * dac_visits / total_visits, NA_real_),
    .groups = "drop"
  ) %>%
  rename(year = year_num) %>%
  arrange(year)

average_dac_row <- yearly_dac_visit_share %>%
  summarise(
    n_years = n(),
    dac_visits = sum(dac_visits, na.rm = TRUE),
    non_dac_visits = sum(non_dac_visits, na.rm = TRUE),
    total_visits = sum(total_visits, na.rm = TRUE)
  ) %>%
  transmute(
    year = "Average",
    dac_visits = if_else(n_years > 0, dac_visits / n_years, NA_real_),
    non_dac_visits = if_else(n_years > 0, non_dac_visits / n_years, NA_real_),
    total_visits = if_else(n_years > 0, total_visits / n_years, NA_real_),
    pct_visits_from_dac = if_else(total_visits > 0, 100 * dac_visits / total_visits, NA_real_)
  )

yearly_dac_visit_share_with_average <- yearly_dac_visit_share %>%
  mutate(year = as.character(year)) %>%
  bind_rows(average_dac_row)

write_csv(yearly_dac_visit_share_with_average, file.path(run_output_dir, "Tables", "yearly_dac_visit_share.csv"))

print(yearly_dac_visit_share_with_average)


print(visitor_age_histogram_data)
print(visitor_home_value_histogram_data)
print(visitor_income_histogram_data)
print(yearly_dac_visit_share_with_average)

#additional demographics figures

# Santa Monica State

## ---------------------------------------------------------------------------
## Santa Monica State Beach: visitors from Los Angeles County only
## ---------------------------------------------------------------------------
santa_monica_la_origin_visits <- data %>%
  filter(POI == "Santa_Monica_State_Beach") %>%
  mutate(
    cbg = as.character(cbg),
    cbg = sprintf("%012.0f", as.numeric(cbg)),
    county_fips = substr(cbg, 1, 5),
    origin_county_name = if_else(
      substr(cbg, 1, 2) != "06",
      "Outside California",
      if_else(
        county_fips %in% county_gis_ca$GEOID,
        county_gis_ca$NAMELSAD[match(county_fips, county_gis_ca$GEOID)],
        NA_character_
      )
    )
  ) %>%
  mutate(year_num = suppressWarnings(as.numeric(year))) %>%
  filter(!is.na(year_num), origin_county_name == "Los Angeles County")

if (nrow(santa_monica_la_origin_visits) == 0) {
  stop("No Santa Monica State Beach visits from Los Angeles County were found.")
}

santa_monica_la_origin_yearly_visits <- santa_monica_la_origin_visits %>%
  group_by(year_num) %>%
  summarise(
    visits = sum(as.numeric(foottraffic), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(year_num)

santa_monica_la_origin_foot_traffic_by_cbg <- santa_monica_la_origin_visits %>%
  group_by(cbg, year_num) %>%
  summarise(foot_traffic = sum(as.numeric(foottraffic), na.rm = TRUE), .groups = "drop")

n_years_santa_monica_la_origin <- santa_monica_la_origin_visits %>%
  summarise(n_years = n_distinct(year_num[!is.na(year_num)])) %>%
  pull(n_years)

if (n_years_santa_monica_la_origin == 0) {
  stop("No valid years found for Santa Monica State Beach LA County-origin visitors.")
}

santa_monica_la_origin_foot_traffic_by_cbg <- santa_monica_la_origin_foot_traffic_by_cbg %>%
  group_by(cbg) %>%
  summarise(average_foot_traffic = sum(foot_traffic, na.rm = TRUE) / n_years_santa_monica_la_origin, .groups = "drop")

write_csv(santa_monica_la_origin_yearly_visits, file.path(run_output_dir, "Tables", "santa_monica_la_origin_yearly_visits.csv"))

santa_monica_la_origin_state_codes <- unique(na.omit(substr(santa_monica_la_origin_foot_traffic_by_cbg$cbg, 1, 2)))
if (length(santa_monica_la_origin_state_codes) == 0) {
  stop("Could not find any state FIPS codes for Santa Monica LA County-origin visitors.")
}

santa_monica_la_origin_census_bg <- bind_rows(lapply(santa_monica_la_origin_state_codes, function(state_code) {
  message("Fetching ACS block group data for Santa Monica LA County-origin visitors, state FIPS ", state_code)
  get_acs(
    geography = "block group",
    variables = acs_variables,
    year = 2022,
    survey = "acs5",
    state = state_code,
    geometry = FALSE,
    output = "wide"
  )
}))

santa_monica_la_origin_census_bg <- santa_monica_la_origin_census_bg %>%
  select(GEOID, all_of(selected_estimate_cols)) %>%
  rename(!!!setNames(selected_estimate_cols, names(acs_variables))) %>%
  filter(GEOID %in% santa_monica_la_origin_foot_traffic_by_cbg$cbg)

missing_santa_monica_la_origin_bg <- setdiff(unique(santa_monica_la_origin_foot_traffic_by_cbg$cbg), santa_monica_la_origin_census_bg$GEOID)
if (length(missing_santa_monica_la_origin_bg) > 0) {
  warning(
    "No ACS counts were retrieved for the following Santa Monica LA County-origin block groups (they will be treated as zero population): ",
    paste(sort(missing_santa_monica_la_origin_bg), collapse = ", ")
  )
}

santa_monica_la_origin_data_bg <- santa_monica_la_origin_foot_traffic_by_cbg %>%
  left_join(santa_monica_la_origin_census_bg, by = c("cbg" = "GEOID"), suffix = c("", "_acs"))

for (field in c("total_pop", demo_fields)) {
  acs_field <- paste0(field, "_acs")
  if (acs_field %in% names(santa_monica_la_origin_data_bg)) {
    santa_monica_la_origin_data_bg[[field]] <- santa_monica_la_origin_data_bg[[acs_field]]
  }
}

santa_monica_la_origin_data_bg <- santa_monica_la_origin_data_bg %>%
  mutate(
    total_pop = replace_na(total_pop, 0),
    across(all_of(demo_fields), ~ replace_na(.x, 0))
  ) %>%
  mutate(
    across(
      all_of(demo_fields),
      ~ if_else(total_pop > 0, .x / total_pop, 0),
      .names = "{.col}_prop"
    )
  )

santa_monica_la_origin_demographics <- santa_monica_la_origin_data_bg %>%
  summarise(
    total_visitors = sum(average_foot_traffic, na.rm = TRUE),
    across(
      all_of(prop_fields),
      ~ sum(.x * average_foot_traffic, na.rm = TRUE),
      .names = "{.col}_weighted"
    )
  ) %>%
  mutate(
    across(
      ends_with("_weighted"),
      ~ if_else(total_visitors > 0, (.x / total_visitors) * 100, NA_real_),
      .names = "{.col}_pct"
    )
  ) %>%
  select(-ends_with("_weighted")) %>%
  rename_with(~ sub("_prop_weighted_pct$", "_pct", .x), ends_with("_pct"))

los_angeles_county_demographics <- get_acs(
  geography = "county",
  variables = acs_variables,
  year = 2022,
  survey = "acs5",
  state = "06",
  county = "037",
  geometry = FALSE,
  output = "wide"
) %>%
  filter(GEOID == "06037") %>%
  select(GEOID, NAME, all_of(selected_estimate_cols)) %>%
  rename(!!!setNames(selected_estimate_cols, names(acs_variables)))

los_angeles_county_demographics_breakdown <- los_angeles_county_demographics %>%
  transmute(
    geography = NAME,
    total_population = total_pop,
    across(all_of(demo_fields))
  ) %>%
  pivot_longer(
    cols = all_of(demo_fields),
    names_to = "race_category",
    values_to = "population_count"
  ) %>%
  mutate(
    race_category = recode(race_category, !!!race_label_map)
  ) %>%
  group_by(geography, total_population, race_category) %>%
  summarise(
    population_count = sum(population_count, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    race_category = factor(race_category, levels = race_order),
    percent_population = if_else(total_population > 0, (population_count / total_population) * 100, NA_real_)
  ) %>%
  arrange(race_category) %>%
  select(geography, race_category, total_population, population_count, percent_population)

santa_monica_la_origin_demographics_breakdown <- santa_monica_la_origin_demographics %>%
  pivot_longer(
    cols = ends_with("_pct"),
    names_to = "race_category",
    values_to = "percent_visitors"
  ) %>%
  mutate(
    race_category = sub("_pct$", "", race_category),
    race_category = recode(race_category, !!!race_label_map)
  ) %>%
  group_by(race_category) %>%
  summarise(
    total_visitors = first(total_visitors),
    percent_visitors = sum(percent_visitors, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(race_category = as.character(race_category)) %>%
  left_join(
    los_angeles_county_demographics_breakdown %>%
      mutate(race_category = as.character(race_category)) %>%
      select(race_category, county_percent = percent_population),
    by = "race_category"
  ) %>%
  mutate(
    race_category = factor(race_category, levels = race_order),
    proportion = percent_visitors / 100,
    estimated_visitors = total_visitors * proportion
  ) %>%
  arrange(race_category) %>%
  select(race_category, total_visitors, percent_visitors, county_percent, estimated_visitors)

print(santa_monica_la_origin_demographics_breakdown)
write_csv(santa_monica_la_origin_demographics_breakdown, file.path(run_output_dir, "Tables", "santa_monica_la_origin_demographics_breakdown.csv"))

## ---------------------------------------------------------------------------
## Santa Monica State Beach DAC share: LA County-origin visitors vs LA County benchmark
## ---------------------------------------------------------------------------
la_county_dac_population_summary <- get_acs(
  geography = "tract",
  variables = c(total_pop = "B01003_001"),
  year = 2022,
  survey = "acs5",
  state = "06",
  county = "037",
  geometry = FALSE,
  output = "wide"
) %>%
  transmute(
    tract_fips = GEOID,
    total_pop = suppressWarnings(as.numeric(total_popE)),
    is_dac = tract_fips %in% dac_tracts
  ) %>%
  summarise(
    total_population_la_county = sum(total_pop, na.rm = TRUE),
    population_in_dac = sum(total_pop[is_dac], na.rm = TRUE)
  ) %>%
  mutate(
    pct_population_in_dac = if_else(total_population_la_county > 0, 100 * population_in_dac / total_population_la_county, NA_real_)
  )

write_csv(la_county_dac_population_summary, file.path(run_output_dir, "Tables", "la_county_population_share_in_dac_tracts.csv"))
print(la_county_dac_population_summary)

santa_monica_la_origin_dac_share <- santa_monica_la_origin_foot_traffic_by_cbg %>%
  mutate(
    tract_fips = substr(cbg, 1, 11),
    is_dac = tract_fips %in% dac_tracts
  ) %>%
  summarise(
    dac_visits = sum(average_foot_traffic[is_dac], na.rm = TRUE),
    non_dac_visits = sum(average_foot_traffic[!is_dac], na.rm = TRUE),
    total_visits = sum(average_foot_traffic, na.rm = TRUE)
  ) %>%
  mutate(
    pct_visits_from_dac = if_else(total_visits > 0, 100 * dac_visits / total_visits, NA_real_),
    comparison_group = "Santa Monica LA County-origin visitors"
  )

santa_monica_la_origin_dac_share_comparison <- la_county_dac_population_summary %>%
  transmute(
    comparison_group = "Los Angeles County population",
    dac_visits = NA_real_,
    non_dac_visits = NA_real_,
    total_visits = total_population_la_county,
    pct_visits_from_dac = pct_population_in_dac
  ) %>%
  bind_rows(santa_monica_la_origin_dac_share) %>%
  select(comparison_group, dac_visits, non_dac_visits, total_visits, pct_visits_from_dac)

print(santa_monica_la_origin_dac_share_comparison)
write_csv(santa_monica_la_origin_dac_share_comparison, file.path(run_output_dir, "Tables", "santa_monica_la_origin_dac_share_comparison.csv"))

# Santa Monica State Beach totals across all available years, split by CA vs non-CA origins
santa_monica_state_beach_visits <- data %>%
    filter(POI == "Santa_Monica_State_Beach") %>%
    mutate(
        year_num = suppressWarnings(as.numeric(year)),
        cbg = as.character(cbg),
        origin_state = substr(cbg, 1, 2),
        origin_group = if_else(origin_state == "06", "CA", "Not CA")
    ) %>%
    filter(!is.na(year_num)) %>%
    group_by(year_num, origin_group) %>%
    summarise(total_visits = sum(as.numeric(foottraffic), na.rm = TRUE), .groups = "drop") %>%
    arrange(year_num, origin_group)

santa_monica_state_beach_total_visits <- santa_monica_state_beach_visits %>%
    group_by(origin_group) %>%
    summarise(total_visits = sum(total_visits, na.rm = TRUE), .groups = "drop")

santa_monica_state_beach_total_visits_with_overall <- santa_monica_state_beach_total_visits %>%
    bind_rows(
        tibble::tibble(
            origin_group = "Overall",
            total_visits = sum(santa_monica_state_beach_total_visits$total_visits, na.rm = TRUE)
        )
    )

print(santa_monica_state_beach_visits)
print(santa_monica_state_beach_total_visits_with_overall)
message("Santa Monica State Beach total visits across all years (CA): ", format(santa_monica_state_beach_total_visits_with_overall$total_visits[santa_monica_state_beach_total_visits_with_overall$origin_group == "CA"], big.mark = ",", scientific = FALSE))
message("Santa Monica State Beach total visits across all years (Not CA): ", format(santa_monica_state_beach_total_visits_with_overall$total_visits[santa_monica_state_beach_total_visits_with_overall$origin_group == "Not CA"], big.mark = ",", scientific = FALSE))
message("Santa Monica State Beach total visits across all years (Overall): ", format(santa_monica_state_beach_total_visits_with_overall$total_visits[santa_monica_state_beach_total_visits_with_overall$origin_group == "Overall"], big.mark = ",", scientific = FALSE))

write_csv(santa_monica_state_beach_visits, file.path(run_output_dir, "Tables", "santa_monica_state_beach_visits_by_year_and_origin.csv"))
write_csv(santa_monica_state_beach_total_visits_with_overall, file.path(run_output_dir, "Tables", "santa_monica_state_beach_total_visits_by_origin.csv"))
