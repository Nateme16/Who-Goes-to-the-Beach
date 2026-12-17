# This script reads and combines Placer origins data from multiple CSV files,
# cleans and summarizes the data, and creates an OPC project beach dataset
# with beaches grouped by county and region according to project specifications.
#
# Configuration (environment variables; see README.md):
#   WGTB_ORIGINS_DIR  directory containing the Placer origins CSV files; searched recursively
#                     (default: "data/origins")
#   WGTB_OUTPUT_DIR   directory where results are written (default: "output")

#Load libraries
library(dplyr)

#Input and output locations
origins_dir <- normalizePath(Sys.getenv("WGTB_ORIGINS_DIR", unset = file.path("data", "origins")), mustWork = TRUE)
output_dir <- Sys.getenv("WGTB_OUTPUT_DIR", unset = "output")
beach_origins_dir <- file.path(output_dir, "beach_origins_march2026")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

#Read in data and combine all origins files by finding all csv files in the folder and subfolders

all_files <- list.files(path = origins_dir, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
if (length(all_files) == 0) stop("No CSV files found in ", origins_dir)

test=data.frame(all_files)

#get colnames of first file
colnames <- colnames(read.csv(all_files[1]))
print(colnames)
#get column default types
coltypes <- sapply(read.csv(all_files[1]), class)
print(coltypes)

#col types
colClasses = c(entity_name = "character", start_time = "character", end_time = "character", cbg = "character", foottraffic = "numeric",year="character",quarter="character")

all_data <- data.frame()

for (file in all_files) { 
    temp_data <- read.csv(file, colClasses = colClasses)
    #keep only needed columns
    cols=c("entity_name","start_time","end_time","cbg","foottraffic")
    
    # Check if all required columns are present
    if (all(cols %in% colnames(temp_data))) {
        temp_data <- temp_data[, cols, drop = FALSE]
        all_data <- rbind(all_data, temp_data)
    } else {
        # Keep track of files with missing columns
        if (!exists("skipped_files")) skipped_files <- c()
        skipped_files <- c(skipped_files, file)
        print(paste("Skipped file (missing columns):", file))
    }
}

#see some data
test=all_data[1:100000,]

#create year and quarter columns
all_data$year <- format(as.Date(all_data$start_time), "%Y")
all_data$quarter <- paste0("Q", ceiling(as.numeric(format(as.Date(all_data$start_time), "%m")) / 3))    

#check to see how many years and quarters we have for each beach in a dataframe
year_quarter_summary <- all_data %>%
    group_by(entity_name, year, quarter) %>%
    summarise(count = n(), .groups = 'drop')

#find beach that has missing quarters
year_quarter_counts <- year_quarter_summary %>%
    group_by(entity_name, year) %>%
    summarise(num_quarters = n(), .groups = 'drop')

#see Orange_County_Beach_Segment NA year
check_OC=all_data %>%
    filter(entity_name == "Orange_County_Beaches")

#fix NA year for Orange_County_Beaches by using end_time instead of start_time
all_data$year[is.na(all_data$year) & all_data$entity_name == "Orange_County_Beaches"] <- "2023"
all_data$quarter[is.na(all_data$quarter) & all_data$entity_name == "Orange_County_Beaches"] <- "Q4"

#check again to see if we have all quarters for each beach and year
year_quarter_summary <- all_data %>%
    group_by(entity_name, year, quarter) %>%
    summarise(count = n(), .groups = 'drop')

#get unique beach entity names
unique_beaches <- data.frame(unique(all_data$entity_name))

#Write combined data to csv
write.csv(all_data, file.path(output_dir, "combined_origins_March2026.csv"), row.names = FALSE)

#read back in

#all_data <- read.csv(file.path(output_dir, "combined_origins_March2026.csv"), colClasses = c(cbg = "character"))
test=all_data[1:100,]

#get unique beach names in all_data
beaches <- data.frame(unique(all_data$entity_name))

#Create summary of total visits by year and quarter for each beach
summary_beach <- all_data %>%
    group_by(entity_name, year, quarter) %>%
    summarise(total_visits = sum(foottraffic), .groups = 'drop')

#create summary of total visits for each cbg by year for each beach
summary_year_beach <- all_data %>%
    group_by(entity_name, year, cbg) %>%
    summarise(total_visits = sum(foottraffic), .groups = 'drop')

#create seperate files for each beach and year in a folder for each beach using summary_year_beach dataset

for (beach in unique(summary_year_beach$entity_name)) {
    beach_data <- summary_year_beach %>%
        filter(entity_name == beach)

    for (yr in unique(beach_data$year)) {
        year_data <- beach_data %>%
            filter(year == yr)
        # Create directory for beach if it doesn't exist
        dir.create(file.path(beach_origins_dir, beach), showWarnings = FALSE, recursive = TRUE)
        # Write year data to CSV
        write.csv(year_data, file.path(beach_origins_dir, beach, paste0(beach, "_origins_", yr, ".csv")), row.names = FALSE)
    }
}

beaches=as.data.frame(unique(all_data$entity_name))
#create all_data for project beaches only and county groupings we want for this project

beaches_needed <- c(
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
    "Ventura_County_Beaches"
)

San_Diego_County_Beaches <- c(
    "Oceanside_Beach_Segment",
    "Carlsbad_Beach_Segment",
    "Encinitas_Beach_Segment",
    "Solana_Beach_Segment",
    "Del_Mar_Beach_Segment",
    "Coronado_Beach_Segment",
    "City_of_San_Diego_Beach_Segment",
    "Imperial_Beach_Segment",
    "Camp_Pendleton-San_Onofre_Beaches"
)

San_Francisco_County_Beaches_bay <- c(
    "Crissy_Field_Beach",
    "Baker_Beach",
    "China_Beach"
)

Marin_County_Beaches_bay <- c(
    "San_Rafael_Shoreline_Park",
    "Paradise_Beach_Park_Tiburon",
    "Schoonmaker_Beach",
    "Bayfront_Park_Beach_Mill_Valley",
    "China_Camp_State_Beach_and_McNears_Beach",
    "Angel_Island_State_Park_Beaches"
)

Contra_Costa_County_Beaches_bay <- c(
    "Pt_Isabel_Regional_Shoreline",
    "Point_Pinole_Regional_Shoreline",
    "Martinez_Regional_Shoreline",
    "Bayfront_Park",
    "Keller_Beach"
)

Alemeda_County_Beaches_bay <- c(
    "Alameda_Crown_Memorial_State_Beach",
    "Eastshore_State_Park_Beaches")

San_Mateo_County_Beaches_bay <- c(
    "Foster_City_Shoreline_and_Coyote_Point_Beaches",
    "Bair_Island_Beaches"
)

San_Francisco_Bay_Beaches <- c(
    "Crissy_Field_Beach",
    "Baker_Beach",
    "China_Beach",
    "Alameda_Crown_Memorial_State_Beach",
    "Pt_Isabel_Regional_Shoreline",
    "Paradise_Beach_Park_Tiburon",
    "Schoonmaker_Beach",
    "Eastshore_State_Park_Beaches",
    "Bayfront_Park_Beach_Mill_Valley",
    "China_Camp_State_Beach_and_McNears_Beach",
    "San_Rafael_Shoreline_Park",
    "Angel_Island_State_Park_Beaches",
    "Foster_City_Shoreline_and_Coyote_Point_Beaches",
    "Bair_Island_Beaches",
    "Keller_Beach",
    "Point_Pinole_Regional_Shoreline",
    "Martinez_Regional_Shoreline",
    "Bayfront_Park"
)

#get needed data (all beaches plus groups added below)

data_project <- all_data

#check if all beaches in list are present in data
missing_beaches <- setdiff(beaches_needed, unique(data_project$entity_name))

if(length(missing_beaches) > 0) {
    print("The following beaches are missing from the data:")
    print(missing_beaches)
} else {
    print("All specified beaches are present in the data.")
}       

## create new column in data_project to categorize beaches by countygroup
data_project$countygroup=NA
data_project$countygroup=data_project$entity_name

#bring in San_Diego_County_Beaches
data_San_Diego_County <- all_data %>%
    filter(entity_name %in% San_Diego_County_Beaches)
data_San_Diego_County$countygroup="San_Diego_County_Beaches"

#check if all beaches in list are present in data
missing_beaches_San_Diego <- setdiff(San_Diego_County_Beaches, unique(data_San_Diego_County$entity_name))
if(length(missing_beaches_San_Diego) > 0) {
    print("The following San Diego County beaches are missing from the data:")
    print(missing_beaches_San_Diego)
} else {
    print("All specified San Diego County beaches are present in the data.")
}

#bring in San_Francisco_County_Beaches_bay
data_San_Francisco_County_bay <- all_data %>%
    filter(entity_name %in% San_Francisco_County_Beaches_bay)   

data_San_Francisco_County_bay$countygroup="San_Francisco_County_Beaches_bay"

#check if all beaches in list are present in data
missing_beaches_San_Francisco_county <- setdiff(San_Francisco_County_Beaches_bay, unique(data_San_Francisco_County_bay$entity_name))
if(length(missing_beaches_San_Francisco_county) > 0) {
    print("The following San Francisco county bay beaches are missing from the data:")
    print(missing_beaches_San_Francisco_county)
} else {
    print("All specified San Francisco county bay beaches are present in the data.")
}

#bring in Marin_County_Beaches_bay
data_Marin_County_bay <- all_data %>%
    filter(entity_name %in% Marin_County_Beaches_bay)
data_Marin_County_bay$countygroup="Marin_County_Beaches_bay"

#check if all beaches in list are present in data
missing_beaches_Marin_County <- setdiff(Marin_County_Beaches_bay, unique(data_Marin_County_bay$entity_name))
if(length(missing_beaches_Marin_County) > 0) {
    print("The following Marin County bay beaches are missing from the data:")
    print(missing_beaches_Marin_County)     
} else {
    print("All specified Marin County bay beaches are present in the data.")
}   

#bring in San_Francisco_Bay_Beaches
data_San_Francisco_Bay <- all_data %>%
    filter(entity_name %in% San_Francisco_Bay_Beaches)
data_San_Francisco_Bay$countygroup="San_Francisco_Bay_Beaches"  

#check if all beaches in list are present in data
missing_beaches_San_Francisco_Bay <- setdiff(San_Francisco_Bay_Beaches, unique(data_San_Francisco_Bay$entity_name))
if(length(missing_beaches_San_Francisco_Bay) > 0) {
    print("The following San Francisco Bay beaches are missing from the data:")
    print(missing_beaches_San_Francisco_Bay)
} else {
    print("All specified San Francisco Bay beaches are present in the data.")
}   

#bring in Contra_Costa_County_Beaches_bay
data_Contra_Costa_County_bay <- all_data %>%
    filter(entity_name %in% Contra_Costa_County_Beaches_bay)
data_Contra_Costa_County_bay$countygroup="Contra_Costa_County_Beaches_bay"      

#check if all beaches in list are present in data
missing_beaches_Contra_Costa_County <- setdiff(Contra_Costa_County_Beaches_bay, unique(data_Contra_Costa_County_bay$entity_name))
if(length(missing_beaches_Contra_Costa_County) > 0) {
    print("The following Contra Costa County bay beaches are missing from the data:")
    print(missing_beaches_Contra_Costa_County)
} else {
    print("All specified Contra Costa County bay beaches are present in the data.")
}

#bring in Alemeda_County_Beaches_bay
data_Alemeda_County_bay <- all_data %>%
    filter(entity_name %in% Alemeda_County_Beaches_bay)
data_Alemeda_County_bay$countygroup="Alemeda_County_Beaches_bay"    

#check if all beaches in list are present in data
missing_beaches_Alemeda_County <- setdiff(Alemeda_County_Beaches_bay, unique(data_Alemeda_County_bay$entity_name))
if(length(missing_beaches_Alemeda_County) > 0) {
    print("The following Alemeda County bay beaches are missing from the data:")
    print(missing_beaches_Alemeda_County)
} else {
    print("All specified Alemeda County bay beaches are present in the data.")
}   

#bring in San_Mateo_County_Beaches_bay
data_San_Mateo_County_bay <- all_data %>%
    filter(entity_name %in% San_Mateo_County_Beaches_bay)
data_San_Mateo_County_bay$countygroup="San_Mateo_County_Beaches_bay"    

#check if all beaches in list are present in data
missing_beaches_San_Mateo_County <- setdiff(San_Mateo_County_Beaches_bay, unique(data_San_Mateo_County_bay$entity_name))
if(length(missing_beaches_San_Mateo_County) > 0) {
    print("The following San Mateo County bay beaches are missing from the data:")
    print(missing_beaches_San_Mateo_County)
} else {
    print("All specified San Mateo County bay beaches are present in the data.")
}   

#collapse San_Diego_County_Beaches into one row per cbg quarter and year
data_San_Diego_County_summary <- data_San_Diego_County %>%
    group_by(cbg, year, quarter) %>%
    summarise(
        foottraffic = sum(foottraffic),
        countygroup = first(countygroup),
        # add any other columns you want to keep, using first() or another summary function
        .groups = 'drop'
    ) %>%
    mutate(entity_name = "San_Diego_County_Beaches", countygroup = "San_Diego_County_Beaches")

#collapse San_Francisco_County_Beaches_bay into one row per cbg
data_San_Francisco_County_bay_summary <- data_San_Francisco_County_bay %>%
    group_by(cbg,year,quarter) %>%
    summarise(
        foottraffic = sum(foottraffic),
        countygroup = first(countygroup),
        .groups = 'drop'
    ) %>%
    mutate(entity_name = "San_Francisco_County_Beaches_bay", countygroup = "San_Francisco_County_Beaches_bay")

#collapse Marin_County_Beaches_bay into one row per cbg, keeping all columns
    data_Marin_County_bay_summary <- data_Marin_County_bay %>%
        group_by(cbg,year,quarter) %>%
        summarise(
            foottraffic = sum(foottraffic),
            countygroup = first(countygroup),
            .groups = 'drop'
        ) %>%
        mutate(entity_name = "Marin_County_Beaches_bay", countygroup = "Marin_County_Beaches_bay")  

#collapse San_Francisco_Bay_Beaches into one row per cbg, keeping all columns
    data_San_Francisco_Bay_summary <- data_San_Francisco_Bay %>%
        group_by(cbg,year,quarter) %>%
        summarise(
            foottraffic = sum(foottraffic),
            countygroup = first(countygroup),
            .groups = 'drop'
        ) %>%
        mutate(entity_name = "San_Francisco_Bay_Beaches", countygroup = "San_Francisco_Bay_Beaches")

#collapse Contra_Costa_County_Beaches_bay into one row per cbg
data_Contra_Costa_County_bay_summary <- data_Contra_Costa_County_bay %>%
    group_by(cbg,year,quarter) %>%
    summarise(
        foottraffic = sum(foottraffic),
        countygroup = first(countygroup),
        .groups = 'drop'
    ) %>%
    mutate(entity_name = "Contra_Costa_County_Beaches_bay", countygroup = "Contra_Costa_County_Beaches_bay")    

#collapse Alemeda_County_Beaches_bay into one row per cbg
data_Alemeda_County_bay_summary <- data_Alemeda_County_bay %>%
    group_by(cbg,year,quarter) %>%
    summarise(
        foottraffic = sum(foottraffic),
        countygroup = first(countygroup),
        .groups = 'drop'
    ) %>%
    mutate(entity_name = "Alemeda_County_Beaches_bay", countygroup = "Alemeda_County_Beaches_bay")

#collapse San_Mateo_County_Beaches_bay into one row per cbg
data_San_Mateo_County_bay_summary <- data_San_Mateo_County_bay %>%
    group_by(cbg,year,quarter) %>%
    summarise(
        foottraffic = sum(foottraffic),
        countygroup = first(countygroup),
        .groups = 'drop'
    ) %>%
    mutate(entity_name = "San_Mateo_County_Beaches_bay", countygroup = "San_Mateo_County_Beaches_bay")

## cut data_project to only needed columns
data_project <- data_project[, c("cbg","year","quarter","foottraffic","countygroup","entity_name")]
test=data_project[1:100000,]
unique(data_project$countygroup)

## combine all data for project which includes beaches_needed, San_Diego_County_Beaches, San_Francisco_County_Beaches_bay, Marin_County_Beaches_bay
data_project_all <- rbind(data_project, data_San_Diego_County_summary, data_San_Francisco_County_bay_summary, data_Marin_County_bay_summary, data_Contra_Costa_County_bay_summary, data_Alemeda_County_bay_summary, data_San_Mateo_County_bay_summary,data_San_Francisco_Bay_summary)

#rename countygroup to POI and remove entity_name column since we don't need it anymore
data_project_all <- data_project_all %>%
    select(-entity_name) %>%
    rename(POI = countygroup)

test=data_project_all[1:1000,]
unique(data_project_all$POI)

write.csv(data_project_all, file.path(output_dir, "combined_origins_withCountygroups_March2026.csv"), row.names = FALSE)
