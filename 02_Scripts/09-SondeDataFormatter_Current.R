## This script is the current main script that formats the Kor data into the MHK format
## Authors - Hannah Cane 
## Adapted from Waheed Saroyia and Chrisopher Jamieson

### [INSTRUCTIONS]
# In order to have the data be automatically formatted, the exported CSV file must be renamed to
# "AllExports.csv" and put into the "KorFormat" folder. Then, this script can be exectuted.

## Load libraries being used
library(readr) # Reads data
library(dplyr) # Splits data

#Which KOr export file are you working with - change it here####
kor_export_file<-"KorExport_2026_08_07_to_2026_12_01.csv"
year<-2026

# Adds a list of global variables into the current environment from 00_Globals.r
# This portion of the code assumes that you are in the root of the repository
# - Root <- This is the root of the repository
#   - 01_Data
#     - MHK_Data
#       - ...
#   - 02_Scripts
#     - ...
#   - 03_Graphs
#     - ...
#   - ...
PATH_TO_DATA <- file.path("01_Data")

# Path to the data directory if the working directory is the scripts (or any of the other sub-directory) directory
# - Root
#   - 01_Data
#     - MHK_Data
#       - ...
#   - 02_Scripts <- Working directory
#     - ...
#   - 03_Graphs
#     - ...
#   - ...
if (!dir.exists(PATH_TO_DATA)) {
  PATH_TO_DATA <- file.path("..", "01_Data")
}

# If the directory fails to exist in both cases, then stop the program because
# the program is not running in a supported working directory
if (!dir.exists(PATH_TO_DATA)) {
  stop(paste("This script is being run from ", getwd(), " which is not supported"))
}

# Directory that holds all of the data pertaining to Mohonk
MOHONK_DATA_DIR <- file.path(PATH_TO_DATA, "MHK_Data")

# Directory containing unformatted data exported from Kor Software
KOR_UNFORMATTED_DATA_DIR <- file.path(MOHONK_DATA_DIR, "EXO1Sonde", "KorFormat")

# CSV Containing all of the exported data from Kor Software
KOR_UNFORMATTED_DATA_ALL <- file.path(KOR_UNFORMATTED_DATA_DIR, kor_export_file)

# Directory containing all of the formatted data from Kor Software and formatted with a script
KOR_FORMATTED_DATA_DIR <- file.path(MOHONK_DATA_DIR, "EXO1Sonde", "Profile_correct_format", year)

# This is the path to the exported Kor file
kor_file_path <- KOR_UNFORMATTED_DATA_ALL


## Guess the encoding of the file so that it can be read properly by R
# The return value is a tibble that is sorted from least probable to most probable
# This code assumes that the encoding with the highest probability is the correct one
possible_encoding <- as.character(guess_encoding(kor_file_path)[1, 1])



## R fails to read files encoded in ASCII for some reason; however, there's a solution!
# Because UTF-8 is a superset of ASCII, all ASCII characters are UTF-8 characters!
# So far, there have been no issues with treating ASCII files like UTF-8 files
if (possible_encoding == "ASCII") {
  possible_encoding <- "UTF-8"
}

## Kor creates "rep=," at the top of the file and it messes up R so this will remove that
# Remember to read the file with the correct encoding!
raw_file <- file(description = kor_file_path, encoding = possible_encoding)

# Read each line and check to see if "rep=" is the first line
lines <- readLines(raw_file)

if (lines[1] == "sep=,") {
  lines <- lines[-1] # Removes the first line
}

# Write the changes
writeLines(lines, kor_file_path)
# WARNING! This function will re-encode and modify the data (it deletes the first line)!

## Update the possible encoding
possible_encoding <- as.character(guess_encoding(kor_file_path)[1, 1])

## R fails to read files encoded in ASCII for some reason; however, there's a solution!
# Because UTF-8 is a superset of ASCII, all ASCII characters are UTF-8 characters!
# So far, there have been no issues with treating ASCII files like UTF-8 files
if (possible_encoding == "ASCII") {
  possible_encoding <- "UTF-8"
}


## Read the data from the modified (or not modified) Kor file
# Because it's a CSV file the delimiter is ","
exported_kor_file_data <- read_delim(kor_file_path, delim = ",", locale = locale(encoding = possible_encoding))

## Now, it's time to split the data by dates
# Using group_by, each element can be grouped according to its date
# Then, using group_split each group will be put into a separate tibble and then they all are stored in a list
split_data <- exported_kor_file_data |> 
  group_by(DATE, `SITE NAME`) |>
  group_split()


## Helper function
# Creates the name for the file when it's saved
create_file_name <- function (lakeID,date, error_appended = "") {
  return(paste(lakeID,"_", date, "_profile", error_appended, ".csv", sep = ""))
}

## Now, it's time to export all of the data in the correct format!
# for each dataframe in the split_data dataframe, do
##data.index <- 1
for (data.index in 1:length(split_data)) {
  #Split out the single data frame####
  temp.df <- split_data[[data.index]]
  
  
  
  #Get the number of rows for the profile
  numberOfRows<-nrow(temp.df)
  
  #Generate a backwards depth vector
  depth_vector<-seq(nrow(temp.df)*0.25-0.25,0,by=-0.25)
  
  
  # Create a data frame with the headings of the formatted csv
  formatted_data <- temp.df %>% 
    rename(Site_Name=`SITE NAME`)%>%
    dplyr::select(
      Date  = starts_with("DATE"),
      Time  = starts_with("TIME"),
      Site_Name,
      temp_degC  = starts_with("TEMP"),
      doConcentration_mgpL = starts_with("DO (MG"),
      doSaturation_percent = starts_with("DO (% SAT"),
      chlorophyll_RFU = starts_with("CHLOROPHYLL"),
      phycocyaninBGA_RFU_14C102008  = starts_with("PHYCOCYANIN"),
     # pH  = starts_with("pH-"),
      specificConductivity_uSpcm = starts_with("SP COND"),
      salinity_psu = starts_with("SAL (PSU"),
      tds_mgpL = starts_with("TDS"),
      barometerAirHandheld_mbars = starts_with("BAROMETER")) %>% 
    mutate(
      lakeID = case_when(
        Site_Name == "Osiris" ~ "OSR",
        Site_Name == "Mohonk" ~ "MHK",
        TRUE ~ NA_character_)) %>%  
    mutate(  
      Depth_m = depth_vector,
      turbidity_Fnu = NA,
      orp_MV = NA,
      waterPressure_barA = NA, 
      pH = NA 
      ) %>% 
    #lat/long/elev for mohonk from Olesky et al. 2024 and Osiris is from google
    mutate(latitude=case_when(lakeID=="MHK"~41.766,
                              lakeID=="OSR"~41.5797,
                              .default=NA), 
           
           longitude=case_when(lakeID=="MHK"~ -74.158,
                               lakeID=="OSR"~ -74.1662,
                               .default=NA), 
           altitude_m= case_when(lakeID == "MHK" ~ 379,
                                 lakeID == "OSR" ~ 354,
                                 .default = NA))
  
  #Get out the shortened lake name
  lakeID<-formatted_data$lakeID[1]
  
  #flips the rows of the dataframe
  formatted_data <- formatted_data[nrow(formatted_data):1, ]
  
  # Format the date to be file name friendly
  date <- temp.df$DATE[1]
  date_as_string <- sub("(\\d+)/(\\d+)/(\\d{4})$", "\\3/\\1/\\2", as.character(date))
  
  ## If there are no leading zeros for the month or day, then append a 0 to the string
  date_split <- strsplit(date_as_string, "/")
  
  year <- date_split[[1]][1]
  month <- date_split[[1]][2]
  day <- date_split[[1]][3]
  
  if (nchar(day) < 2) day <- paste("0", day, sep = "")
  if (nchar(month) < 2) month <- paste("0", month, sep = "")
  
  # Converts the date to a string
  date_as_string <- paste(year, month, day, sep = "_")
  
  
  KOR_FORMATTED_DATA_DIR <- file.path(MOHONK_DATA_DIR, "EXO1Sonde", "Profile_correct_format", year)
  
  
  # Path to the current file being created
  current_file_to_save <- file.path(KOR_FORMATTED_DATA_DIR, create_file_name(lakeID,date_as_string))
  
  # If the file is already there, then DO NOT overwrite it!
  #if (!file.exists(current_file_to_save)) {
  # Save the data frame to a CSV file with the new file path
  # If the file has mistakes, append [MISTAKE FOUND] to the file name
  # if (data_input_error == TRUE)
  #  save_file_name <- create_file_name(lakeID,date_as_string, error_type)
  #else
  # save_file_name <- create_file_name(lakeID,(date_as_string))
  
  # Since this file has mistakes, its name will be different an therefore current_file_to_save must be overwritten
  #current_file_to_save <- file.path(KOR_FORMATTED_DATA_DIR)
  
  # Ensure the file with mistakes does not exist already
  #if (!file.exists(current_file_to_save))
  readr::write_csv(formatted_data, current_file_to_save)
  
  
}
