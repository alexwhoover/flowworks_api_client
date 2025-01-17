# Import functions
source("H:/ISDP/3_Projects/1_City_Wide/Monitoring/Data_Management/400_Project_Work/R Tools/flowworks_download/download_functions.R")

# Request an authentication token from FlowWorks, which must be used in any API requests
token <- get_token(username = "xxxx", password = "xxxx")

# Get a list of all sites on FlowWorks
# This step could also be done manually, but I did not want to type out all the site names
# Example of manual way: sites <- c("Creekside Rain Gauge", "Dunbar Library Rain Gauge", ...)
sites <- get_site_lookup(token) %>%
  # Filter full site name list for sites that contain the text string "Rain" and do not contain the text string "VA".
  filter(grepl("Rain", site_name) & !grepl("VA", site_name)) %>%
  # Pull the site_name column and convert it to a list
  pull(site_name)

print(sites)

# Define directory for csvs to be saved
directory <- "H:/ISDP/3_Projects/1_City_Wide/Monitoring/Data_Management/400_Project_Work/R Tools/flowworks_download/testing_downloads"

# Define the common channel names that are common amongst the sites provided in "sites"
common_channel_names_list = c("FINAL Rainfall", "QAQC Data Flags")

# Give column header names for the csv corresponding to the channel names in "common_channel_names_list"
header_list = c("Rainfall (mm)", "QAQC Flags")

# Define the start date of download
start_date = "2024-01-01T00:00:00"

# Define the end date of download
end_date = "2024-02-01T00:00:00"

# Download data
dl_multi_site(token, directory, sites[1:5], common_channel_names_list, header_list, start_date, end_date)
