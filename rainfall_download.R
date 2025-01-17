library(httr2)
library(dplyr)
library(tidyr)
library(purrr)
library(data.table)
library(stringr)

# FUNCTIONS ####

get_channels <- function(base_url, token, site_id) {
  url <- paste0(base_url, "/sites/", site_id, "/channels")
  
  req <- request(url) %>%
    req_headers(Authorization = paste("Bearer", token))
  
  resp <- req_perform(req) %>%
    resp_body_json()
  
  df <- map_dfr(resp$Resources, ~ data.frame(
    channel_name = .x$Name,
    channel_id = .x$Id,
    channel_type = ifelse(!is.null(.x$ChannelType), .x$ChannelType, NA),
    channel_unit = ifelse(!is.null(.x$Unit), .x$Unit, NA),
    stringsAsFactors = FALSE
  )) %>%
    filter(
      channel_name == "FINAL Rainfall" & channel_unit == "mm" |
      channel_name == "QAQC Data Flags"
    )
  
  if (all(c("FINAL Rainfall", "QAQC Data Flags") %in% df$channel_name)) {
    df_wide <- df %>%
      select(channel_name, channel_id) %>%
      pivot_wider(
        names_from = channel_name,
        values_from = channel_id
      ) %>%
      mutate(site_id = site_id) %>%
      select("site_id" = "site_id", "rainfall_id" = "FINAL Rainfall", "qaqc_id" = "QAQC Data Flags")
    
    return(df_wide)
    
  } else {
    print(paste("Site", site_id, "does not contain both final channels."))
    return(NULL)
  }
}

download_channel <- function(base_url, token, site_id, channel_id, start_date = NA, end_date = NA) {
  # Define URL
  url <- paste0(base_url, "/sites/", site_id, "/channels/", channel_id, "/data")
  
  # Define HTTP Request
  req <- request(url) %>%
    req_url_query(startDateFilter = start_date,
                  endDateFilter = end_date) %>%
    req_headers(Authorization = paste("Bearer", token))
  
  # Perform Request and Format Response
  tryCatch(
    {
      resp <- req_perform(req) %>%
        resp_body_json()
      
      df <- map_dfr(resp$Resources, 
                    ~ data.frame(
                      datetime = .x$DataTime,
                      value = .x$DataValue,
                      stringsAsFactors = FALSE
                    )
      )
      
      return(df)
    },
    error = function(e) {
      print(paste("site ID:", site_id, ", channel ID:", channel_id, "resulted in an error."))
      return(NULL)
    }
  )
  
}

download_site <- function(base_url, token, site_id, rainfall_id, qaqc_id, start_date = NA, end_date = NA) {
  df_rainfall <- download_channel(base_url, token, site_id, rainfall_id, start_date, end_date)
  df_qaqc <- download_channel(base_url, token, site_id, qaqc_id, start_date, end_date)
  
  if(!is.null(df_rainfall) & !is.null(df_qaqc)) {
    df_rainfall <- df_rainfall %>% select("Timestamp" = datetime, "Rainfall Depth (mm)" = value)
    df_qaqc <- df_qaqc %>% select("Timestamp" = datetime, "Flag" = value)
    
    
    df_merged <- df_rainfall %>%
      full_join(df_qaqc, by = "Timestamp") %>%
      mutate(
        Timestamp = gsub("-", "/", sub("T", " ", Timestamp))
      )
    
    return(df_merged)
  } else {
    return(NULL)
  }
}

# AUTHENTICATION ####

# Define base url
base_url <- "https://developers.flowworks.com/fwapi/v2"

# Define FlowWorks credentials
credentials <- list(
  UserName = "Ahoover",
  Password = "Tristan2295!"
)

# Define HTTP Request
req <- request(paste0(base_url, "/tokens")) %>%
  req_body_json(credentials)

# Perform Request and Receive Token
token <- req_perform(req) %>%
  resp_body_json()

# ID LOOKUP DICTIONARY ####

# Define URL
url <- paste0(base_url, "/sites")

# Define HTTP Request
req <- request(url) %>%
  req_url_query(siteTypeFilter = "Rainfall") %>%
  req_headers(Authorization = paste("Bearer", token))

# Perform Request and Format Response
resp <- req_perform(req) %>%
  resp_body_json()

# Create lookup dictionary for site_id
df_lookup <- map_dfr(resp$Resources, ~ data.frame(
  name = .x$Name,
  site_id = .x$Id,
  stringsAsFactors = FALSE
)) %>%
  filter(
    !(name %in% c("VA01 Rain Gauge", "VA30 Rain Gauge"))
  )

# Add channel ID's to the lookup dictionary

df_channels <- lapply(df_lookup$site_id, function(site_id) {
  result <- get_channels(base_url = base_url, site_id = site_id, token = token)
  if(!is.null(result)) {
    return(result)
  } else {
    return(NULL)
  }
}) %>%
  map_dfr(
    ~ data.frame(
      site_id = .x$site_id,
      rainfall_id = .x$rainfall_id,
      qaqc_id = .x$qaqc_id,
      stringsAsFactors = FALSE
    )
  )

df_lookup <- left_join(df_lookup, df_channels, by = "site_id")

# DOWNLOAD DATA ####
for (i in 1:nrow(df_lookup)) {
  site_name = df_lookup[i, 1]
  file_name = paste0("rainfall_csvs/", site_name, ".csv")
  
  site_id = df_lookup[i, 2]
  rainfall_id = df_lookup[i, 3]
  qaqc_id = df_lookup[i, 4]
  
  # Download Site Data
  df <- download_site(base_url = base_url, token = token, site_id = site_id, rainfall_id = rainfall_id, qaqc_id = qaqc_id, start_date = "2019-01-01T00:00:00", end_date = "2024-01-01T00:00:00")
  
  if (!is.null(df)) {
    print(paste0(i, "/", nrow(df_lookup), " - ", site_name, " Downloaded."))
    write(paste0("Site Name, ", site_name), file_name)
    fwrite(df, file_name, append = TRUE, col.names = TRUE)
  }
}








# 
# test <- download_channel(base_url, token, site_id = "20081", channel_id = "15484", start_date = "2015-01-01T00:00:00")
#   
# test2 <- download_site(base_url, token, "20081", "15484", "15485", "15486", start_date = "2015-01-01T00:00:00")
# resp <- get_channels(base_url, "20081", token)
# 
# for (i in 1:10) {
#   print(i)
# }
# test2 <- test2 %>% mutate(Timestamp = gsub("-", "/", sub("T", " ", Timestamp)))
# write(paste0("Site Name, ", df_lookup$name[1]), "testing.csv")
# fwrite(test2, "testing.csv", append = TRUE, col.names = TRUE)
# 
# test3 <- df_lookup %>% filter(is.na(depth_id))
