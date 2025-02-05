# Author: Alex Hoover
# Date Created: October, 2024
# Date Updated: October 24, 2024
# - Fixed column headers sometimes not aligning with data in dl_multi_site()



library(httr2)
library(dplyr)
library(tidyr)
library(purrr)
library(data.table)

# Inputs:
# - username: FlowWorks username.
# - password: FlowWorks password.
# - base_url: The base url for the http request.
#
# Output:
# - A character string token
get_token <- function(username, password, base_url = "https://developers.flowworks.com/fwapi/v2") {
  # Define FlowWorks credentials
  credentials <- list(
    UserName = username,
    Password = password
  )
  
  # Define HTTP Request
  req <- request(paste0(base_url, "/tokens")) %>%
    req_body_json(credentials)
  
  # Perform request
  response <- req_perform(req)
  
  # Check if the status code is 401 (Unauthorized)
  if (response$status_code == 401) {
    stop("Error 401: Unauthorized. Please check your username and password.")
  }
  
  # Perform Request and Receive Token
  token <- response %>%
    resp_body_json()
  
  return(token)
}

# Inputs:
# - token: The user token to authenticate http request
# - site_name: The Flowworks site name
# - base_url: API endpoint
#
# Outputs:
# - The Flowworks site id of the site as a character string
get_site_id_from_name <- function(token, site_name, base_url = "https://developers.flowworks.com/fwapi/v2") {
  # Define endpoint URL
  url <- paste0(base_url, "/sites")
  
  # Define HTTP Request
  req <- request(url) %>%
    req_url_query(siteNameFilter = site_name) %>%
    req_headers(Authorization = paste("Bearer", token))
  
  # Perform Request and Format Response
  resp <- req_perform(req) %>%
    resp_body_json()
  
  if(length(resp$Resources) == 0) {
    stop("No site found with that name.")
  }
  
  # Reformat the response to a dataframe
  # This is necessary because the siteNameFilter is not an exact match. It can return multiple sites if the name is included in another.
  # Ex. DTN_CSO001 and DTN_CSO001_OLD
   site_id <- map_dfr(resp$Resources, ~ data.frame(
    site_name = .x$Name,
    site_id = .x$Id,
    stringsAsFactors = FALSE
  )) %>%
    filter(site_name == !!site_name) %>%
     pull(site_id)
  
  if(length(site_id) > 1) {
    warning("Site name not unique. Multiple sites found.")
  }
  
  return(as.character(site_id))
}

# Inputs:
# - token: The user token to authenticate http request
# - site_id: The site ID
# - base_url: The base url for the http request
#
# Output:
# - A dataframe with columns site_id, channel_name, channel_id, channel_type, channel_unit
# - Output contains all channels for a given site
get_channels <- function(token, site_id, base_url = "https://developers.flowworks.com/fwapi/v2") {
  # Define endpoint URL
  url <- paste0(base_url, "/sites/", site_id, "/channels")
  
  # Create the request to be sent
  req <- request(url) %>%
    req_headers(Authorization = paste("Bearer", token))
  
  # Send the request
  resp <- req_perform(req) %>%
    resp_body_json()
  
  # Reformat the response to a dataframe
  df <- map_dfr(resp$Resources, ~ data.frame(
    channel_name = .x$Name,
    channel_id = .x$Id,
    channel_type = ifelse(!is.null(.x$ChannelType), .x$ChannelType, NA),
    channel_unit = ifelse(!is.null(.x$Unit), .x$Unit, NA),
    stringsAsFactors = FALSE
  )) %>%
    mutate(site_id = site_id) %>%
    select(site_id, everything())
  
  return(df)
}

# Inputs:
# - token: The user token to authenticate http request
# - site_id: The Flowworks site ID
# - channel_name: The Flowworks channel name
# - base_url: API endpoint
#
# Outputs:
# - The Flowworks channel id as a character string
get_channel_id_from_name <- function(token, site_id, channel_name, base_url = "https://developers.flowworks.com/fwapi/v2") {
  df_channels <- get_channels(token, site_id)
  
  if(!(channel_name %in% df_channels$channel_name)) {
    stop("Channel name does not exist for site.")
  }
  
  
  channel_id <- df_channels %>%
    filter(channel_name == !!channel_name) %>%
    pull(channel_id)
  
  return(as.character(channel_id))
}



# Inputs:
# - token: The user token to authenticate http request
# - site_id: The site ID
# - channel_id: The channel ID
# - start_date: The start date for downloaded data in format yyyy-mm-ddThh:mm:ss. Period is inclusive of start_date.
# - end_date: The end date for downloaded data in format yyyy-mm-ddThh:mm:ss. Period is inclusive of end_date.
# - interval_unit: To be used if not using start_date and end_date. Options are 'Y', 'M', 'D', 'HH', 'MM', 'SS'
# - interval_duration: To be used if not using start_date and end_date. An integer specifying the number of interval units to retrieve.
# - base_url: The base url for the http request
#
# Output:
# - A dataframe with column headers 'datetime' and 'value'
#
# Example:
# - start_date = '2015-01-01T00:00:00' and end_date = '2015-12-31T11:55:00' will download all data from 2015
# - interval_unit = 'M' and interval_duration = 5 will download the last 5 months of data
dl_channel_by_id <- function(token, site_id, channel_id, start_date = NA, end_date = NA, interval_unit = NA, interval_duration = NA, base_url = "https://developers.flowworks.com/fwapi/v2") {
  # Define endpoint URL
  url <- paste0(base_url, "/sites/", site_id, "/channels/", channel_id, "/data")
  
  # Define HTTP Request
  req <- request(url) %>%
    req_url_query(startDateFilter = start_date,
                  endDateFilter = end_date,
                  intervalTypeFilter = interval_unit,
                  intervalNumberFilter = interval_duration) %>%
    req_headers(Authorization = paste("Bearer", token))
  
  # Perform Request and Format Response
    response <- req_perform(req)
    
    if (response$status_code == 401) {
      stop("Error 401: Unauthorized. Please check inputs")
    }
    
    response <- response %>% resp_body_json()
    
    if (length(response$Resources) == 0) {
      stop("Error: The HTTP request was successful, but returned no data. Ensure that the period requested contains data.")
    }
    
    df <- map_dfr(response$Resources, 
                  ~ data.frame(
                    datetime = .x$DataTime,
                    value = .x$DataValue,
                    stringsAsFactors = FALSE
                  )
    ) %>% mutate(
      datetime = as.POSIXct(datetime, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
    )
    
    return(df)
}

# Inputs:
# - token: The user token to authenticate http request
# - site_name: The site name
# - channel_name: The channel name
# - start_date: The start date for downloaded data in format yyyy-mm-ddThh:mm:ss. Period is inclusive of start_date.
# - end_date: The end date for downloaded data in format yyyy-mm-ddThh:mm:ss. Period is inclusive of end_date.
# - interval_unit: To be used if not using start_date and end_date. Options are 'Y', 'M', 'D', 'HH', 'MM', 'SS'
# - interval_duration: To be used if not using start_date and end_date. An integer specifying the number of interval units to retrieve.
# - base_url: The base url for the http request
#
# Output:
# - A dataframe with column headers 'datetime' and 'value'
#
# Example:
# - start_date = '2015-01-01T00:00:00' and end_date = '2015-12-31T11:55:00' will download all data from 2015
# - interval_unit = 'M' and interval_duration = 5 will download the last 5 months of data
dl_channel_by_name <- function(token, site_name, channel_name, start_date = NA, end_date = NA, interval_unit = NA, interval_duration = NA, base_url = "https://developers.flowworks.com/fwapi/v2") {
  # Get site_id and channel_id from names
  site_id <- get_site_id_from_name(token, site_name, base_url)
  channel_id <- get_channel_id_from_name(token, site_id, channel_name, base_url)
  
  # Download data
  df <- dl_channel_by_id(token, site_id, channel_id, start_date, end_date, interval_unit, interval_duration, base_url)
  
  return(df)
}



# Inputs:
# - token: The user token to authenticate http request
# - site_id: The site ID
# - channel_list: A list of channel ID's
# - header_list: A list of corresponding header names for channel_list. channel_list and headers_list must of same length.
# - start_date: The start date for downloaded data in format yyyy-mm-ddThh:mm:ss. Period is inclusive of start_date.
# - end_date: The end date for downloaded data in format yyyy-mm-ddThh:mm:ss. Period is inclusive of end_date.
# - interval_unit: To be used if not using start_date and end_date. Options are 'Y', 'M', 'D', 'HH', 'MM', 'SS'
# - interval_duration: To be used if not using start_date and end_date. An integer specifying the number of interval units to retrieve.
# - base_url: The base url for the http request
#
# Output:
# - A long dataframe with columns site_id, channel_header, datetime, value
dl_multi_channel_by_id <- function(token, site_id, channel_list, header_list, start_date = NA, end_date = NA, interval_unit = NA, interval_duration = NA, base_url = "https://developers.flowworks.com/fwapi/v2") {
  data_list <- list()
  
  if(length(channel_list) != length(header_list)) {
    stop("channel_list and header_list are different lengths.")
  }
  
  for (i in 1:length(channel_list)) {
    tryCatch({
      channel_id <- channel_list[i]
      channel_header <- header_list[i]
      temp_df <- dl_channel_by_id(token, site_id, channel_id, start_date, end_date, interval_unit, interval_duration, base_url)
      data_list[[channel_header]] <- temp_df
    }, error = function(e) {
      warning(paste0("An error has occured while downloading data for channel: ", channel_list[i], " from site: ", site_id, "Error: ", e$message))
    })
  }
  
  df <- map_dfr(data_list, ~tibble(.x), .id = "channel_header") %>%
    mutate(site_id = site_id) %>%
    select(site_id, channel_header, datetime, value)
  
  return(df)
}


# Inputs:
# - token: user token to authenticate http request
#
# Output:
# - A dataframe with columns site_name, site_id
# - The dataframe contains the corresponding site_id for every site on FlowWorks
get_site_lookup <- function(token, base_url = "https://developers.flowworks.com/fwapi/v2") {
  # Define endpoint URL
  url <- paste0(base_url, "/sites")
  
  # Define HTTP Request
  req <- request(url) %>%
    req_headers(Authorization = paste("Bearer", token))
  
  # Perform Request and Format Response
  resp <- req_perform(req) %>%
    resp_body_json()
  
  # Create lookup dictionary for site_id
  df_lookup <- map_dfr(resp$Resources, ~ data.frame(
    site_name = .x$Name,
    site_id = .x$Id,
    stringsAsFactors = FALSE
  ))
  
  return(df_lookup)
}

# Inputs:
# - df: A df from dl_multi_channel_by_id
# - site_name: Name of site
# - file_name: Name for file
# - directory: Directory to save csv file
#
# Output:
# - A saved csv file in the directory specified, with name equal to file_name
dl_csv <- function(df, site_name, file_name, directory) {
  filepath <- paste0(directory, "/", file_name, ".csv")
  
  df_long <- df %>%
    select(datetime, channel_header, value) %>%
    pivot_wider(names_from = "channel_header", values_from = "value") %>%
    arrange(datetime) %>%
    mutate(datetime = format(datetime, format = "%Y/%m/%d %H:%M:%S")) %>%
    select("Timestamp" = datetime, everything())
  
  write(paste0("Site Name, ", site_name), filepath)
  fwrite(df_long, filepath, append = TRUE, col.names = TRUE)
}

# Inputs:
# - token: user token to authenticate http request
# - directory: Directory to save csv file
# - site_names_list: A list of character strings containing the site names to download
# - common_channel_names_list: A list of character strings of common channel names to download from FlowWorks
# - header_list: A list of character strings of corresponding column header names for the common channel names
# - start_date: The start date for downloaded data in format yyyy-mm-ddThh:mm:ss. Period is inclusive of start_date.
# - end_date: The end date for downloaded data in format yyyy-mm-ddThh:mm:ss. Period is inclusive of end_date.
# - interval_unit: To be used if not using start_date and end_date. Options are 'Y', 'M', 'D', 'HH', 'MM', 'SS'
# - interval_duration: To be used if not using start_date and end_date. An integer specifying the number of interval units to retrieve.
# - base_url: The base url for the http request
#
# Output:
# - Multiple downloaded csvs in the chosen directory. The names of the files correspond to the site name.
dl_multi_site <- function(token, directory, site_names_list, common_channel_names_list, header_list, start_date = NA, end_date = NA, interval_unit = NA, interval_duration = NA, base_url = "https://developers.flowworks.com/fwapi/v2") {
  # Get site_id lookup table
  df_lookup <- get_site_lookup(token) %>%
    # Filter for desired sites
    filter(site_name %in% site_names_list)
  
  for (site_name in site_names_list) {
    tryCatch({
        # Get site_id from site_name
        site_id <- df_lookup %>%
          filter(site_name == !!site_name) %>%
          pull(site_id) %>%
          as.character()
        
        # Get all channels for current site
        channels_df <- get_channels(token, site_id)
        
        # Filter channels to only include the common_channel_names_list
        filtered_channels <- channels_df %>%
          filter(channel_name %in% common_channel_names_list)
        
        # Extract the channel IDs from filtered_channels
        channel_list <- filtered_channels %>%
          arrange(match(channel_name, common_channel_names_list)) %>%
          pull(channel_id)
        
        # Use the header_list as the headers
        if (length(channel_list) != length(header_list)) {
          stop("Mismatch between number of channels and headers.")
        }
        
        # Download the data for the current site using dl_multi_channel_by_id
        site_data <- dl_multi_channel_by_id(
          token = token,
          site_id = site_id,
          channel_list = channel_list,
          header_list = header_list,
          start_date = start_date,
          end_date = end_date,
          interval_unit = interval_unit,
          interval_duration = interval_duration,
          base_url = base_url
        )
        
        # Save the data as a CSV using dl_csv
        dl_csv(site_data, site_name, site_name, directory)
        
        # Print message
        print(paste0(site_name, " has been downloaded. (", which(site_names_list == site_name), " / ", length(site_names_list), ")"))
    }, error = function(e) {
      warning(paste0("An error has occured while downloading data for site: ", site_name, ". Error: ", e$message))
    })
  }
}

# EXAMPLE USAGE
# token <- get_token(username = ****, password = ****)
# df <- get_site_lookup(token)
# 
# 
# directory <- "C:/Git/FlowworksAPI/Downloads"
# site_names_list <- fread("CSO_sites.csv", header = FALSE) %>% pull()
# common_channel_names_list = c("Final Depth", "Final Velocity", "Final Flow")
# header_list = c("Depth (mm)", "Velocity (m/s)", "Flow (L/s)")
# start_date = "2024-01-01T00:00:00"
# end_date = "2024-12-31T23:59:00"
# 
# dl_multi_site(token, directory, site_names_list, common_channel_names_list, header_list, start_date, end_date)
