## Author

Alex Hoover (alex.hoover@vancouver.ca, alexwhoover@gmail.com)

# FlowWorks API Python Client

This repository provides a Python client (`FlowWorksClient`) for interacting with the FlowWorks API, enabling you to authenticate, list sites and channels, and download channel data as pandas DataFrames or CSV files.

## Features

- Authenticate with FlowWorks API using your username and password
- List available sites and channels
- Download data for individual or multiple channels as pandas DataFrames
- Export channel data to CSV

## Installation

Clone this repository and ensure you have Python 3.7+ and the following packages installed:

- `requests`
- `pandas`

You can install dependencies with:

```bash
pip install pandas requests
```

## Usage

See `scripts/example_usage.py` for a complete example. Below is a typical workflow:

### 1. Import and Initialize the Client

```python
from flowworks.client import FlowWorksClient

client = FlowWorksClient(username="your_username", password="your_password")
```

### 2. Download Multiple Channel Data to CSV

```python
client.dl_channels_to_csv(
	"SITE_NAME",
	["Channel 1", "Channel 2", "Channel 3"],
	path="data/output.csv",
	start_date="YYYY-MM-DDTHH:MM:SS",  # Optional: filter by date
    	end_date="YYYY-MM-DDTHH:MM:SS"     # Optional: filter by date
)
```

### 3. Download Channel Data as DataFrame

```python
df = client.dl_channels(
	"SITE_NAME",
	["Channel 1", "Channel 2"]
    	start_date="YYYY-MM-DDTHH:MM:SS",  # Optional: filter by date
    	end_date="YYYY-MM-DDTHH:MM:SS"     # Optional: filter by date
)
```

## API Reference

### `FlowWorksClient`

#### Initialization

```python
FlowWorksClient(username, password, base_url="https://developers.flowworks.com/fwapi/v2")
```
- `username`: Your FlowWorks username
- `password`: Your FlowWorks password
- `base_url`: (Optional) API base URL

#### Methods

- `dl_channel(site_name, channel_name, **kwargs)`
	- Download a single channel as a DataFrame.
- `dl_channels(site_name, channel_list, **kwargs)`
	- Download multiple channels and merge as a DataFrame (full outer join on timestamp).
- `dl_channel_to_csv(site_name, channel_name, path, **kwargs)`
	- Download a single channel and save to CSV.
- `dl_channels_to_csv(site_name, channel_list, path, **kwargs)`
	- Download multiple channels and save to CSV.

## Example

```python
from flowworks.client import FlowWorksClient

client = FlowWorksClient(username="COV_user", password="Slug123")

client.dl_channels_to_csv(
	"DTS_423498_US1",
	["Final Depth", "Final Velocity", "Final Flow"],
	path="data/DTS_423498_US1.csv",
	start_date="2024-10-01T00:00:00"
)
```

## Notes

- The client automatically authenticates and caches site/channel lookups.
- All channel data is returned as pandas DataFrames, with timestamps as the merge key.