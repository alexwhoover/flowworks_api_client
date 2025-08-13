# Set path to parent folder
import sys
from pathlib import Path
sys.path.append(str(Path(__file__).resolve().parent.parent))

# Import FlowWorksClient class
from flowworks.client import FlowWorksClient

client = FlowWorksClient(username="ahoover", password="Tristan2295!")

client.dl_channels_to_csv("DTS_423498_US1", ["Final Depth", "Final Velocity", "Final Flow"], path = "data/DTS_423498_US1.csv", start_date = "2024-10-01T00:00:00")