# Opens the application from the source folders.
# Stop it with the Stop button or Esc. Source this file again after editing code.
source("load.R")

print(launch_studio())

# With your own terrain, placed in the data folder:
# print(launch_studio("data/my-terrain.tif", z_unit = "ft"))

# To continue with scenarios saved from the application:
# print(launch_studio("data/my-terrain.tif", z_unit = "ft", scenarios = "data/dam-scenarios.json"))
