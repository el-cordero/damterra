# Data and results of the Germantown Dam case study and the verification

The scripts calculate the values reported in the article on damterra. Run them from the main folder of the repository, for example
`Rscript analysis/exact-valleys.R`.

| Script | Calculates | Time |
|---|---|---|
| `germantown.R` | Removal of the dam from lidar data, storage at the published levels, highest usable level, site search | 2 min |
| `germantown-alternatives.R` | Built dam and selected sites at equal storage, uncertainty of level and depth. Run after `germantown.R`. | 4 min |
| `germantown-survey.R` | Comparison with the field survey made before construction and with the design cross section. Run after `germantown.R`. | 1 min |
| `reference-dams.R` | Comparison with the 106 reference dams published with LOCASIN | 1 min |
| `exact-valleys.R` | Storage in 1,440 V-shaped valleys with a known solution | 5 min |
| `benchmark.R` | Results and run times by cell size | 10 min |

The three Germantown scripts need the lidar tiles of the U.S. Geological Survey, which are not included because of their size (1.8 GB).
Download the 1 m DEM tiles x71y439, x71y440, x71y441, x72y439, x72y440 and x72y441 of the project OH_Statewide_Phase3_2021_B21 from
https://apps.nationalmap.gov/downloader/ into one folder and pass this folder to the scripts:
`Rscript analysis/germantown.R <folder>`. The prepared 10 m terrain in `data/` is sufficient for trying the package on the case study.

## data

Coordinates are in UTM zone 16N (NAD 83), and elevations are in meters above NAVD 88 unless stated otherwise.

| File | Contents | Source |
|---|---|---|
| `germantown-ground-10m.tif` | Terrain after removal of the dam, 10 m cells | USGS lidar DEM of 2021 |
| `germantown-axis.gpkg` | Axis of the dam | This study |
| `germantown-scenarios.json` | Built dam and two alternative sites, for the application | This study |
| `germantown-lidar-dam-site.tif` | Lidar surface with the dam | USGS lidar DEM of 2021 |
| `germantown-800ft-lidar.geojson` | Shoreline at 800 ft calculated from the lidar data | This study |
| `germantown-usgs-map-1905-1909.tif`, `germantown-usgs-dam-site.tif` | Joined topographic maps of the Miamisburg and Oxford quadrangles, and a detail at the dam | USGS, 1908 and 1911 |
| `germantown-800ft-contour-smooth.geojson` | 800 ft contour traced from the maps and smoothed | This study |
| `germantown-dam-1906-contours.geojson`, `germantown-dam-contours-smooth.geojson` | Contours at the dam traced from the maps, as traced and smoothed, in feet | This study |
| `germantown-survey-1920.csv` | Storage and inundated area at 30 water levels from the field survey made before construction, transcribed, in US customary units | Woodward (1920), Tables VII and X to XII |
| `germantown-original-axis-1920.csv` | Original ground along the axis of the dam, read from the longitudinal section, in feet | Woodward (1920), Figure 14 |

Woodward, S. M. (1920), *Hydraulics of the Miami flood control project*, Technical Reports, Part VII, The Miami Conservancy District, is available at http://depts.washington.edu/sjbx/Burges/.

Data of the U.S. Geological Survey are in the public domain. The other files are covered by the license of the repository.

## results

| File | Contents |
|---|---|
| `germantown-storage.csv` | Published and calculated storage and area for seven floods and the spillway level, on 5, 10 and 20 m cells |
| `germantown-survey.csv` | Storage and area of the original survey and of the lidar terrain at 28 levels |
| `germantown-design-fill.csv`, `germantown-axis-ground.csv` | Embankment volume for the measured and the design cross section, and the original and reconstructed ground along the axis |
| `germantown-sites.csv` | Sites selected by the search |
| `germantown-alternatives.csv`, `germantown-profiles.csv` | Water level, fill, length and height of the built dam and the selected sites at equal storage, and the ground along their axes |
| `germantown-uncertainty.csv`, `germantown-uncertainty-runs.csv` | Medians and 90% intervals by source of error, and the single simulations |
| `exact-valleys.csv`, `exact-valleys-runs.csv` | Storage error by relative cell size, and the single grids |
| `reference-dams.csv` | Net storage and fill of the 106 reference dams, damterra and LOCASIN |
| `benchmark.csv` | Water level, quantities and run times by cell size, on two cores of an Intel Xeon processor at 2.1 GHz |

The reference results of LOCASIN are from Teschemacher et al. (2020), https://doi.org/10.3390/w12051491, under the BSD 3-Clause License.
