# LOCASIN test case

Files derived from the test case of LOCASIN, <https://github.com/steschemacher/LOCASIN>,
copyright (c) 2019 steschemacher, BSD 3-Clause License (see `LICENSE`).

* `dem5.tif`: `testcase/data/dem5.txt` as a compressed GeoTIFF, with the coordinate
  system EPSG:31468 added. Elevations in metres.
* `walls.csv`: centres of the cells on LOCASIN's dam axis, from `refGK_dam_coords`
  and `dam_elevations` in `testcase/results/basins_selected.mat`, moved by half a
  cell because LOCASIN stores the lower left corner.
* `dams.csv`: straight line fitted to those cells and lengthened until both ends
  stand above the crest. The upstream points are ours.
* `curves.csv`: `ShA_wall` from the same result file.
* `candidates.csv` and `candidate_cells.csv`: all 106 dams that LOCASIN tried, with
  its vertical-wall areas and volumes (`area_m2`, `volume_m3`), storage behind the sloping
  embankment (`net_volume_m3`), embankment fill (`fill_m3`, 3 m crest and 2:1 slopes), and
  the cells on each dam axis as cell numbers of `dem5.tif`. From `testcase/results/dam_points.mat`.

Terrain source given by LOCASIN: Bayerische Vermessungsverwaltung (2015), Gelaendemodell
DGM1, and Bayerisches Landesamt fuer Umwelt.

`data-raw/locasin.R` and `data-raw/locasin.py` in the source repository rebuild these files.
