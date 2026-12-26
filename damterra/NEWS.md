# damterra 0.7.0

* `undam()` and `compare_undam()` can cut the channel of a former stream into the rebuilt
  ground: `stream` gives its course, for example from a map made before the dam was built,
  with `stream_width_m`, `stream_bed` and `bank_slope`.
* The search for the toe of an existing dam no longer stops at a low bench. The lower part
  of the face beyond it is included in the footprint.

# damterra 0.6.0

* `dam_design()` accepts faces with benches, steps and several slopes, as points from the
  crest down (`face_up`, `face_down`). Volumes, footprints, figures and reports follow them.
* `dam_design(surface = )` takes the dam from a raster, such as the lidar data that contains
  an existing dam or a design surface. Its lowest crest point limits the freeboard.
* `read_dam()` measures the usual cross-section of an existing dam, with its benches, and
  returns it as a design that can be placed on any axis.

# damterra 0.5.0

* `undam()` removes an existing dam from the elevation data and rebuilds the ground beneath
  it, by a straight slope between the toes, along the course of the valley, with a smooth
  surface, or from an older survey such as a map from before the dam was built.
* The area to rebuild is found from the shape of the dam, or set by a width or a polygon.
* `compare_undam()` sets the methods side by side, with a table and a plot of the ground
  under the crest.

# damterra 0.4.0

* Dams can be embankments, walls or sheet pile walls: `dam_design(type = )`. Each type has
  its own default dimensions, and a depth below ground (`embedment_m`).
* The crest can be fixed at an elevation (`crest_m`) instead of following the water level.
* `embankment()` also reports freeboard, face area, foundation volume and, for sheet pile
  walls, sheet area.
* `dam_footprint()` returns the ground covered by the dam as a polygon.
* `compare_dams()` sets dams of different alignment, type and water level side by side,
  with a map of all of them.
* `dam_report()` adapts to the dam type and can include a comparison of scenarios.
* `plot()` draws the footprint, the foundation and sheet piles.

# damterra 0.3.0

* `embankment()` measures fill volume, footprint, crest length and displaced storage of an
  earthfill embankment on the terrain. `dam_design()` sets its cross-section.
* `compare_depths()` tabulates storage, area, fill and screening ratios across water depths.
* `flooded_land()` reports the area of each land class affected by the reservoir.
* `valley_profile()` and `plot(type = "profile")` give the long section of the reservoir.
* `dam_report()` writes a formatted, self-contained site report.
* `find_dam_sites()` now
  * ranks by storage per unit of embankment fill, single criteria or weighted scores,
  * accepts a range of volumes and selects the best depth at each crossing,
  * applies land-class limits and a maximum drainage area,
  * can exclude overlapping reservoirs,
  * records the outcome of every crossing evaluated in `crossings`.
* The column `required_m3` in the site table is now `storage_m3`, `unbeaten` is
  `nondominated`, and `efficiency` is replaced by `storage_ratio`.
* Figures share one style, with scale bar, north arrow and depth legend, in metric or US units.
* The LOCASIN benchmark now includes net storage and embankment fill for all 106 dams.

# damterra 0.2.0

* Dams can have any number of bends.
* `find_dam_sites()` tries dams along every stream and ranks them. `site_model()` opens one.
* `dam_uncertainty()` shows how errors in terrain, dam position and volume change the answer.
* `culverts` in `dam_model()` lets water pass road embankments. `suggest_culverts()`
  looks for likely ones.
* `flow_network()` traces drainage once for reuse with many dams.
* `upstream` can be left out of `dam_model()`.
* All 106 dams tried by LOCASIN are included as a benchmark: `locasin_dams()`.

# damterra 0.1.0

First version.

* Pool, storage curve and water depth behind a straight dam.
* Water level for a required volume.
* Drainage area of a dam and storm runoff.
* Optional 'WhiteboxTools' engine for storage, drainage, filling and breaching, and a
  whole-terrain site index.
* Checked against exact shapes, LOCASIN's published test case and 'WhiteboxTools'.
