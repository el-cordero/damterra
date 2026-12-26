# damterrastudio 0.3.1

* Dams, contours and layers appear on the map when correction grids for a coordinate system cannot be downloaded,
  for example behind a company firewall.
* The storage axis and the results strip leave room for volumes of many million cubic metres.

# damterrastudio 0.3.0

* Vertices can be added, moved and deleted on the map, with the keyboard, in a table of coordinates or as text.
* Undo and redo for alignments, culverts, dam sections and the list of scenarios.
* Dam types: embankment, wall and sheet pile, each with its own dimensions, a section drawn to scale and its
  footprint on the map. The crest can follow the water level or stay at a fixed elevation.
* Scenarios replace alternatives. One is always active. Copy, rename, delete and show all
  dams and reservoirs on the map, comparison at each scenario's own level or at one requirement, and a file to
  save and reopen them.
* Contours stay readable on aerial imagery: outlined lines, labels on index contours, and a choice of interval,
  colour and weight. Terrain shading steps back when a basemap is chosen.
* Searchable user guide inside the application, linked from each panel. `studio_guide()` writes it as a page.
* Scenarios are kept when terrain is clipped or replaced by other data for the same area.

# damterrastudio 0.2.0

* Redesigned interface: workflow rail, results strip, neutral relief and one accent for dams.
* Engineering terminology throughout.
* Embankment section inputs, with crest length, fill volume and net storage per unit of fill updated live.
* Long section of the reservoir beside the valley cross-section.
* Site report with one click: key figures, site plan, sections, quantities, assumptions and limitations.
* Screening by storage per unit of fill, with land-class limits, a maximum drainage area, non-overlapping
  reservoirs and the outcome of every crossing on the map.
* Affected land by class for any polygon layer.
* Alternatives compared side by side, including embankment quantities.
* Acre-feet and cubic yards by default in US units. Starting values now match the units chosen.
* Entered volumes no longer drift when units are switched repeatedly.

# damterrastudio 0.1.0

First version.
