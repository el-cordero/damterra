"""Read LOCASIN's result file. Usage: python3 locasin.py <LOCASIN folder> <output folder>"""
import csv, os, sys
import h5py
import numpy as np

src, out = sys.argv[1:3]
f = h5py.File(os.path.join(src, "testcase/results/basins_selected.mat"), "r")
g = f["basins_selected"]
walls, curves, tops = [], [], []
for i in (0, 1):
    get = lambda k: np.array(f[g[k][()].ravel()[i]])
    top = float(get("dam_top_elev").ravel()[0])
    xy, el = get("refGK_dam_coords"), get("dam_elevations").ravel()
    tops.append([i + 1, repr(top)])
    walls += [[i + 1, x + 2.5, y + 2.5] for (x, y), e in zip(xy, el) if abs(e - top) < 1e-3]
    curves += [[i + 1, *map(float, r)] for r in get("ShA_wall").T]
for name, head, rows in (("walls", ["basin", "x", "y"], walls),
                         ("curves", ["basin", "volume_m3", "depth_m", "area_m2"], curves),
                         ("tops", ["basin", "crest_m"], tops)):
    with open(os.path.join(out, name + ".csv"), "w", newline="") as h:
        w = csv.writer(h); w.writerow(head); w.writerows(rows)

# Every dam that LOCASIN tried: storage behind a vertical wall, storage behind the
# sloping embankment, and embankment fill.
g = h5py.File(os.path.join(src, "testcase/results/dam_points.mat"), "r")
p = g["dam_points"]
dams, cells = [], []
for i in range(p["acc"].size):
    get = lambda k: np.array(g[p[k][()].ravel()[i]])
    top = float(get("dam_top_elev").ravel()[0])
    dams.append([i + 1, get("x_coord").item() + 2.5, get("y_coord").item() + 2.5, repr(top),
                 get("dam_axis_lengths").ravel()[0], get("basin_areas").ravel()[-1],
                 get("basin_volumes").ravel()[-1], get("basin_volumes").ravel()[0],
                 get("dam_volumes").ravel()[0]])
    xy = get("refGK_dam_coords")
    el = get("dam_elevations").reshape(len(xy), -1)[:, 0]
    # Column and row on the 262 by 133 grid, as one-based cell numbers of terra.
    for (x, y), e in zip(xy, el):
        if abs(e - top) < 1e-3:
            col = round((x - 4472949) / 5) + 1
            row = 133 - round((y - 5543742) / 5)
            cells.append([i + 1, (row - 1) * 262 + col])
for name, head, rows in (("candidates", ["id", "x", "y", "crest_m", "length_m", "area_m2", "volume_m3",
                                    "net_volume_m3", "fill_m3"], dams),
                         ("candidate_cells", ["id", "cell"], cells)):
    with open(os.path.join(out, name + ".csv"), "w", newline="") as h:
        w = csv.writer(h); w.writerow(head); w.writerows(rows)
