#!/usr/bin/env python3
"""
3D wall-mounted hemisphere: pole-free Prism-18 BL + Tet-10 HXT Q2 mesh
  - Pole-free rotated filleted sphere (r_f = 0.15, rotated pi/2 around Y)
  - Triangular surface meshing (Algorithm=6, RecombineAll=0)
  - 5-layer curved Prism-18 boundary layer (heights: -0.014 .. -0.115)
  - Pure Tet-10 outer volume via Algorithm3D=10 (HXT) -- ZERO Pyramids!
  - Multi-zone Min sizing field (bump distance/threshold + inner/outer wake boxes)
"""
import argparse
import math
import os
import numpy as np
import gmsh


X_MIN, X_MAX = -4.0, 12.0
Y_MIN, Y_MAX = 0.0, 4.0
Z_MIN, Z_MAX = 0.0, 5.0

SPHERE_RADIUS = 0.5
FILLET_RADIUS = 0.15


def classify_occ_surfaces():
    far_s, sym_s, floor_s, hemi_s = [], [], [], []
    for _, s in gmsh.model.getEntities(2):
        stype = gmsh.model.getType(2, s)
        x0, y0, z0, x1, y1, z1 = gmsh.model.getBoundingBox(2, s)
        if stype == "Plane" and abs(y0 - Y_MIN) < 1e-3 and abs(y1 - Y_MIN) < 1e-3:
            sym_s.append(s)
        elif stype == "Plane" and abs(z0 - Z_MIN) < 1e-3 and abs(z1 - Z_MIN) < 1e-3:
            floor_s.append(s)
        elif stype == "Plane" and (
            (abs(x0 - X_MIN) < 1e-3 and abs(x1 - X_MIN) < 1e-3)
            or (abs(x0 - X_MAX) < 1e-3 and abs(x1 - X_MAX) < 1e-3)
            or (abs(y0 - Y_MAX) < 1e-3 and abs(y1 - Y_MAX) < 1e-3)
            or (abs(z0 - Z_MAX) < 1e-3 and abs(z1 - Z_MAX) < 1e-3)
        ):
            far_s.append(s)
        else:
            hemi_s.append(s)
    assert len(sym_s) == 1, f"Expected 1 sym surface, got {sym_s}"
    assert len(floor_s) == 1, f"Expected 1 floor surface, got {floor_s}"
    assert len(far_s) == 4, f"Expected 4 farfield surfaces, got {far_s}"
    assert len(hemi_s) == 2, f"Expected 2 pole-free hemisphere+fillet surfaces, got {hemi_s}"
    return sym_s, floor_s, far_s, hemi_s


def relax_bad_interior_q2_nodes(wall_surfs, bnd_surfs, max_iters=6):
    wall_nodes = set()
    for s in wall_surfs:
        for cl in gmsh.model.mesh.getElements(2, s)[2]:
            wall_nodes.update(int(n) for n in cl)

    bnd_nodes = set()
    for s in bnd_surfs:
        for cl in gmsh.model.mesh.getElements(2, s)[2]:
            bnd_nodes.update(int(n) for n in cl)
    fixed = wall_nodes | bnd_nodes

    n_corners_map = {11: 4, 12: 8, 13: 6, 14: 5}
    etypes = [int(e) for e in gmsh.model.mesh.getElements(3)[0]]

    def get_bad_elems(et):
        pts, _ = gmsh.model.mesh.getIntegrationPoints(et, "Gauss4")
        nqp = len(pts) // 3
        _, dets, _ = gmsh.model.mesh.getJacobians(et, pts)
        dets = dets.reshape(-1, nqp)
        dmin = dets.min(axis=1)
        return np.where(dmin <= 0.0)[0], dmin

    def ho_parents_for(et):
        _, _, _, nn, lcoords, _ = gmsh.model.mesh.getElementProperties(et)
        nc = n_corners_map[et]
        lcoords = lcoords.reshape(-1, 3)
        parents = {}
        for i in range(nc, nn):
            lc = lcoords[i]
            if et == 12:
                ps = [
                    c for c in range(nc)
                    if all(abs(lc[d]) < 1e-9 or abs(lc[d] - lcoords[c, d]) < 1e-9 for d in range(3))
                ]
            else:
                dists = np.linalg.norm(lcoords[:nc] - lc, axis=1)
                dmin_v = dists.min()
                ps = np.where(dists <= dmin_v * 1.05 + 1e-6)[0].tolist()
            parents[i] = ps
        return nc, nn, parents

    for it in range(max_iters):
        total_bad = 0
        moved = set()
        for et in etypes:
            if et not in n_corners_map:
                continue
            bad_idx, _ = get_bad_elems(et)
            if len(bad_idx) == 0:
                continue
            total_bad += len(bad_idx)
            nc, nn, parents = ho_parents_for(et)
            _, conn = gmsh.model.mesh.getElementsByType(et)
            conn = conn.reshape(-1, nn)
            for bi in bad_idx:
                for i in range(nc, nn):
                    nid = int(conn[bi, i])
                    if nid in wall_nodes or nid in moved:
                        continue
                    coord, _, _, _ = gmsh.model.mesh.getNode(nid)
                    lin = np.mean(
                        [gmsh.model.mesh.getNode(int(conn[bi, p]))[0] for p in parents[i]],
                        axis=0,
                    )
                    if np.linalg.norm(coord - lin) > 1e-12:
                        gmsh.model.mesh.setNode(nid, lin.tolist(), [])
                        moved.add(nid)
        if total_bad == 0:
            print(f"  Q2 relaxation converged in {it} HO pass(es): 0 negative Jacobians!")
            return
        print(f"  Q2 HO pass {it}: {total_bad} negative element(s), moved {len(moved)} node(s)")
        if not moved:
            break

    c2e = {}
    elem_data = {}
    for et in etypes:
        if et not in n_corners_map:
            continue
        nc, nn, parents = ho_parents_for(et)
        _, conn = gmsh.model.mesh.getElementsByType(et)
        conn = conn.reshape(-1, nn)
        elem_data[et] = (nc, nn, parents, conn)
        for ei in range(len(conn)):
            for n in conn[ei, :nc]:
                c2e.setdefault(int(n), []).append((et, ei))

    for it in range(25):
        bad_pairs = []
        fc = set()
        for et, (nc, nn, parents, conn) in elem_data.items():
            bad_idx, _ = get_bad_elems(et)
            for bi in bad_idx:
                bad_pairs.append((et, int(bi)))
                for n in conn[bi, :nc]:
                    if int(n) not in fixed:
                        fc.add(int(n))
        if not bad_pairs:
            print(f"  Local corner relaxation converged at iter {it}: 0 negative Jacobians!")
            return
        if not fc:
            print(f"  Local corner relaxation stuck with {len(bad_pairs)} bad elem(s) (no free corners)")
            break
        for nid in fc:
            cur = np.array(gmsh.model.mesh.getNode(nid)[0])
            nbrs = []
            for et2, ei2 in c2e[nid]:
                nc2, _, _, conn2 = elem_data[et2]
                for n2 in conn2[ei2, :nc2]:
                    if int(n2) != nid:
                        nbrs.append(gmsh.model.mesh.getNode(int(n2))[0])
            new_p = cur + 0.25 * (np.mean(nbrs, axis=0) - cur)
            if new_p[1] < 0.005:
                new_p[1] = 0.005
            gmsh.model.mesh.setNode(nid, new_p.tolist(), [])
        touched = {pair for nid in fc for pair in c2e[nid]}
        for et2, ei2 in touched:
            nc2, nn2, parents2, conn2 = elem_data[et2]
            for i in range(nc2, nn2):
                nid = int(conn2[ei2, i])
                if nid in fixed:
                    continue
                lin = np.mean(
                    [gmsh.model.mesh.getNode(int(conn2[ei2, p]))[0] for p in parents2[i]],
                    axis=0,
                )
                gmsh.model.mesh.setNode(nid, lin.tolist(), [])

    rem = sum(len(get_bad_elems(et)[0]) for et in etypes if et in n_corners_map)
    print(f"  After relaxation: {rem} negative element(s) remain")


def build_hemisphere_q2(
    out_dir,
    size_min=0.085,
    size_max=1.5,
    wake_inner=0.18,
    wake_outer=0.35,
    n_fillet_arc=21,
    n_fillet_width=4,
    write_ascii=True,
):
    os.makedirs(out_dir, exist_ok=True)
    gmsh.initialize()
    gmsh.option.setNumber("General.Terminal", 0)
    gmsh.model.add("hemisphere_wall_q2")

    bl_num_elements = [1, 1, 1, 1, 1]
    bl_heights = [-0.014, -0.032, -0.055, -0.083, -0.115]
    assert max(abs(h) for h in bl_heights) < FILLET_RADIUS

    # 1. OCC pole-free rotated filleted sphere
    box = gmsh.model.occ.addBox(X_MIN, Y_MIN, Z_MIN, X_MAX - X_MIN, Y_MAX - Y_MIN, Z_MAX - Z_MIN)
    sph = gmsh.model.occ.addSphere(0.0, 0.0, 0.0, SPHERE_RADIUS)
    gmsh.model.occ.rotate([(3, sph)], 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, math.pi / 2.0)
    out, _ = gmsh.model.occ.cut([(3, box)], [(3, sph)])
    gmsh.model.occ.synchronize()

    jedges = []
    for _, e in gmsh.model.getEntities(1):
        x0, y0, z0, x1, y1, z1 = gmsh.model.getBoundingBox(1, e)
        if (
            abs(z0 - Z_MIN) < 1e-5
            and abs(z1 - Z_MIN) < 1e-5
            and max(abs(x0), abs(x1)) < SPHERE_RADIUS + 0.1
            and y1 < SPHERE_RADIUS + 0.1
        ):
            jedges.append(e)
    gmsh.model.occ.fillet([out[0][1]], jedges, [FILLET_RADIUS])
    gmsh.model.occ.synchronize()

    sym_s, floor_s, far_s, hemi_s = classify_occ_surfaces()
    wall_s = hemi_s + floor_s

    # 2. Structured TRIANGULAR strip on the fillet (no setRecombine -> Prism-18 BL, 0 Pyramids!)
    fillet_surfs = [s for s in hemi_s if gmsh.model.getType(2, s) != "Sphere"]
    assert len(fillet_surfs) == 1, f"Expected 1 fillet surface, got {fillet_surfs}"
    fillet_s = fillet_surfs[0]
    for _, c in gmsh.model.getBoundary([(2, fillet_s)], oriented=False):
        bb = gmsh.model.getBoundingBox(1, c)
        diag = ((bb[3] - bb[0]) ** 2 + (bb[4] - bb[1]) ** 2 + (bb[5] - bb[2]) ** 2) ** 0.5
        npts = n_fillet_width if diag < 0.35 else n_fillet_arc
        gmsh.model.mesh.setTransfiniteCurve(c, npts)
    gmsh.model.mesh.setTransfiniteSurface(fillet_s)

    # 3. Remove original OCC volume & planar side/far faces non-recursively
    gmsh.model.removeEntities([(3, out[0][1])], recursive=False)
    gmsh.model.removeEntities([(2, s) for s in far_s + sym_s], recursive=False)
    gmsh.model.geo.synchronize()

    # 4. 5-layer curved Prism-18 BL off triangular wall surfaces
    ext = gmsh.model.geo.extrudeBoundaryLayer(
        [(2, s) for s in wall_s],
        bl_num_elements,
        bl_heights,
        recombine=True,
    )
    gmsh.model.geo.synchronize()

    wall_curves = {
        c[1] for ws in wall_s for c in gmsh.model.getBoundary([(2, ws)], oriented=False)
    }
    bl_vols, bl_top_s, bl_side_s = [], [], []
    for dim, tag in ext:
        if dim == 3 and tag not in bl_vols:
            bl_vols.append(tag)
        elif dim == 2 and tag not in bl_top_s and tag not in bl_side_s:
            cs = {c[1] for c in gmsh.model.getBoundary([(2, tag)], oriented=False)}
            if cs & wall_curves:
                bl_side_s.append(tag)
            else:
                bl_top_s.append(tag)

    # 5. Rebuild pure-GEO top face, vertical lines, and 4 planar side walls
    top_pts = {
        (X_MIN, Y_MIN): gmsh.model.geo.addPoint(X_MIN, Y_MIN, Z_MAX),
        (X_MIN, Y_MAX): gmsh.model.geo.addPoint(X_MIN, Y_MAX, Z_MAX),
        (X_MAX, Y_MAX): gmsh.model.geo.addPoint(X_MAX, Y_MAX, Z_MAX),
        (X_MAX, Y_MIN): gmsh.model.geo.addPoint(X_MAX, Y_MIN, Z_MAX),
    }
    t_inlet = gmsh.model.geo.addLine(top_pts[(X_MIN, Y_MIN)], top_pts[(X_MIN, Y_MAX)])
    t_side = gmsh.model.geo.addLine(top_pts[(X_MIN, Y_MAX)], top_pts[(X_MAX, Y_MAX)])
    t_outlet = gmsh.model.geo.addLine(top_pts[(X_MAX, Y_MAX)], top_pts[(X_MAX, Y_MIN)])
    t_sym = gmsh.model.geo.addLine(top_pts[(X_MAX, Y_MIN)], top_pts[(X_MIN, Y_MIN)])
    top_s = gmsh.model.geo.addPlaneSurface(
        [gmsh.model.geo.addCurveLoop([t_inlet, t_side, t_outlet, t_sym])]
    )

    bl_corners = {}
    for s in bl_top_s:
        for _, c in gmsh.model.getBoundary([(2, s)], oriented=False):
            for _, p in gmsh.model.getBoundary([(1, c)], oriented=False):
                x, y, _ = gmsh.model.getValue(0, p, [])
                key = (round(x, 1), round(y, 1))
                if key in top_pts:
                    bl_corners[key] = p
    assert len(bl_corners) == 4, f"Expected 4 BL top corners, got {bl_corners}"
    v_lines = {k: gmsh.model.geo.addLine(bl_corners[k], top_pts[k]) for k in top_pts}
    gmsh.model.geo.synchronize()

    cc = {}
    for s in bl_top_s:
        for _, c in gmsh.model.getBoundary([(2, s)], oriented=False):
            cc[c] = cc.get(c, 0) + 1
    outer_bl_curves = [c for c, cnt in cc.items() if cnt == 1]

    plane_curves = {"inlet": [], "outlet": [], "side": [], "sym": []}
    for c in outer_bl_curves:
        ps = [p[1] for p in gmsh.model.getBoundary([(1, c)], oriented=False)]
        xs = [gmsh.model.getValue(0, p, [])[0] for p in ps]
        ys = [gmsh.model.getValue(0, p, [])[1] for p in ps]
        if all(abs(x - X_MIN) < 1e-2 for x in xs):
            plane_curves["inlet"].append(c)
        elif all(abs(x - X_MAX) < 1e-2 for x in xs):
            plane_curves["outlet"].append(c)
        elif all(abs(y - Y_MAX) < 1e-2 for y in ys):
            plane_curves["side"].append(c)
        elif all(abs(y - Y_MIN) < 1e-2 for y in ys):
            plane_curves["sym"].append(c)
        else:
            raise RuntimeError(f"Unclassified outer BL curve {c}: xs={xs}, ys={ys}")

    new_sides = {}
    defs = {
        "inlet": (t_inlet, (X_MIN, Y_MIN), (X_MIN, Y_MAX)),
        "side": (t_side, (X_MIN, Y_MAX), (X_MAX, Y_MAX)),
        "outlet": (t_outlet, (X_MAX, Y_MAX), (X_MAX, Y_MIN)),
        "sym": (t_sym, (X_MAX, Y_MIN), (X_MIN, Y_MIN)),
    }
    for name, (tc, k1, k2) in defs.items():
        cl = gmsh.model.geo.addCurveLoop(
            [tc, v_lines[k1], v_lines[k2]] + plane_curves[name], reorient=True
        )
        new_sides[name] = gmsh.model.geo.addPlaneSurface([cl])

    sl = gmsh.model.geo.addSurfaceLoop(bl_top_s + [top_s] + list(new_sides.values()))
    outer_vol = gmsh.model.geo.addVolume([sl])
    gmsh.model.geo.synchronize()

    # Classify exterior BL lateral faces only
    bl_sym_s, bl_far_s, bl_int_s = [], [], []
    for s in bl_side_s:
        adj_vols = gmsh.model.getAdjacencies(2, s)[0]
        if len(adj_vols) != 1:
            bl_int_s.append(s)
            continue
        pts = set()
        for _, c in gmsh.model.getBoundary([(2, s)], oriented=False):
            for _, p in gmsh.model.getBoundary([(1, c)], oriented=False):
                pts.add(p)
        coords = [gmsh.model.getValue(0, p, []) for p in pts]
        xs = [v[0] for v in coords]
        ys = [v[1] for v in coords]
        if all(abs(y - Y_MIN) < 1e-2 for y in ys):
            bl_sym_s.append(s)
        elif (
            all(abs(x - X_MIN) < 1e-2 for x in xs)
            or all(abs(x - X_MAX) < 1e-2 for x in xs)
            or all(abs(y - Y_MAX) < 1e-2 for y in ys)
        ):
            bl_far_s.append(s)
        else:
            raise RuntimeError(f"Unclassified BL side surface {s}: xs={xs}, ys={ys}")
    print(f"Excluded {len(bl_int_s)} internal BL seam surfaces: {bl_int_s}")

    # 6. Physical groups
    pg_int = gmsh.model.addPhysicalGroup(3, bl_vols + [outer_vol], tag=1)
    gmsh.model.setPhysicalName(3, pg_int, "INTERIOR")

    pg_wall = gmsh.model.addPhysicalGroup(2, wall_s, tag=2)
    gmsh.model.setPhysicalName(2, pg_wall, "ADIABATIC")

    sym_all = bl_sym_s + [new_sides["sym"]]
    pg_sym = gmsh.model.addPhysicalGroup(2, sym_all, tag=3)
    gmsh.model.setPhysicalName(2, pg_sym, "SYMMETRY")

    far_all = bl_far_s + [top_s, new_sides["inlet"], new_sides["outlet"], new_sides["side"]]
    pg_far = gmsh.model.addPhysicalGroup(2, far_all, tag=4)
    gmsh.model.setPhysicalName(2, pg_far, "CHARACTERISTIC")

    # 7. Multi-zone Min sizing field: bump distance/threshold + inner/outer wake boxes
    f_dist = gmsh.model.mesh.field.add("Distance")
    gmsh.model.mesh.field.setNumbers(f_dist, "SurfacesList", hemi_s)
    gmsh.model.mesh.field.setNumber(f_dist, "Sampling", 100)

    f_thr = gmsh.model.mesh.field.add("Threshold")
    gmsh.model.mesh.field.setNumber(f_thr, "InField", f_dist)
    gmsh.model.mesh.field.setNumber(f_thr, "SizeMin", size_min)
    gmsh.model.mesh.field.setNumber(f_thr, "SizeMax", size_max)
    gmsh.model.mesh.field.setNumber(f_thr, "DistMin", 0.15)
    gmsh.model.mesh.field.setNumber(f_thr, "DistMax", 2.5)

    f_in = gmsh.model.mesh.field.add("Box")
    gmsh.model.mesh.field.setNumber(f_in, "VIn", wake_inner)
    gmsh.model.mesh.field.setNumber(f_in, "VOut", size_max)
    gmsh.model.mesh.field.setNumber(f_in, "XMin", -1.2)
    gmsh.model.mesh.field.setNumber(f_in, "XMax", 6.0)
    gmsh.model.mesh.field.setNumber(f_in, "YMin", 0.0)
    gmsh.model.mesh.field.setNumber(f_in, "YMax", 1.3)
    gmsh.model.mesh.field.setNumber(f_in, "ZMin", 0.0)
    gmsh.model.mesh.field.setNumber(f_in, "ZMax", 1.2)
    gmsh.model.mesh.field.setNumber(f_in, "Thickness", 1.0)

    f_out = gmsh.model.mesh.field.add("Box")
    gmsh.model.mesh.field.setNumber(f_out, "VIn", wake_outer)
    gmsh.model.mesh.field.setNumber(f_out, "VOut", size_max)
    gmsh.model.mesh.field.setNumber(f_out, "XMin", -1.5)
    gmsh.model.mesh.field.setNumber(f_out, "XMax", 10.0)
    gmsh.model.mesh.field.setNumber(f_out, "YMin", 0.0)
    gmsh.model.mesh.field.setNumber(f_out, "YMax", 2.2)
    gmsh.model.mesh.field.setNumber(f_out, "ZMin", 0.0)
    gmsh.model.mesh.field.setNumber(f_out, "ZMax", 2.0)
    gmsh.model.mesh.field.setNumber(f_out, "Thickness", 1.5)

    f_min = gmsh.model.mesh.field.add("Min")
    gmsh.model.mesh.field.setNumbers(f_min, "FieldsList", [f_thr, f_in, f_out])
    gmsh.model.mesh.field.setAsBackgroundMesh(f_min)

    # 8. Gmsh 5.0.0 options (triangular surfaces -> Prism-18 BL + Tet-10 HXT, zero Pyramids)
    gmsh.option.setNumber("Mesh.CharacteristicLengthExtendFromBoundary", 0)
    gmsh.option.setNumber("Mesh.CharacteristicLengthFromPoints", 0)
    gmsh.option.setNumber("Mesh.CharacteristicLengthFromCurvature", 0)
    gmsh.option.setNumber("Mesh.CharacteristicLengthMin", size_min * 0.7)
    gmsh.option.setNumber("Mesh.CharacteristicLengthMax", size_max)
    gmsh.option.setNumber("Mesh.Algorithm", 6)               # Frontal-Delaunay (tris)
    gmsh.option.setNumber("Mesh.RecombineAll", 0)
    gmsh.option.setNumber("Mesh.Algorithm3D", 10)            # HXT (tets only, 0 pyramids)
    gmsh.option.setNumber("Mesh.Recombine3DAll", 0)
    gmsh.option.setNumber("Mesh.SubdivisionAlgorithm", 0)
    gmsh.option.setNumber("Mesh.MshFileVersion", 4.1)
    gmsh.option.setNumber("Mesh.SecondOrderIncomplete", 0)   # Complete Q2 (Prism-18/Tet-10)
    gmsh.option.setNumber("Mesh.SecondOrderLinear", 0)
    gmsh.option.setNumber("Mesh.ElementOrder", 2)
    gmsh.option.setNumber("Mesh.SaveAll", 0)

    gmsh.model.mesh.generate(3)

    gmsh.option.setNumber("Mesh.HighOrderOptimize", 2)
    gmsh.option.setNumber("Mesh.HighOrderThresholdMin", 0.10)
    gmsh.option.setNumber("Mesh.HighOrderThresholdMax", 2.0)
    gmsh.model.mesh.optimize("HighOrder")

    # Project BL lateral SYMMETRY and outer box farfield nodes onto exact planes
    snapped = 0
    for s in sym_all:
        nids = set()
        for cl in gmsh.model.mesh.getElements(2, s)[2]:
            nids.update(int(n) for n in cl)
        for nid in nids:
            xyz, _, _, _ = gmsh.model.mesh.getNode(nid)
            if abs(xyz[1] - Y_MIN) > 1e-12:
                gmsh.model.mesh.setNode(nid, [xyz[0], Y_MIN, xyz[2]], [])
                snapped += 1
    for s in bl_far_s:
        nids = set()
        for cl in gmsh.model.mesh.getElements(2, s)[2]:
            nids.update(int(n) for n in cl)
        coords = np.array([gmsh.model.mesh.getNode(nid)[0] for nid in nids])
        if np.max(np.abs(coords[:, 0] - X_MIN)) < 0.2:
            axis, val = 0, X_MIN
        elif np.max(np.abs(coords[:, 0] - X_MAX)) < 0.2:
            axis, val = 0, X_MAX
        elif np.max(np.abs(coords[:, 1] - Y_MAX)) < 0.2:
            axis, val = 1, Y_MAX
        else:
            continue
        for nid in nids:
            xyz, _, _, _ = gmsh.model.mesh.getNode(nid)
            if abs(xyz[axis] - val) > 1e-12:
                new_xyz = list(xyz)
                new_xyz[axis] = val
                gmsh.model.mesh.setNode(nid, new_xyz, [])
                snapped += 1
    print(f"Snapped {snapped} BL lateral node(s) onto exact symmetry/farfield planes")

    relax_bad_interior_q2_nodes(wall_s, sym_all + far_all)

    counts = {}
    for et in gmsh.model.mesh.getElements(3)[0]:
        name = gmsh.model.mesh.getElementProperties(et)[0]
        counts[name] = len(gmsh.model.mesh.getElementsByType(et)[0])
    print("FINAL 3D ELEMENT COUNTS:", counts)
    print(f"Params: size_min={size_min}, wake_inner={wake_inner}, wake_outer={wake_outer}, n_fillet_arc={n_fillet_arc}, n_fillet_width={n_fillet_width}")

    bin_path = os.path.join(out_dir, "hemisphere_wall.Q2.msh")
    gmsh.option.setNumber("Mesh.Binary", 1)
    gmsh.write(bin_path)
    print("Wrote:", bin_path, f"({os.path.getsize(bin_path)/1e6:.2f} MB)")

    if write_ascii:
        asc_path = os.path.join(out_dir, "hemisphere_wall.Q2.ascii.msh")
        gmsh.option.setNumber("Mesh.Binary", 0)
        gmsh.write(asc_path)
        print("Wrote:", asc_path, f"({os.path.getsize(asc_path)/1e6:.2f} MB)")

    gmsh.finalize()


if __name__ == "__main__":
    p = argparse.ArgumentParser()
    p.add_argument("out_dir", nargs="?", default=".")
    p.add_argument("--size-min", type=float, default=0.085)
    p.add_argument("--size-max", type=float, default=1.5)
    p.add_argument("--wake-inner", type=float, default=0.18)
    p.add_argument("--wake-outer", type=float, default=0.35)
    p.add_argument("--n-fillet-arc", type=int, default=21)
    p.add_argument("--n-fillet-width", type=int, default=4)
    p.add_argument("--no-ascii", action="store_true")
    args = p.parse_args()
    build_hemisphere_q2(
        args.out_dir,
        size_min=args.size_min,
        size_max=args.size_max,
        wake_inner=args.wake_inner,
        wake_outer=args.wake_outer,
        n_fillet_arc=args.n_fillet_arc,
        n_fillet_width=args.n_fillet_width,
        write_ascii=not args.no_ascii,
    )
