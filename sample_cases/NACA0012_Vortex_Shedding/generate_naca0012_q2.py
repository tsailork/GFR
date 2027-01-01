#!/usr/bin/env python3
"""
Generate the Q2 mixed (Quad-9 boundary layer + Tria-6 wake/farfield) MSH 4.1
mesh for the NACA 0012 airfoil at 10 deg angle of attack using Gmsh 5.x.

Usage:
    python3 generate_naca0012_q2.py [output_path]

Default output: ../grid_files/naca0012_aoa10.Q2.msh (Binary MSH 4.1)
"""
import math
import os
import sys
import numpy as np
import gmsh

CHORD = 1.0
AOA_DEG = 10.0
PIVOT = (0.25, 0.0)
FARFIELD_RADIUS = 20.0
N_SPLINE_PTS = 81


def naca0012_y(x):
    """Exact closed-trailing-edge NACA 0012 half-thickness (t = 0.12)."""
    t = 0.12
    return 5.0 * t * (
        0.2969 * np.sqrt(x)
        - 0.1260 * x
        - 0.3516 * x**2
        + 0.2843 * x**3
        - 0.1036 * x**4
    )


def rotate_pts(x, y, aoa_deg, pivot=(0.25, 0.0)):
    """Rotate airfoil clockwise by aoa_deg (nose up = positive AoA in +x flow)."""
    theta = -math.radians(aoa_deg)
    ct, st = math.cos(theta), math.sin(theta)
    px, py = pivot
    dx, dy = x - px, y - py
    return px + ct * dx - st * dy, py + st * dx + ct * dy


def generate(out_path, binary=True):
    gmsh.initialize()
    gmsh.option.setNumber("General.Terminal", 1)
    gmsh.model.add("naca0012_aoa10_q2")

    beta = np.linspace(0.0, np.pi, N_SPLINE_PTS)
    x_c = 0.5 * (1.0 - np.cos(beta)) * CHORD
    yt = naca0012_y(x_c)
    yt[0] = 0.0
    yt[-1] = 0.0

    xu, yu = rotate_pts(x_c, yt, AOA_DEG, PIVOT)
    xl, yl = rotate_pts(x_c, -yt, AOA_DEG, PIVOT)

    lc_le, lc_mid, lc_te, lc_far = 0.036, 0.075, 0.032, 3.5

    def pt_lc(xc):
        w = 4.0 * xc * (1.0 - xc)
        return lc_le * (1.0 - w) + lc_mid * w

    p_le = gmsh.model.geo.addPoint(xu[0], yu[0], 0.0, lc_le)
    p_te = gmsh.model.geo.addPoint(xu[-1], yu[-1], 0.0, lc_te)

    upper_pts = [p_le] + [
        gmsh.model.geo.addPoint(xu[i], yu[i], 0.0, pt_lc(x_c[i]))
        for i in range(1, N_SPLINE_PTS - 1)
    ] + [p_te]
    lower_pts = [p_te] + [
        gmsh.model.geo.addPoint(xl[i], yl[i], 0.0, pt_lc(x_c[i]))
        for i in range(N_SPLINE_PTS - 2, 0, -1)
    ] + [p_le]

    c_upper = gmsh.model.geo.addSpline(upper_pts)
    c_lower = gmsh.model.geo.addSpline(lower_pts)
    loop_airfoil = gmsh.model.geo.addCurveLoop([c_upper, c_lower])

    cx, cy, R = 2.0, 0.0, FARFIELD_RADIUS
    p_c = gmsh.model.geo.addPoint(cx, cy, 0.0, lc_far)
    p_e = gmsh.model.geo.addPoint(cx + R, cy, 0.0, lc_far)
    p_n = gmsh.model.geo.addPoint(cx, cy + R, 0.0, lc_far)
    p_w = gmsh.model.geo.addPoint(cx - R, cy, 0.0, lc_far)
    p_s = gmsh.model.geo.addPoint(cx, cy - R, 0.0, lc_far)

    arc1 = gmsh.model.geo.addCircleArc(p_e, p_c, p_n)
    arc2 = gmsh.model.geo.addCircleArc(p_n, p_c, p_w)
    arc3 = gmsh.model.geo.addCircleArc(p_w, p_c, p_s)
    arc4 = gmsh.model.geo.addCircleArc(p_s, p_c, p_e)
    loop_far = gmsh.model.geo.addCurveLoop([arc1, arc2, arc3, arc4])

    surf = gmsh.model.geo.addPlaneSurface([loop_far, loop_airfoil])
    gmsh.model.geo.synchronize()

    pg_int = gmsh.model.addPhysicalGroup(2, [surf], tag=1)
    gmsh.model.setPhysicalName(2, pg_int, "INTERIOR")
    pg_wall = gmsh.model.addPhysicalGroup(1, [c_upper, c_lower], tag=2)
    gmsh.model.setPhysicalName(1, pg_wall, "ADIABATIC")
    pg_far = gmsh.model.addPhysicalGroup(1, [arc1, arc2, arc3, arc4], tag=3)
    gmsh.model.setPhysicalName(1, pg_far, "CHARACTERISTIC")

    # Structured Q2 quad boundary layer + trailing-edge fan
    f_bl = gmsh.model.mesh.field.add("BoundaryLayer")
    gmsh.model.mesh.field.setNumbers(f_bl, "CurvesList", [c_upper, c_lower])
    gmsh.model.mesh.field.setNumbers(f_bl, "FanPointsList", [p_te])
    gmsh.model.mesh.field.setNumbers(f_bl, "FanPointsSizesList", [4])
    gmsh.model.mesh.field.setNumber(f_bl, "Size", 0.018)
    gmsh.model.mesh.field.setNumber(f_bl, "Ratio", 1.32)
    gmsh.model.mesh.field.setNumber(f_bl, "Thickness", 0.16)
    gmsh.model.mesh.field.setNumber(f_bl, "Quads", 1)
    gmsh.model.mesh.field.setAsBoundaryLayer(f_bl)

    f_dist = gmsh.model.mesh.field.add("Distance")
    gmsh.model.mesh.field.setNumbers(f_dist, "CurvesList", [c_upper, c_lower])
    gmsh.model.mesh.field.setNumber(f_dist, "Sampling", 200)

    f_thresh = gmsh.model.mesh.field.add("Threshold")
    gmsh.model.mesh.field.setNumber(f_thresh, "InField", f_dist)
    gmsh.model.mesh.field.setNumber(f_thresh, "SizeMin", 0.09)
    gmsh.model.mesh.field.setNumber(f_thresh, "SizeMax", lc_far)
    gmsh.model.mesh.field.setNumber(f_thresh, "DistMin", 0.30)
    gmsh.model.mesh.field.setNumber(f_thresh, "DistMax", 14.0)

    f_wake1 = gmsh.model.mesh.field.add("Box")
    gmsh.model.mesh.field.setNumber(f_wake1, "VIn", 0.22)
    gmsh.model.mesh.field.setNumber(f_wake1, "VOut", lc_far)
    gmsh.model.mesh.field.setNumber(f_wake1, "XMin", -0.3)
    gmsh.model.mesh.field.setNumber(f_wake1, "XMax", 5.5)
    gmsh.model.mesh.field.setNumber(f_wake1, "YMin", -1.2)
    gmsh.model.mesh.field.setNumber(f_wake1, "YMax", 1.2)
    gmsh.model.mesh.field.setNumber(f_wake1, "Thickness", 1.8)

    f_wake2 = gmsh.model.mesh.field.add("Box")
    gmsh.model.mesh.field.setNumber(f_wake2, "VIn", 0.42)
    gmsh.model.mesh.field.setNumber(f_wake2, "VOut", lc_far)
    gmsh.model.mesh.field.setNumber(f_wake2, "XMin", -0.5)
    gmsh.model.mesh.field.setNumber(f_wake2, "XMax", 11.0)
    gmsh.model.mesh.field.setNumber(f_wake2, "YMin", -2.0)
    gmsh.model.mesh.field.setNumber(f_wake2, "YMax", 2.0)
    gmsh.model.mesh.field.setNumber(f_wake2, "Thickness", 3.0)

    f_min = gmsh.model.mesh.field.add("Min")
    gmsh.model.mesh.field.setNumbers(f_min, "FieldsList", [f_thresh, f_wake1, f_wake2])
    gmsh.model.mesh.field.setAsBackgroundMesh(f_min)

    gmsh.option.setNumber("Mesh.Algorithm", 6)
    gmsh.option.setNumber("Mesh.MeshSizeExtendFromBoundary", 1)
    gmsh.option.setNumber("Mesh.MeshSizeFromPoints", 1)
    gmsh.option.setNumber("Mesh.MeshSizeFromCurvature", 0)
    gmsh.option.setNumber("Mesh.SecondOrderIncomplete", 0)
    gmsh.option.setNumber("Mesh.SaveAll", 0)
    gmsh.option.setNumber("Mesh.MshFileVersion", 4.1)
    gmsh.option.setNumber("Mesh.Binary", 1 if binary else 0)

    gmsh.model.mesh.generate(2)
    gmsh.model.mesh.setOrder(2)
    gmsh.option.setNumber("Mesh.HighOrderOptimize", 2)
    gmsh.model.mesh.optimize("HighOrder")
    gmsh.write(out_path)
    gmsh.finalize()


if __name__ == "__main__":
    default_out = os.path.join(
        os.path.dirname(os.path.abspath(__file__)),
        "..", "grid_files", "naca0012_aoa10.Q2.msh"
    )
    out = sys.argv[1] if len(sys.argv) > 1 else default_out
    generate(out, binary=True)
    print(f"Wrote {out}")
