"""Reuse the geometric fan and its triangulations within one sum."""
from collections import Counter
from contextlib import contextmanager
from multiprocessing import Pool
import os

import sympy as sp
from pySecDec.algebra import Polynomial
from pySecDec.decomposition import geometric
from pySecDec.decomposition.common import Sector
from pySecDecContrib import dirname as contrib_dirname


def matrix_key(matrix):
    return matrix.shape, matrix.dtype.str, matrix.tobytes()


def fan_key(polynomials):
    return tuple(matrix_key(poly.expolist) for poly in polynomials)


def geometry(spec):
    variables, bases = spec
    xs = list(map(sp.Symbol, variables))
    sector = Sector(Polynomial.from_expression(base, xs) for base in bases)
    polynomials = [product.factors[1] for product in sector.cast]
    fan = geometric.generate_fan(*polynomials)
    workdir = f"geometry-{os.getpid()}"
    normaliz = os.path.join(contrib_dirname, "bin", "normaliz")
    triangles = {
        (matrix_key(cone), normaliz): geometric.triangulate(
            cone, normaliz, workdir, switch_representation=True)
        for cone in fan
    }
    return fan_key(polynomials), fan, triangles


@contextmanager
def share_geometry(items, workers):
    repeated = Counter((tuple(item["variables"]), tuple(p[0] for p in item["polynomials"]))
                       for item in items)
    specs = [spec for spec, count in repeated.items() if count > 1]
    if not specs:
        yield
        return
    # Materialize the small geometry tables before the independent package
    # processes fork. Each package still transforms its own polynomials.
    fans, triangulations = {}, {}
    with Pool(min(workers, len(specs))) as pool:
        for key, fan, triangles in pool.imap_unordered(geometry, specs, chunksize=1):
            fans[key] = fan
            triangulations.update(triangles)

    original_fan = geometric.generate_fan
    original_triangulate = geometric.triangulate

    def generate_fan(*polynomials):
        key = fan_key(polynomials)
        if key in fans:
            return fans[key]
        return original_fan(*polynomials)

    def triangulate(cone, normaliz, workdir, *, switch_representation=False):
        key = matrix_key(cone), normaliz
        if switch_representation and key in triangulations:
            return triangulations[key]
        return original_triangulate(cone, normaliz, workdir, switch_representation=switch_representation)

    geometric.generate_fan = generate_fan
    geometric.triangulate = triangulate
    try:
        yield
    finally:
        geometric.generate_fan = original_fan
        geometric.triangulate = original_triangulate
