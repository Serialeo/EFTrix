"""Reuse the geometric fan and its triangulations across split pieces and batches."""
from collections import Counter
from contextlib import contextmanager
from functools import lru_cache, partial
from multiprocessing import Pool
import os

import sympy as sp
from pySecDec.algebra import Polynomial, ExponentiatedPolynomial
from pySecDec.decomposition import geometric
from pySecDec.decomposition.common import Sector
from pySecDec.decomposition.geometric import geometric_decomposition_ku
from pySecDecContrib import dirname as contrib_dirname
from EndpointSectors import at_origin, decompose_corners


def matrix_key(matrix):
    return matrix.shape, matrix.dtype.str, matrix.tobytes()


def fan_key(polynomials):
    return tuple(matrix_key(poly.expolist) for poly in polynomials)


@lru_cache(maxsize=4096)
def _exp_singular_flag(exp_str, principal_name):
    exp = sp.sympify(exp_str)
    if principal_name and any(str(s) == principal_name for s in exp.free_symbols):
        return True
    return bool(at_origin(exp) < 0)


def _geometry_key(item, principal_name):
    """Deduplication key preserving all geometric blowups and pre-splits."""
    return (
        tuple(item["variables"]),
        tuple((p[0], _exp_singular_flag(p[1], principal_name)) for p in item["polynomials"]),
    )


def _geometry_worker(args):
    spec, regulators, principal_name = args
    variables, poly_specs = spec
    xs = [sp.Symbol(v) for v in variables]
    regs = [sp.Symbol(r) for r in regulators]
    syms = xs + regs
    cast = []
    for base, exp in poly_specs:
        p = Polynomial.from_expression(base, syms)
        cast.append(ExponentiatedPolynomial(
            p.expolist, p.coeffs, Polynomial.from_expression(exp, syms), syms))
    workdir = f"geometry-{os.getpid()}"
    normaliz = os.path.join(contrib_dirname, "bin", "normaliz")
    local_fans, local_tris = {}, {}
    orig_fan = geometric.generate_fan
    orig_tri = geometric.triangulate

    def rec_fan(*polynomials):
        key = fan_key(polynomials)
        if key not in local_fans:
            local_fans[key] = orig_fan(*polynomials)
        return local_fans[key]

    def rec_tri(cone, norm_exe, wd, *, switch_representation=False):
        if switch_representation:
            key = matrix_key(cone), norm_exe
            if key not in local_tris:
                local_tris[key] = orig_tri(cone, norm_exe, wd, switch_representation=True)
            return local_tris[key]
        return orig_tri(cone, norm_exe, wd, switch_representation=False)

    geometric.generate_fan = rec_fan
    geometric.triangulate = rec_tri
    try:
        principal = sp.Symbol(principal_name) if principal_name else None
        dec = partial(geometric_decomposition_ku, normaliz=normaliz, workdir=workdir)
        for _ in decompose_corners(dec, Sector(cast), range(len(xs)), principal=principal):
            pass
    finally:
        geometric.generate_fan = orig_fan
        geometric.triangulate = orig_tri
    return local_fans, local_tris


def make_geometry_cache():
    return {"fans": {}, "tris": {}, "specs": set()}


@contextmanager
def share_geometry(items, workers, *, regulators=(), principal=None, cache=None):
    """Precompute and share fans/triangulations for repeated geometries,
    including all split sub-sectors produced by EndpointSectors.decompose_corners.
    Pass `cache = make_geometry_cache()` to reuse across batches in one job."""
    if cache is None:
        fans, triangulations, seen_specs = {}, {}, set()
        persistent = False
    else:
        fans, triangulations, seen_specs = cache["fans"], cache["tris"], cache["specs"]
        persistent = True

    counts = Counter()
    rep_spec = {}
    for item in items:
        gkey = _geometry_key(item, principal)
        counts[gkey] += 1
        if gkey not in rep_spec:
            rep_spec[gkey] = (
                tuple(item["variables"]),
                tuple((p[0], p[1]) for p in item["polynomials"]),
            )
    min_count = 1 if persistent else 2
    todo_keys = [gk for gk, count in counts.items() if count >= min_count and gk not in seen_specs]

    original_fan = geometric.generate_fan
    original_triangulate = geometric.triangulate

    def cached_fan(*polynomials):
        key = fan_key(polynomials)
        if key in fans:
            return fans[key]
        return original_fan(*polynomials)

    def cached_triangulate(cone, normaliz, workdir, *, switch_representation=False):
        key = matrix_key(cone), normaliz
        if switch_representation and key in triangulations:
            return triangulations[key]
        return original_triangulate(cone, normaliz, workdir, switch_representation=switch_representation)

    geometric.generate_fan = cached_fan
    geometric.triangulate = cached_triangulate
    try:
        if todo_keys:
            reg_list = list(regulators)
            if not reg_list:
                used = set()
                for gk in todo_keys:
                    spec = rep_spec[gk]
                    vset = set(spec[0])
                    for _, exp in spec[1]:
                        used.update(str(s) for s in sp.sympify(exp).free_symbols if str(s) not in vset)
                reg_list = sorted(used)
            worker_args = [(rep_spec[gk], reg_list, principal) for gk in todo_keys]
            if workers > 1 and len(worker_args) > 1:
                with Pool(min(workers, len(worker_args))) as pool:
                    for lf, lt in pool.imap_unordered(_geometry_worker, worker_args, chunksize=1):
                        fans.update(lf)
                        triangulations.update(lt)
            else:
                for arg in worker_args:
                    lf, lt = _geometry_worker(arg)
                    fans.update(lf)
                    triangulations.update(lt)
            seen_specs.update(todo_keys)
        yield
    finally:
        geometric.generate_fan = original_fan
        geometric.triangulate = original_triangulate
