"""Resolve mixed lower and upper corners before Laurent subtraction."""
from collections import Counter
from fractions import Fraction
from functools import lru_cache
from itertools import combinations, product as tuples

import numpy as np
import sympy as sp
from pySecDec.decomposition.splitting import find_singular_sets_at_one, split


@lru_cache(maxsize=4096)
def _sympify_str(text):
    return sp.sympify(text)


def _exact_numeric_coeffs(coeffs):
    out = []
    for c in coeffs:
        if isinstance(c, (int, np.integer, sp.Integer)):
            out.append(int(c))
        elif isinstance(c, sp.Rational):
            out.append(Fraction(int(c.p), int(c.q)))
        else:
            return None
    return out


def _singular_sets_at_one(base, allowed):
    """Minimal nonempty subsets S <= allowed where base's constant term vanishes at x_S = 1."""
    expolist = base.expolist
    n_cols = expolist.shape[1]
    outside = [j for j in range(n_cols) if j not in allowed]
    allowed_support = [j for j in sorted(allowed) if expolist[:, j].any()]
    k = len(allowed_support)
    if k == 0:
        return []
    coeffs = _exact_numeric_coeffs(base.coeffs)
    if coeffs is None or k > 12:
        minimal = []
        for coordinates in find_singular_sets_at_one(base):
            corner = set(coordinates)
            if corner and corner <= allowed and not any(other <= corner for other in minimal):
                minimal.append(corner)
        return minimal

    row_ok = ~expolist[:, outside].any(axis=1) if outside else None
    nz = expolist[:, allowed_support] != 0
    weights = 1 << np.arange(k, dtype=np.int64)
    masks = (nz * weights).sum(axis=1)
    size = 1 << k
    sums = [0] * size
    if row_ok is None:
        for m, c in zip(masks.tolist(), coeffs):
            sums[m] += c
    else:
        for ok, m, c in zip(row_ok.tolist(), masks.tolist(), coeffs):
            if ok:
                sums[m] += c

    for bit in range(k):
        step = 1 << bit
        for m in range(step, size):
            if m & step:
                sums[m] += sums[m ^ step]

    minimal_masks = []
    for r in range(1, k + 1):
        for comb in combinations(range(k), r):
            m = 0
            for b in comb:
                m |= 1 << b
            if sums[m] == 0 and not any((old & m) == old for old in minimal_masks):
                minimal_masks.append(m)
    return [{allowed_support[b] for b in range(k) if (m >> b) & 1} for m in minimal_masks]


def at_origin(expression):
    return expression.subs(dict.fromkeys(expression.free_symbols, 0))


def regular_univariate(sector, base, axis, principal):
    exponent = _sympify_str(str(base.exponent))
    lower_power = int(sector.Jacobian.expolist[:, axis].min())
    for product in sector.cast:
        monomial = product.factors[0]
        degree = int(monomial.expolist[0, axis])
        if degree:
            lower_power += degree * _sympify_str(str(monomial.exponent))
    lower_power = sp.sympify(lower_power)
    # An upper logarithm is integrable on its own. A lower power below -1
    # invokes integration by parts, which can differentiate it at the upper face.
    # During pole location analysis the principal parameter has no fixed value.
    if principal is not None and (exponent.has(principal) or lower_power.has(principal)):
        return False
    return at_origin(exponent) >= 0 and at_origin(lower_power) >= -1


def split_axis(sector, indices, principal=None):
    """Select a coordinate that separates the most unresolved corners."""
    allowed = set(indices)
    hits = Counter()
    for _, base in (product.factors for product in sector.cast):
        if not any(c < 0 for c in base.coeffs) or not any(c > 0 for c in base.coeffs):
            continue
        support = set(base.expolist.any(axis=0).nonzero()[0])
        if len(support) == 1 and regular_univariate(sector, base, next(iter(support)), principal):
            continue
        for corner in _singular_sets_at_one(base, allowed):
            hits.update(corner)
    return min(hits, key=lambda k: (-hits[k], k)) if hits else None


def zero_faces(base, indices):
    """The largest faces x_S = v_S, v in {0, 1}, on which base vanishes identically."""
    expolist = base.expolist
    support = [i for i in indices if expolist[:, i].any()]
    k = len(support)
    if k == 0:
        return []
    others = [i for i in range(expolist.shape[1]) if i not in support]
    coeffs = _exact_numeric_coeffs(base.coeffs)
    if coeffs is None:
        faces = []
        for size in range(1, k + 1):
            for chosen in combinations(support, size):
                free = [i for i in support if i not in chosen] + others
                for values in tuples((0, 1), repeat=size):
                    face = dict(zip(chosen, values))
                    if any(known.items() <= face.items() for known in faces):
                        continue
                    rest = Counter()
                    for powers, coeff in zip(expolist, base.coeffs):
                        if all(face[i] or not powers[i] for i in chosen):
                            rest[tuple(powers[free])] += coeff
                    if not any(rest.values()):
                        faces.append(face)
        return faces

    nz = expolist[:, support] != 0
    signs = np.array([1 if c > 0 else (-1 if c < 0 else 0) for c in coeffs], dtype=np.int8)
    all_rows = np.ones(len(coeffs), dtype=bool)
    faces = []
    for size in range(1, k + 1):
        for pos in combinations(range(k), size):
            chosen = tuple(support[p] for p in pos)
            free = [support[p] for p in range(k) if p not in pos] + others
            for values in tuples((0, 1), repeat=size):
                face = dict(zip(chosen, values))
                if any(known.items() <= face.items() for known in faces):
                    continue
                zero_pos = [p for p, v in zip(pos, values) if v == 0]
                keep = ~nz[:, zero_pos].any(axis=1) if zero_pos else all_rows
                if not keep.any():
                    faces.append(face)
                    continue
                ksigns = signs[keep]
                if not ((ksigns > 0).any() and (ksigns < 0).any()):
                    continue
                kept_idx = np.flatnonzero(keep)
                if free:
                    rest = {}
                    for row_key, idx in zip(expolist[kept_idx][:, free].tolist(), kept_idx.tolist()):
                        rk = tuple(row_key)
                        rest[rk] = rest.get(rk, 0) + coeffs[idx]
                    if not any(rest.values()):
                        faces.append(face)
                else:
                    if sum(coeffs[idx] for idx in kept_idx.tolist()) == 0:
                        faces.append(face)
    return faces


def mixed_axis(sector, indices, principal=None):
    """The coordinate at 1 on the most zero faces that must be split before
    geometric decomposition: any face of two or more coordinates, or a
    single-coordinate face whose exponent is negative/symbolic or whose
    coordinate enters a polynomial without a constant term (which geometric
    blowups map into multivariate upper zeros)."""
    blowup_vars = set()
    for _, base in (item.factors for item in sector.cast):
        if not base.has_constant_term():
            blowup_vars.update(i for i in indices if base.expolist[:, i].any())
    hits = Counter()
    for _, base in (item.factors for item in sector.cast):
        if not any(c < 0 for c in base.coeffs) or not any(c > 0 for c in base.coeffs):
            continue
        raw_exp = getattr(base, 'exponent', None)
        if raw_exp is None:
            singular_exp = False
        else:
            exp = _sympify_str(str(raw_exp))
            singular_exp = (principal is not None and exp.has(principal)) or at_origin(exp) < 0
        for face in zero_faces(base, indices):
            if len(face) > 1:
                hits.update(i for i, value in face.items() if value)
            elif len(face) == 1:
                i, value = next(iter(face.items()))
                if value and (singular_exp or i in blowup_vars):
                    hits[i] += 1
    return min(hits, key=lambda k: (-hits[k], k)) if hits else None


def decompose_corners(decompose, sector, indices, principal=None):
    """Split the coordinates of zero faces at 1 before the decomposition: a
    chart of the whole cube keeps these corners, and each chart would be
    split and decomposed again."""
    axis = mixed_axis(sector, indices, principal)
    if axis is None:
        yield from decompose_endpoints(decompose, sector, indices, principal)
    else:
        for piece in split(sector, 10, axis):
            yield from decompose_corners(decompose, piece, indices, principal)


def decompose_endpoints(decompose, sector, indices, principal=None):
    for chart in decompose(sector, indices):
        axis = split_axis(chart, indices, principal)
        if axis is None:
            yield chart
        else:
            # pySecDec's seeded splitter maps a single axis at 10/20 with seed 10.
            for piece in split(chart, 10, axis):
                yield from decompose_endpoints(decompose, piece, indices, principal)


def install_endpoint_decomposition(maker):
    original = maker.get_decomposition_routines

    def get_decomposition_routines(name, normaliz, workdir):
        strategy = original(name, normaliz, workdir)
        if name == 'geometric_no_primary':
            secondary = strategy['secondary']
            strategy['secondary'] = lambda sector, indices: decompose_corners(secondary, sector, indices)
        return strategy

    maker.get_decomposition_routines = get_decomposition_routines
