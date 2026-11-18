"""Resolve mixed lower and upper corners before Laurent subtraction."""
from collections import Counter

import sympy as sp
from pySecDec.decomposition.splitting import find_singular_sets_at_one, split


def at_origin(expression):
    return expression.subs(dict.fromkeys(expression.free_symbols, 0))


def regular_univariate(sector, base, axis, principal):
    exponent = sp.sympify(str(base.exponent))
    lower_power = int(sector.Jacobian.expolist[:, axis].min())
    for product in sector.cast:
        monomial = product.factors[0]
        degree = int(monomial.expolist[0, axis])
        if degree:
            lower_power += degree * sp.sympify(str(monomial.exponent))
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
        minimal = []
        for coordinates in find_singular_sets_at_one(base):
            corner = set(coordinates)
            if corner and corner <= allowed and not any(other <= corner for other in minimal):
                minimal.append(corner)
                hits.update(corner)
    return min(hits, key=lambda k: (-hits[k], k)) if hits else None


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
            strategy['secondary'] = lambda sector, indices: decompose_endpoints(secondary, sector, indices)
        return strategy

    maker.get_decomposition_routines = get_decomposition_routines
