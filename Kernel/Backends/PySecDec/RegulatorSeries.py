"""Truncate an ordered Laurent series of sector subtraction poles."""

import numpy as np
from pySecDec.algebra import Polynomial
from pySecDec.expansion import OrderError, _expand_singular_step


def expand_singular(product, indices, orders):
    limits = tuple(zip(indices, orders, strict=True))
    powers = np.zeros(product.number_of_variables, dtype=int)

    def terms(expression, depth):
        if depth == len(limits):
            yield powers.copy(), expression
            return
        index, order = limits[depth]
        try:
            series = _expand_singular_step(expression, index, order)
        except OrderError:
            # This coefficient of the earlier regulators is above the cutoff.
            # Other coefficients can start at different powers of this regulator.
            return
        for exponents, coefficient in zip(series.expolist, series.coeffs):
            powers[index] = exponents[index]
            yield from terms(coefficient, depth + 1)

    retained = list(terms(product, 0))
    if not retained:
        raise OrderError(f"No terms through the requested orders {list(orders)}")
    exponents, coefficients = zip(*retained)
    return Polynomial(np.array(exponents), np.array(coefficients, dtype=object),
                      product.symbols, copy=False)
