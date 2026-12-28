"""Direct batched multi-numerator runtime generation and compilation for CPU.

Groups contour-free items by exact measure (variables, polynomials), decomposes
each measure once with shared fan/triangulation geometry, combines all items'
prefactor-weighted numerators in 30-digit Decimal arithmetic (after exact
integer coordinate transforms), emits RuntimeCoefficients sector headers
directly (bypassing make_package / sum_package / Make), and compiles batched
translation units into one disteval shared library per effective dimension.

Any contour-deformed or non-runtime-eligible items are returned as fallback
items to be handled by the standard MakePackage / sum_package pipeline and
merged into the same disteval sum.
"""
import ast
from collections import defaultdict
from concurrent.futures import ThreadPoolExecutor
from decimal import Decimal, localcontext
from fractions import Fraction
import math
from multiprocessing import Pool
import json
import os
from pathlib import Path
import shutil
import subprocess

import numpy as np
import sympy as sp
from pySecDec.algebra import Polynomial, ExponentiatedPolynomial, Product, refactorize
from pySecDec.decomposition import geometric
from pySecDec.decomposition.common import Sector
from pySecDec.decomposition.geometric import transform_variables
from pySecDec.decomposition.splitting import split
from pySecDec.misc import version as psd_version
from pySecDecContrib import dirname as contrib_dirname

import EndpointSectors
import RuntimeCoefficients
import SectorGeometry

_SPLIT_FRAC = Fraction(int(np.random.RandomState(10).randint(1, 20)), 20)
_DECIMAL_PREC = 36
_CHOP_TOL = Decimal('1e-24')

# Global state inherited by forked Pool workers (zero-copy read-only access).
_W_STATE = {}


def parse_gaussian_polynomial(expr_str, var_names, syms):
    """Parse a Gaussian-rational polynomial string in `var_names` (with imaginary unit `I`)
    into `(re_dict, im_dict)` where each maps `exp_tuple -> Fraction`.

    Uses fast Python AST evaluation with exact Fraction arithmetic, falling back
    to pySecDec's Polynomial.from_expression if non-polynomial constructs appear.
    Returns None if coefficients are not Gaussian rationals or contain unknown symbols.
    """
    n = len(var_names)
    var_to_idx = {v: i for i, v in enumerate(var_names)}
    zero_exp = (0,) * n

    def add_real(a, b, sign=1):
        if not b:
            return a
        if not a:
            return b if sign == 1 else {e: -c for e, c in b.items()}
        out = dict(a)
        for e, c in b.items():
            nv = out.get(e, Fraction(0)) + sign * c
            if nv:
                out[e] = nv
            else:
                out.pop(e, None)
        return out

    def mul_real(a, b):
        if not a or not b:
            return {}
        if len(a) == 1 and zero_exp in a:
            c0 = a[zero_exp]
            return b if c0 == 1 else {e: c0 * c for e, c in b.items()}
        if len(b) == 1 and zero_exp in b:
            c0 = b[zero_exp]
            return a if c0 == 1 else {e: c * c0 for e, c in a.items()}
        out = {}
        for ea, ca in a.items():
            for eb, cb in b.items():
                e = tuple(x + y for x, y in zip(ea, eb))
                nv = out.get(e, Fraction(0)) + ca * cb
                if nv:
                    out[e] = nv
                else:
                    out.pop(e, None)
        return out

    def add_c(a, b, sign=1):
        return add_real(a[0], b[0], sign), add_real(a[1], b[1], sign)

    def mul_c(a, b):
        ar, ai = a
        br, bi = b
        re = add_real(mul_real(ar, br), mul_real(ai, bi), -1)
        im = add_real(mul_real(ar, bi), mul_real(ai, br), 1)
        return re, im

    def is_const(val):
        r, i = val
        return (not r or (len(r) == 1 and zero_exp in r)) and (not i or (len(i) == 1 and zero_exp in i))

    def eval_node(node):
        if isinstance(node, ast.Constant) and isinstance(node.value, int) and not isinstance(node.value, bool):
            return ({zero_exp: Fraction(node.value)} if node.value else {}), {}
        if isinstance(node, ast.Name):
            if node.id == 'I':
                return {}, {zero_exp: Fraction(1)}
            idx = var_to_idx.get(node.id)
            if idx is None:
                raise ValueError(f'unknown symbol {node.id}')
            e = [0] * n
            e[idx] = 1
            return {tuple(e): Fraction(1)}, {}
        if isinstance(node, ast.UnaryOp):
            val = eval_node(node.operand)
            if isinstance(node.op, ast.UAdd):
                return val
            if isinstance(node.op, ast.USub):
                return ({e: -c for e, c in val[0].items()}, {e: -c for e, c in val[1].items()})
            raise ValueError('unsupported unary op')
        if isinstance(node, ast.BinOp):
            left = eval_node(node.left)
            right = eval_node(node.right)
            if isinstance(node.op, ast.Add):
                return add_c(left, right, 1)
            if isinstance(node.op, ast.Sub):
                return add_c(left, right, -1)
            if isinstance(node.op, ast.Mult):
                return mul_c(left, right)
            if isinstance(node.op, ast.Div):
                if not is_const(right):
                    raise ValueError('non-constant division')
                dr = right[0].get(zero_exp, Fraction(0))
                di = right[1].get(zero_exp, Fraction(0))
                norm2 = dr * dr + di * di
                if norm2 == 0:
                    raise ValueError('division by zero')
                inv_c = (
                    ({zero_exp: dr / norm2} if dr else {}),
                    ({zero_exp: -di / norm2} if di else {}),
                )
                return mul_c(left, inv_c)
            if isinstance(node.op, ast.Pow):
                if not is_const(right) or right[1]:
                    raise ValueError('non-real-constant exponent')
                exp_val = right[0].get(zero_exp, Fraction(0))
                if exp_val.denominator != 1 or exp_val.numerator < 0:
                    raise ValueError('non-nonnegative integer exponent')
                k = exp_val.numerator
                if k == 0:
                    return {zero_exp: Fraction(1)}, {}
                if not left[1] and len(left[0]) == 1:
                    (e0, c0), = left[0].items()
                    return {tuple(v * k for v in e0): c0 ** k}, {}
                res = ({zero_exp: Fraction(1)}, {})
                base = left
                while k > 0:
                    if k & 1:
                        res = mul_c(res, base)
                    k >>= 1
                    if k:
                        base = mul_c(base, base)
                return res
            raise ValueError('unsupported binop')
        raise ValueError('unsupported ast node')

    try:
        tree = ast.parse(expr_str, mode='eval')
        return eval_node(tree.body)
    except (SyntaxError, ValueError, RecursionError):
        try:
            p = Polynomial.from_expression(expr_str, syms)
            if p.expolist[:, n:].any():
                return None
            re_out, im_out = {}, {}
            for e, c in zip(p.expolist, p.coeffs):
                sc = sp.sympify(str(c))
                rc, ic = sc.as_real_imag()
                if not (isinstance(rc, sp.Rational) and isinstance(ic, sp.Rational)):
                    return None
                key = tuple(int(v) for v in e[:n])
                if rc:
                    nv = re_out.get(key, Fraction(0)) + Fraction(int(rc.p), int(rc.q))
                    if nv:
                        re_out[key] = nv
                    else:
                        re_out.pop(key, None)
                if ic:
                    nv = im_out.get(key, Fraction(0)) + Fraction(int(ic.p), int(ic.q))
                    if nv:
                        im_out[key] = nv
                    else:
                        im_out.pop(key, None)
            return re_out, im_out
        except Exception:
            return None


def _canonical_int_poly(d_map):
    """Normalize a nonempty {exp_tuple: Fraction} to (canon_key, int_dict, scale_frac)
    such that d_map == scale_frac * int_dict, with primitive positive-leading ints."""
    items = sorted(d_map.items())
    lcm_d = math.lcm(*(f.denominator for _, f in items))
    ints = [(e, int(f.numerator * (lcm_d // f.denominator))) for e, f in items]
    g = math.gcd(*(abs(v) for _, v in ints))
    sign = -1 if ints[0][1] < 0 else 1
    div = sign * g
    canon = tuple((e, v // div) for e, v in ints)
    return canon, dict(canon), Fraction(sign * g, lcm_d)


def _decompose_ku_with_ops(sector, indices, normaliz, workdir, ops):
    """Exact mirror of pySecDec.decomposition.geometric.geometric_decomposition_ku
    that yields (subsector, ops + [('blowup', transformation)])."""
    n_total = sector.number_of_variables
    idx_list = list(indices)
    index_array = np.array(idx_list)
    # Build reduced polynomial views for generate_fan
    reduced_bases = []
    for product in sector.cast:
        base = product.factors[1]
        reduced_bases.append(Polynomial(base.expolist[:, idx_list], base.coeffs,
                                        [base.polysymbols[i] for i in idx_list], copy=False))
    fan = geometric.generate_fan(*reduced_bases)
    for cone in fan:
        for dualcone in geometric.triangulate(cone, normaliz, workdir, switch_representation=True):
            if dualcone.shape[0] != cone.shape[1]:
                continue
            trans_cone = dualcone.T
            subsector = sector.copy()
            transformation = np.identity(n_total, dtype=int)
            transformation[index_array.reshape(-1, 1), index_array] = trans_cone
            jac_det = int(abs(np.linalg.det(trans_cone)) + 0.5)
            subsector.Jacobian = jac_det * transform_variables(
                subsector.Jacobian, transformation, subsector.Jacobian.polysymbols)
            for i, product in enumerate(subsector.cast):
                tm = transform_variables(product.factors[0], transformation, product.factors[0].polysymbols)
                tp = transform_variables(product.factors[1], transformation, product.factors[1].polysymbols)
                subsector.cast[i] = Product(tm, tp)
                refactorize(subsector.cast[i])
            subsector.Jacobian *= Polynomial([transformation.sum(axis=0) - 1], [1])
            yield subsector, ops + (('blowup', trans_cone),)


def _decompose_endpoints_with_ops(sector, indices, normaliz, workdir, ops):
    s = _SPLIT_FRAC
    s1 = Fraction(1, 1) - s
    for chart, chart_ops in _decompose_ku_with_ops(sector, indices, normaliz, workdir, ops):
        axis = EndpointSectors.split_axis(chart, indices)
        if axis is None:
            yield chart, chart_ops
        else:
            pieces = list(split(chart, 10, axis))
            yield from _decompose_endpoints_with_ops(
                pieces[0], indices, normaliz, workdir,
                chart_ops + (('scale', axis, s.numerator, s.denominator),))
            yield from _decompose_endpoints_with_ops(
                pieces[1], indices, normaliz, workdir,
                chart_ops + (('flip_scale', axis, s1.numerator, s1.denominator),))


def decompose_with_ops(sector, indices, normaliz, workdir, ops=()):
    """Exact mirror of EndpointSectors.decompose_corners recording exact coordinate ops."""
    axis = EndpointSectors.mixed_axis(sector, indices)
    if axis is None:
        yield from _decompose_endpoints_with_ops(sector, indices, normaliz, workdir, ops)
    else:
        s = _SPLIT_FRAC
        s1 = Fraction(1, 1) - s
        pieces = list(split(sector, 10, axis))
        yield from decompose_with_ops(
            pieces[0], indices, normaliz, workdir,
            ops + (('scale', axis, s.numerator, s.denominator),))
        yield from decompose_with_ops(
            pieces[1], indices, normaliz, workdir,
            ops + (('flip_scale', axis, s1.numerator, s1.denominator),))


def apply_ops_to_poly_matrix(E_in, R_in, ops):
    """Apply coordinate ops to an exact integer polynomial matrix (E_in, R_in).

    E_in: (T, n) int64 array; R_in: list of length T of exact-int lists of length U.
    Returns (E_out, R_out, scale_den) where true polynomial matrix is R_out / scale_den.
    """
    E = E_in.copy()
    R = [list(row) for row in R_in]
    scale_den = 1
    if len(E) == 0:
        return E, R, scale_den
    n = E.shape[1]
    U = len(R[0])

    for op in ops:
        kind = op[0]
        if kind == 'blowup':
            M = op[1]
            E = E @ M
            # Coalesce if any duplicate exponent rows appeared
            if len(E) > 1:
                seen = {}
                new_E, new_R = [], []
                for e_row, r_row in zip(E.tolist(), R):
                    key = tuple(e_row)
                    idx = seen.get(key)
                    if idx is None:
                        seen[key] = len(new_E)
                        new_E.append(e_row)
                        new_R.append(list(r_row))
                    else:
                        acc = new_R[idx]
                        for u in range(U):
                            acc[u] += r_row[u]
                kept_E, kept_R = [], []
                for e_row, r_row in zip(new_E, new_R):
                    if any(r_row):
                        kept_E.append(e_row)
                        kept_R.append(r_row)
                E = np.array(kept_E, dtype=np.int64) if kept_E else np.zeros((0, n), dtype=np.int64)
                R = kept_R
        elif kind == 'scale':
            _, axis, num, den = op
            max_d = int(E[:, axis].max())
            if max_d == 0:
                continue
            num_pows = [num ** k for k in range(max_d + 1)]
            den_pows = [den ** k for k in range(max_d + 1)]
            for t_idx, e_val in enumerate(E[:, axis].tolist()):
                fac = num_pows[e_val] * den_pows[max_d - e_val]
                row = R[t_idx]
                for u in range(U):
                    row[u] *= fac
            scale_den *= den_pows[max_d]
        elif kind == 'flip_scale':
            _, axis, num, den = op
            max_d = int(E[:, axis].max())
            if max_d == 0:
                continue
            den_pows = [den ** k for k in range(max_d + 1)]
            neg_num_pows = [(-num) ** k for k in range(max_d + 1)]
            other_cols = [k for k in range(n) if k != axis]
            groups = defaultdict(list)
            for e_row, r_row in zip(E.tolist(), R):
                okey = tuple(e_row[k] for k in other_cols)
                groups[okey].append((e_row[axis], r_row))
            new_E, new_R = [], []
            for okey, items in groups.items():
                gmax = max(e for e, _ in items)
                for j in range(gmax + 1):
                    acc = [0] * U
                    for e, r_row in items:
                        if e >= j:
                            bc = math.comb(e, j)
                            for u in range(U):
                                if r_row[u]:
                                    acc[u] += bc * r_row[u]
                    if any(acc):
                        fac = den_pows[max_d - j] * neg_num_pows[j]
                        for u in range(U):
                            acc[u] *= fac
                        full_e = [0] * n
                        for pos, k in enumerate(other_cols):
                            full_e[k] = okey[pos]
                        full_e[axis] = j
                        new_E.append(full_e)
                        new_R.append(acc)
            E = np.array(new_E, dtype=np.int64) if new_E else np.zeros((0, n), dtype=np.int64)
            R = new_R
            scale_den *= den_pows[max_d]
        if len(E) == 0:
            break

    # Periodically divide out common integer factor between R and scale_den to keep ints small
    if R and scale_den > 1:
        g = scale_den
        for row in R:
            for v in row:
                if v:
                    g = math.gcd(g, abs(v))
                    if g == 1:
                        break
            if g == 1:
                break
        if g > 1:
            scale_den //= g
            for row in R:
                for u in range(U):
                    row[u] //= g

    return E, R, scale_den


def _sympy_to_decimal_pair(expr):
    """Convert a numeric SymPy expression (from ginsh Digits=30) to (Decimal_re, Decimal_im)."""
    if expr == 0:
        return Decimal(0), Decimal(0)
    if isinstance(expr, (int, np.integer)):
        return Decimal(int(expr)), Decimal(0)
    if isinstance(expr, sp.Integer):
        return Decimal(int(expr)), Decimal(0)
    if isinstance(expr, sp.Rational):
        return Decimal(int(expr.p)) / Decimal(int(expr.q)), Decimal(0)
    ev = expr.evalf(34)
    re_v, im_v = ev.as_real_imag()
    d_re = Decimal(0) if re_v == 0 else Decimal(str(re_v))
    d_im = Decimal(0) if im_v == 0 else Decimal(str(im_v))
    return d_re, d_im


def _extract_sector_cast(sector, n, regs):
    """Extract (exponents_array, regular_pow_list) from a decomposed Sector (Jacobian + cast)."""
    m = len(regs)
    jac = sector.Jacobian
    if len(jac.coeffs) != 1:
        return None, None
    exponents = np.array([[sp.Integer(0)] * (m + 1) for _ in range(n)], dtype=object)
    regular_pow = []
    # Jacobian is a pure monomial with exponent 1
    for j in range(n):
        exponents[j, 0] += int(jac.expolist[0, j])
    jac_coeff = RuntimeCoefficients.rational(jac.coeffs[0])
    if jac_coeff != 1:
        one_exp = (sp.Integer(1),) + (sp.Integer(0),) * m
        regular_pow.append((((tuple([0] * n), jac_coeff),), one_exp))

    for prod in sector.cast:
        monomial, poly = prod.factors
        e = RuntimeCoefficients.affine(monomial.exponent, regs)
        base = RuntimeCoefficients.items(poly, n)
        power = RuntimeCoefficients.affine(poly.exponent, regs)
        if e is None or base is None or power is None:
            return None, None
        for j in range(n):
            exponents[j] += int(monomial.expolist[0, j]) * np.array(e, dtype=object)
        if not (power[0] == 0 and all(v == 0 for v in power[1:])):
            regular_pow.append((base, power))
        coeff = RuntimeCoefficients.rational(monomial.coeffs[0])
        if coeff != 1:
            regular_pow.append((((tuple([0] * n), coeff),), e))
    return exponents, regular_pow


def _bernstein_sign_on_unit_cube(poly_terms, n_vars, max_grid=4096):
    """Exact integer Bernstein-basis sign certificate on [0, 1]^n.
    Returns +1 if P >= 0 on [0, 1]^n, -1 if P <= 0 on [0, 1]^n, else 0."""
    max_deg = [0] * n_vars
    for mon, _ in poly_terms:
        for i, v in enumerate(mon):
            if v > max_deg[i]:
                max_deg[i] = v
    active = [i for i, d in enumerate(max_deg) if d > 0]
    if not active:
        val = sum((Fraction(int(c.p), int(c.q)) for _, c in poly_terms), Fraction(0))
        return 1 if val >= 0 else -1
    shape = [max_deg[i] + 1 for i in active]
    total = math.prod(shape)
    if total > max_grid:
        return 0
    scale = math.lcm(*(int(c.q) for _, c in poly_terms))
    for dim in shape:
        d = dim - 1
        scale *= math.lcm(*(math.comb(d, r) for r in range(dim)))
    arr = [0] * total
    strides = [1] * len(active)
    for k in range(len(active) - 2, -1, -1):
        strides[k] = strides[k + 1] * shape[k + 1]
    for mon, c in poly_terms:
        idx = sum(mon[active[k]] * strides[k] for k in range(len(active)))
        arr[idx] += int(c.p) * (scale // int(c.q))
    for ax, dim in enumerate(shape):
        d = dim - 1
        st = strides[ax]
        comb_d = [math.comb(d, r) for r in range(dim)]
        comb_jr = [[math.comb(j, r) for r in range(j + 1)] for j in range(dim)]
        outer_step = st * dim
        for base in range(0, total, outer_step):
            for off in range(st):
                p0 = base + off
                vals = [arr[p0 + r * st] // comb_d[r] for r in range(dim)]
                for j in range(dim):
                    s_val = 0
                    row_c = comb_jr[j]
                    for r in range(j + 1):
                        s_val += row_c[r] * vals[r]
                    arr[p0 + j * st] = s_val
    if all(v >= 0 for v in arr):
        return 1
    if all(v <= 0 for v in arr):
        return -1
    return 0


def _poly_nonneg_on_unit_cube(expr, xs):
    """Exact sufficient certificate that a rational polynomial `expr` >= 0 on [0, 1]^n.

    Any pullback of a polynomial >= 0 on [0, 1]^n under blowups (x_i = prod y_k^M)
    and [0, 1]-splits (x_i = s y_i or 1 - (1-s) y_i) remains >= 0 on [0, 1]^n.
    """
    try:
        c, facs = sp.factor_list(expr)
    except Exception:
        return False
    if not isinstance(c, sp.Rational):
        return False
    sign = 1 if c > 0 else (-1 if c < 0 else 0)
    if sign == 0:
        return True
    n_vars = len(xs)
    for f, mult in facs:
        if mult % 2 == 0:
            continue
        try:
            p = sp.Poly(f, *xs)
        except sp.PolynomialError:
            return False
        terms = p.terms()
        if any(not isinstance(coef, sp.Rational) for _, coef in terms):
            return False
        if all(coef >= 0 for _, coef in terms):
            continue
        if all(coef <= 0 for _, coef in terms):
            sign *= -1
            continue
        c0 = sum((coef for mon, coef in terms if all(v == 0 for v in mon)), sp.Integer(0))
        neg_s = sum((coef for mon, coef in terms if any(v > 0 for v in mon) and coef < 0), sp.Integer(0))
        pos_s = sum((coef for mon, coef in terms if any(v > 0 for v in mon) and coef > 0), sp.Integer(0))
        if c0 + neg_s >= 0:
            continue
        if c0 + pos_s <= 0:
            sign *= -1
            continue
        bs = _bernstein_sign_on_unit_cube(terms, n_vars)
        if bs > 0:
            continue
        if bs < 0:
            sign *= -1
            continue
        return False
    return sign > 0


def _process_measure_worker(args):
    """Worker processing one unique measure group M -> emits direct sector .hpp files.

    Returns (mid, True, sector_metas) on success, or (mid, False, None) to trigger fallback.
    """
    mid, measure_key, group_items = args
    reg_names = _W_STATE['regulators']
    requested_orders = _W_STATE['requested_orders']
    hpp_dir = Path(_W_STATE['hpp_dir'])
    normaliz = _W_STATE['normaliz']
    expand_ginac_fn = _W_STATE['expand_ginac']
    lead_orders_map = _W_STATE['lead_orders']
    m = len(reg_names)

    variables, poly_specs = measure_key
    n = len(variables)
    xs = [sp.Symbol(v) for v in variables]
    regs = [sp.Symbol(r) for r in reg_names]
    syms = xs + regs

    # 1. Parse measure polynomials and verify affine exponents + rational bases
    cast = []
    measure_pow_real = True
    for base_str, exp_str in poly_specs:
        af = RuntimeCoefficients.affine(exp_str, regs)
        if af is None:
            return mid, False, None
        p = Polynomial.from_expression(base_str, syms)
        if RuntimeCoefficients.items(p, n) is None:
            return mid, False, None
        if measure_pow_real and not (af[0].is_Integer and all(v == 0 for v in af[1:])):
            if not _poly_nonneg_on_unit_cube(sp.sympify(base_str), xs):
                measure_pow_real = False
        cast.append(ExponentiatedPolynomial(
            p.expolist, p.coeffs, Polynomial.from_expression(exp_str, syms), syms))

    # 2. Parse all unique Gaussian-rational numerators into canonical primitive real columns
    str_parsed = {}
    canon_to_u = {}
    int_dicts = []
    all_exps = set()
    # Each item contributes 0, 1, or 2 entries: (prefactor_str, u_col, scale_frac, mul_i)
    item_contribs = []

    def register_real_poly(d_map):
        canon, idict, scale_f = _canonical_int_poly(d_map)
        u = canon_to_u.get(canon)
        if u is None:
            u = len(int_dicts)
            canon_to_u[canon] = u
            int_dicts.append(idict)
            all_exps.update(idict.keys())
        return u, scale_f

    for item in group_items:
        ns = item['numerator']
        parsed = str_parsed.get(ns)
        if parsed is None:
            parsed = parse_gaussian_polynomial(ns, variables, syms)
            if parsed is None:
                return mid, False, None
            str_parsed[ns] = parsed
        re_d, im_d = parsed
        if re_d:
            u, sc = register_real_poly(re_d)
            item_contribs.append((item['prefactor'], u, sc, False))
        if im_d:
            u, sc = register_real_poly(im_d)
            item_contribs.append((item['prefactor'], u, sc, True))

    U = len(int_dicts)
    if not all_exps or U == 0:
        return mid, True, []

    exp_list = sorted(all_exps)
    E_y = np.array(exp_list, dtype=np.int64)
    R_y = [[int_dicts[u].get(e, 0) for u in range(U)] for e in exp_list]

    # 3. Compute P_min and required_pole across items in this measure
    leads = [lead_orders_map[item['prefactor']] for item in group_items]
    P_min = tuple(min(ld[i] for ld in leads) for i in range(m))
    required_pole = [int(requested_orders[i] - P_min[i]) for i in range(m)]

    # 4. Decompose measure ONCE with cached SectorGeometry + op tracking
    workdir = f'direct_norm_{os.getpid()}_{mid}'
    sectors_ops = list(decompose_with_ops(Sector(cast), range(n), normaliz, workdir))

    # 5. Transform (E_y, R_y) per sector in exact integer arithmetic, pull out common_shift_raw,
    #    validate eligibility & expand poles for every sector to get exact L_M.
    sec_records = []
    lowest_list = []
    for sid, (sec, ops) in enumerate(sectors_ops, start=1):
        exponents, regular_pow = _extract_sector_cast(sec, n, regs)
        if exponents is None:
            return mid, False, None
        E_x, R_x, scale_den = apply_ops_to_poly_matrix(E_y, R_y, ops)
        if len(E_x) == 0:
            continue
        common_shift = E_x.min(axis=0)
        if common_shift.any():
            E_x = E_x - common_shift
            for j in range(n):
                if common_shift[j]:
                    exponents[j, 0] += int(common_shift[j])
        pole_data = RuntimeCoefficients.expand_sector_poles(exponents, regular_pow, regs, required_pole)
        if pole_data is None:
            return mid, False, None
        if pole_data['empty']:
            continue
        lowest_list.append(pole_data['lowest'])
        sec_records.append((sid, exponents, regular_pow, E_x, R_x, scale_den, pole_data))

    if not sec_records:
        return mid, True, []

    L_M = tuple(min(lo[i] for lo in lowest_list) for i in range(m))
    pref_req = [int(requested_orders[i] - L_M[i]) for i in range(m)]

    # 6. Expand unique prefactors up to pref_req and combine C_mat[u, delta] in 30-digit Decimal
    with localcontext() as ctx:
        ctx.prec = _DECIMAL_PREC
        pref_series = {}
        for item, ld in zip(group_items, leads):
            pf = item['prefactor']
            if pf in pref_series:
                continue
            if any(ld[i] > pref_req[i] for i in range(m)):
                pref_series[pf] = []
                continue
            series = expand_ginac_fn(pf, reg_names, pref_req).denest()
            terms_pf = []
            for e_row, c_val in zip(series.expolist, series.coeffs):
                d_re, d_im = _sympy_to_decimal_pair(c_val)
                if d_re != 0 or d_im != 0:
                    terms_pf.append((tuple(int(v) for v in e_row), d_re, d_im))
            pref_series[pf] = terms_pf

        # Accumulate C_mat[(u, delta)] = (re, im, scale)
        c_acc = {}
        all_deltas_set = set()
        for pf, u, scale_f, mul_i in item_contribs:
            d_scale = Decimal(scale_f.numerator) / Decimal(scale_f.denominator)
            for delta, d_re, d_im in pref_series[pf]:
                if any(delta[i] > pref_req[i] for i in range(m)):
                    continue
                if mul_i:
                    vr = -d_im * d_scale
                    vi = d_re * d_scale
                else:
                    vr = d_re * d_scale
                    vi = d_im * d_scale
                key = (u, delta)
                old = c_acc.get(key)
                sc = abs(vr) + abs(vi)
                if old is None:
                    c_acc[key] = [vr, vi, sc]
                else:
                    old[0] += vr
                    old[1] += vi
                    old[2] += sc
                all_deltas_set.add(delta)

        # Chop exact cancellations in C_mat
        active_deltas = set()
        c_clean = {}
        for (u, delta), (vr, vi, sc) in c_acc.items():
            tol = _CHOP_TOL * sc
            if abs(vr) <= tol:
                vr = Decimal(0)
            if abs(vi) <= tol:
                vi = Decimal(0)
            if vr != 0 or vi != 0:
                c_clean[(u, delta)] = (vr, vi)
                active_deltas.add(delta)

        if not active_deltas:
            return mid, True, []

        deltas = sorted(active_deltas)
        D = len(deltas)
        delta_to_id = {delta: di for di, delta in enumerate(deltas)}
        # Sparse per-u list of (di, vr, vi, |vr|+|vi|)
        u_entries = [[] for _ in range(U)]
        for (u, delta), (vr, vi) in c_clean.items():
            u_entries[u].append((delta_to_id[delta], vr, vi, abs(vr) + abs(vi)))

        # 7. For each sector, compute W_x = R_x @ C_mat / scale_den in 30-digit Decimal and emit .hpp
        sector_metas = []
        for sid, exponents, regular_pow, E_x, R_x, scale_den, pole_data in sec_records:
            inv_sden = Decimal(1) / Decimal(scale_den)
            T = len(R_x)
            W_re = np.zeros((T, D), dtype=np.float64)
            W_im = np.zeros((T, D), dtype=np.float64)
            any_im = False
            row_keep = np.zeros(T, dtype=bool)
            max_cancel = 1.0

            for t_idx, r_row in enumerate(R_x):
                acc_r = [Decimal(0)] * D
                acc_i = [Decimal(0)] * D
                acc_s = [Decimal(0)] * D
                for u, r_val in enumerate(r_row):
                    if not r_val:
                        continue
                    ents = u_entries[u]
                    if not ents:
                        continue
                    dr = Decimal(r_val)
                    adr = abs(dr)
                    for di, vr, vi, sc_u in ents:
                        acc_r[di] += dr * vr
                        acc_i[di] += dr * vi
                        acc_s[di] += adr * sc_u
                nz_row = False
                for di in range(D):
                    sc = acc_s[di]
                    if sc == 0:
                        continue
                    tol = _CHOP_TOL * sc
                    rv = acc_r[di]
                    iv = acc_i[di]
                    if abs(rv) <= tol:
                        rv = Decimal(0)
                    if abs(iv) <= tol:
                        iv = Decimal(0)
                    mag = abs(rv) + abs(iv)
                    if mag > 0:
                        ratio = float(sc / mag)
                        if ratio > max_cancel:
                            max_cancel = ratio
                    elif sc > 0:
                        max_cancel = 1e30
                    if rv != 0:
                        W_re[t_idx, di] = float(rv * inv_sden)
                        nz_row = True
                    if iv != 0:
                        W_im[t_idx, di] = float(iv * inv_sden)
                        any_im = True
                        nz_row = True
                row_keep[t_idx] = nz_row

            if not row_keep.any():
                continue

            E_sec = E_x[row_keep]
            Wr_sec = W_re[row_keep]
            Wi_sec = W_im[row_keep] if any_im else None

            # Drop unused delta columns for this sector
            col_nz = (Wr_sec != 0.0).any(axis=0)
            if Wi_sec is not None:
                col_nz |= (Wi_sec != 0.0).any(axis=0)
            if not col_nz.any():
                continue
            kept_cols = [di for di in range(D) if col_nz[di]]
            sec_deltas = [deltas[di] for di in kept_cols]
            Wr_sec = np.ascontiguousarray(Wr_sec[:, kept_cols])
            if Wi_sec is not None:
                Wi_sec = np.ascontiguousarray(Wi_sec[:, kept_cols])
                if not (Wi_sec != 0.0).any():
                    Wi_sec = None

            # If combination cancelled leading powers of x_j, shift exponents & re-expand poles
            extra_shift = E_sec.min(axis=0)
            if extra_shift.any():
                E_sec = E_sec - extra_shift
                exponents = exponents.copy()
                for j in range(n):
                    if extra_shift[j]:
                        exponents[j, 0] += int(extra_shift[j])
                sec_P_min = tuple(min(delta[i] for delta in sec_deltas) for i in range(m))
                sec_req_pole = [int(requested_orders[i] - sec_P_min[i]) for i in range(m)]
                pole_data = RuntimeCoefficients.expand_sector_poles(exponents, regular_pow, regs, sec_req_pole)
                if pole_data is None:
                    return mid, False, None
                if pole_data['empty']:
                    continue

            # Build factored real-polynomial form (R_float, C_re, C_im) when fewer real cols
            # and no significant cancellation occurred in R_x @ C_mat.
            factored = None
            eff_W_cols = (2 * len(sec_deltas)) if (Wi_sec is not None) else len(sec_deltas)
            if not extra_shift.any() and max_cancel < 1e4:
                kept_rows_idx = np.flatnonzero(row_keep).tolist()
                active_u = [u for u in range(U) if u_entries[u] and any(R_x[t_i][u] for t_i in kept_rows_idx)]
                if 0 < len(active_u) < eff_W_cols:
                    u_pos = {u: idx for idx, u in enumerate(active_u)}
                    U_eff = len(active_u)
                    D_eff = len(sec_deltas)
                    col_to_new = {old_d: new_d for new_d, old_d in enumerate(kept_cols)}
                    # Normalize each column of R_float by its max abs entry to prevent float overflow
                    R_float = np.zeros((len(kept_rows_idx), U_eff), dtype=np.float64)
                    u_scales = []
                    for new_u, u in enumerate(active_u):
                        max_r = max(abs(R_x[t_i][u]) for t_i in kept_rows_idx)
                        sc_dec = Decimal(max_r)
                        inv_sc = Decimal(1) / sc_dec
                        u_scales.append(sc_dec * inv_sden)
                        for ri_new, t_i in enumerate(kept_rows_idx):
                            rv_int = R_x[t_i][u]
                            if rv_int:
                                R_float[ri_new, new_u] = float(Decimal(rv_int) * inv_sc)
                    C_re = np.zeros((U_eff, D_eff), dtype=np.float64)
                    C_im = np.zeros((U_eff, D_eff), dtype=np.float64) if Wi_sec is not None else None
                    for new_u, u in enumerate(active_u):
                        sc_u = u_scales[new_u]
                        for old_d, vr, vi, _ in u_entries[u]:
                            nd = col_to_new.get(old_d)
                            if nd is not None:
                                C_re[new_u, nd] = float(vr * sc_u)
                                if C_im is not None:
                                    C_im[new_u, nd] = float(vi * sc_u)
                    factored = (R_float, C_re, C_im)

            tag = f'm{mid}_s{sid}'
            hpp_path = hpp_dir / f'{tag}.hpp'
            # Also verify no negative constant factor entered regular_pow with non-integer exponent
            sec_pow_real = measure_pow_real and all(
                (e[0].is_Integer and all(v == 0 for v in e[1:]))
                or not (len(terms) == 1 and all(v == 0 for v in terms[0][0]) and terms[0][1] < 0)
                for terms, e in regular_pow
            )
            meta = RuntimeCoefficients.emit_direct_sector(
                tag, n, regs, requested_orders, exponents, regular_pow,
                sec_deltas, E_sec, Wr_sec, Wi_sec, pole_data, hpp_path,
                factored=factored, pow_is_real=sec_pow_real,
            )
            if meta is None:
                return mid, False, None
            if meta['orders']:
                sector_metas.append(meta)

    return mid, True, sector_metas


def ensure_builtin_so(target_so, cpu_cxx, cpu_ld_flags):
    """Compile disteval builtin.so once per job workspace."""
    target_so = Path(target_so)
    if target_so.exists():
        return target_so
    disteval_inc = os.path.join(contrib_dirname, 'disteval')
    builtin_cpp = os.path.join(disteval_inc, 'builtin.cpp')
    cmd = [
        cpu_cxx, '-shared', '-fPIC', '-std=c++17', '-O1', '-march=native',
        '-funsafe-math-optimizations', f'-I{disteval_inc}',
    ]
    if cpu_ld_flags:
        cmd.extend(cpu_ld_flags.split())
    cmd.extend([builtin_cpp, '-o', str(target_so)])
    subprocess.run(cmd, check=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    return target_so


def _partition_sectors(metas, target_tus):
    """Greedy LPT bin-packing of sector metas into balanced translation units."""
    if not metas:
        return []
    n_bins = max(1, min(len(metas), target_tus))
    bins = [[] for _ in range(n_bins)]
    loads = [0] * n_bins
    for meta in sorted(metas, key=lambda x: -(x['table_terms'] + 64 * len(x['orders']))):
        bi = min(range(n_bins), key=lambda i: loads[i])
        bins[bi].append(meta)
        loads[bi] += meta['table_terms'] + 64 * len(meta['orders']) + 32
    return [b for b in bins if b]


_LIBMVEC_CACHE = {}


def _has_libmvec(cpu_cxx, cpu_ld_flags):
    key = (cpu_cxx, cpu_ld_flags)
    if key in _LIBMVEC_CACHE:
        return _LIBMVEC_CACHE[key]
    import tempfile
    probe = (
        'using v4d = double __attribute__((vector_size(32)));\n'
        'extern "C" v4d _ZGVdN4v_log(v4d);\n'
        'extern "C" v4d _ZGVdN4vv_pow(v4d, v4d);\n'
        'extern "C" v4d probe(v4d x) { return _ZGVdN4v_log(x) + _ZGVdN4vv_pow(x, x); }\n'
    )
    ok = False
    try:
        with tempfile.TemporaryDirectory(prefix='probe_mvec_') as td:
            so = os.path.join(td, 'p.so')
            cmd = [cpu_cxx, '-shared', '-fPIC', '-O1', '-march=native', '-x', 'c++', '-']
            if cpu_ld_flags:
                cmd.extend(cpu_ld_flags.split())
            cmd.extend(['-lmvec', '-lm', '-o', so])
            res = subprocess.run(cmd, input=probe, text=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
            ok = (res.returncode == 0)
    except Exception:
        ok = False
    _LIBMVEC_CACHE[key] = ok
    return ok


def generate_direct_batch(run_idx, run, regulators, workers, *,
                          geometry_cache, lowest_order_fn, expand_ginac_fn,
                          lead_order_cache, cpu_cxx, cpu_ld_flags, builtin_so_path,
                          opt_level='-O1'):
    """Process all contour-free measures of one batch via DirectRuntime.

    Returns (rt_families_info, fallback_items, gen_seconds, build_seconds, n_rt_sectors).
    `rt_families_info` is a dict ready to be written/merged into psd<r>/disteval/ after
    any fallback sum_package finishes.
    """
    import time

    t_gen0 = time.perf_counter()
    requested_orders = [int(o) for o in run['orders']]
    m = len(regulators)

    fallback_items = []
    measure_groups = defaultdict(list)
    for item in run['integrals']:
        if item['contour'] is not None:
            fallback_items.append(item)
        else:
            mkey = (tuple(item['variables']), tuple(sorted(map(tuple, item['polynomials']))))
            measure_groups[mkey].append(item)

    if not measure_groups:
        return None, fallback_items, 0.0, 0.0, 0

    # Precompute cached leading orders for all unique prefactors in this batch
    for items in measure_groups.values():
        for item in items:
            pf = item['prefactor']
            if pf not in lead_order_cache:
                lead_order_cache[pf] = tuple(int(lowest_order_fn(pf, reg)) for reg in regulators)

    work_root = Path(f'psd{run_idx}_rt')
    hpp_dir = work_root / 'hpp'
    src_dir = work_root / 'src'
    out_dir = work_root / 'out'
    hpp_dir.mkdir(parents=True, exist_ok=True)
    src_dir.mkdir(parents=True, exist_ok=True)
    out_dir.mkdir(parents=True, exist_ok=True)

    rep_items = [items[0] for items in measure_groups.values()]
    normaliz = os.path.join(contrib_dirname, 'bin', 'normaliz')

    all_metas = []
    with SectorGeometry.share_geometry(rep_items, workers, regulators=regulators, cache=geometry_cache):
        _W_STATE.clear()
        _W_STATE.update({
            'regulators': list(regulators),
            'requested_orders': requested_orders,
            'hpp_dir': str(hpp_dir),
            'normaliz': normaliz,
            'expand_ginac': expand_ginac_fn,
            'lead_orders': lead_order_cache,
        })
        tasks = [(mid, mkey, items) for mid, (mkey, items) in enumerate(measure_groups.items())]
        if workers > 1 and len(tasks) > 1:
            with Pool(min(workers, len(tasks))) as pool:
                results = list(pool.imap_unordered(_process_measure_worker, tasks, chunksize=1))
        else:
            results = [_process_measure_worker(t) for t in tasks]

    # Collect results in deterministic measure order
    results.sort(key=lambda r: r[0])
    task_items_by_mid = {mid: items for mid, _, items in tasks}
    for mid, ok, metas in results:
        if not ok:
            fallback_items.extend(task_items_by_mid[mid])
        else:
            all_metas.extend(metas)

    t_gen = time.perf_counter() - t_gen0
    if not all_metas:
        shutil.rmtree(work_root, ignore_errors=True)
        return {'families': [], 'out_dir': None, 'work_root': None}, fallback_items, t_gen, 0.0, 0

    # Group non-empty sectors by effective integration dimension (min 1 for disteval)
    t_bld0 = time.perf_counter()
    by_dim = defaultdict(list)
    for meta in all_metas:
        eff_dim = max(1, max((len(vs) for vs in meta['integration_variables']), default=0))
        by_dim[eff_dim].append(meta)

    # Write balanced batched .cpp TUs per effective dimension
    disteval_inc = os.path.join(contrib_dirname, 'disteval')
    use_mvec = _has_libmvec(cpu_cxx, cpu_ld_flags)
    cxx_base = [
        cpu_cxx, '-c', '-fPIC', '-std=c++17', opt_level, '-march=native',
        '-fno-math-errno', '-ffp-contract=fast', '-funsafe-math-optimizations',
        f'-I{disteval_inc}',
    ]
    if use_mvec:
        cxx_base.append('-DEFTRIX_HAVE_LIBMVEC')
    ld_base = [cpu_cxx, '-shared'] + (cpu_ld_flags.split() if cpu_ld_flags else [])
    ld_tail = ['-lmvec', '-lm'] if use_mvec else ['-lm']

    compile_jobs = []
    family_records = []
    total_load = sum(m_rec['table_terms'] + 64 * len(m_rec['orders']) + 32 for m_rec in all_metas)
    total_target_tus = max(workers * 2, min(len(all_metas), max(workers, total_load // 12000 + workers)))

    for eff_dim in sorted(by_dim):
        metas_d = by_dim[eff_dim]
        fam = f'rt_d{eff_dim}'
        dim_load = sum(m_rec['table_terms'] + 64 * len(m_rec['orders']) + 32 for m_rec in metas_d)
        n_tus = max(1, round(total_target_tus * dim_load / max(1, total_load)))
        bins = _partition_sectors(metas_d, n_tus)
        objs = []
        by_order = defaultdict(list)
        all_kernels = []

        for bi, chunk in enumerate(bins):
            parts = [RuntimeCoefficients.CPU_PROLOGUE]
            for meta in chunk:
                tag = meta['tag']
                n = meta['dimension']
                parts.append(f'#include "../hpp/{tag}.hpp"\n')
                for oi, alpha in enumerate(meta['orders']):
                    suffix = '_'.join(map(str, alpha)).replace('-', 'n')
                    kname = f'{tag}_o{suffix}'
                    all_kernels.append(kname)
                    by_order[tuple(alpha)].append(kname)
                    parts.append(RuntimeCoefficients.cpu_kernel_direct(
                        fam, tag, oi, suffix, n, meta['integration_variables'][oi],
                        vec4=meta.get('vec4', False)))
            cpp_path = src_dir / f'{fam}_b{bi}.cpp'
            obj_path = src_dir / f'{fam}_b{bi}.o'
            cpp_path.write_text('\n'.join(parts))
            objs.append(obj_path)
            compile_jobs.append((cpp_path, obj_path))

        lowest_orders = [int(v) for v in np.min(list(by_order.keys()), axis=0)]
        descr = {
            'name': fam,
            'type': 'integral',
            'dimension': int(eff_dim),
            'regulators': list(regulators),
            'realp': [],
            'complexp': [],
            'deformp_count': 0,
            'complex_result': True,
            'requested_orders': requested_orders,
            'prefactor': '1',
            'prefactor_lowest_orders': [0] * m,
            'prefactor_highest_orders': [int(r - l) for r, l in zip(requested_orders, lowest_orders)],
            'expanded_prefactor': [{'regulator_powers': [0] * m, 'coefficient': '1'}],
            'lowest_orders': lowest_orders,
            'kernels': all_kernels,
            'orders': [
                {'regulator_powers': list(alpha), 'kernels': kers}
                for alpha, kers in sorted(by_order.items())
            ],
            'generated_by': psd_version,
        }
        (out_dir / f'{fam}.json').write_text(json.dumps(descr))
        family_records.append({
            'name': fam,
            'dimension': int(eff_dim),
            'lowest_orders': lowest_orders,
            'objs': objs,
            'so_path': out_dir / f'{fam}.so',
        })

    # Compile builtin.so (if needed) + all .cpp TUs in parallel (at most `workers` threads)
    def run_compile(job):
        cpp_p, obj_p = job
        proc = subprocess.run(cxx_base + ['-o', str(obj_p), str(cpp_p)],
                              stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        if proc.returncode != 0:
            raise RuntimeError(f'Failed compiling {cpp_p}:\n{proc.stdout[-3000:]}')

    with ThreadPoolExecutor(max_workers=workers) as ex:
        futs = []
        if not Path(builtin_so_path).exists():
            futs.append(ex.submit(ensure_builtin_so, builtin_so_path, cpu_cxx, cpu_ld_flags))
        for job in compile_jobs:
            futs.append(ex.submit(run_compile, job))
        for fut in futs:
            fut.result()

    # Link one .so per effective dimension in parallel and drop .o immediately
    def run_link(frec):
        cmd = ld_base + ['-o', str(frec['so_path'])] + [str(o) for o in frec['objs']] + ld_tail
        proc = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
        if proc.returncode != 0:
            raise RuntimeError(f'Failed linking {frec["so_path"]}:\n{proc.stdout[-3000:]}')
        for o in frec['objs']:
            try:
                o.unlink()
            except OSError:
                pass

    with ThreadPoolExecutor(max_workers=min(workers, len(family_records))) as ex:
        for fut in [ex.submit(run_link, frec) for frec in family_records]:
            fut.result()

    t_bld = time.perf_counter() - t_bld0
    return {
        'families': family_records,
        'out_dir': out_dir,
        'work_root': work_root,
        'requested_orders': requested_orders,
        'regulators': list(regulators),
    }, fallback_items, t_gen, t_bld, len(all_metas)


def install_direct_into_disteval(run_idx, rt_info, builtin_so_path, has_fallback):
    """Move compiled rt_d<D>.so/.json and builtin.so into psd<r>/disteval/ and write/merge psd<r>.json."""
    disteval_dir = Path(f'psd{run_idx}') / 'disteval'
    coeffs_dir = disteval_dir / 'coefficients'
    coeffs_dir.mkdir(parents=True, exist_ok=True)

    # Install builtin.so if not already present (e.g. when has_fallback is False)
    dst_builtin = disteval_dir / 'builtin.so'
    if not dst_builtin.exists():
        try:
            os.link(builtin_so_path, dst_builtin)
        except OSError:
            shutil.copy2(builtin_so_path, dst_builtin)

    families = rt_info['families']
    out_dir = rt_info['out_dir']
    m = len(rt_info['regulators'])
    req = rt_info['requested_orders']

    rt_sum_entries = []
    for frec in families:
        fam = frec['name']
        shutil.move(str(out_dir / f'{fam}.so'), str(disteval_dir / f'{fam}.so'))
        shutil.move(str(out_dir / f'{fam}.json'), str(disteval_dir / f'{fam}.json'))
        (coeffs_dir / f'{fam}_coefficient0.txt').write_text('1')
        rt_sum_entries.append({
            'integral': fam,
            'coefficient': f'{fam}_coefficient0.txt',
            'coefficient_lowest_orders': [0] * m,
            'coefficient_highest_orders': [int(r - l) for r, l in zip(req, frec['lowest_orders'])],
        })

    sum_json_path = disteval_dir / f'psd{run_idx}.json'
    if has_fallback:
        data = json.loads(sum_json_path.read_text())
        data['max_dimension'] = max(data['max_dimension'], max(f['dimension'] for f in families))
        data['complex_result'] = True
        data['integrals'].extend(f['name'] for f in families)
        if isinstance(data['sums'], dict):
            data['sums']['sum0'].extend(rt_sum_entries)
        else:
            data['sums'][0].extend(rt_sum_entries)
        sum_json_path.write_text(json.dumps(data, indent=2))
    else:
        data = {
            'name': f'psd{run_idx}',
            'type': 'sum',
            'max_dimension': max(f['dimension'] for f in families),
            'regulators': rt_info['regulators'],
            'realp': [],
            'complexp': [],
            'complex_result': True,
            'requested_orders': req,
            'integrals': [f['name'] for f in families],
            'sums': {'sum0': rt_sum_entries},
            'generated_by': psd_version,
        }
        sum_json_path.write_text(json.dumps(data, indent=2))

    if rt_info['work_root'] is not None:
        shutil.rmtree(rt_info['work_root'], ignore_errors=True)
