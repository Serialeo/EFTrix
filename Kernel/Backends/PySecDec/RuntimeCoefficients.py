"""Numerical Laurent coefficients of affine powers with integer endpoint poles.

For sectors without contour deformation and with rational-coefficient
polynomials raised to affine regulator exponents:
  - Simple poles (a_j = -1 for j in S): direct boundary subtraction over masks
    R containing S, with only prod(1 / b_j.r) expanded symbolically.
  - One higher-order integer pole (a_h <= -2, K = -1 - a_h >= 1): exact
    integration by parts on x_h to power -1 followed by simple-pole subtraction,
    evaluating x_h-derivatives at runtime via truncated Taylor jets of order K.

All polynomial values, powers, logarithms, and logarithmic jets are hoisted and
evaluated at most once per unique restricted polynomial per sample point.
"""
from collections import defaultdict
import importlib
import itertools
import json
import math
from pathlib import Path
import re

import numpy as np
import sympy as sp
from pySecDec import algebra as alg
from pySecDec.expansion import OrderError
from PolynomialTable import (
    emit_runtime_polynomial,
    emit_runtime_polynomial_jet,
    emit_runtime_polynomial_multijet,
    emit_runtime_vector_polynomial,
    emit_runtime_vector_polynomial_multijet,
    emit_runtime_bucket_evaluator,
)
from RegulatorSeries import expand_singular


def rational(c):
    if isinstance(c, (int, np.integer, sp.Rational)):
        return sp.Rational(int(c)) if isinstance(c, np.integer) else sp.Rational(c)
    if type(c) is alg.Polynomial and not c.expolist.any():
        return sum((rational(x) for x in c.coeffs), sp.Integer(0))
    if isinstance(c, alg._Expression):
        value = sp.sympify(str(c))
        if isinstance(value, sp.Rational):
            return value
    raise ValueError('coefficient is not rational: ' + str(c))


def items(poly, dimension):
    if poly.expolist[:, dimension:].any():
        return None
    try:
        return tuple((tuple(map(int, e[:dimension])), rational(c))
                     for e, c in zip(poly.expolist, poly.coeffs) if rational(c))
    except ValueError:
        return None


def affine(exponent, regulators):
    try:
        e = sp.Poly(str(exponent), *regulators)
    except sp.PolynomialError:
        return None
    if e.total_degree() > 1 or any(not c.is_Rational for c in e.coeffs()):
        return None
    return (e.coeff_monomial(1), *(e.coeff_monomial(r) for r in regulators))


def cnumber(c):
    return float(sp.Rational(c)).hex()


def _real_pow_expr(p, e0, *, use_ipow=False, vec4=False):
    e0 = sp.Rational(e0)
    one = 'v4_splat(1.0)' if vec4 else '1.0'
    ip = 'v4_ipow' if vec4 else 'ipow'
    sq = 'v4_sqrt' if vec4 else 'sqrt'
    pw = 'v4_pow' if vec4 else 'pow'
    if e0 == 0:
        return one
    if e0 == 1:
        return f'({p})'
    if e0 == -1:
        return f'({one}/({p}))'
    if e0 == 2:
        return f'(({p})*({p}))'
    if e0 == -2:
        return f'({one}/(({p})*({p})))'
    if e0 == 3:
        return f'(({p})*({p})*({p}))'
    if e0 == -3:
        return f'({one}/(({p})*({p})*({p})))'
    if e0 == 4:
        return f'((({p})*({p}))*(({p})*({p})))'
    if e0 == -4:
        return f'({one}/((({p})*({p}))*(({p})*({p}))))'
    if use_ipow and e0.is_Integer and abs(int(e0)) <= 64:
        return f'{ip}({p},{int(e0)})'
    if e0 == sp.Rational(1, 2):
        return f'{sq}({p})'
    if e0 == sp.Rational(-1, 2):
        return f'({one}/{sq}({p}))'
    if use_ipow and e0.q == 2 and abs(int(e0.p)) <= 63:
        k = (int(e0.p) - 1) // 2
        if k == 0:
            return f'{sq}({p})'
        return f'({sq}({p})*{ip}({p},{k}))'
    return f'{pw}({p},{cnumber(e0)})'


def _power_expr(p, e0, *, real_only=False, use_ipow=False, vec4=False):
    e0 = sp.Rational(e0)
    if real_only:
        return _real_pow_expr(p, e0, use_ipow=use_ipow, vec4=vec4)
    if e0.is_Integer and (abs(int(e0)) <= 4 or (use_ipow and abs(int(e0)) <= 64)):
        return f'complex_t({_real_pow_expr(p, e0, use_ipow=use_ipow)},0.0)'
    if e0.q == 2 and (abs(int(e0.p)) == 1 or (use_ipow and abs(int(e0.p)) <= 63)):
        return f'(({p})>=0.0?complex_t({_real_pow_expr(p, e0, use_ipow=use_ipow)},0.0):power({p},{cnumber(e0)}))'
    return f'power({p},{cnumber(e0)})'


def _gamma_list(m, max_deg):
    out = []
    for deg in range(max_deg + 1):
        for tup in itertools.product(range(deg + 1), repeat=m):
            if sum(tup) == deg:
                out.append(tup)
    return out


def _rat_poly_inv(expr, regs):
    p = alg.Polynomial.from_expression(expr, regs)
    return alg.ExponentiatedPolynomial(p.expolist, p.coeffs, -1, regs)


def _expand_product(factors, m, required):
    try:
        expanded = expand_singular(alg.Product(*factors), list(range(m)), required)
        return [(tuple(map(int, e)), rational(c))
                for e, c in zip(expanded.expolist, expanded.coeffs) if rational(c)]
    except OrderError:
        return []


def process(env):
    n, regs = len(env['integration_variables']), env['regulators']
    m, sector = len(regs), env['sector']
    if env['contour_deformation_polynomial'] is not None:
        return None
    if str(env['this_primary_sector_remainder_expression']).strip() not in ('1', '+ (1)', '+ (1)*1'):
        return None
    products = [env['Jacobian'], *sector.cast, *sector.other]
    exponents = np.array([[sp.Integer(0)] * (m + 1) for _ in range(n)], dtype=object)
    regular = []
    for prod in products:
        monomial, poly = prod.factors
        e = affine(monomial.exponent, regs)
        base, power = items(poly, n), affine(poly.exponent, regs)
        if e is None or base is None or power is None:
            return None
        for j in range(n):
            exponents[j] += int(monomial.expolist[0, j]) * np.array(e, dtype=object)
        regular.append((base, power))
        # Monomial coefficients are not stripped by refactorize, so retain them.
        coeff = rational(monomial.coeffs[0])
        if coeff != 1:
            regular.append((((tuple([0] * n), coeff),), e))

    # Reject non-integer exponents below -1 or unregulated poles.
    if any((not e[0].is_Integer) and e[0] < -1 for e in exponents):
        return None
    simple = [j for j, e in enumerate(exponents) if e[0] == -1]
    higher = [j for j, e in enumerate(exponents) if e[0].is_Integer and e[0] <= -2]
    if any(all(v == 0 for v in exponents[j, 1:]) for j in simple + higher):
        return None
    if len(higher) > 1:
        Ks = tuple(int(-1 - exponents[h, 0]) for h in higher)
        if math.prod(k + 1 for k in Ks) > 32 or (3 ** len(higher)) > 81 or sum(Ks) > 6:
            return None

    required = env['required_orders']
    dest = Path(env['name']) / 'runtime'
    dest.mkdir(exist_ok=True)

    if not higher:
        s = len(simple)
        coefficients = []
        for mask in range(1 << s):
            factors = []
            for bit, j in enumerate(simple):
                if mask >> bit & 1:
                    slope = sum((e * r for e, r in zip(exponents[j, 1:], regs)), sp.Integer(0))
                    factors.append(_rat_poly_inv(slope, regs))
            if not factors:
                factors = [alg.Polynomial.from_expression(1, regs)]
            coefficients.append(_expand_product(factors, m, required))
        powers = [e for cs in coefficients for e, _ in cs]
        if not powers:
            return _emit_zero_sector(env, dest, n, required, exponents)
        lowest = np.min(powers, axis=0)
        order_vectors = list(itertools.product(*(range(int(lo), int(hi) + 1)
                             for lo, hi in zip(lowest, required))))
        names = {a: (env['sector_index'], '_'.join(map(str, a)).replace('-', 'n')) for a in order_vectors}
        model = dict(dimension=n, regulators=[str(r) for r in regs], singular=simple,
                     exponents=exponents.tolist(), regular=regular,
                     coefficients=coefficients, orders=order_vectors,
                     sector=env['sector_index'], name=env['name'])
        emit(model, dest)
    elif len(higher) == 1:
        # One higher-order integer pole variable h with K = -1 - a_h >= 1 IBP steps.
        h = higher[0]
        a_h = exponents[h, 0]
        K = int(-1 - a_h)
        # Every non-linear power factor must be nonvanishing at the origin (guaranteed
        # for sector.cast polynomials after decomposition).
        for base, e in regular:
            if e[0] == 1 and all(v == 0 for v in e[1:]):
                continue
            if e[0] == 0 and all(v == 0 for v in e[1:]):
                continue
            if not any(all(v == 0 for v in ex) for ex, _ in base):
                return None

        b_h = sum((exponents[h, 1 + i] * regs[i] for i in range(m)), sp.Integer(0))
        all_simple = simple + [h]
        coeffs_ibp = []
        for p in range(K):
            cs_p = []
            ibp_facs = [_rat_poly_inv(a_h + 1 + q + b_h, regs) for q in range(p + 1)]
            sign_p = alg.Polynomial.from_expression((-1) ** p, regs)
            for S0 in range(1 << len(simple)):
                facs = [sign_p, *ibp_facs]
                for bit, j in enumerate(simple):
                    if S0 >> bit & 1:
                        slope = sum((exponents[j, 1 + i] * regs[i] for i in range(m)), sp.Integer(0))
                        facs.append(_rat_poly_inv(slope, regs))
                cs_p.append(_expand_product(facs, m, required))
            coeffs_ibp.append(cs_p)

        cs_K = []
        ibp_facs_K = [_rat_poly_inv(a_h + 1 + q + b_h, regs) for q in range(K)]
        sign_K = alg.Polynomial.from_expression((-1) ** K, regs)
        for Sa in range(1 << len(all_simple)):
            facs = [sign_K, *ibp_facs_K]
            for bit, j in enumerate(all_simple):
                if Sa >> bit & 1:
                    slope = sum((exponents[j, 1 + i] * regs[i] for i in range(m)), sp.Integer(0))
                    facs.append(_rat_poly_inv(slope, regs))
            cs_K.append(_expand_product(facs, m, required))
        coeffs_ibp.append(cs_K)

        powers = [e for cs_branch in coeffs_ibp for cs in cs_branch for e, _ in cs]
        if not powers:
            return _emit_zero_sector(env, dest, n, required, exponents)
        lowest = np.min(powers, axis=0)
        order_vectors = list(itertools.product(*(range(int(lo), int(hi) + 1)
                             for lo, hi in zip(lowest, required))))
        names = {a: (env['sector_index'], '_'.join(map(str, a)).replace('-', 'n')) for a in order_vectors}
        model = dict(dimension=n, regulators=[str(r) for r in regs],
                     higher_var=h, higher_K=K, simple=simple,
                     exponents=exponents.tolist(), regular=regular,
                     coeffs_ibp=coeffs_ibp, orders=order_vectors,
                     sector=env['sector_index'], name=env['name'])
        emit_ibp(model, dest)
    else:
        # Multiple higher-order integer pole variables h_0..h_{d-1} with K_t = -1 - a_{h_t} >= 1.
        d = len(higher)
        Ks = tuple(int(-1 - exponents[h, 0]) for h in higher)
        for base, e in regular:
            if (e[0] == 1 or e[0] == 0) and all(v == 0 for v in e[1:]):
                continue
            if not any(all(v == 0 for v in ex) for ex, _ in base):
                return None

        b_h = [sum((exponents[h, 1 + i] * regs[i] for i in range(m)), sp.Integer(0)) for h in higher]
        a_h = [exponents[h, 0] for h in higher]
        coeffs_multi = []
        branch_ps = []
        for B in range(1 << d):
            p_ranges = [range(Ks[t]) if not ((B >> t) & 1) else (Ks[t],) for t in range(d)]
            ps_B = list(itertools.product(*p_ranges))
            branch_ps.append(ps_B)
            bulk_vars = [higher[t] for t in range(d) if (B >> t) & 1]
            active_s = simple + bulk_vars
            s_B = len(active_s)
            cs_B = []
            for p in ps_B:
                ibp_facs = [alg.Polynomial.from_expression((-1) ** sum(p), regs)]
                for t in range(d):
                    if not ((B >> t) & 1):
                        for q in range(p[t] + 1):
                            ibp_facs.append(_rat_poly_inv(a_h[t] + 1 + q + b_h[t], regs))
                    else:
                        for q in range(Ks[t]):
                            ibp_facs.append(_rat_poly_inv(a_h[t] + 1 + q + b_h[t], regs))
                cs_p = []
                for S_B in range(1 << s_B):
                    facs = list(ibp_facs)
                    for bit, j in enumerate(active_s):
                        if S_B >> bit & 1:
                            slope = sum((exponents[j, 1 + i] * regs[i] for i in range(m)), sp.Integer(0))
                            facs.append(_rat_poly_inv(slope, regs))
                    cs_p.append(_expand_product(facs, m, required))
                cs_B.append(cs_p)
            coeffs_multi.append(cs_B)

        powers = [e for cs_B in coeffs_multi for cs_p in cs_B for cs in cs_p for e, _ in cs]
        if not powers:
            return _emit_zero_sector(env, dest, n, required, exponents)
        lowest = np.min(powers, axis=0)
        order_vectors = list(itertools.product(*(range(int(lo), int(hi) + 1)
                             for lo, hi in zip(lowest, required))))
        names = {a: (env['sector_index'], '_'.join(map(str, a)).replace('-', 'n')) for a in order_vectors}
        model = dict(dimension=n, regulators=[str(r) for r in regs],
                     higher_vars=higher, higher_Ks=Ks, simple=simple,
                     exponents=exponents.tolist(), regular=regular,
                     branch_ps=branch_ps, coeffs_multi=coeffs_multi,
                     orders=order_vectors, sector=env['sector_index'], name=env['name'])
        emit_multi_ibp(model, dest)

    meta = {
        'sector': model['sector'],
        'dimension': model['dimension'],
        'orders': [list(map(int, a)) for a in model['orders']],
        'integration_variables': model['integration_variables'],
        'empty_orders': model['empty_orders'],
        'table_terms': model['table_terms'],
    }
    (dest / ('sector%d.json' % env['sector_index'])).write_text(json.dumps(meta))
    return np.minimum(env['lowest_orders'], lowest), set(), list(map(str, exponents[:, 0])), names


def _emit_zero_sector(env, dest, n, required, exponents):
    """Emit a stub runtime sector when all terms exceed required_orders."""
    sector_idx = env['sector_index']
    lowest = np.array([int(o) for o in required], dtype=int)
    order_vec = tuple(int(o) for o in required)
    names = {order_vec: (sector_idx, '_'.join(map(str, order_vec)).replace('-', 'n'))}
    (dest / ('sector%d.hpp' % sector_idx)).write_text(
        f'namespace s{sector_idx} {{\n'
        'FN complex_t evaluate(int order, const double *x) { (void)order; (void)x; return complex_t(0.0, 0.0); }\n'
        '}\n'
    )
    meta = {
        'sector': sector_idx,
        'dimension': n,
        'orders': [list(order_vec)],
        'integration_variables': [[]],
        'empty_orders': [True],
        'table_terms': 0,
    }
    (dest / ('sector%d.json' % sector_idx)).write_text(json.dumps(meta))
    return np.minimum(env['lowest_orders'], lowest), set(), list(map(str, exponents[:, 0])), names


def _real_mono_mul(j, e0, *, vec4=False):
    e0 = sp.Rational(e0)
    sq = 'v4_sqrt' if vec4 else 'sqrt'
    pw = 'v4_pow' if vec4 else 'pow'
    if e0 == 1:
        return f'mono_base*=x[{j}];'
    if e0 == 2:
        return f'mono_base*=x[{j}]*x[{j}];'
    if e0 == sp.Rational(1, 2):
        return f'mono_base*={sq}(x[{j}]);'
    if e0 == sp.Rational(-1, 2):
        return f'mono_base/={sq}(x[{j}]);'
    return f'mono_base*={pw}(x[{j}],{cnumber(e0)});'


def route(environment):
    maker = importlib.import_module('pySecDec.code_writer.make_package')
    if environment['contour_deformation_polynomial'] is not None:
        return maker._form_secondary_sector(environment)
    # The generic subtraction must receive its original mathematical input.
    candidate = dict(environment)
    candidate['sector'] = environment['sector'].copy()
    result = maker._runtime_secondary_sector(candidate)
    return maker._form_secondary_sector(environment) if result is None else result


def install():
    maker = importlib.import_module('pySecDec.code_writer.make_package')
    maker._form_secondary_sector = maker._process_secondary_sector
    source = Path(maker.__file__).read_text()
    start = source.index('def _process_secondary_sector(')
    end = source.index('    # define symbols for the `other_polynomials', start)
    # Parsing already-numeric coefficients into an expression is unnecessary.
    prefix = source[start:end].replace(
        'def _process_secondary_sector(', 'def _runtime_secondary_sector('
    ).replace(
        'Expression(coeff, symbols_polynomials_to_decompose)',
        '(coeff if isinstance(coeff, (int, np.integer, sp.Number)) else Expression(coeff, symbols_polynomials_to_decompose))',
    )
    # The input numerator has no symbolic polynomial-name references.
    prefix = prefix.replace('''    for replacement in replacements:
        for i, poly in enumerate(sector.other):
            poly = poly.replace(-1, replacement, remove=True)
            for j, coeff in enumerate(poly.coeffs):
                poly.coeffs[j] = coeff.simplify()
            sector.other[i] = poly
''', '''    for i, poly in enumerate(sector.other):
        sector.other[i] = ExponentiatedPolynomial(poly.expolist[:, :-len(polynomial_names)],
            poly.coeffs, poly.exponent, list(poly.polysymbols)[:-len(polynomial_names)], copy=False)
''')
    prefix += '    return _runtime_process(locals())\n'
    prefix = prefix.replace("    print('writing FORM files for sector', sector_index)\n", '')
    maker._runtime_process = process
    exec(compile(prefix, maker.__file__, 'exec'), maker.__dict__)
    maker._process_secondary_sector = route


def emit(model, dest):
    n, m = model['dimension'], len(model['regulators'])
    singular, regular, coefficients, orders = (model[k] for k in
                                               ('singular', 'regular', 'coefficients', 'orders'))
    count = 1 << len(singular)
    tag = 's%d' % model['sector']
    code = ['namespace %s {' % tag]
    poly_names = {}
    variants = []
    for terms, exponent in regular:
        dispatch = []
        for mask in range(count):
            kept = tuple((e, c) for e, c in terms if all(not e[j] for b, j in
                         enumerate(singular) if mask >> b & 1))
            if kept not in poly_names:
                name = 'p%d' % len(poly_names)
                poly_names[kept] = name
                code.append(emit_runtime_polynomial(name, kept, n))
            dispatch.append(poly_names[kept])
        variants.append(dispatch)
    # The same restricted polynomial can occur at many R. Evaluate it once
    # per sample point, and share its powers and logarithms across boundaries.
    powers, logs = {}, {}
    for dispatch, (_, e) in zip(variants, regular):
        for name in dispatch:
            if e[0] and (name, e[0]) not in powers:
                powers[name, e[0]] = len(powers)
            if any(e[1:]) and name not in logs:
                logs[name] = len(logs)
    for k, (dispatch, (_, e)) in enumerate(zip(variants, regular)):
        if e[0]:
            code.append('DATA unsigned int fp%d[] = {%s};' % (k, ','.join(str(powers[name, e[0]]) for name in dispatch)))
        if any(e[1:]):
            code.append('DATA unsigned int lp%d[] = {%s};' % (k, ','.join(str(logs[name]) for name in dispatch)))
    code.append('FN complex_t boundary(int mask,const complex_t*fp,const complex_t*lp,complex_t*L) {')
    code.append('complex_t f(1.0,0.0);')
    code.extend('L[%d]=complex_t(0.0,0.0);' % j for j in range(m))
    for k, (_, e) in enumerate(regular):
        if e[0] == 1 and all(v == 0 for v in e[1:]):
            code.append('complex_t p%dv=fp[fp%d[mask]]; if(p%dv==complex_t(0.0,0.0)) return complex_t(0.0,0.0); f*=p%dv;' % (k, k, k, k))
    for k, (_, e) in enumerate(regular):
        if e[0] == 1 and all(v == 0 for v in e[1:]):
            continue
        if e[0]:
            code.append('f*=fp[fp%d[mask]];' % k)
        if any(v != 0 for v in e[1:]):
            code.extend('L[%d]+=%s*lp[lp%d[mask]];' % (j, cnumber(v), k) for j, v in enumerate(e[1:]) if v)
    code.append('return f; }')
    # Group the small rational/exponential convolution by target order and S.
    table, offsets, degrees = [], [0], [0] * m
    for alpha in orders:
        for cs in coefficients:
            for c, w in cs:
                beta = tuple(a - b for a, b in zip(alpha, c))
                if min(beta) >= 0:
                    table.append((w, beta))
                    degrees = [max(a, b) for a, b in zip(degrees, beta)]
            offsets.append(len(table))
    degree = max(degrees)
    code.append('struct Term { double w; unsigned int b[%d]; };' % m)
    code.append('DATA Term terms[] = {%s};' % (','.join('{%s,{%s}}' % (cnumber(w), ','.join(map(str, b))) for w, b in table) or '{0.0,{0}}'))
    code.append('DATA int offsets[] = {%s};' % ','.join(map(str, offsets)))
    rlist, roff = [], [0]
    for order in range(len(orders)):
        active = [S for S in range(count) if offsets[order * count + S] < offsets[order * count + S + 1]]
        for R in range(count):
            if any(S & R == S for S in active) and not any(
                    e[0] == 1 and not any(e[1:]) and not any(
                        all(not ex[j] for bit, j in enumerate(singular) if R >> bit & 1)
                        for ex, c in terms)
                    for terms, e in regular):
                rlist.append(R)
        roff.append(len(rlist))
    code.append('DATA unsigned int rlist[] = {%s};' % (','.join(map(str, rlist)) or '0'))
    code.append('DATA int roff[] = {%s};' % ','.join(map(str, roff)))
    used = []
    integration_variables = []
    empty_orders = []
    for order, alpha in enumerate(orders):
        rs = rlist[roff[order]:roff[order + 1]]
        empty_orders.append(len(rs) == 0)
        used.extend([int(any(name == dispatch[R] for dispatch in variants for R in rs))
                     for name in poly_names.values()])
        support = set()
        for R in rs:
            restricted = [tuple((e, c) for e, c in terms if all(not e[j] for b, j in
                          enumerate(singular) if R >> b & 1)) for terms, _ in regular]
            for S, cs in enumerate(coefficients):
                if S & R != S:
                    continue
                for c, w in cs:
                    beta = tuple(a - b for a, b in zip(alpha, c))
                    if min(beta) < 0:
                        continue
                    removed = {j for b, j in enumerate(singular) if S >> b & 1}
                    for j, e in enumerate(model['exponents']):
                        if j not in removed and (e[0] or any(b * v for b, v in zip(beta, e[1:]))):
                            support.add(j)
                    for terms, (_, e) in zip(restricted, regular):
                        if e[0] or any(b * v for b, v in zip(beta, e[1:])):
                            support.update(j for ex, _ in terms for j, v in enumerate(ex) if v)
        integration_variables.append(sorted(support))
    model['integration_variables'] = integration_variables
    model['empty_orders'] = empty_orders
    code.append('DATA unsigned char pused[] = {%s};' % ','.join(map(str, used)))
    if degree > 0:
        inv_k = ['1.0'] + [float(1.0 / k).hex() for k in range(1, degree + 1)]
        code.append('DATA double inv_k[] = {%s};' % ','.join(inv_k))
    code.append('FN complex_t evaluate(int order,const double*x) {')
    code.append('complex_t total(0.0,0.0);')
    code.append('if(roff[order]==roff[order+1]) return total;')
    code.append('double pv[%d]; complex_t fp[%d],lp[%d];' % (len(poly_names), max(1, len(powers)), max(1, len(logs))))
    code.extend('pv[%d]=pused[order*%d+%d]?%s(x):1.0;' % (i, len(poly_names), i, name) for i, name in enumerate(poly_names.values()))
    for (name, e), i in powers.items():
        pid = int(name[1:])
        expression = _power_expr('pv[%d]' % pid, e)
        code.append('fp[%d]=pused[order*%d+%d]?%s:complex_t(1.0,0.0);' % (i, len(poly_names), pid, expression))
    code.extend('lp[%d]=pused[order*%d+%d]?branchlog(pv[%d]):complex_t(0.0,0.0);' % (i, len(poly_names), int(name[1:]), int(name[1:])) for name, i in logs.items())
    code.append('double logx[%d]; for(int j=0;j<%d;++j) logx[j]=log(x[j]);' % (n, n))
    code.append('double mono_base=1.0; complex_t ml_base[%d];' % m)
    code.extend('ml_base[%d]=complex_t(0.0,0.0);' % j for j in range(m))
    for j, e in enumerate(model['exponents']):
        if j in singular:
            code.append('double inv%d=1.0/x[%d];' % (j, j))
            continue
        if e[0]:
            code.append(_real_mono_mul(j, e[0]))
        code.extend('ml_base[%d]+=%s*logx[%d];' % (k, cnumber(v), j) for k, v in enumerate(e[1:]) if v)
    code.append('for(int ri=roff[order];ri<roff[order+1];++ri) { int R=rlist[ri]; complex_t L[%d]; complex_t f=boundary(R,fp,lp,L);' % m)
    code.append('if(f==complex_t(0.0,0.0)) continue;')
    code.append('for(int S=R;;S=(S-1)&R) { int z=order*%d+S; int begin=offsets[z],end=offsets[z+1]; if(begin<end) {' % count)
    code.append('double mono=mono_base; complex_t ml[%d];' % m)
    code.extend('ml[%d]=ml_base[%d];' % (j, j) for j in range(m))
    for bit, j in enumerate(singular):
        code.append('if(!(S & %d)) { mono*=inv%d;' % (1 << bit, j))
        code.extend('ml[%d]+=%s*logx[%d];' % (k, cnumber(v), j) for k, v in enumerate(model['exponents'][j][1:]) if v)
        code.append('}')
    code.append('complex_t powers[%d][%d];' % (m, degree + 1))
    for j, d in enumerate(degrees):
        code.append('powers[%d][0]=complex_t(1.0,0.0);' % j)
        if d > 0:
            code.append('for(int k=1;k<=%d;++k) powers[%d][k]=powers[%d][k-1]*(L[%d]+ml[%d])*inv_k[k];' % (d, j, j, j, j))
    code.append('complex_t c(0.0,0.0); for(int k=begin;k<end;++k) { complex_t t(terms[k].w,0.0);')
    code.extend('t*=powers[%d][terms[k].b[%d]];' % (j, j) for j in range(m))
    code.append('c+=t; } double sign=(POPCOUNT(unsigned(R^S))&1)?-1.0:1.0; total+=sign*mono*f*c; } if(S==0) break; } }')
    code.append('return total; }\n}')
    (dest / ('sector%d.hpp' % model['sector'])).write_text('\n'.join(code) + '\n')
    model['table_terms'] = len(table)


def emit_ibp(model, dest):
    """Emit runtime/sector<S>.hpp for a sector with one higher-order integer pole x_h (K = -1 - a_h >= 1).

    Hoists all polynomial, power, logarithm, and logarithmic-jet evaluations once per
    unique (restricted_polynomial, x_h_mode) per sample point.
    """
    n, m = model['dimension'], len(model['regulators'])
    h, K = model['higher_var'], model['higher_K']
    simple = model['simple']
    s0 = len(simple)
    all_simple = simple + [h]
    s_all = s0 + 1
    count0 = 1 << s0
    count_all = 1 << s_all
    regular = model['regular']
    coeffs_ibp = model['coeffs_ibp']
    orders = model['orders']
    tag = 's%d' % model['sector']

    lin_indices, pow_indices = [], []
    for idx, (terms, e) in enumerate(regular):
        if e[0] == 1 and all(v == 0 for v in e[1:]):
            lin_indices.append(idx)
        elif e[0] == 0 and all(v == 0 for v in e[1:]):
            continue
        else:
            pow_indices.append(idx)

    code = ['namespace %s {' % tag]

    # Deduplicate restricted polynomials into two pools:
    # - scalar pool `s_polys`: independent of x_h (shared across all 3 x_h modes!)
    # - jet pool `j_polys`: depends on x_h (emitted once, cached per (j_id, mode)!)
    # Evaluation slots `slots`:
    #   scalar slot = ('S', s_id)  -> value at x (independent of x_h)
    #   jet slot    = ('J', j_id, mode) where mode in {0 (x_h=1), 1 (x_h=0), 2 (x_h=sample)}
    s_poly_map = {}   # kept_terms -> s_id
    j_poly_map = {}   # kept_terms -> j_id
    slot_map = {}     # ('S', s_id) or ('J', j_id, mode) -> slot_id
    slot_info = []    # list of ('S', s_id) or ('J', j_id, mode)

    def get_slot(kept, mode):
        has_h = any(ex[h] > 0 for ex, _ in kept)
        if not has_h:
            if kept not in s_poly_map:
                sid = len(s_poly_map)
                s_poly_map[kept] = sid
                code.append(emit_runtime_polynomial(f'sp{sid}', kept, n))
            key = ('S', s_poly_map[kept])
        else:
            if kept not in j_poly_map:
                jid = len(j_poly_map)
                j_poly_map[kept] = jid
                code.append(emit_runtime_polynomial_jet(f'jp{jid}', kept, n, h, K))
            key = ('J', j_poly_map[kept], mode)
        if key not in slot_map:
            slot_map[key] = len(slot_info)
            slot_info.append(key)
        return slot_map[key]

    # factor_slots[idx][mode][R0] = slot_id
    # mode 0: x_h = 1 (full kept); mode 1: x_h = 0 (pruned e[h] <= K); mode 2: x_h = sample (full kept)
    factor_slots = {}
    for idx in lin_indices + pow_indices:
        terms, _ = regular[idx]
        m0, m1, m2 = [], [], []
        for R0 in range(count0):
            kept = tuple((ex, c) for ex, c in terms if all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1))
            kept0 = tuple((ex, c) for ex, c in kept if ex[h] <= K)
            m0.append(get_slot(kept, 0))
            m1.append(get_slot(kept0, 1))
            m2.append(get_slot(kept, 2))
        factor_slots[idx] = (m0, m1, m2)

    nslots = len(slot_info)
    # Build deduplicated power, log, and log-jet tables over slots
    powers = {}   # (slot_id, e0) -> fp_id
    logs = {}     # slot_id -> lp_id
    logjets = {}  # slot_id -> lv_id (only for 'J' slots used by power factors!)
    for idx in pow_indices:
        _, e = regular[idx]
        for mode in (0, 1, 2):
            for sl in factor_slots[idx][mode]:
                if e[0] and (sl, e[0]) not in powers:
                    powers[(sl, e[0])] = len(powers)
                if any(v != 0 for v in e[1:]) and sl not in logs:
                    logs[sl] = len(logs)
                if slot_info[sl][0] == 'J' and sl not in logjets:
                    logjets[sl] = len(logjets)

    # Emit compact dispatch arrays per factor and mode
    for idx in lin_indices:
        for mode in (0, 1, 2):
            code.append(f'DATA unsigned int lin{idx}_m{mode}[] = {{{",".join(map(str, factor_slots[idx][mode]))}}};')
    for idx in pow_indices:
        _, e = regular[idx]
        for mode in (0, 1, 2):
            sls = factor_slots[idx][mode]
            if e[0]:
                code.append(f'DATA unsigned int fp{idx}_m{mode}[] = {{{",".join(str(powers[(sl, e[0])]) for sl in sls)}}};')
            if any(v != 0 for v in e[1:]):
                code.append(f'DATA unsigned int lp{idx}_m{mode}[] = {{{",".join(str(logs[sl]) for sl in sls)}}};')
            # For log-jet, store lv_id or -1 if this slot is scalar (x_h-independent)!
            if any(slot_info[sl][0] == 'J' for sl in sls):
                lv_ids = [str(logjets[sl]) if slot_info[sl][0] == 'J' else '-1' for sl in sls]
                code.append(f'DATA int lv{idx}_m{mode}[] = {{{",".join(lv_ids)}}};')

    # Regulator multi-indices gamma of total degree <= K
    gammas_K = _gamma_list(m, K)
    gamma_to_id = {g: i for i, g in enumerate(gammas_K)}
    ngam_K = len(gammas_K)
    slot_offsets = []
    slot_gammas = []
    for p in range(K):
        slot_offsets.append(len(slot_gammas))
        for g in _gamma_list(m, p):
            slot_gammas.append((p, g))
    nslots_1 = len(slot_gammas)

    # Precompute convolution tables
    table1, offsets1 = [], [0]
    tableK, offsetsK = [], [0]
    degrees = [0] * m
    for alpha in orders:
        for S0 in range(count0):
            merged_t = defaultdict(lambda: sp.Integer(0))
            for p in range(K):
                gams_p = _gamma_list(m, p)
                base_slot = slot_offsets[p]
                for c, w in coeffs_ibp[p][S0]:
                    for gi, g in enumerate(gams_p):
                        beta = tuple(alpha[i] - c[i] - g[i] for i in range(m))
                        if min(beta) >= 0:
                            merged_t[(base_slot + gi, beta)] += w
            for (sl, beta), w in sorted(merged_t.items()):
                if w != 0:
                    table1.append((w, sl, beta))
                    degrees = [max(a, b) for a, b in zip(degrees, beta)]
            offsets1.append(len(table1))

        for Sa in range(count_all):
            merged_t = defaultdict(lambda: sp.Integer(0))
            for c, w in coeffs_ibp[K][Sa]:
                for gi, g in enumerate(gammas_K):
                    beta = tuple(alpha[i] - c[i] - g[i] for i in range(m))
                    if min(beta) >= 0:
                        merged_t[(gi, beta)] += w
            for (gi, beta), w in sorted(merged_t.items()):
                if w != 0:
                    tableK.append((w, gi, beta))
                    degrees = [max(a, b) for a, b in zip(degrees, beta)]
            offsetsK.append(len(tableK))

    degree = max(degrees)
    code.append(f'struct Term {{ double w; unsigned int g; unsigned int b[{m}]; }};')
    code.append('DATA Term terms1[] = {' + (','.join(f'{{{cnumber(w)},{g},{{{",".join(map(str, b))}}}}}' for w, g, b in table1) or '{0.0,0,{0}}') + '};')
    code.append('DATA int offsets1[] = {' + ','.join(map(str, offsets1)) + '};')
    code.append('DATA Term termsK[] = {' + (','.join(f'{{{cnumber(w)},{g},{{{",".join(map(str, b))}}}}}' for w, g, b in tableK) or '{0.0,0,{0}}') + '};')
    code.append('DATA int offsetsK[] = {' + ','.join(map(str, offsetsK)) + '};')

    # Dead linear-numerator masks
    lin_dead_full = [
        any(not any(all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1) for ex, _ in regular[idx][0])
            for idx in lin_indices)
        for R0 in range(count0)
    ]
    lin_dead_x0 = [
        any(not any(ex[h] <= K and all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1) for ex, _ in regular[idx][0])
            for idx in lin_indices)
        for R0 in range(count0)
    ]

    rlist1, roff1 = [], [0]
    rlistK, roffK = [], [0]
    for oi in range(len(orders)):
        act1 = [S0 for S0 in range(count0) if offsets1[oi * count0 + S0] < offsets1[oi * count0 + S0 + 1]]
        for R0 in range(count0):
            if not lin_dead_full[R0] and any((S0 & R0) == S0 for S0 in act1):
                rlist1.append(R0)
        roff1.append(len(rlist1))

        actK = [Sa for Sa in range(count_all) if offsetsK[oi * count_all + Sa] < offsetsK[oi * count_all + Sa + 1]]
        for Ra in range(count_all):
            R0 = Ra & (count0 - 1)
            dead = lin_dead_x0[R0] if (Ra >> s0 & 1) else lin_dead_full[R0]
            if not dead and any((Sa & Ra) == Sa for Sa in actK):
                rlistK.append(Ra)
        roffK.append(len(rlistK))

    code.append('DATA unsigned int rlist1[] = {' + (','.join(map(str, rlist1)) or '0') + '};')
    code.append('DATA int roff1[] = {' + ','.join(map(str, roff1)) + '};')
    code.append('DATA unsigned int rlistK[] = {' + (','.join(map(str, rlistK)) or '0') + '};')
    code.append('DATA int roffK[] = {' + ','.join(map(str, roffK)) + '};')

    # Per-order slot usage (`sused`) and active `integration_variables`
    sused = []
    integration_variables = []
    empty_orders = []
    for oi, alpha in enumerate(orders):
        rs1 = rlist1[roff1[oi]:roff1[oi + 1]]
        rsK = rlistK[roffK[oi]:roffK[oi + 1]]
        empty_orders.append(len(rs1) == 0 and len(rsK) == 0)

        active_slots = set()
        for R0 in rs1:
            for idx in lin_indices + pow_indices:
                active_slots.add(factor_slots[idx][0][R0])
        for Ra in rsK:
            R0 = Ra & (count0 - 1)
            mode = 1 if (Ra >> s0 & 1) else 2
            for idx in lin_indices + pow_indices:
                active_slots.add(factor_slots[idx][mode][R0])
        sused.extend(1 if sl in active_slots else 0 for sl in range(nslots))

        support = set()
        for R0 in rs1:
            for idx in lin_indices + pow_indices:
                terms, _ = regular[idx]
                for ex, _ in terms:
                    if all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1):
                        support.update(j for j in range(n) if j != h and ex[j])
            for S0 in range(count0):
                if (S0 & R0) != S0:
                    continue
                if offsets1[oi * count0 + S0] == offsets1[oi * count0 + S0 + 1]:
                    continue
                removed = {j for b, j in enumerate(simple) if S0 >> b & 1} | {h}
                for j, e in enumerate(model['exponents']):
                    if j not in removed and any(v != 0 for v in e):
                        support.add(j)
        for Ra in rsK:
            R0 = Ra & (count0 - 1)
            xh0 = bool(Ra >> s0 & 1)
            for idx in lin_indices + pow_indices:
                terms, _ = regular[idx]
                for ex, _ in terms:
                    if (not xh0 or ex[h] <= K) and all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1):
                        support.update(j for j in range(n) if (not xh0 or j != h) and ex[j])
            for Sa in range(count_all):
                if (Sa & Ra) != Sa:
                    continue
                if offsetsK[oi * count_all + Sa] == offsetsK[oi * count_all + Sa + 1]:
                    continue
                removed = {j for b, j in enumerate(all_simple) if Sa >> b & 1}
                for j, e in enumerate(model['exponents']):
                    if j not in removed and any(v != 0 for v in e):
                        support.add(j)
        integration_variables.append(sorted(support))
    model['integration_variables'] = integration_variables
    model['empty_orders'] = empty_orders
    code.append('DATA unsigned char sused[] = {' + ','.join(map(str, sused)) + '};')
    if degree > 0:
        inv_k = ['1.0'] + [float(1.0 / k).hex() for k in range(1, degree + 1)]
        code.append('DATA double inv_k[] = {' + ','.join(inv_k) + '};')

    # Emit two lightweight boundary combiners (pure table lookup + small loops, zero pow/log/div):
    # - boundary_1(R0, jv, fp, lp, lv, L, G1): mode 0 (x_h=1), computes G_0..G_{K-1} (only E_0..E_{K-1}!)
    # - boundary_K(R0, mode_is_0, jv, fp, lp, lv, L, GK): mode 1 or 2, computes G_K (E_0..E_K)
    def emit_boundary_combiner(fn_name, modes, max_p, only_top):
        is_branch1 = not only_top
        mode_param = '' if len(modes) == 1 else 'bool xh0, '
        code.append(f'FN complex_t {fn_name}(int R0, {mode_param}const double (*jv)[{K + 1}], const complex_t *fp, const complex_t *lp, const double (*lv)[{K}], complex_t *L, double *G) {{')
        code.append(f'  double num[{max_p + 1}]; num[0] = 1.0; for (int q = 1; q <= {max_p}; ++q) num[q] = 0.0;')
        for idx in lin_indices:
            sl_expr = f'lin{idx}_m{modes[0]}[R0]' if len(modes) == 1 else f'(xh0 ? lin{idx}_m1[R0] : lin{idx}_m2[R0])'
            code.append(f'  {{ const double *pj = jv[{sl_expr}];')
            code.append(f'    double nxt[{max_p + 1}] = {{0.0}};')
            code.append(f'    for (int a = 0; a <= {max_p}; ++a) for (int b = 0; a + b <= {max_p}; ++b) nxt[a + b] += num[a] * pj[b];')
            code.append(f'    for (int q = 0; q <= {max_p}; ++q) num[q] = nxt[q]; }}')
        code.append('  if (' + ' && '.join(f'num[{q}] == 0.0' for q in range(max_p + 1)) + ') return complex_t(0.0, 0.0);')
        code.append('  complex_t f0(1.0, 0.0);')
        for i in range(m):
            code.append(f'  L[{i}] = complex_t(0.0, 0.0);')
        if max_p >= 1:
            code.append(f'  double A[{max_p + 1}] = {{0.0}};')
            code.append(f'  double B[{max_p + 1}][{m}] = {{{{0.0}}}};')
        for idx in pow_indices:
            _, e = regular[idx]
            if e[0]:
                fp_expr = f'fp{idx}_m{modes[0]}[R0]' if len(modes) == 1 else f'(xh0 ? fp{idx}_m1[R0] : fp{idx}_m2[R0])'
                code.append(f'  f0 *= fp[{fp_expr}];')
            if any(v != 0 for v in e[1:]):
                lp_expr = f'lp{idx}_m{modes[0]}[R0]' if len(modes) == 1 else f'(xh0 ? lp{idx}_m1[R0] : lp{idx}_m2[R0])'
                code.append(f'  {{ const complex_t l0 = lp[{lp_expr}];')
                for i, v in enumerate(e[1:]):
                    if v:
                        code.append(f'    L[{i}] += {cnumber(v)} * l0;')
                code.append('  }')
            if max_p >= 1 and any(slot_info[sl][0] == 'J' for mode in modes for sl in factor_slots[idx][mode]):
                lv_expr = f'lv{idx}_m{modes[0]}[R0]' if len(modes) == 1 else f'(xh0 ? lv{idx}_m1[R0] : lv{idx}_m2[R0])'
                code.append(f'  {{ const int lvid = {lv_expr}; if (lvid >= 0) {{ const double *v = lv[lvid];')
                if e[0]:
                    for q in range(1, max_p + 1):
                        code.append(f'    A[{q}] += {cnumber(e[0])} * v[{q - 1}];')
                for i, v in enumerate(e[1:]):
                    if v:
                        for q in range(1, max_p + 1):
                            code.append(f'    B[{q}][{i}] += {cnumber(v)} * v[{q - 1}];')
                code.append('  } }')

        ng_cur = len(_gamma_list(m, max_p))
        code.append(f'  double E[{max_p + 1}][{ng_cur}] = {{{{0.0}}}};')
        code.append('  E[0][0] = 1.0;')
        for q in range(1, max_p + 1):
            for j in range(1, q + 1):
                for pg in _gamma_list(m, q - j):
                    pg_id = gamma_to_id[pg]
                    code.append(f'  E[{q}][{pg_id}] += {float(j / q).hex()} * A[{j}] * E[{q - j}][{pg_id}];')
                    for i in range(m):
                        ng = tuple(pg[t] + (1 if t == i else 0) for t in range(m))
                        ng_id = gamma_to_id[ng]
                        code.append(f'  E[{q}][{ng_id}] += {float(j / q).hex()} * B[{j}][{i}] * E[{q - j}][{pg_id}];')

        p_range = range(K) if is_branch1 else [K]
        for p in p_range:
            pfact = float(math.factorial(p)).hex()
            base = slot_offsets[p] if is_branch1 else 0
            for gi, g in enumerate(_gamma_list(m, p)):
                gid = gamma_to_id[g]
                deg_g = sum(g)
                expr = ' + '.join(f'num[{p - q}] * E[{q}][{gid}]' for q in range(deg_g, p + 1))
                if p >= 2:
                    code.append(f'  G[{base + gi}] = {pfact} * ({expr});')
                else:
                    code.append(f'  G[{base + gi}] = {expr};')
        code.append('  return f0;')
        code.append('}')

    emit_boundary_combiner('boundary_1', (0,), K - 1, only_top=False)
    emit_boundary_combiner('boundary_K', (1, 2), K, only_top=True)

    # Emit evaluate(int order, const double *x)
    code.append('FN complex_t evaluate(int order, const double *x) {')
    code.append('  complex_t total(0.0, 0.0);')
    code.append('  if (roff1[order] == roff1[order + 1] && roffK[order] == roffK[order + 1]) return total;')
    code.append(f'  double x1[{n}], x0[{n}];')
    code.append(f'  for (int j = 0; j < {n}; ++j) {{ x1[j] = x[j]; x0[j] = x[j]; }}')
    code.append(f'  x1[{h}] = 1.0; x0[{h}] = 0.0;')
    code.append(f'  const unsigned char *uord = sused + order * {nslots};')
    code.append(f'  double jv[{max(1, nslots)}][{K + 1}];')
    code.append(f'  complex_t fp[{max(1, len(powers))}], lp[{max(1, len(logs))}];')
    code.append(f'  double lv[{max(1, len(logjets))}][{K}];')

    # Hoisted polynomial evaluation (once per active unique (poly, mode))
    for sl, info in enumerate(slot_info):
        if info[0] == 'S':
            sid = info[1]
            code.append(f'  if (uord[{sl}]) {{ jv[{sl}][0] = sp{sid}(x);' + ''.join(f' jv[{sl}][{q}] = 0.0;' for q in range(1, K + 1)) + ' }')
        else:
            _, jid, mode = info
            xarg = 'x1' if mode == 0 else ('x0' if mode == 1 else 'x')
            code.append(f'  if (uord[{sl}]) jp{jid}({xarg}, jv[{sl}]);')

    # Hoisted power, branchlog, and logarithmic jet v[1..K]
    for (sl, e0), fpid in powers.items():
        expr = _power_expr(f'jv[{sl}][0]', e0)
        code.append(f'  fp[{fpid}] = uord[{sl}] ? {expr} : complex_t(1.0, 0.0);')
    for sl, lpid in logs.items():
        code.append(f'  lp[{lpid}] = uord[{sl}] ? branchlog(jv[{sl}][0]) : complex_t(0.0, 0.0);')
    for sl, lvid in logjets.items():
        code.append(f'  if (uord[{sl}]) {{ const double inv0 = 1.0 / jv[{sl}][0]; double u[{K + 1}];')
        for q in range(1, K + 1):
            code.append(f'    u[{q}] = jv[{sl}][{q}] * inv0;')
        for q in range(1, K + 1):
            if q == 1:
                code.append(f'    lv[{lvid}][0] = u[1];')
            else:
                terms_s = ' - '.join(f'{float(i).hex()} * lv[{lvid}][{i - 1}] * u[{q - i}]' for i in range(1, q))
                code.append(f'    lv[{lvid}][{q - 1}] = ({float(q).hex()} * u[{q}] - {terms_s}) * {float(1.0 / q).hex()};')
        code.append('  }')

    code.append(f'  double logx[{n}]; for (int j = 0; j < {n}; ++j) logx[j] = log(x[j]);')
    code.append(f'  double mono_base = 1.0; complex_t ml_base[{m}];')
    for i in range(m):
        code.append(f'  ml_base[{i}] = complex_t(0.0, 0.0);')
    for j, e in enumerate(model['exponents']):
        if j in all_simple:
            code.append(f'  double inv{j} = 1.0 / x[{j}];')
            continue
        if e[0]:
            code.append('  ' + _real_mono_mul(j, e[0]))
        for i, v in enumerate(e[1:]):
            if v:
                code.append(f'  ml_base[{i}] += {cnumber(v)} * logx[{j}];')

    # Branch p < K (at x_h = 1)
    code.append('  for (int ri = roff1[order]; ri < roff1[order + 1]; ++ri) {')
    code.append('    const int R0 = rlist1[ri];')
    code.append(f'    complex_t L[{m}]; double G1[{max(1, nslots_1)}];')
    code.append('    const complex_t f0 = boundary_1(R0, jv, fp, lp, lv, L, G1);')
    code.append('    if (f0 == complex_t(0.0, 0.0)) continue;')
    code.append('    for (int S0 = R0; ; S0 = (S0 - 1) & R0) {')
    code.append(f'      const int z = order * {count0} + S0; const int begin = offsets1[z], end = offsets1[z + 1];')
    code.append('      if (begin < end) {')
    code.append(f'        double mono = mono_base; complex_t ml[{m}];')
    for i in range(m):
        code.append(f'        ml[{i}] = ml_base[{i}];')
    for bit, j in enumerate(simple):
        code.append(f'        if (!(S0 & {1 << bit})) {{ mono *= inv{j};')
        for i, v in enumerate(model['exponents'][j][1:]):
            if v:
                code.append(f'          ml[{i}] += {cnumber(v)} * logx[{j}];')
        code.append('        }')
    code.append(f'        complex_t powers[{m}][{degree + 1}];')
    for i, d in enumerate(degrees):
        code.append(f'        powers[{i}][0] = complex_t(1.0, 0.0);')
        if d > 0:
            code.append(f'        for (int k = 1; k <= {d}; ++k) powers[{i}][k] = powers[{i}][k - 1] * (L[{i}] + ml[{i}]) * inv_k[k];')
    code.append('        complex_t c(0.0, 0.0);')
    code.append('        for (int k = begin; k < end; ++k) {')
    code.append('          complex_t t(terms1[k].w * G1[terms1[k].g], 0.0);')
    for i in range(m):
        code.append(f'          t *= powers[{i}][terms1[k].b[{i}]];')
    code.append('          c += t;')
    code.append('        }')
    code.append('        const double sign = (POPCOUNT(unsigned(R0 ^ S0)) & 1) ? -1.0 : 1.0;')
    code.append('        total += sign * mono * f0 * c;')
    code.append('      }')
    code.append('      if (S0 == 0) break;')
    code.append('    }')
    code.append('  }')

    # Branch p == K (integrated with x_h^(-1 + b_h.r))
    code.append('  for (int ri = roffK[order]; ri < roffK[order + 1]; ++ri) {')
    code.append('    const int Ra = rlistK[ri];')
    code.append(f'    const int R0 = Ra & {count0 - 1}; const bool xh0 = (Ra >> {s0}) & 1;')
    code.append(f'    complex_t L[{m}]; double GK[{ngam_K}];')
    code.append('    const complex_t f0 = boundary_K(R0, xh0, jv, fp, lp, lv, L, GK);')
    code.append('    if (f0 == complex_t(0.0, 0.0)) continue;')
    code.append('    for (int Sa = Ra; ; Sa = (Sa - 1) & Ra) {')
    code.append(f'      const int z = order * {count_all} + Sa; const int begin = offsetsK[z], end = offsetsK[z + 1];')
    code.append('      if (begin < end) {')
    code.append(f'        double mono = mono_base; complex_t ml[{m}];')
    for i in range(m):
        code.append(f'        ml[{i}] = ml_base[{i}];')
    for bit, j in enumerate(all_simple):
        code.append(f'        if (!(Sa & {1 << bit})) {{ mono *= inv{j};')
        for i, v in enumerate(model['exponents'][j][1:]):
            if v:
                code.append(f'          ml[{i}] += {cnumber(v)} * logx[{j}];')
        code.append('        }')
    code.append(f'        complex_t powers[{m}][{degree + 1}];')
    for i, d in enumerate(degrees):
        code.append(f'        powers[{i}][0] = complex_t(1.0, 0.0);')
        if d > 0:
            code.append(f'        for (int k = 1; k <= {d}; ++k) powers[{i}][k] = powers[{i}][k - 1] * (L[{i}] + ml[{i}]) * inv_k[k];')
    code.append('        complex_t c(0.0, 0.0);')
    code.append('        for (int k = begin; k < end; ++k) {')
    code.append('          complex_t t(termsK[k].w * GK[termsK[k].g], 0.0);')
    for i in range(m):
        code.append(f'          t *= powers[{i}][termsK[k].b[{i}]];')
    code.append('          c += t;')
    code.append('        }')
    code.append('        const double sign = (POPCOUNT(unsigned(Ra ^ Sa)) & 1) ? -1.0 : 1.0;')
    code.append('        total += sign * mono * f0 * c;')
    code.append('      }')
    code.append('      if (Sa == 0) break;')
    code.append('    }')
    code.append('  }')
    code.append('  return total;')
    code.append('}\n}')
    (dest / ('sector%d.hpp' % model['sector'])).write_text('\n'.join(code) + '\n')
    model['table_terms'] = len(table1) + len(tableK)


def emit_multi_ibp(model, dest):
    """Emit runtime/sector<S>.hpp for a sector with multiple higher-order integer poles
    h_0..h_{d-1} (K_t = -1 - a_{h_t} >= 1), using exact multi-variable IBP and
    hoisted multi-index Taylor jets."""
    n, m = model['dimension'], len(model['regulators'])
    higher = tuple(model['higher_vars'])
    Ks = tuple(model['higher_Ks'])
    d = len(higher)
    p_list = list(itertools.product(*(range(k + 1) for k in Ks)))
    J = len(p_list)
    p_to_id = {p: i for i, p in enumerate(p_list)}
    simple = model['simple']
    s0 = len(simple)
    count0 = 1 << s0
    regular = model['regular']
    branch_ps = model['branch_ps']
    coeffs_multi = model['coeffs_multi']
    orders = model['orders']
    tag = 's%d' % model['sector']
    n_branches = 1 << d

    lin_indices, pow_indices = [], []
    for idx, (terms, e) in enumerate(regular):
        if e[0] == 1 and all(v == 0 for v in e[1:]):
            lin_indices.append(idx)
        elif e[0] == 0 and all(v == 0 for v in e[1:]):
            continue
        else:
            pow_indices.append(idx)

    # Global gamma table up to total degree sum(Ks)
    max_K_sum = sum(Ks)
    gammas_all = _gamma_list(m, max_K_sum)
    gamma_to_id = {g: i for i, g in enumerate(gammas_all)}

    # Per-branch metadata, convolution tables, and active masks
    branch_info = []
    degrees = [0] * m
    total_table_terms = 0
    for B in range(n_branches):
        bulk_axes = [t for t in range(d) if (B >> t) & 1]
        bulk_vars = [higher[t] for t in bulk_axes]
        active_s = simple + bulk_vars
        s_B = len(active_s)
        count_B = 1 << s_B
        ps_B = branch_ps[B]

        slot_offsets_B = {}
        slot_gammas_B = []
        for p in ps_B:
            slot_offsets_B[p] = len(slot_gammas_B)
            for g in _gamma_list(m, sum(p)):
                slot_gammas_B.append((p, g))
        nslots_B = len(slot_gammas_B)

        table_B, offsets_B = [], [0]
        for oi, alpha in enumerate(orders):
            for S_B in range(count_B):
                merged_t = defaultdict(lambda: sp.Integer(0))
                for pi, p in enumerate(ps_B):
                    gams_p = _gamma_list(m, sum(p))
                    base_slot = slot_offsets_B[p]
                    for c, w in coeffs_multi[B][pi][S_B]:
                        for gi, g in enumerate(gams_p):
                            beta = tuple(alpha[i] - c[i] - g[i] for i in range(m))
                            if min(beta) >= 0:
                                merged_t[(base_slot + gi, beta)] += w
                for (sl, beta), w in sorted(merged_t.items()):
                    if w != 0:
                        table_B.append((w, sl, beta))
                        degrees = [max(a, b) for a, b in zip(degrees, beta)]
                offsets_B.append(len(table_B))

        # Dead linear-numerator masks for branch B
        def mode_tuple_for(R_B):
            mt = []
            for t in range(d):
                if not ((B >> t) & 1):
                    mt.append(0)
                else:
                    pos = bulk_axes.index(t)
                    mt.append(1 if ((R_B >> (s0 + pos)) & 1) else 2)
            return tuple(mt)

        lin_dead_B = []
        for R_B in range(count_B):
            R0 = R_B & (count0 - 1)
            mt = mode_tuple_for(R_B)
            dead = any(
                not any(
                    all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1)
                    and all(ex[higher[t]] <= Ks[t] for t in range(d) if mt[t] == 1)
                    for ex, _ in regular[idx][0]
                )
                for idx in lin_indices
            )
            lin_dead_B.append(dead)

        rlist_B, roff_B = [], [0]
        for oi in range(len(orders)):
            act = [S_B for S_B in range(count_B) if offsets_B[oi * count_B + S_B] < offsets_B[oi * count_B + S_B + 1]]
            for R_B in range(count_B):
                if not lin_dead_B[R_B] and any((S_B & R_B) == S_B for S_B in act):
                    rlist_B.append(R_B)
            roff_B.append(len(rlist_B))

        total_table_terms += len(table_B)
        branch_info.append(dict(
            B=B, bulk_axes=bulk_axes, bulk_vars=bulk_vars, active_s=active_s,
            s_B=s_B, count_B=count_B, ps_B=ps_B, slot_offsets_B=slot_offsets_B,
            nslots_B=nslots_B, table_B=table_B, offsets_B=offsets_B,
            rlist_B=rlist_B, roff_B=roff_B,
            mode_tuples=[mode_tuple_for(R_B) for R_B in range(count_B)],
        ))

    active_branches = [bi for bi in branch_info if bi['rlist_B']]
    code = ['namespace %s {' % tag]

    # Deduplicate restricted polynomials into scalar pool & multijet pool across active branches
    s_poly_map = {}
    j_poly_map = {}
    slot_map = {}
    slot_info = []

    def get_slot(kept, mt):
        eff_mt = tuple(mt[t] if any(ex[higher[t]] > 0 for ex, _ in kept) else -1 for t in range(d))
        if all(v == -1 for v in eff_mt):
            if kept not in s_poly_map:
                sid = len(s_poly_map)
                s_poly_map[kept] = sid
                code.append(emit_runtime_polynomial(f'sp{sid}', kept, n))
            key = ('S', s_poly_map[kept])
        else:
            if kept not in j_poly_map:
                jid = len(j_poly_map)
                j_poly_map[kept] = jid
                code.append(emit_runtime_polynomial_multijet(f'jp{jid}', kept, n, higher, Ks))
            # Map -1 -> 2 (sample coordinate, unused by polynomial) to maximize x_pt sharing
            pt_key = tuple(2 if v == -1 else v for v in eff_mt)
            key = ('J', j_poly_map[kept], pt_key)
        if key not in slot_map:
            slot_map[key] = len(slot_info)
            slot_info.append(key)
        return slot_map[key]

    # factor_slots[B][idx][R_B] = slot_id
    factor_slots = {}
    for bi in active_branches:
        B = bi['B']
        used_R = set(bi['rlist_B'])
        f_B = {}
        for idx in lin_indices + pow_indices:
            terms, _ = regular[idx]
            arr = [0] * bi['count_B']
            for R_B in range(bi['count_B']):
                if R_B not in used_R:
                    continue
                R0 = R_B & (count0 - 1)
                mt = bi['mode_tuples'][R_B]
                kept = tuple(
                    (ex, c) for ex, c in terms
                    if all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1)
                    and all(ex[higher[t]] <= Ks[t] for t in range(d) if mt[t] == 1)
                )
                arr[R_B] = get_slot(kept, mt)
            f_B[idx] = arr
        factor_slots[B] = f_B

    nslots = len(slot_info)
    powers, logs, logjets = {}, {}, {}
    for bi in active_branches:
        B = bi['B']
        used_R = set(bi['rlist_B'])
        for idx in pow_indices:
            _, e = regular[idx]
            for R_B in used_R:
                sl = factor_slots[B][idx][R_B]
                if e[0] and (sl, e[0]) not in powers:
                    powers[(sl, e[0])] = len(powers)
                if any(v != 0 for v in e[1:]) and sl not in logs:
                    logs[sl] = len(logs)
                if slot_info[sl][0] == 'J' and sl not in logjets:
                    logjets[sl] = len(logjets)

    # Emit dispatch arrays per active branch
    for bi in active_branches:
        B = bi['B']
        used_R = set(bi['rlist_B'])
        for idx in lin_indices:
            code.append(f'DATA unsigned int lin{idx}_b{B}[] = {{{",".join(map(str, factor_slots[B][idx]))}}};')
        for idx in pow_indices:
            _, e = regular[idx]
            sls = factor_slots[B][idx]
            if e[0]:
                fp_arr = [str(powers[(sl, e[0])]) if R_B in used_R else '0' for R_B, sl in enumerate(sls)]
                code.append(f'DATA unsigned int fp{idx}_b{B}[] = {{{",".join(fp_arr)}}};')
            if any(v != 0 for v in e[1:]):
                lp_arr = [str(logs[sl]) if R_B in used_R else '0' for R_B, sl in enumerate(sls)]
                code.append(f'DATA unsigned int lp{idx}_b{B}[] = {{{",".join(lp_arr)}}};')
            if any(slot_info[sls[R_B]][0] == 'J' for R_B in used_R):
                lv_arr = [str(logjets[sls[R_B]]) if (R_B in used_R and slot_info[sls[R_B]][0] == 'J') else '-1'
                          for R_B in range(bi['count_B'])]
                code.append(f'DATA int lv{idx}_b{B}[] = {{{",".join(lv_arr)}}};')

    degree = max(degrees)
    code.append(f'struct Term {{ double w; unsigned int g; unsigned int b[{m}]; }};')
    for bi in active_branches:
        B = bi['B']
        code.append(
            f'DATA Term terms_b{B}[] = {{' +
            (','.join(f'{{{cnumber(w)},{g},{{{",".join(map(str, b))}}}}}' for w, g, b in bi['table_B']) or '{0.0,0,{0}}') +
            '};'
        )
        code.append(f'DATA int offsets_b{B}[] = {{{",".join(map(str, bi["offsets_B"]))}}};')
        code.append(f'DATA unsigned int rlist_b{B}[] = {{{",".join(map(str, bi["rlist_B"])) or "0"}}};')
        code.append(f'DATA int roff_b{B}[] = {{{",".join(map(str, bi["roff_B"]))}}};')

    # Per-order slot usage & active integration_variables
    sused = []
    integration_variables = []
    empty_orders = []
    for oi, alpha in enumerate(orders):
        any_r = False
        active_slots = set()
        support = set()
        for bi in active_branches:
            B = bi['B']
            rs = bi['rlist_B'][bi['roff_B'][oi]:bi['roff_B'][oi + 1]]
            if not rs:
                continue
            any_r = True
            fixed_one = {higher[t] for t in range(d) if not ((B >> t) & 1)}
            count_B = bi['count_B']
            active_s = bi['active_s']
            for R_B in rs:
                R0 = R_B & (count0 - 1)
                mt = bi['mode_tuples'][R_B]
                fixed_zero = {j for b, j in enumerate(simple) if R0 >> b & 1} | {
                    higher[t] for t in range(d) if mt[t] == 1
                }
                for idx in lin_indices + pow_indices:
                    active_slots.add(factor_slots[B][idx][R_B])
                    terms, _ = regular[idx]
                    for ex, _ in terms:
                        if (all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1)
                                and all(ex[higher[t]] <= Ks[t] for t in range(d) if mt[t] == 1)):
                            support.update(j for j in range(n) if j not in fixed_one and j not in fixed_zero and ex[j])
                for S_B in range(count_B):
                    if (S_B & R_B) != S_B:
                        continue
                    if bi['offsets_B'][oi * count_B + S_B] == bi['offsets_B'][oi * count_B + S_B + 1]:
                        continue
                    removed = fixed_one | {j for bit, j in enumerate(active_s) if S_B >> bit & 1}
                    for j, e in enumerate(model['exponents']):
                        if j not in removed and any(v != 0 for v in e):
                            support.add(j)
        empty_orders.append(not any_r)
        sused.extend(1 if sl in active_slots else 0 for sl in range(nslots))
        integration_variables.append(sorted(support))

    model['integration_variables'] = integration_variables
    model['empty_orders'] = empty_orders
    code.append('DATA unsigned char sused[] = {' + (','.join(map(str, sused)) or '0') + '};')
    if degree > 0:
        inv_k = ['1.0'] + [float(1.0 / k).hex() for k in range(1, degree + 1)]
        code.append('DATA double inv_k[] = {' + ','.join(inv_k) + '};')

    # Emit branch-specific boundary combiners
    for bi in active_branches:
        B = bi['B']
        M_B = tuple(Ks[t] - 1 if not ((B >> t) & 1) else Ks[t] for t in range(d))
        sub_ps = [p for p in p_list if all(p[t] <= M_B[t] for t in range(d))]
        sub_pids = [p_to_id[p] for p in sub_ps]
        max_deg_B = sum(M_B)
        ng_B = len(_gamma_list(m, max_deg_B))
        used_R = set(bi['rlist_B'])

        code.append(f'FN complex_t boundary_b{B}(int R_B, const double (*jv)[{J}], const complex_t *fp, const complex_t *lp, const double (*lv)[{J}], complex_t *L, double *G) {{')
        code.append(f'  double num[{J}] = {{0.0}}; num[0] = 1.0;')
        for idx in lin_indices:
            code.append(f'  {{ const double *pj = jv[lin{idx}_b{B}[R_B]];')
            code.append(f'    double nxt[{J}] = {{0.0}};')
            for pa in sub_ps:
                paid = p_to_id[pa]
                for pb in sub_ps:
                    ps = tuple(pa[t] + pb[t] for t in range(d))
                    if all(ps[t] <= M_B[t] for t in range(d)):
                        code.append(f'    nxt[{p_to_id[ps]}] += num[{paid}] * pj[{p_to_id[pb]}];')
            for pid in sub_pids:
                code.append(f'    num[{pid}] = nxt[{pid}];')
            code.append('  }')
        code.append('  if (' + ' && '.join(f'num[{pid}] == 0.0' for pid in sub_pids) + ') return complex_t(0.0, 0.0);')
        code.append('  complex_t f0(1.0, 0.0);')
        for i in range(m):
            code.append(f'  L[{i}] = complex_t(0.0, 0.0);')
        if len(sub_ps) > 1:
            code.append(f'  double A[{J}] = {{0.0}};')
            code.append(f'  double B[{J}][{m}] = {{{{0.0}}}};')
        for idx in pow_indices:
            _, e = regular[idx]
            if e[0]:
                code.append(f'  f0 *= fp[fp{idx}_b{B}[R_B]];')
            if any(v != 0 for v in e[1:]):
                code.append(f'  {{ const complex_t l0 = lp[lp{idx}_b{B}[R_B]];')
                for i, v in enumerate(e[1:]):
                    if v:
                        code.append(f'    L[{i}] += {cnumber(v)} * l0;')
                code.append('  }')
            if len(sub_ps) > 1 and any(slot_info[factor_slots[B][idx][R_B]][0] == 'J' for R_B in used_R):
                code.append(f'  {{ const int lvid = lv{idx}_b{B}[R_B]; if (lvid >= 0) {{ const double *v = lv[lvid];')
                if e[0]:
                    for pid in sub_pids:
                        if pid > 0:
                            code.append(f'    A[{pid}] += {cnumber(e[0])} * v[{pid}];')
                for i, v in enumerate(e[1:]):
                    if v:
                        for pid in sub_pids:
                            if pid > 0:
                                code.append(f'    B[{pid}][{i}] += {cnumber(v)} * v[{pid}];')
                code.append('  } }')

        code.append(f'  double E[{J}][{ng_B}] = {{{{0.0}}}};')
        code.append('  E[0][0] = 1.0;')
        for p in sub_ps:
            if not any(p):
                continue
            pid = p_to_id[p]
            r_ax = next(t for t in range(d) if p[t] > 0)
            pr = p[r_ax]
            for q in sub_ps:
                if q[r_ax] >= 1 and all(q[t] <= p[t] for t in range(d)):
                    qid = p_to_id[q]
                    pmq = tuple(p[t] - q[t] for t in range(d))
                    pmq_id = p_to_id[pmq]
                    coef = float(q[r_ax] / pr).hex()
                    for pg in _gamma_list(m, sum(pmq)):
                        pg_id = gamma_to_id[pg]
                        code.append(f'  E[{pid}][{pg_id}] += {coef} * A[{qid}] * E[{pmq_id}][{pg_id}];')
                        for i in range(m):
                            ng = tuple(pg[k] + (1 if k == i else 0) for k in range(m))
                            ng_id = gamma_to_id[ng]
                            code.append(f'  E[{pid}][{ng_id}] += {coef} * B[{qid}][{i}] * E[{pmq_id}][{pg_id}];')

        for p in bi['ps_B']:
            pfact = math.prod(math.factorial(pt) for pt in p)
            base = bi['slot_offsets_B'][p]
            for gi, g in enumerate(_gamma_list(m, sum(p))):
                gid = gamma_to_id[g]
                deg_g = sum(g)
                expr_terms = [
                    f'num[{p_to_id[tuple(p[t] - q[t] for t in range(d))]}] * E[{p_to_id[q]}][{gid}]'
                    for q in sub_ps
                    if all(q[t] <= p[t] for t in range(d)) and sum(q) >= deg_g
                ]
                expr = ' + '.join(expr_terms) or '0.0'
                if pfact > 1:
                    code.append(f'  G[{base + gi}] = {float(pfact).hex()} * ({expr});')
                else:
                    code.append(f'  G[{base + gi}] = {expr};')
        code.append('  return f0;')
        code.append('}')

    # Collect unique non-sample evaluation point vectors x_pt needed by 'J' slots
    sample_pt = (2,) * d
    pt_keys = sorted({info[2] for info in slot_info if info[0] == 'J' and info[2] != sample_pt})
    pt_name = {sample_pt: 'x'}
    for pi, pk in enumerate(pt_keys):
        pt_name[pk] = f'xp{pi}'

    # Emit evaluate(int order, const double *x)
    code.append('FN complex_t evaluate(int order, const double *x) {')
    code.append('  complex_t total(0.0, 0.0);')
    if not active_branches:
        code.append('  (void)order; (void)x; return total;\n}\n}')
        (dest / ('sector%d.hpp' % model['sector'])).write_text('\n'.join(code) + '\n')
        model['table_terms'] = 0
        return
    cond = ' && '.join(f'roff_b{bi["B"]}[order] == roff_b{bi["B"]}[order + 1]' for bi in active_branches)
    code.append(f'  if ({cond}) return total;')
    for pk in pt_keys:
        pn = pt_name[pk]
        code.append(f'  double {pn}[{n}]; for (int j = 0; j < {n}; ++j) {pn}[j] = x[j];')
        for t in range(d):
            if pk[t] == 0:
                code.append(f'  {pn}[{higher[t]}] = 1.0;')
            elif pk[t] == 1:
                code.append(f'  {pn}[{higher[t]}] = 0.0;')
    code.append(f'  const unsigned char *uord = sused + order * {nslots};')
    code.append(f'  double jv[{max(1, nslots)}][{J}];')
    code.append(f'  complex_t fp[{max(1, len(powers))}], lp[{max(1, len(logs))}];')
    code.append(f'  double lv[{max(1, len(logjets))}][{J}];')

    for sl, info in enumerate(slot_info):
        if info[0] == 'S':
            sid = info[1]
            code.append(f'  if (uord[{sl}]) {{ jv[{sl}][0] = sp{sid}(x);' + ''.join(f' jv[{sl}][{q}] = 0.0;' for q in range(1, J)) + ' }')
        else:
            _, jid, pk = info
            code.append(f'  if (uord[{sl}]) jp{jid}({pt_name[pk]}, jv[{sl}]);')

    for (sl, e0), fpid in powers.items():
        expr = _power_expr(f'jv[{sl}][0]', e0)
        code.append(f'  fp[{fpid}] = uord[{sl}] ? {expr} : complex_t(1.0, 0.0);')
    for sl, lpid in logs.items():
        code.append(f'  lp[{lpid}] = uord[{sl}] ? branchlog(jv[{sl}][0]) : complex_t(0.0, 0.0);')

    # Multivariate logarithmic jet recurrence for each power 'J' slot
    for sl, lvid in logjets.items():
        code.append(f'  if (uord[{sl}]) {{ const double inv0 = 1.0 / jv[{sl}][0]; double u[{J}]; u[0] = 1.0;')
        for pid in range(1, J):
            code.append(f'    u[{pid}] = jv[{sl}][{pid}] * inv0;')
        code.append(f'    lv[{lvid}][0] = 0.0;')
        for p in p_list:
            if not any(p):
                continue
            pid = p_to_id[p]
            r_ax = next(t for t in range(d) if p[t] > 0)
            pr = p[r_ax]
            sub_terms = []
            for q in p_list:
                if q != p and q[r_ax] >= 1 and all(q[t] <= p[t] for t in range(d)):
                    qid = p_to_id[q]
                    pmq_id = p_to_id[tuple(p[t] - q[t] for t in range(d))]
                    sub_terms.append(f'{float(q[r_ax] / pr).hex()} * lv[{lvid}][{qid}] * u[{pmq_id}]')
            if not sub_terms:
                code.append(f'    lv[{lvid}][{pid}] = u[{pid}];')
            else:
                code.append(f'    lv[{lvid}][{pid}] = u[{pid}] - ({" + ".join(sub_terms)});')
        code.append('  }')

    code.append(f'  double logx[{n}]; for (int j = 0; j < {n}; ++j) logx[j] = log(x[j]);')
    code.append(f'  double mono_base = 1.0; complex_t ml_base[{m}];')
    for i in range(m):
        code.append(f'  ml_base[{i}] = complex_t(0.0, 0.0);')
    all_sing = set(simple) | set(higher)
    for j, e in enumerate(model['exponents']):
        if j in all_sing:
            code.append(f'  double inv{j} = 1.0 / x[{j}];')
            continue
        if e[0]:
            code.append('  ' + _real_mono_mul(j, e[0]))
        for i, v in enumerate(e[1:]):
            if v:
                code.append(f'  ml_base[{i}] += {cnumber(v)} * logx[{j}];')

    for bi in active_branches:
        B = bi['B']
        count_B = bi['count_B']
        active_s = bi['active_s']
        nslots_B = bi['nslots_B']
        code.append(f'  for (int ri = roff_b{B}[order]; ri < roff_b{B}[order + 1]; ++ri) {{')
        code.append(f'    const int R_B = rlist_b{B}[ri];')
        code.append(f'    complex_t L[{m}]; double G[{max(1, nslots_B)}];')
        code.append(f'    const complex_t f0 = boundary_b{B}(R_B, jv, fp, lp, lv, L, G);')
        code.append('    if (f0 == complex_t(0.0, 0.0)) continue;')
        code.append('    for (int S_B = R_B; ; S_B = (S_B - 1) & R_B) {')
        code.append(f'      const int z = order * {count_B} + S_B; const int begin = offsets_b{B}[z], end = offsets_b{B}[z + 1];')
        code.append('      if (begin < end) {')
        code.append(f'        double mono = mono_base; complex_t ml[{m}];')
        for i in range(m):
            code.append(f'        ml[{i}] = ml_base[{i}];')
        for bit, j in enumerate(active_s):
            code.append(f'        if (!(S_B & {1 << bit})) {{ mono *= inv{j};')
            for i, v in enumerate(model['exponents'][j][1:]):
                if v:
                    code.append(f'          ml[{i}] += {cnumber(v)} * logx[{j}];')
            code.append('        }')
        code.append(f'        complex_t powers[{m}][{degree + 1}];')
        for i, d_deg in enumerate(degrees):
            code.append(f'        powers[{i}][0] = complex_t(1.0, 0.0);')
            if d_deg > 0:
                code.append(f'        for (int k = 1; k <= {d_deg}; ++k) powers[{i}][k] = powers[{i}][k - 1] * (L[{i}] + ml[{i}]) * inv_k[k];')
        code.append('        complex_t c(0.0, 0.0);')
        code.append('        for (int k = begin; k < end; ++k) {')
        code.append(f'          complex_t t(terms_b{B}[k].w * G[terms_b{B}[k].g], 0.0);')
        for i in range(m):
            code.append(f'          t *= powers[{i}][terms_b{B}[k].b[{i}]];')
        code.append('          c += t;')
        code.append('        }')
        code.append('        const double sign = (POPCOUNT(unsigned(R_B ^ S_B)) & 1) ? -1.0 : 1.0;')
        code.append('        total += sign * mono * f0 * c;')
        code.append('      }')
        code.append('      if (S_B == 0) break;')
        code.append('    }')
        code.append('  }')

    code.append('  return total;')
    code.append('}\n}')
    (dest / ('sector%d.hpp' % model['sector'])).write_text('\n'.join(code) + '\n')
    model['table_terms'] = total_table_terms


CPU_PROLOGUE = '''#define SECDEC_RESULT_IS_COMPLEX 1
#include "common_cpu.h"
#include <cmath>
#if defined(__AVX__) && !defined(EFTRIX_NO_SIMD)
#include <immintrin.h>
#endif
using std::fma;
using std::log;
using std::pow;
using std::sqrt;
#define FN static __attribute__((noinline))
#define INLINE static inline
#define DATA static const
#define POPCOUNT __builtin_popcount
INLINE complex_t branchlog(double x) { return SecDecInternalLog(x); }
INLINE complex_t power(double x, double e) { return SecDecInternalPow(x, e); }
INLINE double ipow(double x, int n) {
    unsigned int k = n < 0 ? unsigned(-n) : unsigned(n);
    double r = 1.0, b = x;
    while (k) { if (k & 1u) r *= b; b *= b; k >>= 1; }
    return n < 0 ? (1.0 / r) : r;
}
using v4d = double __attribute__((vector_size(32)));
INLINE v4d v4_splat(double a) { return v4d{a, a, a, a}; }
#ifdef EFTRIX_HAVE_LIBMVEC
extern "C" v4d _ZGVdN4v_log(v4d);
extern "C" v4d _ZGVdN4vv_pow(v4d, v4d);
INLINE v4d v4_log(v4d a) { return _ZGVdN4v_log(a); }
INLINE v4d v4_pow(v4d a, double e) { return _ZGVdN4vv_pow(a, v4_splat(e)); }
#else
INLINE v4d v4_log(v4d a) { return v4d{log(a[0]), log(a[1]), log(a[2]), log(a[3])}; }
INLINE v4d v4_pow(v4d a, double e) { return v4d{pow(a[0], e), pow(a[1], e), pow(a[2], e), pow(a[3], e)}; }
#endif
#if defined(__AVX__) && !defined(EFTRIX_NO_SIMD)
INLINE v4d v4_sqrt(v4d a) { return (v4d)_mm256_sqrt_pd((__m256d)a); }
#else
INLINE v4d v4_sqrt(v4d a) { return v4d{sqrt(a[0]), sqrt(a[1]), sqrt(a[2]), sqrt(a[3])}; }
#endif
INLINE v4d v4_ipow(v4d x, int n) {
    unsigned int k = n < 0 ? unsigned(-n) : unsigned(n);
    v4d r = v4_splat(1.0), b = x;
    while (k) { if (k & 1u) r *= b; b *= b; k >>= 1; }
    return n < 0 ? (v4_splat(1.0) / r) : r;
}
'''


def _cpu_kernel(pkg_name, sector, order, suffix, n, variables, is_empty):
    fn_name = f'{pkg_name}__sector_{sector}_order_{suffix}'
    if is_empty:
        return f'''extern "C" int {fn_name}(
    result_t * restrict presult, const uint64_t lattice, const uint64_t index1, const uint64_t index2,
    const uint64_t * restrict genvec, const real_t * restrict shift,
    const real_t * restrict realp, const complex_t * restrict complexp, const real_t * restrict deformp)
{{
    (void)lattice; (void)index1; (void)index2; (void)genvec; (void)shift;
    (void)realp; (void)complexp; (void)deformp;
    *presult = result_t{{}};
    return 0;
}}
'''
    if not variables:
        return f'''extern "C" int {fn_name}(
    result_t * restrict presult, const uint64_t lattice, const uint64_t index1, const uint64_t index2,
    const uint64_t * restrict genvec, const real_t * restrict shift,
    const real_t * restrict realp, const complex_t * restrict complexp, const real_t * restrict deformp)
{{
    (void)lattice; (void)genvec; (void)shift; (void)realp; (void)complexp; (void)deformp;
    double x[{n}]; for (int j = 0; j < {n}; ++j) x[j] = 0.5;
    *presult = double(index2 - index1) * s{sector}::evaluate({order}, x);
    return 0;
}}
'''
    nv = len(variables)
    lines = [
        f'extern "C" int {fn_name}(',
        '    result_t * restrict presult, const uint64_t lattice, const uint64_t index1, const uint64_t index2,',
        '    const uint64_t * restrict genvec, const real_t * restrict shift,',
        '    const real_t * restrict realp, const complex_t * restrict complexp, const real_t * restrict deformp)',
        '{',
        '    (void)realp; (void)complexp; (void)deformp;',
        '    const real_t invlattice = SecDecInternalDenominator((real_t)(double)lattice);',
        '    complex_t acc(0.0, 0.0);',
        '    uint64_t index = index1;',
    ]
    for j in range(nv):
        lines.append(f'    int_t li_{j} = mulmod(genvec[{j}], index, lattice);')
    lines.append('    for (; index < index2; index += 4) {')
    for j in range(nv):
        for k in range(4):
            lines.append(f'        int_t li_{j}_{k} = li_{j}; li_{j} = warponce_i(li_{j} + genvec[{j}], lattice);')
        lines.append(f'        realvec_t v_{j} = {{{{ li_{j}_0*invlattice, li_{j}_1*invlattice, li_{j}_2*invlattice, li_{j}_3*invlattice }}}};')
        lines.append(f'        v_{j} = warponce(v_{j} + shift[{j}], 1);')
    for j in range(nv):
        lines.append(f'        realvec_t w_{j} = korobov3x3_w(v_{j});')
    lines.append('        realvec_t w = ' + '*'.join(f'w_{j}' for j in range(nv)) + ';')
    for j in range(nv):
        lines.append(f'        v_{j} = vec_min(korobov3x3_f(v_{j}), 0x1.fffffffffffffp-1);')
    lines.append('        const int lanes = (index + 4 <= index2) ? 4 : int(index2 - index);')
    lines.append('        for (int lane = 0; lane < lanes; ++lane) {')
    lines.append(f'            double x[{n}]; for (int j = 0; j < {n}; ++j) x[j] = 0.5;')
    for j, vidx in enumerate(variables):
        lines.append(f'            x[{vidx}] = v_{j}.x[lane];')
    lines.append(f'            acc += w.x[lane] * s{sector}::evaluate({order}, x);')
    lines.append('        }')
    lines.append('    }')
    lines.append('    *presult = acc;')
    lines.append('    return 0;')
    lines.append('}\n')
    return '\n'.join(lines)


def write_cpu_runtime_units(package, *, batch_size=8):
    """Emit batched CPU translation units distsrc/runtime_b<B>.cpp for all runtime/sector*.hpp.

    Returns the list of relative object targets ['distsrc/runtime_b0.o', ...].
    """
    package = Path(package)
    rt_dir = package / 'runtime'
    if not rt_dir.exists():
        return []
    hpps = sorted(
        rt_dir.glob('sector*.hpp'),
        key=lambda p: int(re.fullmatch(r'sector(\d+)\.hpp', p.name).group(1)),
    )
    if not hpps:
        return []
    distsrc = package / 'distsrc'
    distsrc.mkdir(exist_ok=True)
    pkg_name = package.name
    objs = []
    for bi in range(0, len(hpps), batch_size):
        chunk = hpps[bi:bi + batch_size]
        parts = [CPU_PROLOGUE]
        for hpp in chunk:
            meta = json.loads(hpp.with_suffix('.json').read_text())
            sector = meta['sector']
            n = meta['dimension']
            empty_flags = meta.get('empty_orders') or [False] * len(meta['orders'])
            parts.append(f'#include "../runtime/{hpp.name}"\n')
            for oi, alpha in enumerate(meta['orders']):
                suffix = '_'.join(map(str, alpha)).replace('-', 'n')
                parts.append(_cpu_kernel(pkg_name, sector, oi, suffix, n,
                                         meta['integration_variables'][oi], empty_flags[oi]))
        bidx = bi // batch_size
        (distsrc / f'runtime_b{bidx}.cpp').write_text('\n'.join(parts))
        objs.append(f'distsrc/runtime_b{bidx}.o')
    return objs


def expand_sector_poles(exponents, regular_pow, regs, required_pole):
    """Validate runtime eligibility and expand all singular pole factors for one sector.

    Returns None if the sector is not runtime-eligible, {'empty': True} if all pole
    terms exceed required_pole, or a dict with expanded pole coefficients and lowest orders.
    """
    m = len(regs)
    if any((not e[0].is_Integer) and e[0] < -1 for e in exponents):
        return None
    simple = [j for j, e in enumerate(exponents) if e[0] == -1]
    higher = [j for j, e in enumerate(exponents) if e[0].is_Integer and e[0] <= -2]
    if any(all(v == 0 for v in exponents[j, 1:]) for j in simple + higher):
        return None

    if not higher:
        s = len(simple)
        coefficients = []
        for mask in range(1 << s):
            factors = []
            for bit, j in enumerate(simple):
                if mask >> bit & 1:
                    slope = sum((e * r for e, r in zip(exponents[j, 1:], regs)), sp.Integer(0))
                    factors.append(_rat_poly_inv(slope, regs))
            if not factors:
                factors = [alg.Polynomial.from_expression(1, regs)]
            coefficients.append(_expand_product(factors, m, required_pole))
        powers = [e for cs in coefficients for e, _ in cs]
        if not powers:
            return {'empty': True}
        return {
            'empty': False,
            'simple': simple,
            'higher': [],
            'Ks': (),
            'coefficients': coefficients,
            'lowest': tuple(int(v) for v in np.min(powers, axis=0)),
        }

    d = len(higher)
    Ks = tuple(int(-1 - exponents[h, 0]) for h in higher)
    if d > 1 and (math.prod(k + 1 for k in Ks) > 32 or (3 ** d) > 81 or sum(Ks) > 6):
        return None
    for base, e in regular_pow:
        if (e[0] == 1 or e[0] == 0) and all(v == 0 for v in e[1:]):
            continue
        if not any(all(v == 0 for v in ex) for ex, _ in base):
            return None

    b_h = [sum((exponents[h, 1 + i] * regs[i] for i in range(m)), sp.Integer(0)) for h in higher]
    a_h = [exponents[h, 0] for h in higher]
    coeffs_multi = []
    branch_ps = []
    for B in range(1 << d):
        p_ranges = [range(Ks[t]) if not ((B >> t) & 1) else (Ks[t],) for t in range(d)]
        ps_B = list(itertools.product(*p_ranges))
        branch_ps.append(ps_B)
        bulk_vars = [higher[t] for t in range(d) if (B >> t) & 1]
        active_s = simple + bulk_vars
        s_B = len(active_s)
        cs_B = []
        for p in ps_B:
            ibp_facs = [alg.Polynomial.from_expression((-1) ** sum(p), regs)]
            for t in range(d):
                if not ((B >> t) & 1):
                    for q in range(p[t] + 1):
                        ibp_facs.append(_rat_poly_inv(a_h[t] + 1 + q + b_h[t], regs))
                else:
                    for q in range(Ks[t]):
                        ibp_facs.append(_rat_poly_inv(a_h[t] + 1 + q + b_h[t], regs))
            cs_p = []
            for S_B in range(1 << s_B):
                facs = list(ibp_facs)
                for bit, j in enumerate(active_s):
                    if S_B >> bit & 1:
                        slope = sum((exponents[j, 1 + i] * regs[i] for i in range(m)), sp.Integer(0))
                        facs.append(_rat_poly_inv(slope, regs))
                cs_p.append(_expand_product(facs, m, required_pole))
            cs_B.append(cs_p)
        coeffs_multi.append(cs_B)

    powers = [e for cs_B in coeffs_multi for cs_p in cs_B for cs in cs_p for e, _ in cs]
    if not powers:
        return {'empty': True}
    return {
        'empty': False,
        'simple': simple,
        'higher': higher,
        'Ks': Ks,
        'branch_ps': branch_ps,
        'coeffs_multi': coeffs_multi,
        'lowest': tuple(int(v) for v in np.min(powers, axis=0)),
    }


def _const_poly_value(terms):
    """If `terms` is a constant polynomial, return its exact Rational value; else None."""
    if not terms:
        return sp.Integer(0)
    if all(all(v == 0 for v in ex) for ex, _ in terms):
        return sum((c for _, c in terms), sp.Integer(0))
    return None


def _poly_terms_nonneg(terms):
    """Exact sufficient check that polynomial `terms` >= 0 on [0, 1]^n."""
    if all(c >= 0 for _, c in terms):
        return True
    c0 = sum((c for ex, c in terms if all(v == 0 for v in ex)), sp.Integer(0))
    neg_s = sum((c for ex, c in terms if any(v > 0 for v in ex) and c < 0), sp.Integer(0))
    return c0 + neg_s >= 0


def _emit_direct_simple(tag, n, m, exponents, regular_pow, deltas, E_x, W_re, W_im,
                        pole_data, required, hpp_path, *, factored=None, pow_is_real=None):
    simple = pole_data['simple']
    coefficients = pole_data['coefficients']
    s = len(simple)
    count = 1 << s
    D = len(deltas)
    is_c = W_im is not None
    if pow_is_real is None:
        pow_is_real = all(
            (e[0].is_Integer and all(v == 0 for v in e[1:])) or _poly_terms_nonneg(terms)
            for terms, e in regular_pow
        )
    use_vec4 = pow_is_real
    vt = 'v4d' if use_vec4 else 'double'
    vone = 'v4_splat(1.0)' if use_vec4 else '1.0'
    vzero = 'v4_splat(0.0)' if use_vec4 else '0.0'
    ptype = 'v4d' if use_vec4 else 'complex_t'
    pone = 'v4_splat(1.0)' if use_vec4 else 'complex_t(1.0,0.0)'
    pzero = 'v4_splat(0.0)' if use_vec4 else 'complex_t(0.0,0.0)'

    # Reachable final target orders alpha <= required
    lo_pairs = []
    for cs in coefficients:
        for c, _ in cs:
            for delta in deltas:
                pair = tuple(c[i] + delta[i] for i in range(m))
                if all(pair[i] <= required[i] for i in range(m)):
                    lo_pairs.append(pair)
    if not lo_pairs:
        return {'tag': tag, 'dimension': n, 'orders': [], 'integration_variables': [], 'table_terms': 0}

    lowest_final = np.min(lo_pairs, axis=0)
    all_orders = list(itertools.product(*(range(int(lo), int(hi) + 1)
                                          for lo, hi in zip(lowest_final, required))))

    # Determine nonzero numerator components per mask R
    keep_rows = []
    nz_d_by_R = []
    for R in range(count):
        r_vars = [j for b, j in enumerate(simple) if R >> b & 1]
        km = ~E_x[:, r_vars].any(axis=1) if r_vars else np.ones(len(E_x), dtype=bool)
        kidx = np.flatnonzero(km)
        keep_rows.append(kidx)
        if len(kidx) == 0:
            nz_d_by_R.append(set())
        else:
            nz_mask = (W_re[kidx] != 0.0).any(axis=0)
            if is_c:
                nz_mask |= (W_im[kidx] != 0.0).any(axis=0)
            nz_d_by_R.append({di for di in range(D) if nz_mask[di]})

    pow_dead = [
        any(e[0] == 1 and not any(e[1:]) and not any(
            all(not ex[j] for b, j in enumerate(simple) if R >> b & 1) for ex, _ in terms)
            for terms, e in regular_pow)
        for R in range(count)
    ]

    # Which regulators actually enter L(R) vs ml(S)?
    has_L_reg = [any(e[1 + i] != 0 for _, e in regular_pow) for i in range(m)]
    has_ml_reg = [any(exponents[j][1 + i] != 0 for j in range(n)) for i in range(m)]

    # Build per-order H[R][g] and S-phase tables; prune empty orders up front.
    orders = []
    rlist_by_oi, slist_by_oi = [], []
    ht_by_oi, st_by_oi = [], []
    nG_by_oi = []
    d_hi_by_oi = []
    degL_max = [0] * m
    degml_max = [0] * m
    ord_degL, ord_degml = [], []
    integration_variables = []

    for alpha in all_orders:
        # 1. For each S, collect all (c, w) that can reach some delta <= alpha - c
        s_valid_c = []
        max_rem_per_S = []
        for S in range(count):
            cs_valid = []
            for c, w in coefficients[S]:
                if any(all(c[i] + delta[i] <= alpha[i] for i in range(m)) for delta in deltas):
                    cs_valid.append((c, w))
            s_valid_c.append(cs_valid)

        # 2. Identify active R masks: non-dead and having some S <= R with compatible (c, delta)
        rs = []
        for R in range(count):
            if pow_dead[R] or not nz_d_by_R[R]:
                continue
            nz_r = nz_d_by_R[R]
            ok = False
            for S in range(count):
                if (S & R) != S or not s_valid_c[S]:
                    continue
                if any(all(c[i] + deltas[di][i] <= alpha[i] for i in range(m))
                       for c, _ in s_valid_c[S] for di in nz_r):
                    ok = True
                    break
            if ok:
                rs.append(R)
        if not rs:
            continue

        union_nz_d = set()
        for R in rs:
            union_nz_d |= nz_d_by_R[R]

        # 3. Identify active S masks: have valid c AND at least one active R >= S
        ss = [S for S in range(count) if s_valid_c[S] and any((S & R) == S for R in rs)]
        if not ss:
            continue

        # 4. Find exact set of needed gamma multi-indices:
        #    gamma = delta + a (a_i = 0 if not has_L_reg[i]) AND alpha - c - gamma = b >= 0 (b_i = 0 if not has_ml_reg[i])
        needed_gammas = set()
        for S in ss:
            for c, _ in s_valid_c[S]:
                for di in union_nz_d:
                    delta = deltas[di]
                    rem = tuple(alpha[i] - c[i] - delta[i] for i in range(m))
                    if min(rem) < 0:
                        continue
                    ranges = []
                    possible = True
                    for i in range(m):
                        if has_L_reg[i] and has_ml_reg[i]:
                            ranges.append(range(rem[i] + 1))
                        elif has_L_reg[i]:
                            ranges.append((rem[i],))
                        elif has_ml_reg[i]:
                            ranges.append((0,))
                        else:
                            if rem[i] != 0:
                                possible = False
                                break
                            ranges.append((0,))
                    if not possible:
                        continue
                    for a in itertools.product(*ranges):
                        needed_gammas.add(tuple(delta[i] + a[i] for i in range(m)))
        if not needed_gammas:
            continue

        gamma_list = sorted(needed_gammas)
        g_to_id = {g: gi for gi, g in enumerate(gamma_list)}

        # 5. Build H-phase table: (gi, di, a) where delta + a == gamma and a_i == 0 if not has_L_reg[i]
        ht_oi = []
        d_hi_oi = 1
        dL_oi = [0] * m
        for gi, g in enumerate(gamma_list):
            for di in sorted(union_nz_d):
                delta = deltas[di]
                a = tuple(g[i] - delta[i] for i in range(m))
                if min(a) < 0:
                    continue
                if any(a[i] > 0 and not has_L_reg[i] for i in range(m)):
                    continue
                ht_oi.append((gi, di, a))
                if di + 1 > d_hi_oi:
                    d_hi_oi = di + 1
                for i in range(m):
                    if a[i] > dL_oi[i]:
                        dL_oi[i] = a[i]

        # 6. Build S-phase table per active S: merged (w, gi, b) where c + gamma + b == alpha
        st_oi = {}
        dml_oi = [0] * m
        active_ss = []
        for S in ss:
            merged_s = defaultdict(lambda: sp.Integer(0))
            for c, w in s_valid_c[S]:
                for gi, g in enumerate(gamma_list):
                    b = tuple(alpha[i] - c[i] - g[i] for i in range(m))
                    if min(b) < 0:
                        continue
                    if any(b[i] > 0 and not has_ml_reg[i] for i in range(m)):
                        continue
                    merged_s[(gi, b)] += w
            items_s = [(w, gi, b) for (gi, b), w in sorted(merged_s.items()) if w != 0]
            if items_s:
                active_ss.append(S)
                st_oi[S] = items_s
                for _, _, b in items_s:
                    for i in range(m):
                        if b[i] > dml_oi[i]:
                            dml_oi[i] = b[i]
        if not active_ss:
            continue

        # 7. Re-prune rs to masks having an active_ss subset
        rs = [R for R in rs if any((S & R) == S for S in active_ss)]
        if not rs:
            continue

        # Compute exact integration_variables support for this order
        support = set()
        for R in rs:
            active_d_R = set()
            for S in active_ss:
                if (S & R) != S:
                    continue
                removed = {j for b_bit, j in enumerate(simple) if S >> b_bit & 1}
                for _, gi, b in st_oi[S]:
                    g = gamma_list[gi]
                    for j, e in enumerate(exponents):
                        if j not in removed and (e[0] or any(bv * v for bv, v in zip(b, e[1:]))):
                            support.add(j)
                    for gi2, di, a in ht_oi:
                        if gi2 != gi or di not in nz_d_by_R[R]:
                            continue
                        active_d_R.add(di)
                        for terms, e in regular_pow:
                            if e[0] or any(av * v for av, v in zip(a, e[1:])):
                                for ex, _ in terms:
                                    if all(not ex[j] for b_bit, j in enumerate(simple) if R >> b_bit & 1):
                                        support.update(j for j, v in enumerate(ex) if v)
            if active_d_R:
                kidx = keep_rows[R]
                cols = sorted(active_d_R)
                row_nz = (W_re[kidx][:, cols] != 0.0).any(axis=1)
                if is_c:
                    row_nz |= (W_im[kidx][:, cols] != 0.0).any(axis=1)
                if row_nz.any():
                    E_act = E_x[kidx[row_nz]]
                    support.update(j for j in range(n) if E_act[:, j].any())

        orders.append(alpha)
        rlist_by_oi.append(rs)
        slist_by_oi.append(active_ss)
        ht_by_oi.append(ht_oi)
        st_by_oi.append(st_oi)
        nG_by_oi.append(len(gamma_list))
        d_hi_by_oi.append(d_hi_oi)
        ord_degL.append(dL_oi)
        ord_degml.append(dml_oi)
        for i in range(m):
            degL_max[i] = max(degL_max[i], dL_oi[i])
            degml_max[i] = max(degml_max[i], dml_oi[i])
        integration_variables.append(sorted(support))

    if not orders:
        return {'tag': tag, 'dimension': n, 'orders': [], 'integration_variables': [], 'table_terms': 0}

    used_R = set(R for rs in rlist_by_oi for R in rs)
    code = [f'namespace {tag} {{']

    # Emit restricted power-factor polynomials, omitting constant bases (especially 1.0!)
    poly_names = {}
    const_vals = {}
    variants = []
    for terms, _ in regular_pow:
        dispatch = [None] * count
        for R in used_R:
            kept = tuple((e, c) for e, c in terms if all(not e[j] for b, j in enumerate(simple) if R >> b & 1))
            cv = _const_poly_value(kept)
            if cv is not None:
                dispatch[R] = ('C', cv)
            else:
                if kept not in poly_names:
                    name = f'p{len(poly_names)}'
                    poly_names[kept] = name
                    code.append(emit_runtime_polynomial(name, kept, n, vec4=use_vec4))
                dispatch[R] = ('P', poly_names[kept])
        variants.append(dispatch)

    # Compact effective simple-pole bits for numerator buckets
    eff_bits = [b for b in range(s) if E_x[:, simple[b]].any()]
    s_eff = len(eff_bits)
    bkt_count = 1 << s_eff
    bkt_mask_all = bkt_count - 1

    def comp_eff(R):
        cm = 0
        for k, b in enumerate(eff_bits):
            if not ((R >> b) & 1):
                cm |= (1 << k)
        return cm

    eff_R_to_bkt = [comp_eff(R) for R in range(count)]
    if s_eff > 0:
        z_weights = 1 << np.arange(s_eff, dtype=np.int64)
        eff_cols = [simple[b] for b in eff_bits]
        row_zmasks = ((E_x[:, eff_cols] != 0) * z_weights).sum(axis=1)
    else:
        row_zmasks = np.zeros(len(E_x), dtype=np.int64)

    used_comp = {eff_R_to_bkt[R] for R in used_R}
    z_buckets_map = {}
    for t_idx, zm in enumerate(row_zmasks.tolist()):
        if any((zm & cm) == zm for cm in used_comp):
            z_buckets_map.setdefault(zm, []).append(t_idx)
    active_z_list = sorted(z_buckets_map.keys())
    bucket_specs = [(zi, zm, np.array(z_buckets_map[zm], dtype=np.int64))
                    for zi, zm in enumerate(active_z_list)]

    # Decide factored vs direct W using static-bound per-sample work & table footprint
    use_factored = False
    if factored is not None:
        R_float, C_re, C_im = factored
        U = R_float.shape[1]
        T_act = sum(len(idxs) for _, _, idxs in bucket_specs)
        avg_dlim = sum(d_hi_by_oi) / max(1, len(d_hi_by_oi))
        c_mul = 2 if is_c else 1
        cost_direct = T_act * c_mul * D + s_eff * max(1, bkt_count // 2) * c_mul * D
        cost_factored = (
            T_act * U
            + s_eff * max(1, bkt_count // 2) * U
            + len(used_comp) * U * c_mul * avg_dlim
        )
        if cost_factored < 0.90 * cost_direct:
            use_factored = True

    if use_factored:
        code.append(emit_runtime_bucket_evaluator('eval_bkt', E_x, R_float, None, n, bucket_specs, dynamic_dlim=False, vec4=use_vec4))
        cm_re_vals = ','.join(('0.0' if C_re[u, d] == 0.0 else float(C_re[u, d]).hex()) for d in range(D) for u in range(U))
        code.append(f'DATA double cm_re[] = {{{cm_re_vals}}};')
        if is_c:
            cm_im_vals = ','.join(('0.0' if C_im[u, d] == 0.0 else float(C_im[u, d]).hex()) for d in range(D) for u in range(U))
            code.append(f'DATA double cm_im[] = {{{cm_im_vals}}};')
    else:
        code.append(emit_runtime_bucket_evaluator('eval_bkt', E_x, W_re, W_im if is_c else None, n, bucket_specs, dynamic_dlim=False, vec4=use_vec4))

    # Build deduplicated power and log tables (only for non-constant polynomials; precompute constant values!)
    powers, logs = {}, {}
    const_f = [1.0] * count
    const_L = [[0.0] * m for _ in range(count)]
    const_f_complex = False
    for dispatch, (_, e) in zip(variants, regular_pow):
        for R in used_R:
            kind, val = dispatch[R]
            if kind == 'P':
                if e[0] and (val, e[0]) not in powers:
                    powers[val, e[0]] = len(powers)
                if any(e[1:]) and val not in logs:
                    logs[val] = len(logs)
            else:
                # Constant base at mask R: fold directly into compile-time constant!
                if val == 0:
                    const_f[R] = 0.0
                else:
                    fv = float(val)
                    if e[0]:
                        if fv > 0 or e[0].is_Integer:
                            const_f[R] *= fv ** float(e[0])
                        else:
                            # Negative constant to fractional power -> keep in powers table
                            const_f_complex = True
                    if any(e[1:]):
                        if fv > 0:
                            lv = math.log(fv)
                            for i, v in enumerate(e[1:]):
                                if v:
                                    const_L[R][i] += float(v) * lv
                        else:
                            const_f_complex = True

    if const_f_complex:
        # Rare fallback: put negative constants into regular polynomial table
        const_f = [1.0] * count
        const_L = [[0.0] * m for _ in range(count)]
        powers, logs = {}, {}
        for k_idx, (terms, e) in enumerate(regular_pow):
            dispatch = variants[k_idx]
            for R in used_R:
                if dispatch[R][0] == 'C':
                    kept = tuple((ex, c) for ex, c in terms if all(not ex[j] for b, j in enumerate(simple) if R >> b & 1))
                    if kept not in poly_names:
                        name = f'p{len(poly_names)}'
                        poly_names[kept] = name
                        code.append(emit_runtime_polynomial(name, kept, n, vec4=use_vec4))
                    dispatch[R] = ('P', poly_names[kept])
                name = dispatch[R][1]
                if e[0] and (name, e[0]) not in powers:
                    powers[name, e[0]] = len(powers)
                if any(e[1:]) and name not in logs:
                    logs[name] = len(logs)

    for k_idx, (dispatch, (_, e)) in enumerate(zip(variants, regular_pow)):
        if e[0] and any(R in used_R and dispatch[R][0] == 'P' for R in range(count)):
            arr = [str(powers[dispatch[R][1], e[0]]) if (R in used_R and dispatch[R][0] == 'P') else '-1'
                   for R in range(count)]
            code.append(f'DATA int fp{k_idx}[] = {{{",".join(arr)}}};')
        if any(e[1:]) and any(R in used_R and dispatch[R][0] == 'P' for R in range(count)):
            arr = [str(logs[dispatch[R][1]]) if (R in used_R and dispatch[R][0] == 'P') else '-1'
                   for R in range(count)]
            code.append(f'DATA int lp{k_idx}[] = {{{",".join(arr)}}};')

    has_const_f = any(const_f[R] != 1.0 for R in used_R)
    has_const_L = any(const_L[R][i] != 0.0 for R in used_R for i in range(m))
    if has_const_f:
        code.append('DATA double cf[] = {' + ','.join(float(v).hex() for v in const_f) + '};')
    if has_const_L:
        for i in range(m):
            if any(const_L[R][i] != 0.0 for R in used_R):
                code.append(f'DATA double cL{i}[] = {{{",".join(float(const_L[R][i]).hex() for R in range(count))}}};')

    any_degL = any(d > 0 for d in degL_max)
    any_degml = any(d > 0 for d in degml_max)
    # Emit compact INLINE boundary(mask, fp, lp, L, use_L)
    if any_degL:
        code.append(f'INLINE {ptype} boundary(int mask,const {ptype}*fp,const {ptype}*lp,{ptype}*L,bool use_L) {{')
    else:
        code.append(f'INLINE {ptype} boundary(int mask,const {ptype}*fp) {{')
    if has_const_f:
        code.append(f'if(cf[mask]==0.0) return {pzero};')
        code.append(f'{ptype} f=' + ('v4_splat(cf[mask]);' if use_vec4 else 'cf[mask];'))
    else:
        code.append(f'{ptype} f={pone};')
    for k_idx, (dispatch, (_, e)) in enumerate(zip(variants, regular_pow)):
        if e[0] and any(R in used_R and dispatch[R][0] == 'P' for R in range(count)):
            if not use_vec4 and e[0] == 1 and all(v == 0 for v in e[1:]):
                code.append(f'{{ int idx=fp{k_idx}[mask]; if(idx>=0){{ {ptype} v=fp[idx]; if(v=={pzero}) return {pzero}; f*=v; }} }}')
            else:
                code.append(f'{{ int idx=fp{k_idx}[mask]; if(idx>=0) f*=fp[idx]; }}')
    if any_degL:
        code.append('if(use_L){')
        for i in range(m):
            if degL_max[i] > 0:
                if has_const_L and any(const_L[R][i] != 0.0 for R in used_R):
                    code.append(f'  L[{i}]=' + (f'v4_splat(cL{i}[mask]);' if use_vec4 else f'cL{i}[mask];'))
                else:
                    code.append(f'  L[{i}]={pzero};')
        for k_idx, (dispatch, (_, e)) in enumerate(zip(variants, regular_pow)):
            if any(e[1 + i] != 0 and degL_max[i] > 0 for i in range(m)) and any(R in used_R and dispatch[R][0] == 'P' for R in range(count)):
                code.append(f'  {{ int idx=lp{k_idx}[mask]; if(idx>=0){{ {ptype} lv=lp[idx];')
                for i, v in enumerate(e[1:]):
                    if v and degL_max[i] > 0:
                        code.append(f'    L[{i}]+={cnumber(v)}*lv;')
                code.append('  } }')
        code.append('}')
    code.append('return f; }')

    # Flatten per-order tables + exact per-order subcube & gating metadata
    rlist, roff = [], [0]
    slist, soff = [], [0]
    ht_flat, hoff = [], [0]
    st_flat, st_off = [], [0]
    s_and_arr, h_sos_arr, b_or_arr, inv_mask_arr = [], [], [], []
    for oi in range(len(orders)):
        rs = rlist_by_oi[oi]
        ss = slist_by_oi[oi]
        rlist.extend(rs)
        roff.append(len(rlist))
        slist.extend(ss)
        soff.append(len(slist))
        ht_flat.extend(ht_by_oi[oi])
        hoff.append(len(ht_flat))
        for S in ss:
            st_flat.extend(st_by_oi[oi][S])
            st_off.append(len(st_flat))
        r_or = 0
        for R in rs:
            r_or |= R
        s_and = (count - 1) if ss else 0
        for S in ss:
            s_and &= S
        s_and_arr.append(s_and)
        h_sos_arr.append(r_or & ~s_and)
        b_or = 0
        for R in rs:
            b_or |= eff_R_to_bkt[R]
        b_or_arr.append(b_or)
        imask = 0
        for bit in range(s):
            if any(not (S & (1 << bit)) for S in ss):
                imask |= (1 << bit)
        inv_mask_arr.append(imask)

    max_nG = max(nG_by_oi)
    max_deg = max(max(degL_max), max(degml_max))

    code.append(f'struct HTerm {{ unsigned short g, d; unsigned char a[{m}]; }};')
    code.append('DATA HTerm hterms[] = {' + ','.join(f'{{{gi},{di},{{{",".join(map(str, a))}}}}}' for gi, di, a in ht_flat) + '};')
    code.append('DATA int hoff[] = {' + ','.join(map(str, hoff)) + '};')
    code.append(f'struct STerm {{ double w; unsigned short g; unsigned char b[{m}]; }};')
    code.append('DATA STerm sterms[] = {' + ','.join(f'{{{cnumber(w)},{gi},{{{",".join(map(str, b))}}}}}' for w, gi, b in st_flat) + '};')
    code.append('DATA int st_off[] = {' + ','.join(map(str, st_off)) + '};')
    code.append('DATA unsigned int rlist[] = {' + ','.join(map(str, rlist)) + '};')
    code.append('DATA int roff[] = {' + ','.join(map(str, roff)) + '};')
    code.append('DATA unsigned int slist[] = {' + ','.join(map(str, slist)) + '};')
    code.append('DATA int soff[] = {' + ','.join(map(str, soff)) + '};')
    code.append('DATA int nG_arr[] = {' + ','.join(map(str, nG_by_oi)) + '};')
    code.append('DATA int d_hi[] = {' + ','.join(map(str, d_hi_by_oi)) + '};')
    code.append('DATA unsigned char r2bkt[] = {' + ','.join(map(str, eff_R_to_bkt)) + '};')
    code.append('DATA unsigned int s_and_arr[] = {' + ','.join(map(str, s_and_arr)) + '};')
    code.append('DATA unsigned int h_sos_arr[] = {' + ','.join(map(str, h_sos_arr)) + '};')
    code.append('DATA unsigned int b_or_arr[] = {' + ','.join(map(str, b_or_arr)) + '};')
    code.append('DATA unsigned int inv_mask[] = {' + ','.join(map(str, inv_mask_arr)) + '};')

    # Per-order polynomial, log, and bucket usage masks + needs_L / needs_ml flags
    n_pnames = len(poly_names)
    n_z = len(active_z_list)
    n_logs = len(logs)
    pused, lused, zused = [], [], []
    needs_L = [1 if any(d > 0 for d in ord_degL[oi]) else 0 for oi in range(len(orders))]
    needs_ml = [1 if any(d > 0 for d in ord_degml[oi]) else 0 for oi in range(len(orders))]
    for oi in range(len(orders)):
        rs = rlist_by_oi[oi]
        dL_oi = ord_degL[oi]
        p_act = set()
        l_act = set()
        for dispatch, (_, e) in zip(variants, regular_pow):
            need_f = bool(e[0])
            need_l = any(e[1 + i] != 0 and dL_oi[i] > 0 for i in range(m))
            if not (need_f or need_l):
                continue
            for R in rs:
                if dispatch[R][0] == 'P':
                    nm = dispatch[R][1]
                    p_act.add(nm)
                    if need_l:
                        l_act.add(nm)
        pused.extend(int(name in p_act) for name in poly_names.values())
        lused.extend(int(name in l_act) for name in logs.keys())
        ord_comps = {eff_R_to_bkt[R] for R in rs}
        zused.extend(int(any((zm & cm) == zm for cm in ord_comps)) for zm in active_z_list)
    code.append('DATA unsigned char pused[] = {' + (','.join(map(str, pused)) or '0') + '};')
    if any_degL and n_logs > 0:
        code.append('DATA unsigned char lused[] = {' + (','.join(map(str, lused)) or '0') + '};')
    code.append('DATA unsigned char zused[] = {' + (','.join(map(str, zused)) or '0') + '};')
    if any_degL:
        code.append('DATA unsigned char needs_L[] = {' + ','.join(map(str, needs_L)) + '};')
    if any_degml:
        code.append('DATA unsigned char needs_ml[] = {' + ','.join(map(str, needs_ml)) + '};')
    if max_deg > 0:
        inv_k = ['1.0'] + [float(1.0 / k).hex() for k in range(1, max_deg + 1)]
        code.append('DATA double inv_k[] = {' + ','.join(inv_k) + '};')

    log_vars = [j for j, e in enumerate(exponents) if any(v != 0 for v in e[1:])]
    if use_vec4:
        code.append('FN void evaluate4(int order,const v4d*x,v4d&out_r,v4d&out_i) {')
        code.append('const int r_beg=roff[order], r_end=roff[order+1];')
        code.append('if(r_beg==r_end){ out_r=v4_splat(0.0); out_i=v4_splat(0.0); return; }')
    else:
        code.append('FN complex_t evaluate(int order,const double*x) {')
        code.append('const int r_beg=roff[order], r_end=roff[order+1];')
        code.append('if(r_beg==r_end) return complex_t(0.0,0.0);')
    code.append('const int nG=nG_arr[order];')
    if use_factored:
        code.append('const int dlim=d_hi[order];')
    if any_degL:
        code.append('const bool use_L = needs_L[order] != 0;')
    if n_pnames > 0:
        code.append(f'{vt} pv[{n_pnames}];')
        code.extend(f'pv[{i}]=pused[order*{n_pnames}+{i}]?{name}(x):{vone};' for i, name in enumerate(poly_names.values()))
    code.append(f'{ptype} fp[{max(1, len(powers))}];')
    for (name, e), i in powers.items():
        pid = int(name[1:])
        expression = _power_expr(f'pv[{pid}]', e, real_only=pow_is_real, use_ipow=True, vec4=use_vec4)
        code.append(f'fp[{i}]=pused[order*{n_pnames}+{pid}]?{expression}:{pone};')
    if any_degL:
        code.append(f'{ptype} lp[{max(1, n_logs)}];')
        if n_logs > 0:
            code.append('if(use_L){')
            for name, i in logs.items():
                pid = int(name[1:])
                lexpr = (f'v4_log(pv[{pid}])' if use_vec4 else f'log(pv[{pid}])') if pow_is_real else f'branchlog(pv[{pid}])'
                code.append(f'  lp[{i}]=lused[order*{n_logs}+{i}]?{lexpr}:{pzero};')
            code.append('}')

    # Single-pass bucket evaluation + subcube-pruned SOS-DP over eff_bits (static inner bounds!)
    code.append('const int b_or = int(b_or_arr[order]);')
    if use_factored:
        code.append(f'{vt} bkt_r[{bkt_count}][{U}];')
        if s_eff > 0:
            code.append(f'for(int m=b_or;;m=(m-1)&b_or){{ for(int u=0;u<{U};++u) bkt_r[m][u]={vzero}; if(m==0) break; }}')
        else:
            code.append(f'for(int u=0;u<{U};++u) bkt_r[0][u]={vzero};')
        code.append(f'eval_bkt(x, zused + order * {n_z}, bkt_r);')
        if s_eff > 0:
            code.append(f'if(b_or) for(int b=0;b<{s_eff};++b){{ const int st=1<<b; if(b_or&st){{ const int rem=b_or^st; for(int sub=rem;;sub=(sub-1)&rem){{ const int dst=sub|st; for(int u=0;u<{U};++u) bkt_r[dst][u]+=bkt_r[sub][u]; if(sub==0) break; }} }} }}')
        # Apply C_mat ONCE per distinct bkt index (<= bkt_count) with static inner loop 0..U
        code.append(f'{vt} nb_r[{bkt_count}][{D}];' + (f' {vt} nb_i[{bkt_count}][{D}];' if is_c else ''))
        code.append(f'unsigned char nb_done[{bkt_count}];')
        if s_eff > 0:
            code.append('for(int m=b_or;;m=(m-1)&b_or){ nb_done[m]=0; if(m==0) break; }')
        else:
            code.append('nb_done[0]=0;')
    else:
        code.append(f'{vt} bkt_r[{bkt_count}][{D}];')
        if is_c:
            code.append(f'{vt} bkt_i[{bkt_count}][{D}];')
        if s_eff > 0:
            if is_c:
                code.append(f'for(int m=b_or;;m=(m-1)&b_or){{ for(int d=0;d<{D};++d){{ bkt_r[m][d]={vzero}; bkt_i[m][d]={vzero}; }} if(m==0) break; }}')
            else:
                code.append(f'for(int m=b_or;;m=(m-1)&b_or){{ for(int d=0;d<{D};++d) bkt_r[m][d]={vzero}; if(m==0) break; }}')
        else:
            if is_c:
                code.append(f'for(int d=0;d<{D};++d){{ bkt_r[0][d]={vzero}; bkt_i[0][d]={vzero}; }}')
            else:
                code.append(f'for(int d=0;d<{D};++d) bkt_r[0][d]={vzero};')
        if is_c:
            code.append(f'eval_bkt(x, zused + order * {n_z}, bkt_r, bkt_i);')
        else:
            code.append(f'eval_bkt(x, zused + order * {n_z}, bkt_r);')
        if s_eff > 0:
            if is_c:
                code.append(f'if(b_or) for(int b=0;b<{s_eff};++b){{ const int st=1<<b; if(b_or&st){{ const int rem=b_or^st; for(int sub=rem;;sub=(sub-1)&rem){{ const int dst=sub|st; for(int d=0;d<{D};++d){{ bkt_r[dst][d]+=bkt_r[sub][d]; bkt_i[dst][d]+=bkt_i[sub][d]; }} if(sub==0) break; }} }} }}')
            else:
                code.append(f'if(b_or) for(int b=0;b<{s_eff};++b){{ const int st=1<<b; if(b_or&st){{ const int rem=b_or^st; for(int sub=rem;;sub=(sub-1)&rem){{ const int dst=sub|st; for(int d=0;d<{D};++d) bkt_r[dst][d]+=bkt_r[sub][d]; if(sub==0) break; }} }} }}')

    # Phase 1: Initialize active subcube [S_and, R_or] and fill H[R][g] for each active R
    code.append('const int sand=int(s_and_arr[order]), hsos=int(h_sos_arr[order]);')
    if use_vec4:
        code.append(f'v4d Hr[{count}][{max_nG}];')
        if is_c:
            code.append(f'v4d Hi[{count}][{max_nG}];')
            code.append('for(int sub=hsos;;sub=(sub-1)&hsos){ const int m=sand|sub; for(int g=0;g<nG;++g){ Hr[m][g]=v4_splat(0.0); Hi[m][g]=v4_splat(0.0); } if(sub==0) break; }')
        else:
            code.append('for(int sub=hsos;;sub=(sub-1)&hsos){ const int m=sand|sub; for(int g=0;g<nG;++g) Hr[m][g]=v4_splat(0.0); if(sub==0) break; }')
    else:
        code.append(f'complex_t H[{count}][{max_nG}];')
        code.append('for(int sub=hsos;;sub=(sub-1)&hsos){ const int m=sand|sub; for(int g=0;g<nG;++g) H[m][g]=complex_t(0.0,0.0); if(sub==0) break; }')

    code.append('const int h_beg=hoff[order], h_end=hoff[order+1];')
    code.append('for(int ri=r_beg;ri<r_end;++ri){ const int R=rlist[ri];')
    if has_const_f and use_vec4:
        code.append('  if(cf[R]==0.0) continue;')
    if any_degL:
        code.append(f'  {ptype} L[{m}]; const {ptype} f=boundary(R,fp,lp,L,use_L);')
    else:
        code.append(f'  const {ptype} f=boundary(R,fp);')
    if not use_vec4:
        code.append(f'  if(f=={pzero}) continue;')
    code.append('  const int bm=r2bkt[R];')
    if use_factored:
        code.append(f'  if(!nb_done[bm]){{ nb_done[bm]=1; const {vt}*rv=bkt_r[bm];')
        code.append(f'    for(int d=0;d<dlim;++d){{ {vt} vr={vzero};' + (f' {vt} vi={vzero};' if is_c else ''))
        code.append(f'      const double*cr=cm_re+d*{U};' + (f' const double*ci=cm_im+d*{U};' if is_c else ''))
        if use_vec4:
            if is_c:
                code.append(f'      for(int u=0;u<{U};++u){{ vr+=cr[u]*rv[u]; vi+=ci[u]*rv[u]; }} nb_r[bm][d]=vr; nb_i[bm][d]=vi; }} }}')
                code.append('  const v4d*cnv_r=nb_r[bm]; const v4d*cnv_i=nb_i[bm];')
            else:
                code.append(f'      for(int u=0;u<{U};++u) vr+=cr[u]*rv[u]; nb_r[bm][d]=vr; }} }}')
                code.append('  const v4d*cnv_r=nb_r[bm];')
        elif is_c:
            code.append(f'      for(int u=0;u<{U};++u){{ vr=fma(cr[u],rv[u],vr); vi=fma(ci[u],rv[u],vi); }} nb_r[bm][d]=vr; nb_i[bm][d]=vi; }} }}')
            code.append('  const double*cnv_r=nb_r[bm]; const double*cnv_i=nb_i[bm];')
        else:
            code.append(f'      for(int u=0;u<{U};++u) vr=fma(cr[u],rv[u],vr); nb_r[bm][d]=vr; }} }}')
            code.append('  const double*cnv_r=nb_r[bm];')
    else:
        code.append(f'  const {vt}*cnv_r=bkt_r[bm];' + (f' const {vt}*cnv_i=bkt_i[bm];' if is_c else ''))

    if any_degL:
        code.append('  if(use_L){')
        code.append(f'    {ptype} Lpow[{m}][{max(1, max(degL_max) + 1)}];')
        for i, d_deg in enumerate(degL_max):
            if d_deg > 0:
                code.append(f'    Lpow[{i}][0]={pone};')
                code.append(f'    for(int k=1;k<={d_deg};++k) Lpow[{i}][k]=Lpow[{i}][k-1]*L[{i}]*inv_k[k];')
        lp_factors = [f'Lpow[{i}][hterms[k].a[{i}]]' for i in range(m) if degL_max[i] > 0]
        lp_mul = ''.join(f'*{fac}' for fac in lp_factors)
        if use_vec4:
            code.append('    for(int k=h_beg;k<h_end;++k){')
            code.append(f'      const v4d lp_w = f{lp_mul}; const int gg=hterms[k].g, dd=hterms[k].d;')
            code.append('      Hr[R][gg] += lp_w * cnv_r[dd];')
            if is_c:
                code.append('      Hi[R][gg] += lp_w * cnv_i[dd];')
            code.append('    }')
        else:
            code.append('    for(int k=h_beg;k<h_end;++k){')
            code.append(f'      const complex_t lp_w = f{lp_mul}; const int gg=hterms[k].g, dd=hterms[k].d;')
            if is_c:
                code.append('      H[R][gg] += lp_w * complex_t(cnv_r[dd], cnv_i[dd]);')
            else:
                code.append('      H[R][gg] += lp_w * cnv_r[dd];')
            code.append('    }')
        code.append('  } else {')
        if use_vec4:
            code.append('    for(int k=h_beg;k<h_end;++k){ const int gg=hterms[k].g, dd=hterms[k].d; Hr[R][gg]+=f*cnv_r[dd];' + (' Hi[R][gg]+=f*cnv_i[dd];' if is_c else '') + ' }')
        else:
            if is_c:
                code.append('    for(int k=h_beg;k<h_end;++k){ H[R][hterms[k].g] += f * complex_t(cnv_r[hterms[k].d], cnv_i[hterms[k].d]); }')
            else:
                code.append('    for(int k=h_beg;k<h_end;++k){ H[R][hterms[k].g] += f * cnv_r[hterms[k].d]; }')
        code.append('  }')
    else:
        if use_vec4:
            code.append('  for(int k=h_beg;k<h_end;++k){ const int gg=hterms[k].g, dd=hterms[k].d; Hr[R][gg]+=f*cnv_r[dd];' + (' Hi[R][gg]+=f*cnv_i[dd];' if is_c else '') + ' }')
        else:
            if is_c:
                code.append('  for(int k=h_beg;k<h_end;++k){ H[R][hterms[k].g] += f * complex_t(cnv_r[hterms[k].d], cnv_i[hterms[k].d]); }')
            else:
                code.append('  for(int k=h_beg;k<h_end;++k){ H[R][hterms[k].g] += f * cnv_r[hterms[k].d]; }')
    code.append('}')

    # Phase 2: Subcube-pruned Alternating Superset SOS-DP over [S_and, R_or]
    if s > 0:
        if use_vec4:
            if is_c:
                code.append(f'if(hsos) for(int bit=0;bit<{s};++bit){{ const int st=1<<bit; if(hsos&st){{ const int rem=hsos^st; for(int sub=rem;;sub=(sub-1)&rem){{ const int m=sand|sub; for(int g=0;g<nG;++g){{ Hr[m][g]-=Hr[m|st][g]; Hi[m][g]-=Hi[m|st][g]; }} if(sub==0) break; }} }} }}')
            else:
                code.append(f'if(hsos) for(int bit=0;bit<{s};++bit){{ const int st=1<<bit; if(hsos&st){{ const int rem=hsos^st; for(int sub=rem;;sub=(sub-1)&rem){{ const int m=sand|sub; for(int g=0;g<nG;++g) Hr[m][g]-=Hr[m|st][g]; if(sub==0) break; }} }} }}')
        else:
            code.append(f'if(hsos) for(int bit=0;bit<{s};++bit){{ const int st=1<<bit; if(hsos&st){{ const int rem=hsos^st; for(int sub=rem;;sub=(sub-1)&rem){{ const int m=sand|sub; for(int g=0;g<nG;++g) H[m][g]-=H[m|st][g]; if(sub==0) break; }} }} }}')

    # Phase 3: Evaluate mono(S) and ml(S) ONCE per active S (gating divisions & logs!)
    code.append(f'{vt} mono_base={vone};')
    if s > 0:
        code.append('const unsigned int imask=inv_mask[order];')
    simple_bit = {j: bit for bit, j in enumerate(simple)}
    for j, e in enumerate(exponents):
        if j in simple_bit:
            code.append(f'const {vt} inv{j}=(imask&{1 << simple_bit[j]}u)?({vone}/x[{j}]):{vone};')
        elif e[0]:
            code.append(_real_mono_mul(j, e[0], vec4=use_vec4))

    if any_degml:
        code.append('const bool use_ml = needs_ml[order] != 0;')
        if log_vars:
            logfn = 'v4_log' if use_vec4 else 'log'
            for j in log_vars:
                if j in simple_bit:
                    code.append(f'const {vt} logx{j} = (use_ml && (imask&{1 << simple_bit[j]}u)) ? {logfn}(x[{j}]) : {vzero};')
                else:
                    code.append(f'const {vt} logx{j} = use_ml ? {logfn}(x[{j}]) : {vzero};')
            code.append(f'{vt} ml_base[{m}]; for(int i=0;i<{m};++i) ml_base[i]={vzero};')
            code.append('if(use_ml){')
            for j, e in enumerate(exponents):
                if j not in simple_bit:
                    for i, v in enumerate(e[1:]):
                        if v and degml_max[i] > 0:
                            code.append(f'  ml_base[{i}] += {cnumber(v)} * logx{j};')
            code.append('}')

    if use_vec4:
        code.append(f'v4d tot_r={vzero};' + (f' v4d tot_i={vzero};' if is_c else ''))
    else:
        code.append('complex_t total(0.0,0.0);')

    code.append('for(int si=soff[order];si<soff[order+1];++si){ const int S=slist[si];')
    code.append('  const int beg=st_off[si], end=st_off[si+1];')
    code.append(f'  {vt} mono=mono_base;')
    if any_degml:
        code.append(f'  {vt} ml[{m}];')
        if log_vars:
            code.append(f'  if(use_ml) for(int i=0;i<{m};++i) ml[i]=ml_base[i];')
        else:
            code.append(f'  if(use_ml) for(int i=0;i<{m};++i) ml[i]={vzero};')
    for bit, j in enumerate(simple):
        has_j_log = any_degml and any(v != 0 and degml_max[i] > 0 for i, v in enumerate(exponents[j][1:]))
        if has_j_log:
            code.append(f'  if(!(S & {1 << bit})){{ mono*=inv{j}; if(use_ml){{')
            for i, v in enumerate(exponents[j][1:]):
                if v and degml_max[i] > 0:
                    code.append(f'    ml[{i}]+={cnumber(v)}*logx{j};')
            code.append('  } }')
        else:
            code.append(f'  if(!(S & {1 << bit})) mono*=inv{j};')
    if any_degml:
        code.append('  if(use_ml){')
        code.append(f'    {vt} mpow[{m}][{max(degml_max) + 1}];')
        for i, d_deg in enumerate(degml_max):
            if d_deg > 0:
                code.append(f'    mpow[{i}][0]={vone};')
                code.append(f'    for(int k=1;k<={d_deg};++k) mpow[{i}][k]=mpow[{i}][k-1]*ml[{i}]*inv_k[k];')
        mp_mul = ''.join(f'*mpow[{i}][sterms[k].b[{i}]]' for i in range(m) if degml_max[i] > 0)
        if use_vec4:
            code.append(f'    v4d sr={vzero};' + (f' v4d si_v={vzero};' if is_c else ''))
            code.append('    for(int k=beg;k<end;++k){')
            code.append(f'      const v4d w = sterms[k].w{mp_mul}; const int gg=sterms[k].g;')
            code.append('      sr += w * Hr[S][gg];')
            if is_c:
                code.append('      si_v += w * Hi[S][gg];')
            code.append('    }')
            code.append('    tot_r += mono * sr;' + (' tot_i += mono * si_v;' if is_c else ''))
        else:
            code.append('    complex_t sc(0.0,0.0);')
            code.append('    for(int k=beg;k<end;++k){')
            code.append(f'      const double w = sterms[k].w{mp_mul};')
            code.append('      sc += w * H[S][sterms[k].g];')
            code.append('    }')
            code.append('    total += mono * sc;')
        code.append('  } else {')
        if use_vec4:
            code.append(f'    v4d sr={vzero};' + (f' v4d si_v={vzero};' if is_c else ''))
            code.append('    for(int k=beg;k<end;++k){ const double w=sterms[k].w; const int gg=sterms[k].g; sr+=w*Hr[S][gg];' + (' si_v+=w*Hi[S][gg];' if is_c else '') + ' }')
            code.append('    tot_r += mono * sr;' + (' tot_i += mono * si_v;' if is_c else ''))
        else:
            code.append('    complex_t sc(0.0,0.0);')
            code.append('    for(int k=beg;k<end;++k) sc += sterms[k].w * H[S][sterms[k].g];')
            code.append('    total += mono * sc;')
        code.append('  }')
    else:
        if use_vec4:
            code.append(f'  v4d sr={vzero};' + (f' v4d si_v={vzero};' if is_c else ''))
            code.append('  for(int k=beg;k<end;++k){ const double w=sterms[k].w; const int gg=sterms[k].g; sr+=w*Hr[S][gg];' + (' si_v+=w*Hi[S][gg];' if is_c else '') + ' }')
            code.append('  tot_r += mono * sr;' + (' tot_i += mono * si_v;' if is_c else ''))
        else:
            code.append('  complex_t sc(0.0,0.0);')
            code.append('  for(int k=beg;k<end;++k) sc += sterms[k].w * H[S][sterms[k].g];')
            code.append('  total += mono * sc;')
    code.append('}')

    if use_vec4:
        code.append('out_r=tot_r; out_i=' + ('tot_i' if is_c else 'v4_splat(0.0)') + '; }\n}')
    else:
        code.append('return total; }\n}')

    Path(hpp_path).write_text('\n'.join(code) + '\n')
    return {
        'tag': tag,
        'dimension': n,
        'orders': [list(map(int, a)) for a in orders],
        'integration_variables': integration_variables,
        'table_terms': len(ht_flat) + len(st_flat),
        'vec4': use_vec4,
    }


def _emit_direct_ibp(tag, n, m, exponents, regular_pow, deltas, E_x, W_re, W_im,
                     pole_data, required, hpp_path, *, factored=None, pow_is_real=None):
    higher = tuple(pole_data['higher'])
    Ks = tuple(pole_data['Ks'])
    d = len(higher)
    p_list = list(itertools.product(*(range(k + 1) for k in Ks)))
    J = len(p_list)
    p_to_id = {p: i for i, p in enumerate(p_list)}
    simple = pole_data['simple']
    s0 = len(simple)
    count0 = 1 << s0
    branch_ps = pole_data['branch_ps']
    coeffs_multi = pole_data['coeffs_multi']
    n_branches = 1 << d
    D = len(deltas)
    is_c = W_im is not None
    ctype = 'complex_t' if is_c else 'double'
    zero_val = 'complex_t(0.0,0.0)' if is_c else '0.0'
    if pow_is_real is None:
        pow_is_real = all(
            (e[0].is_Integer and all(v == 0 for v in e[1:])) or _poly_terms_nonneg(terms)
            for terms, e in regular_pow
        )
    use_vec4 = pow_is_real
    vt = 'v4d' if use_vec4 else 'double'
    vone = 'v4_splat(1.0)' if use_vec4 else '1.0'
    vzero = 'v4_splat(0.0)' if use_vec4 else '0.0'
    ptype = 'v4d' if use_vec4 else 'complex_t'
    pone = 'v4_splat(1.0)' if use_vec4 else 'complex_t(1.0,0.0)'
    pzero = 'v4_splat(0.0)' if use_vec4 else 'complex_t(0.0,0.0)'

    pow_indices = [idx for idx, (_, e) in enumerate(regular_pow) if not (e[0] == 0 and all(v == 0 for v in e[1:]))]
    gammas_all = _gamma_list(m, sum(Ks))
    gamma_to_id = {g: i for i, g in enumerate(gammas_all)}

    lo_pairs = []
    for cs_B in coeffs_multi:
        for cs_p in cs_B:
            for cs in cs_p:
                for c, _ in cs:
                    for delta in deltas:
                        pair = tuple(c[i] + delta[i] for i in range(m))
                        if all(pair[i] <= required[i] for i in range(m)):
                            lo_pairs.append(pair)
    if not lo_pairs:
        return {'tag': tag, 'dimension': n, 'orders': [], 'integration_variables': [], 'table_terms': 0}

    lowest_final = np.min(lo_pairs, axis=0)
    all_orders = list(itertools.product(*(range(int(lo), int(hi) + 1)
                                          for lo, hi in zip(lowest_final, required))))

    raw_branches = []
    for B in range(n_branches):
        bulk_axes = [t for t in range(d) if (B >> t) & 1]
        bulk_vars = [higher[t] for t in bulk_axes]
        active_s = simple + bulk_vars
        s_B = len(active_s)
        count_B = 1 << s_B
        ps_B = branch_ps[B]

        def mode_tuple_for(R_B):
            mt = []
            for t in range(d):
                if not ((B >> t) & 1):
                    mt.append(0)
                else:
                    pos = bulk_axes.index(t)
                    mt.append(1 if ((R_B >> (s0 + pos)) & 1) else 2)
            return tuple(mt)

        mode_tuples = [mode_tuple_for(R_B) for R_B in range(count_B)]

        keep_rows_B, nz_d_B = [], []
        for R_B in range(count_B):
            R0 = R_B & (count0 - 1)
            mt = mode_tuples[R_B]
            km = np.ones(len(E_x), dtype=bool)
            for b, j in enumerate(simple):
                if R0 >> b & 1:
                    km &= (E_x[:, j] == 0)
            for t in range(d):
                if mt[t] == 1:
                    km &= (E_x[:, higher[t]] <= Ks[t])
            kidx = np.flatnonzero(km)
            keep_rows_B.append(kidx)
            if len(kidx) == 0:
                nz_d_B.append(set())
            else:
                nm = (W_re[kidx] != 0.0).any(axis=0)
                if is_c:
                    nm |= (W_im[kidx] != 0.0).any(axis=0)
                nz_d_B.append({di for di in range(D) if nm[di]})

        per_oi_S = []
        rlist_per_oi = []
        for oi, alpha in enumerate(all_orders):
            entries_oi = []
            s_active_d = []
            for S_B in range(count_B):
                merged_t = defaultdict(lambda: sp.Integer(0))
                for pi, p in enumerate(ps_B):
                    gams_p = _gamma_list(m, sum(p))
                    for c, w in coeffs_multi[B][pi][S_B]:
                        for di, delta in enumerate(deltas):
                            for g in gams_p:
                                beta = tuple(alpha[i] - c[i] - delta[i] - g[i] for i in range(m))
                                if min(beta) >= 0:
                                    merged_t[((di, p, g), beta)] += w
                items_S = [(w, trip, beta) for (trip, beta), w in sorted(merged_t.items()) if w != 0]
                entries_oi.append(items_S)
                s_active_d.append({trip[0] for _, trip, _ in items_S})
            per_oi_S.append(entries_oi)
            rs = []
            for R_B in range(count_B):
                nz_r = nz_d_B[R_B]
                if not nz_r:
                    continue
                if any((S_B & R_B) == S_B and (s_active_d[S_B] & nz_r) for S_B in range(count_B)):
                    rs.append(R_B)
            rlist_per_oi.append(rs)

        raw_branches.append(dict(
            B=B, bulk_axes=bulk_axes, bulk_vars=bulk_vars, active_s=active_s,
            s_B=s_B, count_B=count_B, ps_B=ps_B, mode_tuples=mode_tuples,
            keep_rows_B=keep_rows_B, nz_d_B=nz_d_B,
            per_oi_S=per_oi_S, rlist_per_oi=rlist_per_oi,
        ))

    kept_oi = [oi for oi in range(len(all_orders)) if any(rb['rlist_per_oi'][oi] for rb in raw_branches)]
    if not kept_oi:
        return {'tag': tag, 'dimension': n, 'orders': [], 'integration_variables': [], 'table_terms': 0}

    orders = [all_orders[oi] for oi in kept_oi]

    active_branches = []
    degrees = [0] * m
    total_table_terms = 0
    for rb in raw_branches:
        rlist_B, roff_B = [], [0]
        for oi in kept_oi:
            rlist_B.extend(rb['rlist_per_oi'][oi])
            roff_B.append(len(rlist_B))
        if not rlist_B:
            continue
        used_triples = set()
        raw_table_S = []
        for oi in kept_oi:
            rs = rb['rlist_per_oi'][oi]
            union_nz = set()
            for R_B in rs:
                union_nz |= rb['nz_d_B'][R_B]
            for S_B in range(rb['count_B']):
                filtered = [item for item in rb['per_oi_S'][oi][S_B] if item[1][0] in union_nz]
                for _, trip, _ in filtered:
                    used_triples.add(trip)
                raw_table_S.append(filtered)
        active_triples = sorted(used_triples)
        trip_to_id = {trip: i for i, trip in enumerate(active_triples)}
        table_B, offsets_B = [], [0]
        for filtered in raw_table_S:
            for w, trip, beta in filtered:
                table_B.append((w, trip_to_id[trip], beta))
                degrees = [max(a, b) for a, b in zip(degrees, beta)]
            offsets_B.append(len(table_B))
        total_table_terms += len(table_B)
        rb['rlist_B'] = rlist_B
        rb['roff_B'] = roff_B
        rb['table_B'] = table_B
        rb['offsets_B'] = offsets_B
        rb['active_triples'] = active_triples
        active_branches.append(rb)

    code = [f'namespace {tag} {{']
    use_factored = factored is not None
    if use_factored:
        R_float, C_re, C_im = factored
        U = R_float.shape[1]
        num_eval_type = 'double'
        num_eval_zero = '0.0'
        num_eval_cols = U
        cm_re_vals = ','.join(('0.0' if C_re[u, dd] == 0.0 else float(C_re[u, dd]).hex()) for dd in range(D) for u in range(U))
        code.append(f'DATA double cm_re[] = {{{cm_re_vals}}};')
        if is_c:
            cm_im_vals = ','.join(('0.0' if C_im[u, dd] == 0.0 else float(C_im[u, dd]).hex()) for dd in range(D) for u in range(U))
            code.append(f'DATA double cm_im[] = {{{cm_im_vals}}};')
    else:
        num_eval_type = ctype
        num_eval_zero = zero_val
        num_eval_cols = D

    s_poly_map, j_poly_map, slot_map, slot_info = {}, {}, {}, []

    def get_pow_slot(kept, mt):
        eff_mt = tuple(mt[t] if any(ex[higher[t]] > 0 for ex, _ in kept) else -1 for t in range(d))
        if all(v == -1 for v in eff_mt):
            if kept not in s_poly_map:
                sid = len(s_poly_map)
                s_poly_map[kept] = sid
                code.append(emit_runtime_polynomial(f'sp{sid}', kept, n, vec4=use_vec4))
            key = ('S', s_poly_map[kept])
        else:
            if kept not in j_poly_map:
                jid = len(j_poly_map)
                j_poly_map[kept] = jid
                if d == 1:
                    code.append(emit_runtime_polynomial_jet(f'jp{jid}', kept, n, higher[0], Ks[0], vec4=use_vec4))
                else:
                    code.append(emit_runtime_polynomial_multijet(f'jp{jid}', kept, n, higher, Ks, vec4=use_vec4))
            pt_key = tuple(2 if v == -1 else v for v in eff_mt)
            key = ('J', j_poly_map[kept], pt_key)
        if key not in slot_map:
            slot_map[key] = len(slot_info)
            slot_info.append(key)
        return slot_map[key]

    ns_poly_map, nj_poly_map, nslot_map, nslot_info = {}, {}, {}, []

    def get_num_slot(kidx, mt):
        Ek = E_x[kidx]
        if use_factored:
            Ar = R_float[kidx]
            Ai = None
        else:
            Ar = W_re[kidx]
            Ai = W_im[kidx] if is_c else None
        bkey = (Ek.shape, Ek.tobytes(), Ar.tobytes(), Ai.tobytes() if Ai is not None else b'')
        eff_mt = tuple(mt[t] if (len(Ek) > 0 and Ek[:, higher[t]].any()) else -1 for t in range(d))
        if all(v == -1 for v in eff_mt):
            if bkey not in ns_poly_map:
                nsid = len(ns_poly_map)
                ns_poly_map[bkey] = nsid
                code.append(emit_runtime_vector_polynomial(f'nsp{nsid}', Ek, Ar, Ai, n, vec4=use_vec4))
            key = ('S', ns_poly_map[bkey])
        else:
            if bkey not in nj_poly_map:
                njid = len(nj_poly_map)
                nj_poly_map[bkey] = njid
                code.append(emit_runtime_vector_polynomial_multijet(f'njp{njid}', Ek, Ar, Ai, n, higher, Ks, vec4=use_vec4))
            pt_key = tuple(2 if v == -1 else v for v in eff_mt)
            key = ('J', nj_poly_map[bkey], pt_key)
        if key not in nslot_map:
            nslot_map[key] = len(nslot_info)
            nslot_info.append(key)
        return nslot_map[key]

    factor_slots = {}
    num_slots_B = {}
    for bi in active_branches:
        B = bi['B']
        used_R = set(bi['rlist_B'])
        f_B = {}
        for idx in pow_indices:
            terms, _ = regular_pow[idx]
            arr = [0] * bi['count_B']
            for R_B in used_R:
                R0 = R_B & (count0 - 1)
                mt = bi['mode_tuples'][R_B]
                kept = tuple(
                    (ex, c) for ex, c in terms
                    if all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1)
                    and all(ex[higher[t]] <= Ks[t] for t in range(d) if mt[t] == 1)
                )
                arr[R_B] = get_pow_slot(kept, mt)
            f_B[idx] = arr
        factor_slots[B] = f_B
        narr = [0] * bi['count_B']
        for R_B in used_R:
            narr[R_B] = get_num_slot(bi['keep_rows_B'][R_B], bi['mode_tuples'][R_B])
        num_slots_B[B] = narr

    nslots = len(slot_info)
    nnslots = len(nslot_info)
    powers, logs, logjets = {}, {}, {}
    for bi in active_branches:
        B = bi['B']
        used_R = set(bi['rlist_B'])
        for idx in pow_indices:
            _, e = regular_pow[idx]
            for R_B in used_R:
                sl = factor_slots[B][idx][R_B]
                if e[0] and (sl, e[0]) not in powers:
                    powers[(sl, e[0])] = len(powers)
                if any(v != 0 for v in e[1:]) and sl not in logs:
                    logs[sl] = len(logs)
                if slot_info[sl][0] == 'J' and sl not in logjets:
                    logjets[sl] = len(logjets)

    for bi in active_branches:
        B = bi['B']
        used_R = set(bi['rlist_B'])
        code.append(f'DATA unsigned int nidx_b{B}[] = {{{",".join(map(str, num_slots_B[B]))}}};')
        for idx in pow_indices:
            _, e = regular_pow[idx]
            sls = factor_slots[B][idx]
            if e[0]:
                fp_arr = [str(powers[(sl, e[0])]) if R_B in used_R else '0' for R_B, sl in enumerate(sls)]
                code.append(f'DATA unsigned int fp{idx}_b{B}[] = {{{",".join(fp_arr)}}};')
            if any(v != 0 for v in e[1:]):
                lp_arr = [str(logs[sl]) if R_B in used_R else '0' for R_B, sl in enumerate(sls)]
                code.append(f'DATA unsigned int lp{idx}_b{B}[] = {{{",".join(lp_arr)}}};')
            if any(slot_info[sls[R_B]][0] == 'J' for R_B in used_R):
                lv_arr = [str(logjets[sls[R_B]]) if (R_B in used_R and slot_info[sls[R_B]][0] == 'J') else '-1'
                          for R_B in range(bi['count_B'])]
                code.append(f'DATA int lv{idx}_b{B}[] = {{{",".join(lv_arr)}}};')

    degree = max(degrees)
    code.append(f'struct Term {{ double w; unsigned int g; unsigned int b[{m}]; }};')
    for bi in active_branches:
        B = bi['B']
        code.append(
            f'DATA Term terms_b{B}[] = {{' +
            (','.join(f'{{{cnumber(w)},{g},{{{",".join(map(str, b))}}}}}' for w, g, b in bi['table_B']) or '{0.0,0,{0}}') +
            '};'
        )
        code.append(f'DATA int offsets_b{B}[] = {{{",".join(map(str, bi["offsets_B"]))}}};')
        code.append(f'DATA unsigned int rlist_b{B}[] = {{{",".join(map(str, bi["rlist_B"]))}}};')
        code.append(f'DATA int roff_b{B}[] = {{{",".join(map(str, bi["roff_B"]))}}};')

    sused, nused, integration_variables = [], [], []
    for oi, alpha in enumerate(orders):
        active_slots, active_nslots, support = set(), set(), set()
        for bi in active_branches:
            B = bi['B']
            rs = bi['rlist_B'][bi['roff_B'][oi]:bi['roff_B'][oi + 1]]
            if not rs:
                continue
            fixed_one = {higher[t] for t in range(d) if not ((B >> t) & 1)}
            count_B = bi['count_B']
            active_s = bi['active_s']
            trips = bi['active_triples']
            for R_B in rs:
                R0 = R_B & (count0 - 1)
                mt = bi['mode_tuples'][R_B]
                fixed_zero = {j for b, j in enumerate(simple) if R0 >> b & 1} | {
                    higher[t] for t in range(d) if mt[t] == 1
                }
                active_nslots.add(num_slots_B[B][R_B])
                for idx in pow_indices:
                    active_slots.add(factor_slots[B][idx][R_B])
                    terms, _ = regular_pow[idx]
                    for ex, _ in terms:
                        if (all(not ex[j] for b, j in enumerate(simple) if R0 >> b & 1)
                                and all(ex[higher[t]] <= Ks[t] for t in range(d) if mt[t] == 1)):
                            support.update(j for j in range(n) if j not in fixed_one and j not in fixed_zero and ex[j])
                active_d_R = set()
                for S_B in range(count_B):
                    if (S_B & R_B) != S_B:
                        continue
                    beg, end = bi['offsets_B'][oi * count_B + S_B], bi['offsets_B'][oi * count_B + S_B + 1]
                    if beg == end:
                        continue
                    for k in range(beg, end):
                        di = trips[bi['table_B'][k][1]][0]
                        if di in bi['nz_d_B'][R_B]:
                            active_d_R.add(di)
                    removed = fixed_one | {j for bit, j in enumerate(active_s) if S_B >> bit & 1}
                    for j, e in enumerate(exponents):
                        if j not in removed and any(v != 0 for v in e):
                            support.add(j)
                if active_d_R:
                    kidx = bi['keep_rows_B'][R_B]
                    cols = sorted(active_d_R)
                    row_nz = (W_re[kidx][:, cols] != 0.0).any(axis=1)
                    if is_c:
                        row_nz |= (W_im[kidx][:, cols] != 0.0).any(axis=1)
                    if row_nz.any():
                        E_act = E_x[kidx[row_nz]]
                        support.update(j for j in range(n) if j not in fixed_one and j not in fixed_zero and E_act[:, j].any())
        sused.extend(1 if sl in active_slots else 0 for sl in range(nslots))
        nused.extend(1 if sl in active_nslots else 0 for sl in range(nnslots))
        integration_variables.append(sorted(support))

    code.append('DATA unsigned char sused[] = {' + (','.join(map(str, sused)) or '0') + '};')
    code.append('DATA unsigned char nused[] = {' + (','.join(map(str, nused)) or '0') + '};')
    if degree > 0:
        inv_k = ['1.0'] + [float(1.0 / k).hex() for k in range(1, degree + 1)]
        code.append('DATA double inv_k[] = {' + ','.join(inv_k) + '};')

    num_has_im_arr = (not use_factored) and is_c
    for bi in active_branches:
        B = bi['B']
        M_B = tuple(Ks[t] - 1 if not ((B >> t) & 1) else Ks[t] for t in range(d))
        sub_ps = [p for p in p_list if all(p[t] <= M_B[t] for t in range(d))]
        sub_pids = [p_to_id[p] for p in sub_ps]
        max_deg_B = sum(M_B)
        ng_B = len(_gamma_list(m, max_deg_B))
        used_R = set(bi['rlist_B'])

        if use_vec4:
            nj_param = (f'const v4d (*njv_r)[{num_eval_cols}][{J}], const v4d (*njv_i)[{num_eval_cols}][{J}]'
                        if num_has_im_arr else f'const v4d (*njv_r)[{num_eval_cols}][{J}]')
            g_param = 'v4d *Gr, v4d *Gi' if is_c else 'v4d *Gr'
            code.append(f'FN v4d boundary_b{B}(int R_B, {nj_param}, const v4d *fp, const v4d *lp, const v4d (*lv)[{J}], v4d *L, {g_param}) {{')
        else:
            code.append(f'FN {ptype} boundary_b{B}(int R_B, const {num_eval_type} (*njv)[{num_eval_cols}][{J}], const {ptype} *fp, const {ptype} *lp, const double (*lv)[{J}], {ptype} *L, {ctype} *G) {{')
        code.append(f'  {ptype} f0 = {pone};')
        for i in range(m):
            code.append(f'  L[{i}] = {pzero};')
        if len(sub_ps) > 1:
            if use_vec4:
                code.append(f'  v4d A[{J}]; v4d B[{J}][{m}];')
                code.append(f'  for (int q = 0; q < {J}; ++q) {{ A[q] = v4_splat(0.0); for (int i = 0; i < {m}; ++i) B[q][i] = v4_splat(0.0); }}')
            else:
                code.append(f'  double A[{J}] = {{0.0}};')
                code.append(f'  double B[{J}][{m}] = {{{{0.0}}}};')
        for idx in pow_indices:
            _, e = regular_pow[idx]
            if e[0]:
                code.append(f'  f0 *= fp[fp{idx}_b{B}[R_B]];')
            if any(v != 0 for v in e[1:]):
                code.append(f'  {{ const {ptype} l0 = lp[lp{idx}_b{B}[R_B]];')
                for i, v in enumerate(e[1:]):
                    if v:
                        code.append(f'    L[{i}] += {cnumber(v)} * l0;')
                code.append('  }')
            if len(sub_ps) > 1 and any(slot_info[factor_slots[B][idx][R_B]][0] == 'J' for R_B in used_R):
                code.append(f'  {{ const int lvid = lv{idx}_b{B}[R_B]; if (lvid >= 0) {{ const {vt} *v = lv[lvid];')
                if e[0]:
                    for pid in sub_pids:
                        if pid > 0:
                            code.append(f'    A[{pid}] += {cnumber(e[0])} * v[{pid}];')
                for i, v in enumerate(e[1:]):
                    if v:
                        for pid in sub_pids:
                            if pid > 0:
                                code.append(f'    B[{pid}][{i}] += {cnumber(v)} * v[{pid}];')
                code.append('  } }')

        if use_vec4:
            code.append(f'  v4d E[{J}][{ng_B}]; for (int q = 0; q < {J}; ++q) for (int g = 0; g < {ng_B}; ++g) E[q][g] = v4_splat(0.0);')
            code.append('  E[0][0] = v4_splat(1.0);')
        else:
            code.append(f'  double E[{J}][{ng_B}] = {{{{0.0}}}};')
            code.append('  E[0][0] = 1.0;')
        for p in sub_ps:
            if not any(p):
                continue
            pid = p_to_id[p]
            r_ax = next(t for t in range(d) if p[t] > 0)
            pr = p[r_ax]
            for q in sub_ps:
                if q[r_ax] >= 1 and all(q[t] <= p[t] for t in range(d)):
                    qid = p_to_id[q]
                    pmq = tuple(p[t] - q[t] for t in range(d))
                    pmq_id = p_to_id[pmq]
                    coef = float(q[r_ax] / pr).hex()
                    for pg in _gamma_list(m, sum(pmq)):
                        pg_id = gamma_to_id[pg]
                        code.append(f'  E[{pid}][{pg_id}] += {coef} * A[{qid}] * E[{pmq_id}][{pg_id}];')
                        for i in range(m):
                            ng = tuple(pg[k] + (1 if k == i else 0) for k in range(m))
                            ng_id = gamma_to_id[ng]
                            code.append(f'  E[{pid}][{ng_id}] += {coef} * B[{qid}][{i}] * E[{pmq_id}][{pg_id}];')

        if use_vec4:
            if use_factored:
                used_di_B = sorted({trip[0] for trip in bi['active_triples']})
                code.append(f'  const v4d (*rj)[{J}] = njv_r[nidx_b{B}[R_B]];')
                code.append(f'  v4d nj_r[{D}][{J}];' + (f' v4d nj_i[{D}][{J}];' if is_c else ''))
                for di in used_di_B:
                    code.append(f'  for (int pid = 0; pid < {J}; ++pid) {{')
                    code.append('    v4d vr = v4_splat(0.0);' + (' v4d vi = v4_splat(0.0);' if is_c else ''))
                    code.append(f'    const double *cr = cm_re + {di * U};' + (f' const double *ci = cm_im + {di * U};' if is_c else ''))
                    if is_c:
                        code.append(f'    for (int u = 0; u < {U}; ++u) {{ vr += cr[u] * rj[u][pid]; vi += ci[u] * rj[u][pid]; }}')
                        code.append(f'    nj_r[{di}][pid] = vr; nj_i[{di}][pid] = vi; }}')
                    else:
                        code.append(f'    for (int u = 0; u < {U}; ++u) vr += cr[u] * rj[u][pid];')
                        code.append(f'    nj_r[{di}][pid] = vr; }}')
            else:
                code.append(f'  const v4d (*nj_r)[{J}] = njv_r[nidx_b{B}[R_B]];')
                if is_c:
                    code.append(f'  const v4d (*nj_i)[{J}] = njv_i[nidx_b{B}[R_B]];')
            for g_slot, (di, p, g) in enumerate(bi['active_triples']):
                pfact = math.prod(math.factorial(pt) for pt in p)
                gid = gamma_to_id[g]
                deg_g = sum(g)
                r_terms = [
                    f'nj_r[{di}][{p_to_id[tuple(p[t] - q[t] for t in range(d))]}] * E[{p_to_id[q]}][{gid}]'
                    for q in sub_ps
                    if all(q[t] <= p[t] for t in range(d)) and sum(q) >= deg_g
                ]
                rexpr = ' + '.join(r_terms) or 'v4_splat(0.0)'
                code.append(f'  Gr[{g_slot}] = ' + (f'{float(pfact).hex()} * ({rexpr});' if pfact > 1 else f'{rexpr};'))
                if is_c:
                    i_terms = [
                        f'nj_i[{di}][{p_to_id[tuple(p[t] - q[t] for t in range(d))]}] * E[{p_to_id[q]}][{gid}]'
                        for q in sub_ps
                        if all(q[t] <= p[t] for t in range(d)) and sum(q) >= deg_g
                    ]
                    iexpr = ' + '.join(i_terms) or 'v4_splat(0.0)'
                    code.append(f'  Gi[{g_slot}] = ' + (f'{float(pfact).hex()} * ({iexpr});' if pfact > 1 else f'{iexpr};'))
        else:
            if use_factored:
                used_di_B = sorted({trip[0] for trip in bi['active_triples']})
                code.append(f'  const double (*rj)[{J}] = njv[nidx_b{B}[R_B]];')
                code.append(f'  {ctype} nj[{D}][{J}];')
                for di in used_di_B:
                    code.append(f'  for (int pid = 0; pid < {J}; ++pid) {{')
                    code.append(f'    double vr = 0.0;' + (' double vi = 0.0;' if is_c else ''))
                    code.append(f'    const double *cr = cm_re + {di * U};' + (f' const double *ci = cm_im + {di * U};' if is_c else ''))
                    if is_c:
                        code.append(f'    for (int u = 0; u < {U}; ++u) {{ vr = fma(cr[u], rj[u][pid], vr); vi = fma(ci[u], rj[u][pid], vi); }}')
                        code.append(f'    nj[{di}][pid] = complex_t(vr, vi); }}')
                    else:
                        code.append(f'    for (int u = 0; u < {U}; ++u) vr = fma(cr[u], rj[u][pid], vr);')
                        code.append(f'    nj[{di}][pid] = vr; }}')
            else:
                code.append(f'  const {ctype} (*nj)[{J}] = njv[nidx_b{B}[R_B]];')

            for g_slot, (di, p, g) in enumerate(bi['active_triples']):
                pfact = math.prod(math.factorial(pt) for pt in p)
                gid = gamma_to_id[g]
                deg_g = sum(g)
                expr_terms = [
                    f'nj[{di}][{p_to_id[tuple(p[t] - q[t] for t in range(d))]}] * E[{p_to_id[q]}][{gid}]'
                    for q in sub_ps
                    if all(q[t] <= p[t] for t in range(d)) and sum(q) >= deg_g
                ]
                expr = ' + '.join(expr_terms) or zero_val
                if pfact > 1:
                    code.append(f'  G[{g_slot}] = {float(pfact).hex()} * ({expr});')
                else:
                    code.append(f'  G[{g_slot}] = {expr};')
        code.append('  return f0;')
        code.append('}')

    sample_pt = (2,) * d
    pt_keys = sorted(
        {info[2] for info in slot_info if info[0] == 'J' and info[2] != sample_pt} |
        {info[2] for info in nslot_info if info[0] == 'J' and info[2] != sample_pt}
    )
    pt_name = {sample_pt: 'x'}
    for pi, pk in enumerate(pt_keys):
        pt_name[pk] = f'xp{pi}'

    log_vars = [j for j, e in enumerate(exponents) if any(v != 0 for v in e[1:])]
    cond = ' && '.join(f'roff_b{bi["B"]}[order] == roff_b{bi["B"]}[order + 1]' for bi in active_branches)
    if use_vec4:
        code.append('FN void evaluate4(int order, const v4d *x, v4d &out_r, v4d &out_i) {')
        code.append(f'  if ({cond}) {{ out_r = v4_splat(0.0); out_i = v4_splat(0.0); return; }}')
        code.append('  v4d tot_r = v4_splat(0.0);' + (' v4d tot_i = v4_splat(0.0);' if is_c else ''))
    else:
        code.append('FN complex_t evaluate(int order, const double *x) {')
        code.append('  complex_t total(0.0, 0.0);')
        code.append(f'  if ({cond}) return complex_t(0.0, 0.0);')

    for pk in pt_keys:
        pn = pt_name[pk]
        code.append(f'  {vt} {pn}[{n}]; for (int j = 0; j < {n}; ++j) {pn}[j] = x[j];')
        for t in range(d):
            if pk[t] == 0:
                code.append(f'  {pn}[{higher[t]}] = {vone};')
            elif pk[t] == 1:
                code.append(f'  {pn}[{higher[t]}] = {vzero};')
    code.append(f'  const unsigned char *uord = sused + order * {nslots};')
    code.append(f'  const unsigned char *nuord = nused + order * {nnslots};')
    code.append(f'  {vt} jv[{max(1, nslots)}][{J}];')
    if use_vec4:
        code.append(f'  v4d njv_r[{max(1, nnslots)}][{num_eval_cols}][{J}];')
        if num_has_im_arr:
            code.append(f'  v4d njv_i[{max(1, nnslots)}][{num_eval_cols}][{J}];')
    else:
        code.append(f'  {num_eval_type} njv[{max(1, nnslots)}][{num_eval_cols}][{J}];')
    code.append(f'  {ptype} fp[{max(1, len(powers))}], lp[{max(1, len(logs))}];')
    code.append(f'  {vt} lv[{max(1, len(logjets))}][{J}];')

    for sl, info in enumerate(slot_info):
        if info[0] == 'S':
            sid = info[1]
            code.append(f'  if (uord[{sl}]) {{ jv[{sl}][0] = sp{sid}(x);' + ''.join(f' jv[{sl}][{q}] = {vzero};' for q in range(1, J)) + ' }')
        else:
            _, jid, pk = info
            code.append(f'  if (uord[{sl}]) jp{jid}({pt_name[pk]}, jv[{sl}]);')

    for nsl, info in enumerate(nslot_info):
        if use_vec4:
            if info[0] == 'S':
                nsid = info[1]
                if num_has_im_arr:
                    code.append(f'  if (nuord[{nsl}]) {{ v4d tr[{num_eval_cols}], ti[{num_eval_cols}]; nsp{nsid}(x, tr, ti); for (int dd = 0; dd < {num_eval_cols}; ++dd) {{ njv_r[{nsl}][dd][0] = tr[dd]; njv_i[{nsl}][dd][0] = ti[dd]; for (int q = 1; q < {J}; ++q) {{ njv_r[{nsl}][dd][q] = v4_splat(0.0); njv_i[{nsl}][dd][q] = v4_splat(0.0); }} }} }}')
                else:
                    code.append(f'  if (nuord[{nsl}]) {{ v4d tr[{num_eval_cols}]; nsp{nsid}(x, tr); for (int dd = 0; dd < {num_eval_cols}; ++dd) {{ njv_r[{nsl}][dd][0] = tr[dd]; for (int q = 1; q < {J}; ++q) njv_r[{nsl}][dd][q] = v4_splat(0.0); }} }}')
            else:
                _, njid, pk = info
                if num_has_im_arr:
                    code.append(f'  if (nuord[{nsl}]) njp{njid}({pt_name[pk]}, njv_r[{nsl}], njv_i[{nsl}]);')
                else:
                    code.append(f'  if (nuord[{nsl}]) njp{njid}({pt_name[pk]}, njv_r[{nsl}]);')
        else:
            if info[0] == 'S':
                nsid = info[1]
                code.append(f'  if (nuord[{nsl}]) {{ {num_eval_type} tmp[{num_eval_cols}]; nsp{nsid}(x, tmp); for (int dd = 0; dd < {num_eval_cols}; ++dd) {{ njv[{nsl}][dd][0] = tmp[dd]; for (int q = 1; q < {J}; ++q) njv[{nsl}][dd][q] = {num_eval_zero}; }} }}')
            else:
                _, njid, pk = info
                code.append(f'  if (nuord[{nsl}]) njp{njid}({pt_name[pk]}, njv[{nsl}]);')

    for (sl, e0), fpid in powers.items():
        expr = _power_expr(f'jv[{sl}][0]', e0, real_only=pow_is_real, use_ipow=True, vec4=use_vec4)
        code.append(f'  fp[{fpid}] = uord[{sl}] ? {expr} : {pone};')
    for sl, lpid in logs.items():
        lexpr = (f'v4_log(jv[{sl}][0])' if use_vec4 else f'log(jv[{sl}][0])') if pow_is_real else f'branchlog(jv[{sl}][0])'
        code.append(f'  lp[{lpid}] = uord[{sl}] ? {lexpr} : {pzero};')

    for sl, lvid in logjets.items():
        code.append(f'  if (uord[{sl}]) {{ const {vt} inv0 = {vone} / jv[{sl}][0]; {vt} u[{J}]; u[0] = {vone};')
        for pid in range(1, J):
            code.append(f'    u[{pid}] = jv[{sl}][{pid}] * inv0;')
        code.append(f'    lv[{lvid}][0] = {vzero};')
        for p in p_list:
            if not any(p):
                continue
            pid = p_to_id[p]
            r_ax = next(t for t in range(d) if p[t] > 0)
            pr = p[r_ax]
            sub_terms = []
            for q in p_list:
                if q != p and q[r_ax] >= 1 and all(q[t] <= p[t] for t in range(d)):
                    qid = p_to_id[q]
                    pmq_id = p_to_id[tuple(p[t] - q[t] for t in range(d))]
                    sub_terms.append(f'{float(q[r_ax] / pr).hex()} * lv[{lvid}][{qid}] * u[{pmq_id}]')
            if not sub_terms:
                code.append(f'    lv[{lvid}][{pid}] = u[{pid}];')
            else:
                code.append(f'    lv[{lvid}][{pid}] = u[{pid}] - ({" + ".join(sub_terms)});')
        code.append('  }')

    logfn = 'v4_log' if use_vec4 else 'log'
    for j in log_vars:
        code.append(f'  const {vt} logx{j} = {logfn}(x[{j}]);')
    code.append(f'  {vt} mono_base = {vone}; {ptype} ml_base[{m}];')
    for i in range(m):
        code.append(f'  ml_base[{i}] = {pzero};')
    all_sing = set(simple) | set(higher)
    for j, e in enumerate(exponents):
        if j in all_sing:
            code.append(f'  const {vt} inv{j} = {vone} / x[{j}];')
            continue
        if e[0]:
            code.append('  ' + _real_mono_mul(j, e[0], vec4=use_vec4))
        for i, v in enumerate(e[1:]):
            if v:
                code.append(f'  ml_base[{i}] += {cnumber(v)} * logx{j};')

    for bi in active_branches:
        B = bi['B']
        count_B = bi['count_B']
        active_s = bi['active_s']
        nG_B = max(1, len(bi['active_triples']))
        code.append(f'  for (int ri = roff_b{B}[order]; ri < roff_b{B}[order + 1]; ++ri) {{')
        code.append(f'    const int R_B = rlist_b{B}[ri];')
        if use_vec4:
            code.append(f'    v4d L[{m}]; v4d Gr[{nG_B}];' + (f' v4d Gi[{nG_B}];' if is_c else ''))
            nj_arg = 'njv_r, njv_i' if num_has_im_arr else 'njv_r'
            g_arg = 'Gr, Gi' if is_c else 'Gr'
            code.append(f'    const v4d f0 = boundary_b{B}(R_B, {nj_arg}, fp, lp, lv, L, {g_arg});')
        else:
            code.append(f'    {ptype} L[{m}]; {ctype} G[{nG_B}];')
            code.append(f'    const {ptype} f0 = boundary_b{B}(R_B, njv, fp, lp, lv, L, G);')
            code.append(f'    if (f0 == {pzero}) continue;')
        code.append('    for (int S_B = R_B; ; S_B = (S_B - 1) & R_B) {')
        code.append(f'      const int z = order * {count_B} + S_B; const int begin = offsets_b{B}[z], end = offsets_b{B}[z + 1];')
        code.append('      if (begin < end) {')
        code.append(f'        {vt} mono = mono_base; {ptype} ml[{m}];')
        for i in range(m):
            code.append(f'        ml[{i}] = ml_base[{i}];')
        for bit, j in enumerate(active_s):
            code.append(f'        if (!(S_B & {1 << bit})) {{ mono *= inv{j};')
            for i, v in enumerate(exponents[j][1:]):
                if v:
                    code.append(f'          ml[{i}] += {cnumber(v)} * logx{j};')
            code.append('        }')
        code.append(f'        {ptype} powers[{m}][{degree + 1}];')
        for i, d_deg in enumerate(degrees):
            code.append(f'        powers[{i}][0] = {pone};')
            if d_deg > 0:
                code.append(f'        for (int k = 1; k <= {d_deg}; ++k) powers[{i}][k] = powers[{i}][k - 1] * (L[{i}] + ml[{i}]) * inv_k[k];')
        if use_vec4:
            if is_c:
                code.append('        v4d cr = v4_splat(0.0), ci = v4_splat(0.0);')
                code.append('        for (int k = begin; k < end; ++k) {')
                code.append(f'          v4d pw = v4_splat(terms_b{B}[k].w);' + ''.join(f' pw *= powers[{i}][terms_b{B}[k].b[{i}]];' for i in range(m)))
                code.append(f'          const int gg = terms_b{B}[k].g; cr += pw * Gr[gg]; ci += pw * Gi[gg];')
                code.append('        }')
                code.append('        const v4d sc = ((POPCOUNT(unsigned(R_B ^ S_B)) & 1) ? -1.0 : 1.0) * mono * f0;')
                code.append('        tot_r += sc * cr; tot_i += sc * ci;')
            else:
                code.append('        v4d cr = v4_splat(0.0);')
                code.append('        for (int k = begin; k < end; ++k) {')
                code.append(f'          v4d pw = terms_b{B}[k].w * Gr[terms_b{B}[k].g];' + ''.join(f' pw *= powers[{i}][terms_b{B}[k].b[{i}]];' for i in range(m)))
                code.append('          cr += pw;')
                code.append('        }')
                code.append('        const v4d sc = ((POPCOUNT(unsigned(R_B ^ S_B)) & 1) ? -1.0 : 1.0) * mono * f0;')
                code.append('        tot_r += sc * cr;')
        else:
            code.append('        complex_t c(0.0, 0.0);')
            code.append('        for (int k = begin; k < end; ++k) {')
            if is_c:
                code.append(f'          complex_t t = terms_b{B}[k].w * G[terms_b{B}[k].g];')
            else:
                code.append(f'          complex_t t(terms_b{B}[k].w * G[terms_b{B}[k].g], 0.0);')
            for i in range(m):
                code.append(f'          t *= powers[{i}][terms_b{B}[k].b[{i}]];')
            code.append('          c += t;')
            code.append('        }')
            code.append('        const double sign = (POPCOUNT(unsigned(R_B ^ S_B)) & 1) ? -1.0 : 1.0;')
            code.append('        total += sign * mono * f0 * c;')
        code.append('      }')
        code.append('      if (S_B == 0) break;')
        code.append('    }')
        code.append('  }')

    if use_vec4:
        code.append('  out_r = tot_r; out_i = ' + ('tot_i' if is_c else 'v4_splat(0.0)') + ';\n}\n}')
    else:
        code.append('  return total;\n}\n}')
    Path(hpp_path).write_text('\n'.join(code) + '\n')
    return {
        'tag': tag,
        'dimension': n,
        'orders': [list(map(int, a)) for a in orders],
        'integration_variables': integration_variables,
        'table_terms': total_table_terms,
        'vec4': use_vec4,
    }


def emit_direct_sector(tag, n, regs, required, exponents, regular_pow, deltas, E_x, W_re, W_im,
                       pole_data, hpp_path, *, factored=None, pow_is_real=None):
    """Emit a direct-runtime sector header for a regulator-indexed real or complex numerator."""
    if pole_data is None:
        return None
    if pole_data['empty'] or len(E_x) == 0 or len(deltas) == 0:
        return {'tag': tag, 'dimension': n, 'orders': [], 'integration_variables': [], 'table_terms': 0}
    m = len(regs)
    if not pole_data['higher']:
        return _emit_direct_simple(tag, n, m, exponents, regular_pow, deltas, E_x, W_re, W_im,
                                   pole_data, required, hpp_path, factored=factored, pow_is_real=pow_is_real)
    return _emit_direct_ibp(tag, n, m, exponents, regular_pow, deltas, E_x, W_re, W_im,
                            pole_data, required, hpp_path, factored=factored, pow_is_real=pow_is_real)


def cpu_kernel_direct(fam_name, tag, order, suffix, n, variables, *, vec4=False):
    """Emit a single Korobov 3x3 disteval C kernel calling `{tag}::evaluate(4)`."""
    fn_name = f'{fam_name}__{tag}_o{suffix}'
    if not variables:
        if vec4:
            return f'''extern "C" int {fn_name}(
    result_t * restrict presult, const uint64_t lattice, const uint64_t index1, const uint64_t index2,
    const uint64_t * restrict genvec, const real_t * restrict shift,
    const real_t * restrict realp, const complex_t * restrict complexp, const real_t * restrict deformp)
{{
    (void)lattice; (void)genvec; (void)shift; (void)realp; (void)complexp; (void)deformp;
    v4d x[{n}]; for (int j = 0; j < {n}; ++j) x[j] = v4_splat(0.5);
    v4d rr, ri; {tag}::evaluate4({order}, x, rr, ri);
    *presult = double(index2 - index1) * complex_t(rr[0], ri[0]);
    return 0;
}}
'''
        return f'''extern "C" int {fn_name}(
    result_t * restrict presult, const uint64_t lattice, const uint64_t index1, const uint64_t index2,
    const uint64_t * restrict genvec, const real_t * restrict shift,
    const real_t * restrict realp, const complex_t * restrict complexp, const real_t * restrict deformp)
{{
    (void)lattice; (void)genvec; (void)shift; (void)realp; (void)complexp; (void)deformp;
    double x[{n}]; for (int j = 0; j < {n}; ++j) x[j] = 0.5;
    *presult = double(index2 - index1) * {tag}::evaluate({order}, x);
    return 0;
}}
'''
    nv = len(variables)
    lines = [
        f'extern "C" int {fn_name}(',
        '    result_t * restrict presult, const uint64_t lattice, const uint64_t index1, const uint64_t index2,',
        '    const uint64_t * restrict genvec, const real_t * restrict shift,',
        '    const real_t * restrict realp, const complex_t * restrict complexp, const real_t * restrict deformp)',
        '{',
        '    (void)realp; (void)complexp; (void)deformp;',
        '    const real_t invlattice = SecDecInternalDenominator((real_t)(double)lattice);',
    ]
    if vec4:
        lines.append('    v4d acc_r = v4_splat(0.0), acc_i = v4_splat(0.0);')
        lines.append(f'    v4d x[{n}]; for (int j = 0; j < {n}; ++j) x[j] = v4_splat(0.5);')
    else:
        lines.append('    complex_t acc(0.0, 0.0);')
    lines.append('    uint64_t index = index1;')
    for j in range(nv):
        lines.append(f'    int_t li_{j} = mulmod(genvec[{j}], index, lattice);')
    lines.append('    for (; index < index2; index += 4) {')
    for j in range(nv):
        for k in range(4):
            lines.append(f'        int_t li_{j}_{k} = li_{j}; li_{j} = warponce_i(li_{j} + genvec[{j}], lattice);')
        lines.append(f'        realvec_t v_{j} = {{{{ li_{j}_0*invlattice, li_{j}_1*invlattice, li_{j}_2*invlattice, li_{j}_3*invlattice }}}};')
        lines.append(f'        v_{j} = warponce(v_{j} + shift[{j}], 1);')
    for j in range(nv):
        lines.append(f'        realvec_t w_{j} = korobov3x3_w(v_{j});')
    lines.append('        realvec_t w = ' + '*'.join(f'w_{j}' for j in range(nv)) + ';')
    for j in range(nv):
        lines.append(f'        v_{j} = vec_min(korobov3x3_f(v_{j}), 0x1.fffffffffffffp-1);')
    lines.append('        const int lanes = (index + 4 <= index2) ? 4 : int(index2 - index);')
    if vec4:
        lines.append('        v4d wv = v4d{w.x[0], w.x[1], w.x[2], w.x[3]};')
        lines.append('        if (lanes < 4) {')
        lines.append('            for (int lane = lanes; lane < 4; ++lane) {')
        lines.append('                wv[lane] = 0.0;')
        for j in range(nv):
            lines.append(f'                v_{j}.x[lane] = 0.5;')
        lines.append('            }')
        lines.append('        }')
        for j, vidx in enumerate(variables):
            lines.append(f'        x[{vidx}] = v4d{{v_{j}.x[0], v_{j}.x[1], v_{j}.x[2], v_{j}.x[3]}};')
        lines.append(f'        v4d rr, ri; {tag}::evaluate4({order}, x, rr, ri);')
        lines.append('        acc_r += wv * rr; acc_i += wv * ri;')
    else:
        lines.append('        for (int lane = 0; lane < lanes; ++lane) {')
        lines.append(f'            double x[{n}]; for (int j = 0; j < {n}; ++j) x[j] = 0.5;')
        for j, vidx in enumerate(variables):
            lines.append(f'            x[{vidx}] = v_{j}.x[lane];')
        lines.append(f'            acc += w.x[lane] * {tag}::evaluate({order}, x);')
        lines.append('        }')
    lines.append('    }')
    if vec4:
        lines.append('    *presult = complex_t(acc_r[0]+acc_r[1]+acc_r[2]+acc_r[3], acc_i[0]+acc_i[1]+acc_i[2]+acc_i[3]);')
    else:
        lines.append('    *presult = acc;')
    lines.append('    return 0;')
    lines.append('}\n')
    return '\n'.join(lines)
