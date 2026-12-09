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
from PolynomialTable import emit_runtime_polynomial, emit_runtime_polynomial_jet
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


def _power_expr(p, e0):
    e0 = sp.Rational(e0)
    if e0 == 1:
        return f'complex_t({p},0.0)'
    if e0 == -1:
        return f'complex_t(1.0/({p}),0.0)'
    if e0 == 2:
        return f'complex_t(({p})*({p}),0.0)'
    if e0 == -2:
        return f'complex_t(1.0/(({p})*({p})),0.0)'
    if e0 == 3:
        return f'complex_t(({p})*({p})*({p}),0.0)'
    if e0 == -3:
        return f'complex_t(1.0/(({p})*({p})*({p})),0.0)'
    if e0 == 4:
        return f'complex_t((({p})*({p}))*(({p})*({p})),0.0)'
    if e0 == -4:
        return f'complex_t(1.0/((({p})*({p}))*(({p})*({p}))),0.0)'
    if e0 == sp.Rational(1, 2):
        return f'(({p})>=0.0?complex_t(sqrt({p}),0.0):power({p},{cnumber(e0)}))'
    if e0 == sp.Rational(-1, 2):
        return f'(({p})>=0.0?complex_t(1.0/sqrt({p}),0.0):power({p},{cnumber(e0)}))'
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

    # Reject non-integer exponents below -1.
    if any((not e[0].is_Integer) and e[0] < -1 for e in exponents):
        return None
    simple = [j for j, e in enumerate(exponents) if e[0] == -1]
    higher = [j for j, e in enumerate(exponents) if e[0].is_Integer and e[0] <= -2]
    if len(higher) > 1:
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
    else:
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


def _real_mono_mul(j, e0):
    e0 = sp.Rational(e0)
    if e0 == 1:
        return f'mono_base*=x[{j}];'
    if e0 == 2:
        return f'mono_base*=x[{j}]*x[{j}];'
    if e0 == sp.Rational(1, 2):
        return f'mono_base*=sqrt(x[{j}]);'
    if e0 == sp.Rational(-1, 2):
        return f'mono_base/=sqrt(x[{j}]);'
    return f'mono_base*=pow(x[{j}],{cnumber(e0)});'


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


CPU_PROLOGUE = '''#define SECDEC_RESULT_IS_COMPLEX 1
#include "common_cpu.h"
#include <cmath>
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
