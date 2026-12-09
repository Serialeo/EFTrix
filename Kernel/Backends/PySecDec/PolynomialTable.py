"""Static table-driven polynomial code emission for CPU and CUDA sectors.

Large multivariate polynomials (hundreds to tens of thousands of terms) trigger
superlinear compile times in g++ and ptxas—and stack overflows in g++—when
emitted as a single nested Horner expression.  Above a small term threshold,
emit the monomials as static constant tables evaluated by a short loop over
precomputed coordinate powers.
"""
from collections import defaultdict
import math
import sympy as sp

TABLE_THRESHOLD = 128


def _collect_terms(terms):
    merged = {}
    for exponents, coeff in terms:
        key = tuple(int(v) for v in exponents)
        merged[key] = merged.get(key, sp.Integer(0)) + coeff
    return [(e, c) for e, c in merged.items() if c != 0]


def _hex_double(c):
    return float(c).hex()


def _horner(terms, names, k=0, cast=''):
    if not terms:
        return '%s(0.0)' % cast if cast else '0.0'
    while k < len(names) and all(e[k] == 0 for e, _ in terms):
        k += 1
    if k == len(names):
        val = _hex_double(sum((c for _, c in terms), sp.Integer(0)))
        return '%s(%s)' % (cast, val) if cast else val
    groups = {}
    for e, c in terms:
        groups.setdefault(e[k], []).append((e, c))
    powers = sorted(groups, reverse=True)
    x = names[k]
    out = _horner(groups[powers[0]], names, k + 1, cast)
    for high, low in zip(powers, powers[1:]):
        out = '(%s)*%s+(%s)' % (
            out, '*'.join([x] * (high - low)),
            _horner(groups[low], names, k + 1, cast),
        )
    if powers[-1]:
        out = '(%s)*%s' % (out, '*'.join([x] * powers[-1]))
    return out


def _plan_table(terms, dimension):
    max_deg = [max(e[k] for e, _ in terms) for k in range(dimension)]
    active = [k for k in range(dimension) if max_deg[k] > 0]
    if not active:
        return None
    exp_type = 'unsigned char' if max(max_deg) <= 255 else 'unsigned short'
    n_terms = len(terms)
    best_inner, best_ng = None, n_terms
    if len(active) >= 2:
        for cand in active:
            ovars = [k for k in active if k != cand]
            ng = len({tuple(e[k] for k in ovars) for e, _ in terms})
            if ng < best_ng:
                best_inner, best_ng = cand, ng
    # Group by outer exponents only when it reduces outer products by >= 2x.
    if best_inner is not None and best_ng * 2 <= n_terms:
        ovars = [k for k in active if k != best_inner]
        grouped = defaultdict(list)
        for e, c in terms:
            grouped[tuple(e[k] for k in ovars)].append((e[best_inner], c))
        keys = sorted(grouped)
        coeffs, iexps, oexps, offs = [], [], [], [0]
        for key in keys:
            oexps.extend(key)
            for ie, c in sorted(grouped[key]):
                coeffs.append(_hex_double(c))
                iexps.append(str(ie))
            offs.append(len(coeffs))
        return {
            'mode': 'grouped',
            'active': active,
            'max_deg': max_deg,
            'exp_type': exp_type,
            'ivar': best_inner,
            'ovars': ovars,
            'coeffs': coeffs,
            'iexps': iexps,
            'oexps': oexps,
            'offs': offs,
            'n_groups': len(keys),
        }
    ordered = sorted(terms, key=lambda item: tuple(item[0][k] for k in active))
    coeffs = [_hex_double(c) for _, c in ordered]
    exps = [str(e[k]) for e, _ in ordered for k in active]
    return {
        'mode': 'flat',
        'active': active,
        'max_deg': max_deg,
        'exp_type': exp_type,
        'coeffs': coeffs,
        'exps': exps,
        'n_terms': n_terms,
    }


def emit_runtime_polynomial(name, terms, dimension, *, threshold=TABLE_THRESHOLD):
    """Emit a runtime-sector polynomial function `double name(const double *x)`."""
    merged = _collect_terms(terms)
    if not merged:
        return 'INLINE double %s(const double *x) { return 0.0; }' % name
    if len(merged) <= threshold:
        body = _horner(merged, ['x[%d]' % k for k in range(dimension)])
        qual = 'FN' if len(body) > 4000 else 'INLINE'
        return '%s double %s(const double *x) { return %s; }' % (qual, name, body)
    plan = _plan_table(merged, dimension)
    if plan is None:
        val = _hex_double(sum((c for _, c in merged), sp.Integer(0)))
        return 'INLINE double %s(const double *x) { return %s; }' % (name, val)

    et = plan['exp_type']
    active = plan['active']
    max_deg = plan['max_deg']
    lines = ['DATA double %s_c[] = {%s};' % (name, ','.join(plan['coeffs']))]
    if plan['mode'] == 'grouped':
        lines.append('DATA %s %s_ie[] = {%s};' % (et, name, ','.join(plan['iexps'])))
        lines.append('DATA %s %s_oe[] = {%s};' % (et, name, ','.join(map(str, plan['oexps']))))
        lines.append('DATA int %s_off[] = {%s};' % (name, ','.join(map(str, plan['offs']))))
    else:
        lines.append('DATA %s %s_e[] = {%s};' % (et, name, ','.join(plan['exps'])))

    lines.append('FN double %s(const double *x) {' % name)
    for k in active:
        d = max_deg[k]
        lines.append('  double p%d[%d]; p%d[0]=1.0; for(int i=1;i<=%d;++i) p%d[i]=p%d[i-1]*x[%d];' % (
            k, d + 1, k, d, k, k, k))
    lines.append('  double total = 0.0;')
    if plan['mode'] == 'grouped':
        ivar, ovars = plan['ivar'], plan['ovars']
        nv = len(ovars)
        fac = ' * '.join('p%d[%s_oe[g*%d+%d]]' % (k, name, nv, j) for j, k in enumerate(ovars))
        lines.append('  for (int g = 0; g < %d; ++g) {' % plan['n_groups'])
        lines.append('    double sub = 0.0;')
        lines.append('    for (int i = %s_off[g]; i < %s_off[g+1]; ++i) sub = fma(%s_c[i], p%d[%s_ie[i]], sub);' % (
            name, name, name, ivar, name))
        lines.append('    total = fma(sub, %s, total);' % fac)
        lines.append('  }')
    else:
        na = len(active)
        fac = ' * '.join('p%d[e[%d]]' % (k, j) for j, k in enumerate(active))
        lines.append('  for (int i = 0; i < %d; ++i) {' % plan['n_terms'])
        lines.append('    const %s *e = %s_e + i * %d;' % (et, name, na))
        lines.append('    total = fma(%s_c[i], %s, total);' % (name, fac))
        lines.append('  }')
    lines.append('  return total;')
    lines.append('}')
    return '\n'.join(lines)


def emit_runtime_polynomial_jet(name, terms, dimension, diff_var, max_order, *, threshold=TABLE_THRESHOLD):
    """Emit `void name(const double *x, double *out)` computing
    out[q] = (1/q!) d^q P / dx_{diff_var}^q for q = 0..max_order.

    Uses Horner grouping in `diff_var` for small polynomials and a single-pass
    grouped static table (inner variable = `diff_var`) for large polynomials.
    """
    K = max_order
    merged = _collect_terms(terms)
    if not merged:
        lines = ['INLINE void %s(const double *x, double *out) { (void)x;' % name]
        for q in range(K + 1):
            lines.append('  out[%d] = 0.0;' % q)
        lines.append('}')
        return '\n'.join(lines)

    max_deg = [max(e[k] for e, _ in merged) for k in range(dimension)]
    max_dh = max_deg[diff_var]
    if max_dh == 0:
        s_name = name + '_s'
        scalar_code = emit_runtime_polynomial(s_name, merged, dimension, threshold=threshold)
        lines = [scalar_code, 'INLINE void %s(const double *x, double *out) {' % name]
        lines.append('  out[0] = %s(x);' % s_name)
        for q in range(1, K + 1):
            lines.append('  out[%d] = 0.0;' % q)
        lines.append('}')
        return '\n'.join(lines)

    if len(merged) <= threshold:
        by_d = defaultdict(list)
        for e, c in merged:
            by_d[e[diff_var]].append((e, c))
        xnames = ['x[%d]' % k for k in range(dimension)]
        lines = ['FN void %s(const double *x, double *out) {' % name]
        lines.append('  double ph[%d]; ph[0] = 1.0;' % (max_dh + 1))
        lines.append('  for (int i = 1; i <= %d; ++i) ph[i] = ph[i - 1] * x[%d];' % (max_dh, diff_var))
        for q in range(K + 1):
            lines.append('  double o%d = 0.0;' % q)
        for d in sorted(by_d):
            stripped = [(tuple(0 if k == diff_var else e[k] for k in range(dimension)), c) for e, c in by_d[d]]
            ad_expr = _horner(stripped, xnames)
            lines.append('  { const double a = %s;' % ad_expr)
            for q in range(min(K, d) + 1):
                bc = math.comb(d, q)
                coef = '%s * a' % float(bc).hex() if bc != 1 else 'a'
                if d - q == 0:
                    lines.append('    o%d += %s;' % (q, coef))
                else:
                    lines.append('    o%d = fma(%s, ph[%d], o%d);' % (q, coef, d - q, q))
            lines.append('  }')
        for q in range(K + 1):
            lines.append('  out[%d] = o%d;' % (q, q))
        lines.append('}')
        return '\n'.join(lines)

    active = [k for k in range(dimension) if max_deg[k] > 0]
    ovars = [k for k in active if k != diff_var]
    exp_type = 'unsigned char' if max(max_deg) <= 255 else 'unsigned short'
    lines = []
    if not ovars:
        ordered = sorted(merged, key=lambda item: item[0][diff_var])
        coeffs = [_hex_double(c) for _, c in ordered]
        iexps = [str(e[diff_var]) for e, _ in ordered]
        lines.append('DATA double %s_c[] = {%s};' % (name, ','.join(coeffs)))
        lines.append('DATA %s %s_ie[] = {%s};' % (exp_type, name, ','.join(iexps)))
        lines.append('FN void %s(const double *x, double *out) {' % name)
        lines.append('  double ph[%d]; ph[0] = 1.0;' % (max_dh + 1))
        lines.append('  for (int i = 1; i <= %d; ++i) ph[i] = ph[i - 1] * x[%d];' % (max_dh, diff_var))
        lines.append('  double o[%d] = {0.0};' % (K + 1))
        lines.append('  for (int i = 0; i < %d; ++i) {' % len(ordered))
        lines.append('    const double ci = %s_c[i]; const int d = %s_ie[i];' % (name, name))
        lines.append('    o[0] = fma(ci, ph[d], o[0]);')
        if K >= 1:
            lines.append('    if (d >= 1) { double b = ci * double(d); o[1] = fma(b, ph[d - 1], o[1]);')
            for q in range(2, K + 1):
                lines.append('      if (d >= %d) { b *= double(d - %d) * %s; o[%d] = fma(b, ph[d - %d], o[%d]);' % (
                    q, q - 1, float(1.0 / q).hex(), q, q, q))
            lines.append('    ' + '}' * K)
        lines.append('  }')
        for q in range(K + 1):
            lines.append('  out[%d] = o[%d];' % (q, q))
        lines.append('}')
        return '\n'.join(lines)

    grouped = defaultdict(list)
    for e, c in merged:
        grouped[tuple(e[k] for k in ovars)].append((e[diff_var], c))
    keys = sorted(grouped)
    coeffs, iexps, oexps, offs = [], [], [], [0]
    for key in keys:
        oexps.extend(key)
        for ie, c in sorted(grouped[key]):
            coeffs.append(_hex_double(c))
            iexps.append(str(ie))
        offs.append(len(coeffs))
    lines.append('DATA double %s_c[] = {%s};' % (name, ','.join(coeffs)))
    lines.append('DATA %s %s_ie[] = {%s};' % (exp_type, name, ','.join(iexps)))
    lines.append('DATA %s %s_oe[] = {%s};' % (exp_type, name, ','.join(map(str, oexps))))
    lines.append('DATA int %s_off[] = {%s};' % (name, ','.join(map(str, offs))))
    lines.append('FN void %s(const double *x, double *out) {' % name)
    for k in active:
        d = max_deg[k]
        lines.append('  double p%d[%d]; p%d[0]=1.0; for(int i=1;i<=%d;++i) p%d[i]=p%d[i-1]*x[%d];' % (
            k, d + 1, k, d, k, k, k))
    lines.append('  double tot[%d] = {0.0};' % (K + 1))
    nv = len(ovars)
    fac = ' * '.join('p%d[%s_oe[g*%d+%d]]' % (k, name, nv, j) for j, k in enumerate(ovars))
    lines.append('  for (int g = 0; g < %d; ++g) {' % len(keys))
    lines.append('    double sub[%d] = {0.0};' % (K + 1))
    lines.append('    for (int i = %s_off[g]; i < %s_off[g+1]; ++i) {' % (name, name))
    lines.append('      const double ci = %s_c[i]; const int d = %s_ie[i];' % (name, name))
    lines.append('      sub[0] = fma(ci, p%d[d], sub[0]);' % diff_var)
    if K >= 1:
        lines.append('      if (d >= 1) { double b = ci * double(d); sub[1] = fma(b, p%d[d-1], sub[1]);' % diff_var)
        for q in range(2, K + 1):
            lines.append('        if (d >= %d) { b *= double(d - %d) * %s; sub[%d] = fma(b, p%d[d-%d], sub[%d]);' % (
                q, q - 1, float(1.0 / q).hex(), q, diff_var, q, q))
        lines.append('      ' + '}' * K)
    lines.append('    }')
    lines.append('    const double fac = %s;' % fac)
    for q in range(K + 1):
        lines.append('    tot[%d] = fma(sub[%d], fac, tot[%d]);' % (q, q, q))
    lines.append('  }')
    for q in range(K + 1):
        lines.append('  out[%d] = tot[%d];' % (q, q))
    lines.append('}')
    return '\n'.join(lines)


def emit_numerator_template(name, terms, args, *, cuda=False, threshold=TABLE_THRESHOLD):
    """Emit a templated polynomial evaluator `<name>_(const T &...)` for CPU or CUDA."""
    merged = _collect_terms(terms)
    params = ', '.join('const T &%s' % a for a in args)
    fn_qual = '__device__ __noinline__ static' if cuda else 'static'
    inline_qual = '__device__ static' if cuda else 'static'
    if not merged:
        return 'template<typename T>\n%s T %s_(%s)\n{\n    return T{};\n}\n' % (inline_qual, name, params)
    if len(merged) <= threshold:
        body = _horner(merged, args, 0, cast='(real_t)')
        return 'template<typename T>\n%s T %s_(%s)\n{\n    return T{} + (%s);\n}\n' % (
            inline_qual, name, params, body)
    plan = _plan_table(merged, len(args))
    if plan is None:
        val = _hex_double(sum((c for _, c in merged), sp.Integer(0)))
        return 'template<typename T>\n%s T %s_(%s)\n{\n    return T{} + (real_t)(%s);\n}\n' % (
            inline_qual, name, params, val)

    et = plan['exp_type']
    active = plan['active']
    max_deg = plan['max_deg']
    data_qual = '__device__ static const' if cuda else 'static const'
    lines = ['%s real_t %s_c[] = {%s};' % (data_qual, name, ','.join(plan['coeffs']))]
    if plan['mode'] == 'grouped':
        lines.append('%s %s %s_ie[] = {%s};' % (data_qual, et, name, ','.join(plan['iexps'])))
        lines.append('%s %s %s_oe[] = {%s};' % (data_qual, et, name, ','.join(map(str, plan['oexps']))))
        lines.append('%s int %s_off[] = {%s};' % (data_qual, name, ','.join(map(str, plan['offs']))))
    else:
        lines.append('%s %s %s_e[] = {%s};' % (data_qual, et, name, ','.join(plan['exps'])))

    lines.append('template<typename T>')
    lines.append('%s T %s_(%s)' % (fn_qual, name, params))
    lines.append('{')
    lines.append('    const T one = T{} + (real_t)(0x1.0p+0);')
    for k in active:
        d = max_deg[k]
        lines.append('    T p%d[%d]; p%d[0] = one; for (int i = 1; i <= %d; ++i) p%d[i] = p%d[i - 1] * %s;' % (
            k, d + 1, k, d, k, k, args[k]))
    lines.append('    T total{};')
    if plan['mode'] == 'grouped':
        ivar, ovars = plan['ivar'], plan['ovars']
        nv = len(ovars)
        fac = ' * '.join('p%d[%s_oe[g * %d + %d]]' % (k, name, nv, j) for j, k in enumerate(ovars))
        lines.append('    for (int g = 0; g < %d; ++g) {' % plan['n_groups'])
        lines.append('        T sub{};')
        lines.append('        for (int i = %s_off[g]; i < %s_off[g + 1]; ++i) sub = sub + (real_t)%s_c[i] * p%d[%s_ie[i]];' % (
            name, name, name, ivar, name))
        lines.append('        total = total + sub * (%s);' % fac)
        lines.append('    }')
    else:
        na = len(active)
        fac = ' * '.join('p%d[e[%d]]' % (k, j) for j, k in enumerate(active))
        lines.append('    for (int i = 0; i < %d; ++i) {' % plan['n_terms'])
        lines.append('        const %s *e = %s_e + i * %d;' % (et, name, na))
        lines.append('        total = total + (real_t)%s_c[i] * (%s);' % (name, fac))
        lines.append('    }')
    lines.append('    return total;')
    lines.append('}\n')
    return '\n'.join(lines)
