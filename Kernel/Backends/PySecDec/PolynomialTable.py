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


def emit_runtime_polynomial(name, terms, dimension, *, threshold=TABLE_THRESHOLD, vec4=False):
    """Emit a runtime-sector polynomial function `T name(const T *x)` (T = double or v4d)."""
    vt = 'v4d' if vec4 else 'double'
    splat = (lambda s: f'v4_splat({s})') if vec4 else (lambda s: s)
    merged = _collect_terms(terms)
    if not merged:
        return f'INLINE {vt} {name}(const {vt} *x) {{ (void)x; return {splat("0.0")}; }}'
    if len(merged) <= threshold:
        if all(all(v == 0 for v in e) for e, _ in merged):
            val = _hex_double(sum((c for _, c in merged), sp.Integer(0)))
            return f'INLINE {vt} {name}(const {vt} *x) {{ (void)x; return {splat(val)}; }}'
        body = _horner(merged, ['x[%d]' % k for k in range(dimension)])
        qual = 'FN' if len(body) > 4000 else 'INLINE'
        return f'{qual} {vt} {name}(const {vt} *x) {{ return {body}; }}'
    plan = _plan_table(merged, dimension)
    if plan is None:
        val = _hex_double(sum((c for _, c in merged), sp.Integer(0)))
        return f'INLINE {vt} {name}(const {vt} *x) {{ (void)x; return {splat(val)}; }}'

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

    lines.append(f'FN {vt} {name}(const {vt} *x) {{')
    for k in active:
        d = max_deg[k]
        lines.append(f'  {vt} p{k}[{d + 1}]; p{k}[0]={splat("1.0")}; for(int i=1;i<={d};++i) p{k}[i]=p{k}[i-1]*x[{k}];')
    lines.append(f'  {vt} total = {splat("0.0")};')
    if plan['mode'] == 'grouped':
        ivar, ovars = plan['ivar'], plan['ovars']
        nv = len(ovars)
        fac = ' * '.join('p%d[%s_oe[g*%d+%d]]' % (k, name, nv, j) for j, k in enumerate(ovars))
        lines.append('  for (int g = 0; g < %d; ++g) {' % plan['n_groups'])
        lines.append(f'    {vt} sub = {splat("0.0")};')
        if vec4:
            lines.append(f'    for (int i = {name}_off[g]; i < {name}_off[g+1]; ++i) sub += {name}_c[i] * p{ivar}[{name}_ie[i]];')
            lines.append(f'    total += sub * ({fac});')
        else:
            lines.append('    for (int i = %s_off[g]; i < %s_off[g+1]; ++i) sub = fma(%s_c[i], p%d[%s_ie[i]], sub);' % (
                name, name, name, ivar, name))
            lines.append('    total = fma(sub, %s, total);' % fac)
        lines.append('  }')
    else:
        na = len(active)
        fac = ' * '.join('p%d[e[%d]]' % (k, j) for j, k in enumerate(active))
        lines.append('  for (int i = 0; i < %d; ++i) {' % plan['n_terms'])
        lines.append('    const %s *e = %s_e + i * %d;' % (et, name, na))
        if vec4:
            lines.append(f'    total += {name}_c[i] * ({fac});')
        else:
            lines.append('    total = fma(%s_c[i], %s, total);' % (name, fac))
        lines.append('  }')
    lines.append('  return total;')
    lines.append('}')
    return '\n'.join(lines)


def emit_runtime_polynomial_jet(name, terms, dimension, diff_var, max_order, *, threshold=TABLE_THRESHOLD, vec4=False):
    """Emit `void name(const T *x, T *out)` computing
    out[q] = (1/q!) d^q P / dx_{diff_var}^q for q = 0..max_order.

    Uses Horner grouping in `diff_var` for small polynomials and a single-pass
    grouped static table (inner variable = `diff_var`) for large polynomials.
    """
    vt = 'v4d' if vec4 else 'double'
    splat = (lambda s: f'v4_splat({s})') if vec4 else (lambda s: s)
    K = max_order
    merged = _collect_terms(terms)
    if not merged:
        lines = [f'INLINE void {name}(const {vt} *x, {vt} *out) {{ (void)x;']
        for q in range(K + 1):
            lines.append(f'  out[{q}] = {splat("0.0")};')
        lines.append('}')
        return '\n'.join(lines)

    max_deg = [max(e[k] for e, _ in merged) for k in range(dimension)]
    max_dh = max_deg[diff_var]
    if max_dh == 0:
        s_name = name + '_s'
        scalar_code = emit_runtime_polynomial(s_name, merged, dimension, threshold=threshold, vec4=vec4)
        lines = [scalar_code, f'INLINE void {name}(const {vt} *x, {vt} *out) {{']
        lines.append(f'  out[0] = {s_name}(x);')
        for q in range(1, K + 1):
            lines.append(f'  out[{q}] = {splat("0.0")};')
        lines.append('}')
        return '\n'.join(lines)

    if len(merged) <= threshold:
        by_d = defaultdict(list)
        for e, c in merged:
            by_d[e[diff_var]].append((e, c))
        xnames = ['x[%d]' % k for k in range(dimension)]
        lines = [f'FN void {name}(const {vt} *x, {vt} *out) {{']
        lines.append(f'  {vt} ph[{max_dh + 1}]; ph[0] = {splat("1.0")};')
        lines.append(f'  for (int i = 1; i <= {max_dh}; ++i) ph[i] = ph[i - 1] * x[{diff_var}];')
        for q in range(K + 1):
            lines.append(f'  {vt} o{q} = {splat("0.0")};')
        for d in sorted(by_d):
            stripped = [(tuple(0 if k == diff_var else e[k] for k in range(dimension)), c) for e, c in by_d[d]]
            if vec4 and all(all(v == 0 for v in e) for e, _ in stripped):
                ad_expr = splat(_hex_double(sum((c for _, c in stripped), sp.Integer(0))))
            else:
                ad_expr = _horner(stripped, xnames)
            lines.append(f'  {{ const {vt} a = {ad_expr};')
            for q in range(min(K, d) + 1):
                bc = math.comb(d, q)
                coef = '%s * a' % float(bc).hex() if bc != 1 else 'a'
                if d - q == 0:
                    lines.append('    o%d += %s;' % (q, coef))
                elif vec4:
                    lines.append('    o%d += (%s) * ph[%d];' % (q, coef, d - q))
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
        lines.append(f'FN void {name}(const {vt} *x, {vt} *out) {{')
        lines.append(f'  {vt} ph[{max_dh + 1}]; ph[0] = {splat("1.0")};')
        lines.append(f'  for (int i = 1; i <= {max_dh}; ++i) ph[i] = ph[i - 1] * x[{diff_var}];')
        if vec4:
            lines.append(f'  v4d o[{K + 1}]; for (int q = 0; q <= {K}; ++q) o[q] = v4_splat(0.0);')
        else:
            lines.append(f'  double o[{K + 1}] = {{0.0}};')
        lines.append('  for (int i = 0; i < %d; ++i) {' % len(ordered))
        lines.append('    const double ci = %s_c[i]; const int d = %s_ie[i];' % (name, name))
        if vec4:
            lines.append('    o[0] += ci * ph[d];')
            if K >= 1:
                lines.append('    if (d >= 1) { double b = ci * double(d); o[1] += b * ph[d - 1];')
                for q in range(2, K + 1):
                    lines.append('      if (d >= %d) { b *= double(d - %d) * %s; o[%d] += b * ph[d - %d];' % (
                        q, q - 1, float(1.0 / q).hex(), q, q))
                lines.append('    ' + '}' * K)
        else:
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
    lines.append(f'FN void {name}(const {vt} *x, {vt} *out) {{')
    for k in active:
        d = max_deg[k]
        lines.append(f'  {vt} p{k}[{d + 1}]; p{k}[0]={splat("1.0")}; for(int i=1;i<={d};++i) p{k}[i]=p{k}[i-1]*x[{k}];')
    if vec4:
        lines.append(f'  v4d tot[{K + 1}]; for (int q = 0; q <= {K}; ++q) tot[q] = v4_splat(0.0);')
    else:
        lines.append(f'  double tot[{K + 1}] = {{0.0}};')
    nv = len(ovars)
    fac = ' * '.join('p%d[%s_oe[g*%d+%d]]' % (k, name, nv, j) for j, k in enumerate(ovars))
    lines.append('  for (int g = 0; g < %d; ++g) {' % len(keys))
    if vec4:
        lines.append(f'    v4d sub[{K + 1}]; for (int q = 0; q <= {K}; ++q) sub[q] = v4_splat(0.0);')
    else:
        lines.append(f'    double sub[{K + 1}] = {{0.0}};')
    lines.append('    for (int i = %s_off[g]; i < %s_off[g+1]; ++i) {' % (name, name))
    lines.append('      const double ci = %s_c[i]; const int d = %s_ie[i];' % (name, name))
    if vec4:
        lines.append('      sub[0] += ci * p%d[d];' % diff_var)
        if K >= 1:
            lines.append('      if (d >= 1) { double b = ci * double(d); sub[1] += b * p%d[d-1];' % diff_var)
            for q in range(2, K + 1):
                lines.append('        if (d >= %d) { b *= double(d - %d) * %s; sub[%d] += b * p%d[d-%d];' % (
                    q, q - 1, float(1.0 / q).hex(), q, diff_var, q))
            lines.append('      ' + '}' * K)
    else:
        lines.append('      sub[0] = fma(ci, p%d[d], sub[0]);' % diff_var)
        if K >= 1:
            lines.append('      if (d >= 1) { double b = ci * double(d); sub[1] = fma(b, p%d[d-1], sub[1]);' % diff_var)
            for q in range(2, K + 1):
                lines.append('        if (d >= %d) { b *= double(d - %d) * %s; sub[%d] = fma(b, p%d[d-%d], sub[%d]);' % (
                    q, q - 1, float(1.0 / q).hex(), q, diff_var, q, q))
            lines.append('      ' + '}' * K)
    lines.append('    }')
    lines.append(f'    const {vt} fac = {fac};')
    for q in range(K + 1):
        if vec4:
            lines.append('    tot[%d] += sub[%d] * fac;' % (q, q))
        else:
            lines.append('    tot[%d] = fma(sub[%d], fac, tot[%d]);' % (q, q, q))
    lines.append('  }')
    for q in range(K + 1):
        lines.append('  out[%d] = tot[%d];' % (q, q))
    lines.append('}')
    return '\n'.join(lines)


def emit_runtime_polynomial_multijet(name, terms, dimension, diff_vars, max_orders, *, threshold=TABLE_THRESHOLD, vec4=False):
    """Emit `void name(const T *x, T *out)` computing
    out[idx(p)] = (prod 1/p_t!) d^{p_0}/dx_{h_0}^{p_0} ... P(x)
    for all multi-indices p with 0 <= p_t <= max_orders[t] in row-major order.
    """
    import itertools

    vt = 'v4d' if vec4 else 'double'
    splat = (lambda s: f'v4_splat({s})') if vec4 else (lambda s: s)
    diff_vars = tuple(int(h) for h in diff_vars)
    max_orders = tuple(int(k) for k in max_orders)
    d = len(diff_vars)
    p_list = list(itertools.product(*(range(k + 1) for k in max_orders)))
    J = len(p_list)
    p_to_id = {p: i for i, p in enumerate(p_list)}

    merged = _collect_terms(terms)
    if not merged:
        lines = [f'INLINE void {name}(const {vt} *x, {vt} *out) {{ (void)x;']
        for idx in range(J):
            lines.append(f'  out[{idx}] = {splat("0.0")};')
        lines.append('}')
        return '\n'.join(lines)

    max_deg = [max(e[k] for e, _ in merged) for k in range(dimension)]
    if all(max_deg[h] == 0 for h in diff_vars):
        s_name = name + '_s'
        scalar_code = emit_runtime_polynomial(s_name, merged, dimension, threshold=threshold, vec4=vec4)
        lines = [scalar_code, f'INLINE void {name}(const {vt} *x, {vt} *out) {{']
        lines.append(f'  out[0] = {s_name}(x);')
        for idx in range(1, J):
            lines.append(f'  out[{idx}] = {splat("0.0")};')
        lines.append('}')
        return '\n'.join(lines)

    diff_set = set(diff_vars)
    if len(merged) <= threshold:
        by_d = defaultdict(list)
        for e, c in merged:
            by_d[tuple(e[h] for h in diff_vars)].append((e, c))
        xnames = ['x[%d]' % k for k in range(dimension)]
        lines = [f'FN void {name}(const {vt} *x, {vt} *out) {{']
        for t, h in enumerate(diff_vars):
            md = max_deg[h]
            if md > 0:
                lines.append(f'  {vt} ph{t}[{md + 1}]; ph{t}[0] = {splat("1.0")};')
                lines.append(f'  for (int i = 1; i <= {md}; ++i) ph{t}[i] = ph{t}[i - 1] * x[{h}];')
        for idx in range(J):
            lines.append(f'  {vt} o{idx} = {splat("0.0")};')
        for dtup in sorted(by_d):
            stripped = [(tuple(0 if k in diff_set else e[k] for k in range(dimension)), c)
                        for e, c in by_d[dtup]]
            if vec4 and all(all(v == 0 for v in e) for e, _ in stripped):
                ad_expr = splat(_hex_double(sum((c for _, c in stripped), sp.Integer(0))))
            else:
                ad_expr = _horner(stripped, xnames)
            lines.append(f'  {{ const {vt} a = {ad_expr};')
            ranges = [range(min(max_orders[t], dtup[t]) + 1) for t in range(d)]
            for p in itertools.product(*ranges):
                idx = p_to_id[p]
                bc = math.prod(math.comb(dtup[t], p[t]) for t in range(d))
                factors = []
                if bc != 1:
                    factors.append(float(bc).hex())
                factors.append('a')
                for t in range(d):
                    rem = dtup[t] - p[t]
                    if rem > 0:
                        factors.append('ph%d[%d]' % (t, rem))
                if len(factors) == 1:
                    lines.append('    o%d += %s;' % (idx, factors[0]))
                elif vec4:
                    lines.append('    o%d += %s;' % (idx, ' * '.join(factors)))
                else:
                    lines.append('    o%d = fma(%s, %s, o%d);' % (idx, factors[0], ' * '.join(factors[1:]), idx))
            lines.append('  }')
        for idx in range(J):
            lines.append('  out[%d] = o%d;' % (idx, idx))
        lines.append('}')
        return '\n'.join(lines)

    active = [k for k in range(dimension) if max_deg[k] > 0]
    ovars = [k for k in active if k not in diff_set]
    exp_type = 'unsigned char' if max(max_deg) <= 255 else 'unsigned short'
    grouped = defaultdict(list)
    for e, c in merged:
        okey = tuple(e[k] for k in ovars)
        grouped[okey].append((tuple(e[h] for h in diff_vars), c))
    keys = sorted(grouped)
    coeffs, iexps, oexps, offs = [], [], [], [0]
    for key in keys:
        oexps.extend(key)
        for dtup, c in sorted(grouped[key]):
            coeffs.append(_hex_double(c))
            iexps.extend(str(v) for v in dtup)
        offs.append(len(coeffs))

    lines = ['DATA double %s_c[] = {%s};' % (name, ','.join(coeffs))]
    lines.append('DATA %s %s_ie[] = {%s};' % (exp_type, name, ','.join(iexps)))
    if ovars:
        lines.append('DATA %s %s_oe[] = {%s};' % (exp_type, name, ','.join(map(str, oexps))))
        lines.append('DATA int %s_off[] = {%s};' % (name, ','.join(map(str, offs))))
    lines.append(f'FN void {name}(const {vt} *x, {vt} *out) {{')
    for k in active:
        md = max_deg[k]
        lines.append(f'  {vt} p{k}[{md + 1}]; p{k}[0]={splat("1.0")}; for(int i=1;i<={md};++i) p{k}[i]=p{k}[i-1]*x[{k}];')
    if vec4:
        lines.append(f'  v4d tot[{J}]; for (int q = 0; q < {J}; ++q) tot[q] = v4_splat(0.0);')
    else:
        lines.append(f'  double tot[{J}] = {{0.0}};')

    def emit_term_accum(indent, target, idx_var):
        out_l = []
        out_l.append('%sconst double ci = %s_c[%s];' % (indent, name, idx_var))
        for t, h in enumerate(diff_vars):
            kt = max_orders[t]
            if max_deg[h] == 0:
                if vec4:
                    out_l.append(f'{indent}v4d w{t}[{kt + 1}]; w{t}[0] = v4_splat(1.0);' + ''.join(f' w{t}[{q}] = v4_splat(0.0);' for q in range(1, kt + 1)))
                else:
                    out_l.append('%sdouble w%d[%d] = {1.0%s};' % (indent, t, kt + 1, ', 0.0' * kt))
            else:
                out_l.append('%sconst int d%d = %s_ie[%s * %d + %d];' % (indent, t, name, idx_var, d, t))
                if vec4:
                    out_l.append(f'{indent}v4d w{t}[{kt + 1}]; w{t}[0] = p{h}[d{t}];' + ''.join(f' w{t}[{q}] = v4_splat(0.0);' for q in range(1, kt + 1)))
                else:
                    out_l.append('%sdouble w%d[%d] = {0.0}; w%d[0] = p%d[d%d];' % (indent, t, kt + 1, t, h, t))
                if kt >= 1:
                    out_l.append('%sif (d%d >= 1) { double b = double(d%d); w%d[1] = b * p%d[d%d - 1];' % (indent, t, t, t, h, t))
                    for q in range(2, kt + 1):
                        out_l.append('%s  if (d%d >= %d) { b *= double(d%d - %d) * %s; w%d[%d] = b * p%d[d%d - %d];' % (
                            indent, t, q, t, q - 1, float(1.0 / q).hex(), t, q, h, t, q))
                    out_l.append('%s' % indent + '}' * kt)
        for pid, p in enumerate(p_list):
            prod_w = ' * '.join('w%d[%d]' % (t, p[t]) for t in range(d))
            if vec4:
                out_l.append('%s%s[%d] += ci * (%s);' % (indent, target, pid, prod_w))
            else:
                out_l.append('%s%s[%d] = fma(ci, %s, %s[%d]);' % (indent, target, pid, prod_w, target, pid))
        return out_l

    if not ovars:
        lines.append('  for (int i = 0; i < %d; ++i) {' % len(coeffs))
        lines.extend(emit_term_accum('    ', 'tot', 'i'))
        lines.append('  }')
    else:
        nv = len(ovars)
        fac = ' * '.join('p%d[%s_oe[g*%d+%d]]' % (k, name, nv, j) for j, k in enumerate(ovars))
        lines.append('  for (int g = 0; g < %d; ++g) {' % len(keys))
        if vec4:
            lines.append(f'    v4d sub[{J}]; for (int q = 0; q < {J}; ++q) sub[q] = v4_splat(0.0);')
        else:
            lines.append(f'    double sub[{J}] = {{0.0}};')
        lines.append('    for (int i = %s_off[g]; i < %s_off[g+1]; ++i) {' % (name, name))
        lines.extend(emit_term_accum('      ', 'sub', 'i'))
        lines.append('    }')
        lines.append(f'    const {vt} fac = {fac};')
        for pid in range(J):
            if vec4:
                lines.append('    tot[%d] += sub[%d] * fac;' % (pid, pid))
            else:
                lines.append('    tot[%d] = fma(sub[%d], fac, tot[%d]);' % (pid, pid, pid))
        lines.append('  }')
    for pid in range(J):
        lines.append('  out[%d] = tot[%d];' % (pid, pid))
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


def _hex_f(v):
    v = float(v)
    return '0.0' if v == 0.0 else v.hex()


def emit_runtime_vector_polynomial(name, E_arr, W_re, W_im, dimension, *, dynamic_dlim=False, vec4=False):
    """Emit `void name(const T *x, ...)` computing D polynomials sharing monomials E_arr.
    When vec4=True: real uses `(const v4d *x, v4d *out_r)`, complex uses `(const v4d *x, v4d *out_r, v4d *out_i)`."""
    vt = 'v4d' if vec4 else 'double'
    splat = (lambda s: f'v4_splat({s})') if vec4 else (lambda s: s)
    is_c = W_im is not None
    ctype = 'complex_t' if is_c else 'double'
    zero_val = 'complex_t(0.0,0.0)' if is_c else '0.0'
    T = len(E_arr)
    D = W_re.shape[1]
    sig_tail = ', int dlim' if dynamic_dlim else ''
    d_bound = 'dlim' if dynamic_dlim else str(D)
    out_sig = (f'v4d *out_r, v4d *out_i' if is_c else 'v4d *out_r') if vec4 else f'{ctype} *out'
    if T == 0:
        if vec4:
            zbody = (f'for (int d = 0; d < {d_bound}; ++d) {{ out_r[d] = v4_splat(0.0); out_i[d] = v4_splat(0.0); }}'
                     if is_c else f'for (int d = 0; d < {d_bound}; ++d) out_r[d] = v4_splat(0.0);')
            return f'INLINE void {name}(const v4d *x, {out_sig}{sig_tail}) {{ (void)x; {zbody} }}'
        return (
            f'INLINE void {name}(const double *x, {ctype} *out{sig_tail}) {{ (void)x; '
            f'for (int d = 0; d < {d_bound}; ++d) out[d] = {zero_val}; }}'
        )

    max_deg = [int(E_arr[:, k].max()) for k in range(dimension)]
    active = [k for k in range(dimension) if max_deg[k] > 0]
    if not active:
        s_re = W_re.sum(axis=0)
        s_im = W_im.sum(axis=0) if is_c else None
        lines = [f'INLINE void {name}(const {vt} *x, {out_sig}{sig_tail}) {{ (void)x;']
        for d in range(D):
            guard = f'if ({d} < dlim) ' if dynamic_dlim else ''
            if vec4:
                lines.append(f'  {guard}out_r[{d}] = v4_splat({_hex_f(s_re[d])});')
                if is_c:
                    lines.append(f'  {guard}out_i[{d}] = v4_splat({_hex_f(s_im[d])});')
            elif is_c:
                lines.append(f'  {guard}out[{d}] = complex_t({_hex_f(s_re[d])}, {_hex_f(s_im[d])});')
            else:
                lines.append(f'  {guard}out[{d}] = {_hex_f(s_re[d])};')
        lines.append('}')
        return '\n'.join(lines)

    # Small single-column real polynomial: emit compact Horner directly
    if D == 1 and not is_c and not dynamic_dlim and T <= 64:
        terms_1 = [(tuple(int(v) for v in E_arr[t_idx]), float(W_re[t_idx, 0]))
                   for t_idx in range(T) if W_re[t_idx, 0] != 0.0]
        out_nm = 'out_r' if vec4 else 'out'
        if not terms_1:
            return f'INLINE void {name}(const {vt} *x, {vt} *{out_nm}) {{ (void)x; {out_nm}[0] = {splat("0.0")}; }}'
        if vec4 and all(all(v == 0 for v in e) for e, _ in terms_1):
            val = _hex_f(sum(c for _, c in terms_1))
            return f'INLINE void {name}(const v4d *x, v4d *out_r) {{ (void)x; out_r[0] = v4_splat({val}); }}'
        body = _horner(terms_1, [f'x[{k}]' for k in range(dimension)])
        qual = 'FN' if len(body) > 4000 else 'INLINE'
        return f'{qual} void {name}(const {vt} *x, {vt} *{out_nm}) {{ {out_nm}[0] = {body}; }}'

    exp_type = 'unsigned char' if max(max_deg) <= 255 else 'unsigned short'
    best_inner, best_ng = None, T
    if len(active) >= 2:
        E_list = E_arr.tolist()
        for cand in active:
            ovars = [k for k in active if k != cand]
            ng = len({tuple(row[k] for k in ovars) for row in E_list})
            if ng < best_ng:
                best_inner, best_ng = cand, ng

    lines = []
    if best_inner is not None and best_ng * 2 <= T:
        ovars = [k for k in active if k != best_inner]
        grouped = defaultdict(list)
        for t_idx, row in enumerate(E_arr.tolist()):
            grouped[tuple(row[k] for k in ovars)].append((row[best_inner], t_idx))
        keys = sorted(grouped)
        c_re, c_im, iexps, oexps, offs = [], [], [], [], [0]
        for key in keys:
            oexps.extend(key)
            for ie, t_idx in sorted(grouped[key]):
                iexps.append(str(ie))
                for d in range(D):
                    c_re.append(_hex_f(W_re[t_idx, d]))
                    if is_c:
                        c_im.append(_hex_f(W_im[t_idx, d]))
            offs.append(len(iexps))
        lines.append(f'DATA double {name}_re[] = {{{",".join(c_re)}}};')
        if is_c:
            lines.append(f'DATA double {name}_im[] = {{{",".join(c_im)}}};')
        lines.append(f'DATA {exp_type} {name}_ie[] = {{{",".join(iexps)}}};')
        lines.append(f'DATA {exp_type} {name}_oe[] = {{{",".join(map(str, oexps))}}};')
        lines.append(f'DATA int {name}_off[] = {{{",".join(map(str, offs))}}};')
        lines.append(f'FN void {name}(const {vt} *x, {out_sig}{sig_tail}) {{')
        for k in active:
            md = max_deg[k]
            lines.append(f'  {vt} p{k}[{md + 1}]; p{k}[0]={splat("1.0")}; for(int i=1;i<={md};++i) p{k}[i]=p{k}[i-1]*x[{k}];')
        if vec4:
            lines.append(f'  v4d tr[{D}];' + (f' v4d ti[{D}];' if is_c else ''))
            lines.append(f'  for (int d = 0; d < {d_bound}; ++d) {{ tr[d] = v4_splat(0.0);' + (' ti[d] = v4_splat(0.0);' if is_c else '') + ' }')
        else:
            lines.append(f'  double tr[{D}] = {{0.0}};')
            if is_c:
                lines.append(f'  double ti[{D}] = {{0.0}};')
        nv = len(ovars)
        fac = ' * '.join(f'p{k}[{name}_oe[g*{nv}+{j}]]' for j, k in enumerate(ovars))
        lines.append(f'  for (int g = 0; g < {len(keys)}; ++g) {{')
        if vec4:
            lines.append(f'    v4d sr[{D}];' + (f' v4d si[{D}];' if is_c else ''))
            lines.append(f'    for (int d = 0; d < {d_bound}; ++d) {{ sr[d] = v4_splat(0.0);' + (' si[d] = v4_splat(0.0);' if is_c else '') + ' }')
        else:
            lines.append(f'    double sr[{D}] = {{0.0}};')
            if is_c:
                lines.append(f'    double si[{D}] = {{0.0}};')
        lines.append(f'    for (int i = {name}_off[g]; i < {name}_off[g+1]; ++i) {{')
        lines.append(f'      const {vt} pv = p{best_inner}[{name}_ie[i]];')
        lines.append(f'      const double *cr = {name}_re + i * {D};')
        if vec4:
            if is_c:
                lines.append(f'      const double *ci = {name}_im + i * {D};')
                lines.append(f'      for (int d = 0; d < {d_bound}; ++d) {{ sr[d] += cr[d] * pv; si[d] += ci[d] * pv; }}')
            else:
                lines.append(f'      for (int d = 0; d < {d_bound}; ++d) sr[d] += cr[d] * pv;')
        elif is_c:
            lines.append(f'      const double *ci = {name}_im + i * {D};')
            lines.append(f'      for (int d = 0; d < {d_bound}; ++d) {{ sr[d] = fma(cr[d], pv, sr[d]); si[d] = fma(ci[d], pv, si[d]); }}')
        else:
            lines.append(f'      for (int d = 0; d < {d_bound}; ++d) sr[d] = fma(cr[d], pv, sr[d]);')
        lines.append('    }')
        lines.append(f'    const {vt} fac = {fac};')
        if vec4:
            if is_c:
                lines.append(f'    for (int d = 0; d < {d_bound}; ++d) {{ tr[d] += sr[d] * fac; ti[d] += si[d] * fac; }}')
            else:
                lines.append(f'    for (int d = 0; d < {d_bound}; ++d) tr[d] += sr[d] * fac;')
        elif is_c:
            lines.append(f'    for (int d = 0; d < {d_bound}; ++d) {{ tr[d] = fma(sr[d], fac, tr[d]); ti[d] = fma(si[d], fac, ti[d]); }}')
        else:
            lines.append(f'    for (int d = 0; d < {d_bound}; ++d) tr[d] = fma(sr[d], fac, tr[d]);')
        lines.append('  }')
        if vec4:
            if is_c:
                lines.append(f'  for (int d = 0; d < {d_bound}; ++d) {{ out_r[d] = tr[d]; out_i[d] = ti[d]; }}')
            else:
                lines.append(f'  for (int d = 0; d < {d_bound}; ++d) out_r[d] = tr[d];')
        elif is_c:
            lines.append(f'  for (int d = 0; d < {d_bound}; ++d) out[d] = complex_t(tr[d], ti[d]);')
        else:
            lines.append(f'  for (int d = 0; d < {d_bound}; ++d) out[d] = tr[d];')
        lines.append('}')
        return '\n'.join(lines)

    # Flat table mode
    order = sorted(range(T), key=lambda t_idx: tuple(int(E_arr[t_idx, k]) for k in active))
    c_re, c_im, exps = [], [], []
    for t_idx in order:
        for k in active:
            exps.append(str(int(E_arr[t_idx, k])))
        for d in range(D):
            c_re.append(_hex_f(W_re[t_idx, d]))
            if is_c:
                c_im.append(_hex_f(W_im[t_idx, d]))
    lines.append(f'DATA double {name}_re[] = {{{",".join(c_re)}}};')
    if is_c:
        lines.append(f'DATA double {name}_im[] = {{{",".join(c_im)}}};')
    lines.append(f'DATA {exp_type} {name}_e[] = {{{",".join(exps)}}};')
    lines.append(f'FN void {name}(const {vt} *x, {out_sig}{sig_tail}) {{')
    for k in active:
        md = max_deg[k]
        lines.append(f'  {vt} p{k}[{md + 1}]; p{k}[0]={splat("1.0")}; for(int i=1;i<={md};++i) p{k}[i]=p{k}[i-1]*x[{k}];')
    if vec4:
        lines.append(f'  v4d tr[{D}];' + (f' v4d ti[{D}];' if is_c else ''))
        lines.append(f'  for (int d = 0; d < {d_bound}; ++d) {{ tr[d] = v4_splat(0.0);' + (' ti[d] = v4_splat(0.0);' if is_c else '') + ' }')
    else:
        lines.append(f'  double tr[{D}] = {{0.0}};')
        if is_c:
            lines.append(f'  double ti[{D}] = {{0.0}};')
    na = len(active)
    fac = ' * '.join(f'p{k}[e[{j}]]' for j, k in enumerate(active))
    lines.append(f'  for (int i = 0; i < {T}; ++i) {{')
    lines.append(f'    const {exp_type} *e = {name}_e + i * {na};')
    lines.append(f'    const {vt} fac = {fac};')
    lines.append(f'    const double *cr = {name}_re + i * {D};')
    if vec4:
        if is_c:
            lines.append(f'    const double *ci = {name}_im + i * {D};')
            lines.append(f'    for (int d = 0; d < {d_bound}; ++d) {{ tr[d] += cr[d] * fac; ti[d] += ci[d] * fac; }}')
        else:
            lines.append(f'    for (int d = 0; d < {d_bound}; ++d) tr[d] += cr[d] * fac;')
    elif is_c:
        lines.append(f'    const double *ci = {name}_im + i * {D};')
        lines.append(f'    for (int d = 0; d < {d_bound}; ++d) {{ tr[d] = fma(cr[d], fac, tr[d]); ti[d] = fma(ci[d], fac, ti[d]); }}')
    else:
        lines.append(f'    for (int d = 0; d < {d_bound}; ++d) tr[d] = fma(cr[d], fac, tr[d]);')
    lines.append('  }')
    if vec4:
        if is_c:
            lines.append(f'  for (int d = 0; d < {d_bound}; ++d) {{ out_r[d] = tr[d]; out_i[d] = ti[d]; }}')
        else:
            lines.append(f'  for (int d = 0; d < {d_bound}; ++d) out_r[d] = tr[d];')
    elif is_c:
        lines.append(f'  for (int d = 0; d < {d_bound}; ++d) out[d] = complex_t(tr[d], ti[d]);')
    else:
        lines.append(f'  for (int d = 0; d < {d_bound}; ++d) out[d] = tr[d];')
    lines.append('}')
    return '\n'.join(lines)


def emit_runtime_bucket_evaluator(name, E_arr, W_re, W_im, dimension, buckets, *, dynamic_dlim=False, vec4=False):
    """Emit a single function evaluating all active z-buckets with shared coordinate powers.

    buckets: list of (zi, zm, row_indices_array).
    Writes into `bkt_re[zm][d]` (and `bkt_im[zm][d]` if W_im is not None).
    """
    vt = 'v4d' if vec4 else 'double'
    splat = (lambda s: f'v4_splat({s})') if vec4 else (lambda s: s)
    is_c = W_im is not None
    D = W_re.shape[1]
    d_bound = 'dlim' if dynamic_dlim else str(D)
    sig_dlim = ', int dlim' if dynamic_dlim else ''
    if is_c:
        bkt_params = f'{vt} (*bkt_re)[{D}], {vt} (*bkt_im)[{D}]'
    else:
        bkt_params = f'{vt} (*bkt_re)[{D}]'

    all_rows = [int(r) for _, _, idxs in buckets for r in idxs]
    if not all_rows:
        return f'INLINE void {name}(const {vt} *x, const unsigned char *zu, {bkt_params}{sig_dlim}) {{ (void)x; (void)zu; (void)bkt_re;' + (' (void)bkt_im;' if is_c else '') + (' (void)dlim;' if dynamic_dlim else '') + ' }'

    E_used = E_arr[all_rows]
    max_deg = [int(E_used[:, k].max()) for k in range(dimension)]
    active = [k for k in range(dimension) if max_deg[k] > 0]
    exp_type = 'unsigned char' if (max(max_deg) if max_deg else 0) <= 255 else 'unsigned short'

    data_lines = []
    body_lines = [f'FN void {name}(const {vt} *x, const unsigned char *zu, {bkt_params}{sig_dlim}) {{']
    if not active:
        body_lines.append('  (void)x;')
    for k in active:
        md = max_deg[k]
        if md == 1:
            body_lines.append(f'  const {vt} p{k}[2] = {{{splat("1.0")}, x[{k}]}};')
        elif md == 2:
            body_lines.append(f'  const {vt} p{k}[3] = {{{splat("1.0")}, x[{k}], x[{k}]*x[{k}]}};')
        else:
            body_lines.append(f'  {vt} p{k}[{md + 1}]; p{k}[0]={splat("1.0")}; for(int i=1;i<={md};++i) p{k}[i]=p{k}[i-1]*x[{k}];')

    for zi, zm, idx_z in buckets:
        Ek = E_arr[idx_z]
        Wrk = W_re[idx_z]
        Wik = W_im[idx_z] if is_c else None
        T = len(idx_z)
        b_active = [k for k in active if Ek[:, k].any()]
        body_lines.append(f'  if (zu[{zi}]) {{')
        body_lines.append(f'    {vt} *br = bkt_re[{zm}];' + (f' {vt} *bi = bkt_im[{zm}];' if is_c else ''))
        if not b_active:
            sr = Wrk.sum(axis=0)
            si = Wik.sum(axis=0) if is_c else None
            for d in range(D):
                guard = f'if ({d} < dlim) ' if dynamic_dlim else ''
                if sr[d] != 0.0:
                    body_lines.append(f'    {guard}br[{d}] = {splat(_hex_f(sr[d]))};')
                if is_c and si[d] != 0.0:
                    body_lines.append(f'    {guard}bi[{d}] = {splat(_hex_f(si[d]))};')
            body_lines.append('  }')
            continue

        # Small bucket: unroll monomials directly without table indirection!
        if T <= 4:
            for t_i in range(T):
                fac_parts = [f'p{k}[{int(Ek[t_i, k])}]' for k in b_active if Ek[t_i, k] > 0]
                fac_expr = ' * '.join(fac_parts) if fac_parts else splat('1.0')
                body_lines.append(f'    {{ const {vt} f = {fac_expr};')
                for d in range(D):
                    guard = f'if ({d} < dlim) ' if dynamic_dlim else ''
                    vr = float(Wrk[t_i, d])
                    if vr != 0.0:
                        if vec4:
                            body_lines.append(f'      {guard}br[{d}] += {_hex_f(vr)} * f;')
                        else:
                            body_lines.append(f'      {guard}br[{d}] = fma({_hex_f(vr)}, f, br[{d}]);')
                    if is_c:
                        vi = float(Wik[t_i, d])
                        if vi != 0.0:
                            if vec4:
                                body_lines.append(f'      {guard}bi[{d}] += {_hex_f(vi)} * f;')
                            else:
                                body_lines.append(f'      {guard}bi[{d}] = fma({_hex_f(vi)}, f, bi[{d}]);')
                body_lines.append('    }')
            body_lines.append('  }')
            continue

        bname = f'{name}_z{zi}'
        best_inner, best_ng = None, T
        if len(b_active) >= 2:
            E_list = Ek.tolist()
            for cand in b_active:
                ovars = [k for k in b_active if k != cand]
                ng = len({tuple(row[k] for k in ovars) for row in E_list})
                if ng < best_ng:
                    best_inner, best_ng = cand, ng

        if best_inner is not None and best_ng * 2 <= T:
            ovars = [k for k in b_active if k != best_inner]
            grouped = defaultdict(list)
            for t_i, row in enumerate(Ek.tolist()):
                grouped[tuple(row[k] for k in ovars)].append((row[best_inner], t_i))
            keys = sorted(grouped)
            c_re, c_im, iexps, oexps, offs = [], [], [], [], [0]
            for key in keys:
                oexps.extend(key)
                for ie, t_i in sorted(grouped[key]):
                    iexps.append(str(ie))
                    for d in range(D):
                        c_re.append(_hex_f(Wrk[t_i, d]))
                        if is_c:
                            c_im.append(_hex_f(Wik[t_i, d]))
                offs.append(len(iexps))
            data_lines.append(f'DATA double {bname}_re[] = {{{",".join(c_re)}}};')
            if is_c:
                data_lines.append(f'DATA double {bname}_im[] = {{{",".join(c_im)}}};')
            data_lines.append(f'DATA {exp_type} {bname}_ie[] = {{{",".join(iexps)}}};')
            data_lines.append(f'DATA {exp_type} {bname}_oe[] = {{{",".join(map(str, oexps))}}};')
            data_lines.append(f'DATA int {bname}_off[] = {{{",".join(map(str, offs))}}};')
            nv = len(ovars)
            fac = ' * '.join(f'p{k}[{bname}_oe[g*{nv}+{j}]]' for j, k in enumerate(ovars))
            body_lines.append(f'    for (int g = 0; g < {len(keys)}; ++g) {{')
            if vec4:
                body_lines.append(f'      v4d sr[{D}];' + (f' v4d si[{D}];' if is_c else ''))
                if is_c:
                    body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) {{ sr[d] = v4_splat(0.0); si[d] = v4_splat(0.0); }}')
                else:
                    body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) sr[d] = v4_splat(0.0);')
            else:
                body_lines.append(f'      double sr[{D}] = {{0.0}};' + (f' double si[{D}] = {{0.0}};' if is_c else ''))
            body_lines.append(f'      for (int i = {bname}_off[g]; i < {bname}_off[g+1]; ++i) {{')
            body_lines.append(f'        const {vt} pv = p{best_inner}[{bname}_ie[i]];')
            body_lines.append(f'        const double *cr = {bname}_re + i * {D};' + (f' const double *ci = {bname}_im + i * {D};' if is_c else ''))
            if vec4:
                if is_c:
                    body_lines.append(f'        for (int d = 0; d < {d_bound}; ++d) {{ sr[d] += cr[d] * pv; si[d] += ci[d] * pv; }}')
                else:
                    body_lines.append(f'        for (int d = 0; d < {d_bound}; ++d) sr[d] += cr[d] * pv;')
            elif is_c:
                body_lines.append(f'        for (int d = 0; d < {d_bound}; ++d) {{ sr[d] = fma(cr[d], pv, sr[d]); si[d] = fma(ci[d], pv, si[d]); }}')
            else:
                body_lines.append(f'        for (int d = 0; d < {d_bound}; ++d) sr[d] = fma(cr[d], pv, sr[d]);')
            body_lines.append('      }')
            body_lines.append(f'      const {vt} fac = {fac};')
            if vec4:
                if is_c:
                    body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) {{ br[d] += sr[d] * fac; bi[d] += si[d] * fac; }}')
                else:
                    body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) br[d] += sr[d] * fac;')
            elif is_c:
                body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) {{ br[d] = fma(sr[d], fac, br[d]); bi[d] = fma(si[d], fac, bi[d]); }}')
            else:
                body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) br[d] = fma(sr[d], fac, br[d]);')
            body_lines.append('    }')
        else:
            order = sorted(range(T), key=lambda t_i: tuple(int(Ek[t_i, k]) for k in b_active))
            c_re, c_im, exps = [], [], []
            for t_i in order:
                for k in b_active:
                    exps.append(str(int(Ek[t_i, k])))
                for d in range(D):
                    c_re.append(_hex_f(Wrk[t_i, d]))
                    if is_c:
                        c_im.append(_hex_f(Wik[t_i, d]))
            data_lines.append(f'DATA double {bname}_re[] = {{{",".join(c_re)}}};')
            if is_c:
                data_lines.append(f'DATA double {bname}_im[] = {{{",".join(c_im)}}};')
            data_lines.append(f'DATA {exp_type} {bname}_e[] = {{{",".join(exps)}}};')
            na = len(b_active)
            fac = ' * '.join(f'p{k}[e[{j}]]' for j, k in enumerate(b_active))
            body_lines.append(f'    for (int i = 0; i < {T}; ++i) {{')
            body_lines.append(f'      const {exp_type} *e = {bname}_e + i * {na};')
            body_lines.append(f'      const {vt} fac = {fac};')
            body_lines.append(f'      const double *cr = {bname}_re + i * {D};' + (f' const double *ci = {bname}_im + i * {D};' if is_c else ''))
            if vec4:
                if is_c:
                    body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) {{ br[d] += cr[d] * fac; bi[d] += ci[d] * fac; }}')
                else:
                    body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) br[d] += cr[d] * fac;')
            elif is_c:
                body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) {{ br[d] = fma(cr[d], fac, br[d]); bi[d] = fma(ci[d], fac, bi[d]); }}')
            else:
                body_lines.append(f'      for (int d = 0; d < {d_bound}; ++d) br[d] = fma(cr[d], fac, br[d]);')
            body_lines.append('    }')
        body_lines.append('  }')

    body_lines.append('}')
    return '\n'.join(data_lines + body_lines)


def emit_runtime_vector_polynomial_multijet(name, E_arr, W_re, W_im, dimension, diff_vars, max_orders, *, vec4=False):
    """Emit multi-index Taylor jets for D polynomials sharing monomials E_arr.
    When vec4=True: real uses `(const v4d *x, v4d (*out_r)[J])`, complex adds `v4d (*out_i)[J]`."""
    import itertools

    vt = 'v4d' if vec4 else 'double'
    splat = (lambda s: f'v4_splat({s})') if vec4 else (lambda s: s)
    diff_vars = tuple(int(h) for h in diff_vars)
    max_orders = tuple(int(k) for k in max_orders)
    nd = len(diff_vars)
    p_list = list(itertools.product(*(range(k + 1) for k in max_orders)))
    J = len(p_list)
    is_c = W_im is not None
    ctype = 'complex_t' if is_c else 'double'
    zero_val = 'complex_t(0.0,0.0)' if is_c else '0.0'
    T = len(E_arr)
    D = W_re.shape[1]
    out_sig = (f'v4d (*out_r)[{J}], v4d (*out_i)[{J}]' if is_c else f'v4d (*out_r)[{J}]') if vec4 else f'{ctype} (*out)[{J}]'

    if T == 0:
        if vec4:
            zb = (f'for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) {{ out_r[d][q] = v4_splat(0.0); out_i[d][q] = v4_splat(0.0); }}'
                  if is_c else f'for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) out_r[d][q] = v4_splat(0.0);')
            return f'INLINE void {name}(const v4d *x, {out_sig}) {{ (void)x; {zb} }}'
        return (
            f'INLINE void {name}(const double *x, {ctype} (*out)[{J}]) {{ (void)x; '
            f'for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) out[d][q] = {zero_val}; }}'
        )

    max_deg = [int(E_arr[:, k].max()) for k in range(dimension)]
    if all(max_deg[h] == 0 for h in diff_vars):
        s_name = name + '_s'
        scalar_code = emit_runtime_vector_polynomial(s_name, E_arr, W_re, W_im, dimension, vec4=vec4)
        lines = [scalar_code, f'INLINE void {name}(const {vt} *x, {out_sig}) {{']
        if vec4:
            if is_c:
                lines.append(f'  v4d tr[{D}], ti[{D}]; {s_name}(x, tr, ti);')
                lines.append(f'  for (int d = 0; d < {D}; ++d) {{ out_r[d][0] = tr[d]; out_i[d][0] = ti[d]; for (int q = 1; q < {J}; ++q) {{ out_r[d][q] = v4_splat(0.0); out_i[d][q] = v4_splat(0.0); }} }}')
            else:
                lines.append(f'  v4d tr[{D}]; {s_name}(x, tr);')
                lines.append(f'  for (int d = 0; d < {D}; ++d) {{ out_r[d][0] = tr[d]; for (int q = 1; q < {J}; ++q) out_r[d][q] = v4_splat(0.0); }}')
        else:
            lines.append(f'  {ctype} tmp[{D}]; {s_name}(x, tmp);')
            lines.append(f'  for (int d = 0; d < {D}; ++d) {{ out[d][0] = tmp[d]; for (int q = 1; q < {J}; ++q) out[d][q] = {zero_val}; }}')
        lines.append('}')
        return '\n'.join(lines)

    diff_set = set(diff_vars)
    active = [k for k in range(dimension) if max_deg[k] > 0]
    ovars = [k for k in active if k not in diff_set]
    exp_type = 'unsigned char' if max(max_deg) <= 255 else 'unsigned short'

    grouped = defaultdict(list)
    for t_idx, row in enumerate(E_arr.tolist()):
        okey = tuple(row[k] for k in ovars)
        grouped[okey].append((tuple(row[h] for h in diff_vars), t_idx))
    keys = sorted(grouped)
    c_re, c_im, iexps, oexps, offs = [], [], [], [], [0]
    for key in keys:
        oexps.extend(key)
        for dtup, t_idx in sorted(grouped[key]):
            iexps.extend(str(v) for v in dtup)
            for d in range(D):
                c_re.append(_hex_f(W_re[t_idx, d]))
                if is_c:
                    c_im.append(_hex_f(W_im[t_idx, d]))
        offs.append(len(iexps) // nd)

    lines = [f'DATA double {name}_re[] = {{{",".join(c_re)}}};']
    if is_c:
        lines.append(f'DATA double {name}_im[] = {{{",".join(c_im)}}};')
    lines.append(f'DATA {exp_type} {name}_ie[] = {{{",".join(iexps)}}};')
    if ovars:
        lines.append(f'DATA {exp_type} {name}_oe[] = {{{",".join(map(str, oexps))}}};')
        lines.append(f'DATA int {name}_off[] = {{{",".join(map(str, offs))}}};')

    lines.append(f'FN void {name}(const {vt} *x, {out_sig}) {{')
    for k in active:
        md = max_deg[k]
        lines.append(f'  {vt} p{k}[{md + 1}]; p{k}[0]={splat("1.0")}; for(int i=1;i<={md};++i) p{k}[i]=p{k}[i-1]*x[{k}];')
    if vec4:
        lines.append(f'  v4d tr[{D}][{J}];' + (f' v4d ti[{D}][{J}];' if is_c else ''))
        lines.append(f'  for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) {{ tr[d][q] = v4_splat(0.0);' + (' ti[d][q] = v4_splat(0.0);' if is_c else '') + ' }')
    else:
        lines.append(f'  double tr[{D}][{J}] = {{{{0.0}}}};')
        if is_c:
            lines.append(f'  double ti[{D}][{J}] = {{{{0.0}}}};')

    def emit_term_body(indent, target_r, target_i, idx_var):
        out_l = []
        for t, h in enumerate(diff_vars):
            kt = max_orders[t]
            if max_deg[h] == 0:
                if vec4:
                    out_l.append(f'{indent}v4d w{t}[{kt + 1}]; w{t}[0] = v4_splat(1.0);' + ''.join(f' w{t}[{q}] = v4_splat(0.0);' for q in range(1, kt + 1)))
                else:
                    out_l.append(f'{indent}double w{t}[{kt + 1}] = {{1.0{", 0.0" * kt}}};')
            else:
                out_l.append(f'{indent}const int d{t} = {name}_ie[{idx_var} * {nd} + {t}];')
                if vec4:
                    out_l.append(f'{indent}v4d w{t}[{kt + 1}]; w{t}[0] = p{h}[d{t}];' + ''.join(f' w{t}[{q}] = v4_splat(0.0);' for q in range(1, kt + 1)))
                else:
                    out_l.append(f'{indent}double w{t}[{kt + 1}] = {{0.0}}; w{t}[0] = p{h}[d{t}];')
                if kt >= 1:
                    out_l.append(f'{indent}if (d{t} >= 1) {{ double b = double(d{t}); w{t}[1] = b * p{h}[d{t} - 1];')
                    for q in range(2, kt + 1):
                        out_l.append(f'{indent}  if (d{t} >= {q}) {{ b *= double(d{t} - {q - 1}) * {float(1.0 / q).hex()}; w{t}[{q}] = b * p{h}[d{t} - {q}];')
                    out_l.append(f'{indent}' + '}' * kt)
        if nd == 1:
            wp_name = 'w0'
        else:
            wp_vals = ', '.join(' * '.join(f'w{t}[{p[t]}]' for t in range(nd)) for p in p_list)
            out_l.append(f'{indent}const {vt} wp[{J}] = {{{wp_vals}}};')
            wp_name = 'wp'
        out_l.append(f'{indent}const double *cr = {name}_re + {idx_var} * {D};')
        if vec4:
            if is_c:
                out_l.append(f'{indent}const double *ci = {name}_im + {idx_var} * {D};')
                out_l.append(f'{indent}for (int d = 0; d < {D}; ++d) {{ const double vr = cr[d], vi = ci[d];')
                out_l.append(f'{indent}  for (int q = 0; q < {J}; ++q) {{ {target_r}[d][q] += vr * {wp_name}[q]; {target_i}[d][q] += vi * {wp_name}[q]; }} }}')
            else:
                out_l.append(f'{indent}for (int d = 0; d < {D}; ++d) {{ const double vr = cr[d];')
                out_l.append(f'{indent}  for (int q = 0; q < {J}; ++q) {target_r}[d][q] += vr * {wp_name}[q]; }}')
        elif is_c:
            out_l.append(f'{indent}const double *ci = {name}_im + {idx_var} * {D};')
            out_l.append(f'{indent}for (int d = 0; d < {D}; ++d) {{ const double vr = cr[d], vi = ci[d];')
            out_l.append(f'{indent}  for (int q = 0; q < {J}; ++q) {{ {target_r}[d][q] = fma(vr, {wp_name}[q], {target_r}[d][q]); {target_i}[d][q] = fma(vi, {wp_name}[q], {target_i}[d][q]); }} }}')
        else:
            out_l.append(f'{indent}for (int d = 0; d < {D}; ++d) {{ const double vr = cr[d];')
            out_l.append(f'{indent}  for (int q = 0; q < {J}; ++q) {target_r}[d][q] = fma(vr, {wp_name}[q], {target_r}[d][q]); }}')
        return out_l

    if not ovars:
        lines.append(f'  for (int i = 0; i < {offs[-1]}; ++i) {{')
        lines.extend(emit_term_body('    ', 'tr', 'ti', 'i'))
        lines.append('  }')
    else:
        nv = len(ovars)
        fac = ' * '.join(f'p{k}[{name}_oe[g*{nv}+{j}]]' for j, k in enumerate(ovars))
        lines.append(f'  for (int g = 0; g < {len(keys)}; ++g) {{')
        if vec4:
            lines.append(f'    v4d sr[{D}][{J}];' + (f' v4d si[{D}][{J}];' if is_c else ''))
            lines.append(f'    for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) {{ sr[d][q] = v4_splat(0.0);' + (' si[d][q] = v4_splat(0.0);' if is_c else '') + ' }')
        else:
            lines.append(f'    double sr[{D}][{J}] = {{{{0.0}}}};')
            if is_c:
                lines.append(f'    double si[{D}][{J}] = {{{{0.0}}}};')
        lines.append(f'    for (int i = {name}_off[g]; i < {name}_off[g+1]; ++i) {{')
        lines.extend(emit_term_body('      ', 'sr', 'si', 'i'))
        lines.append('    }')
        lines.append(f'    const {vt} fac = {fac};')
        if vec4:
            if is_c:
                lines.append(f'    for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) {{ tr[d][q] += sr[d][q] * fac; ti[d][q] += si[d][q] * fac; }}')
            else:
                lines.append(f'    for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) tr[d][q] += sr[d][q] * fac;')
        elif is_c:
            lines.append(f'    for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) {{ tr[d][q] = fma(sr[d][q], fac, tr[d][q]); ti[d][q] = fma(si[d][q], fac, ti[d][q]); }}')
        else:
            lines.append(f'    for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) tr[d][q] = fma(sr[d][q], fac, tr[d][q]);')
        lines.append('  }')

    if vec4:
        if is_c:
            lines.append(f'  for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) {{ out_r[d][q] = tr[d][q]; out_i[d][q] = ti[d][q]; }}')
        else:
            lines.append(f'  for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) out_r[d][q] = tr[d][q];')
    elif is_c:
        lines.append(f'  for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) out[d][q] = complex_t(tr[d][q], ti[d][q]);')
    else:
        lines.append(f'  for (int d = 0; d < {D}; ++d) for (int q = 0; q < {J}; ++q) out[d][q] = tr[d][q];')
    lines.append('}')
    return '\n'.join(lines)
