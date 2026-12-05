"""Numerical Laurent coefficients of affine powers with simple endpoint poles.

For singular variables J, choose S integrated analytically and R containing S.
The contribution has sign (-1)**len(R-S), the regular function at x_R=0,
the monomials outside S, and the ordered Laurent series of prod(1/b_j.r).
Only that last series is expanded symbolically.  The exponential of the sum
of logarithms is evaluated through small coefficient tables at sample points.
"""
import importlib
import itertools
import json
import math
from pathlib import Path

import numpy as np
import sympy as sp
from pySecDec import algebra as alg
from pySecDec.expansion import OrderError
from RegulatorSeries import expand_singular


def rational(c):
    if isinstance(c, (int, np.integer, sp.Rational)):
        return sp.Rational(int(c)) if isinstance(c, np.integer) else sp.Rational(c)
    if type(c) is alg.Polynomial and not c.expolist.any():
        return sum((rational(x) for x in c.coeffs), sp.Integer(0))
    if isinstance(c, alg._Expression):
        value=sp.sympify(str(c))
        if isinstance(value,sp.Rational):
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
    c = sp.Rational(c)
    return str(c.p) + '.0' if c.q == 1 else '(%s.0/%s.0)' % (c.p, c.q)


def horner(terms, dimension, k=0):
    if not terms:
        return '0.0'
    while k < dimension and all(e[k] == 0 for e, _ in terms):
        k += 1
    if k == dimension:
        return cnumber(sum((c for _, c in terms), sp.Integer(0)))
    groups = {}
    for e, c in terms:
        groups.setdefault(e[k], []).append((e, c))
    powers = sorted(groups, reverse=True)
    out = horner(groups[powers[0]], dimension, k+1)
    for high, low in zip(powers, powers[1:]):
        out = '(%s)*%s+(%s)' % (out, '*'.join(['x[%d]' % k]*(high-low)),
                                horner(groups[low], dimension, k+1))
    if powers[-1]:
        out = '(%s)*%s' % (out, '*'.join(['x[%d]' % k]*powers[-1]))
    return out


def process(env):
    n, regs = len(env['integration_variables']), env['regulators']
    m, sector = len(regs), env['sector']
    if env['contour_deformation_polynomial'] is not None:
        return None
    if str(env['this_primary_sector_remainder_expression']).strip() not in ('1', '+ (1)', '+ (1)*1'):
        return None
    products = [env['Jacobian'], *sector.cast, *sector.other]
    exponents = np.array([[sp.Integer(0)]*(m+1) for _ in range(n)], dtype=object)
    regular = []
    for prod in products:
        monomial, poly = prod.factors
        e = affine(monomial.exponent, regs)
        base, power = items(poly,n), affine(poly.exponent,regs)
        if e is None or base is None or power is None:
            return None
        for j in range(n):
            exponents[j] += int(monomial.expolist[0,j])*np.array(e, dtype=object)
        regular.append((base,power))
        # Monomial coefficients are not stripped by refactorize, so retain them.
        coeff = rational(monomial.coeffs[0])
        if coeff != 1:
            regular.append((((tuple([0]*n), coeff),), e))
    singular = [j for j,e in enumerate(exponents) if e[0] == -1]
    if any(e[0] < -1 for e in exponents):
        return None
    s = len(singular)
    required = env['required_orders']
    coefficients = []
    for mask in range(1 << s):
        factors = []
        for bit,j in enumerate(singular):
            if mask >> bit & 1:
                slope = sum((e*r for e,r in zip(exponents[j,1:],regs)),sp.Integer(0))
                p=alg.Polynomial.from_expression(slope,regs)
                factors.append(alg.ExponentiatedPolynomial(p.expolist,p.coeffs,-1,regs))
        if not factors:
            factors = [alg.Polynomial.from_expression(1,regs)]
        try:
            expanded = expand_singular(alg.Product(*factors), list(range(m)), required)
            coefficients.append([(tuple(map(int,e)), rational(c)) for e,c in
                                 zip(expanded.expolist,expanded.coeffs) if rational(c)])
        except OrderError:
            coefficients.append([])
    powers = [e for cs in coefficients for e,c in cs]
    if not powers:
        return None
    lowest = np.min(powers,axis=0)
    order_vectors = list(itertools.product(*(range(int(lo),int(hi)+1)
                         for lo,hi in zip(lowest,required))))
    names = {a:(env['sector_index'],'_'.join(map(str,a)).replace('-','n')) for a in order_vectors}
    model = dict(dimension=n, regulators=[str(r) for r in regs], singular=singular,
                 exponents=exponents.tolist(), regular=regular,
                 coefficients=coefficients, orders=order_vectors,
                 sector=env['sector_index'], name=env['name'])
    dest = Path(env['name'])/'runtime'
    dest.mkdir(exist_ok=True)
    emit(model,dest)
    (dest/('sector%d.json'%env['sector_index'])).write_text(json.dumps(model,default=str))
    print('runtime',env['name'],env['sector_index'],'singular',s,'orders',len(names),
          'pole coefficients',sum(map(len,coefficients)),flush=True)
    return np.minimum(env['lowest_orders'],lowest),set(),list(map(str,exponents[:,0])),names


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
    end = source.index('    # define symbols for the `other_polynomials',start)
    # Parsing already-numeric coefficients into an expression is unnecessary.
    prefix = source[start:end].replace('def _process_secondary_sector(', 'def _runtime_secondary_sector(').replace('Expression(coeff, symbols_polynomials_to_decompose)',
                     '(coeff if isinstance(coeff, (int, np.integer, sp.Number)) else Expression(coeff, symbols_polynomials_to_decompose))')
    # The input numerator has no symbolic polynomial-name references.
    prefix=prefix.replace('''    for replacement in replacements:
        for i, poly in enumerate(sector.other):
            poly = poly.replace(-1, replacement, remove=True)
            for j, coeff in enumerate(poly.coeffs):
                poly.coeffs[j] = coeff.simplify()
            sector.other[i] = poly
''','''    for i, poly in enumerate(sector.other):
        sector.other[i] = ExponentiatedPolynomial(poly.expolist[:, :-len(polynomial_names)],
            poly.coeffs, poly.exponent, list(poly.polysymbols)[:-len(polynomial_names)], copy=False)
''')
    prefix += '    return _runtime_process(locals())\n'
    prefix=prefix.replace('writing FORM files for sector','generating runtime coefficients for sector')
    maker._runtime_process = process
    exec(compile(prefix,maker.__file__,'exec'),maker.__dict__)
    maker._process_secondary_sector = route


def emit(model,dest):
    n,m = model['dimension'],len(model['regulators'])
    singular,regular,coefficients,orders = (model[k] for k in
                                          ('singular','regular','coefficients','orders'))
    count = 1 << len(singular)
    tag = 's%d'%model['sector']
    code = ['namespace %s {'%tag]
    poly_names = {}
    variants = []
    for terms,exponent in regular:
        dispatch = []
        for mask in range(count):
            kept = tuple((e,c) for e,c in terms if all(not e[j] for b,j in
                         enumerate(singular) if mask >> b & 1))
            if kept not in poly_names:
                name = 'p%d'%len(poly_names)
                poly_names[kept]=name
                body=horner(kept,n)
                code.append('%s double %s(const double *x) { return %s; }'%('FN' if len(body)>4000 else 'INLINE',name,body))
            dispatch.append(poly_names[kept])
        variants.append(dispatch)
    # The same restricted polynomial can occur at many R.  Evaluate it once
    # per sample point, and share its powers and logarithms across boundaries.
    powers,logs={},{}
    for dispatch,(_,e) in zip(variants,regular):
        for name in dispatch:
            if e[0] and (name,e[0]) not in powers:
                powers[name,e[0]]=len(powers)
            if any(e[1:]) and name not in logs:
                logs[name]=len(logs)
    for k,(dispatch,(_,e)) in enumerate(zip(variants,regular)):
        if e[0]:
            code.append('DATA unsigned int fp%d[] = {%s};'%(k,','.join(str(powers[name,e[0]]) for name in dispatch)))
        if any(e[1:]):
            code.append('DATA unsigned int lp%d[] = {%s};'%(k,','.join(str(logs[name]) for name in dispatch)))
    code.append('FN complex_t boundary(int mask,const complex_t*fp,const complex_t*lp,complex_t*L) {')
    code.append('complex_t f(1.0,0.0);')
    code.extend('L[%d]=complex_t(0.0,0.0);'%j for j in range(m))
    for k,(_,e) in enumerate(regular):
        if e[0]==1 and all(v==0 for v in e[1:]):
            code.append('complex_t p%dv=fp[fp%d[mask]]; if(p%dv==complex_t(0.0,0.0)) return complex_t(0.0,0.0); f*=p%dv;'%(k,k,k,k))
    for k,(_,e) in enumerate(regular):
        if e[0]==1 and all(v==0 for v in e[1:]):
            continue
        if e[0]:
            code.append('f*=fp[fp%d[mask]];'%k)
        if any(v!=0 for v in e[1:]):
            code.extend('L[%d]+=%s*lp[lp%d[mask]];'%(j,cnumber(v),k) for j,v in enumerate(e[1:]) if v)
    code.append('return f; }')
    # Group the small rational/exponential convolution by target order and S.
    table, offsets, degrees = [],[0],[0]*m
    for alpha in orders:
        for cs in coefficients:
            for c,w in cs:
                beta = tuple(a-b for a,b in zip(alpha,c))
                if min(beta)>=0:
                    table.append((w,beta))
                    degrees = [max(a,b) for a,b in zip(degrees,beta)]
            offsets.append(len(table))
    degree = max(degrees)
    code.append('struct Term { double w; unsigned int b[%d]; };'%m)
    code.append('DATA Term terms[] = {%s};'%(','.join('{%s,{%s}}'%(cnumber(w),','.join(map(str,b))) for w,b in table) or '{0.0,{0}}'))
    code.append('DATA int offsets[] = {%s};'%','.join(map(str,offsets)))
    rlist,roff=[],[0]
    for order in range(len(orders)):
        active=[S for S in range(count) if offsets[order*count+S]<offsets[order*count+S+1]]
        for R in range(count):
            if any(S&R==S for S in active) and not any(
                    e[0]==1 and not any(e[1:]) and not any(
                        all(not ex[j] for bit,j in enumerate(singular) if R>>bit&1)
                        for ex,c in terms)
                    for terms,e in regular):
                rlist.append(R)
        roff.append(len(rlist))
    code.append('DATA unsigned int rlist[] = {%s};'%(','.join(map(str,rlist)) or '0'))
    code.append('DATA int roff[] = {%s};'%','.join(map(str,roff)))
    used=[]
    integration_variables=[]
    for order,alpha in enumerate(orders):
        rs=rlist[roff[order]:roff[order+1]]
        used.extend([int(any(name==dispatch[R] for dispatch in variants for R in rs))
                     for name in poly_names.values()])
        support=set()
        for R in rs:
            restricted=[tuple((e,c) for e,c in terms if all(not e[j] for b,j in
                         enumerate(singular) if R>>b&1)) for terms,_ in regular]
            for S,cs in enumerate(coefficients):
                if S&R != S: continue
                for c,w in cs:
                    beta=tuple(a-b for a,b in zip(alpha,c))
                    if min(beta)<0: continue
                    removed={j for b,j in enumerate(singular) if S>>b&1}
                    for j,e in enumerate(model['exponents']):
                        if j not in removed and (e[0] or any(b*v for b,v in zip(beta,e[1:]))):
                            support.add(j)
                    for terms,(_,e) in zip(restricted,regular):
                        if e[0] or any(b*v for b,v in zip(beta,e[1:])):
                            support.update(j for ex,_ in terms for j,v in enumerate(ex) if v)
        integration_variables.append(sorted(support))
    model['integration_variables']=integration_variables
    code.append('DATA unsigned char pused[] = {%s};'%','.join(map(str,used)))
    code.append('FN complex_t evaluate(int order,const double*x) {')
    code.append('complex_t total(0.0,0.0);')
    code.append('if(roff[order]==roff[order+1]) return total;')
    code.append('double pv[%d]; complex_t fp[%d],lp[%d];'%(len(poly_names),max(1,len(powers)),max(1,len(logs))))
    code.extend('pv[%d]=pused[order*%d+%d]?%s(x):1.0;'%(i,len(poly_names),i,name) for i,name in enumerate(poly_names.values()))
    for (name,e),i in powers.items():
        p='pv[%d]'%int(name[1:])
        expression='complex_t(%s,0.0)'%p if e==1 else 'power(%s,%s)'%(p,cnumber(e))
        code.append('fp[%d]=pused[order*%d+%d]?%s:complex_t(1.0,0.0);'%(i,len(poly_names),int(name[1:]),expression))
    code.extend('lp[%d]=pused[order*%d+%d]?branchlog(pv[%d]):complex_t(0.0,0.0);'%(i,len(poly_names),int(name[1:]),int(name[1:])) for name,i in logs.items())
    code.append('double logx[%d]; for(int j=0;j<%d;++j) logx[j]=log(x[j]);'%(n,n))
    # Keep the nonsingular part common.  Building an entire 2**s array of
    # sample-dependent logarithms puts kilobytes in each CUDA thread's stack.
    # A pair needs only s short corrections, so calculate those in registers.
    code.append('double mono_base=1.0; complex_t ml_base[%d];'%m)
    code.extend('ml_base[%d]=complex_t(0.0,0.0);'%j for j in range(m))
    for j,e in enumerate(model['exponents']):
        if j in singular:
            code.append('double inv%d=1.0/x[%d];'%(j,j))
            continue
        if e[0]:
            code.append('mono_base*=pow(x[%d],%s);'%(j,cnumber(e[0])))
        code.extend('ml_base[%d]+=%s*logx[%d];'%(k,cnumber(v),j) for k,v in enumerate(e[1:]) if v)
    code.append('for(int ri=roff[order];ri<roff[order+1];++ri) { int R=rlist[ri]; complex_t L[%d]; complex_t f=boundary(R,fp,lp,L);'%m)
    code.append('for(int S=R;;S=(S-1)&R) { int z=order*%d+S; int begin=offsets[z],end=offsets[z+1]; if(begin<end) {'%count)
    code.append('double mono=mono_base; complex_t ml[%d];'%m)
    code.extend('ml[%d]=ml_base[%d];'%(j,j) for j in range(m))
    for bit,j in enumerate(singular):
        code.append('if(!(S & %d)) { mono*=inv%d;'%(1<<bit,j))
        code.extend('ml[%d]+=%s*logx[%d];'%(k,cnumber(v),j) for k,v in enumerate(model['exponents'][j][1:]) if v)
        code.append('}')
    code.append('complex_t powers[%d][%d];'%(m,degree+1))
    for j,d in enumerate(degrees):
        code.append('powers[%d][0]=complex_t(1.0,0.0);'%j)
        code.append('for(int k=1;k<=%d;++k) powers[%d][k]=powers[%d][k-1]*(L[%d]+ml[%d])/double(k);'%(d,j,j,j,j))
    code.append('complex_t c(0.0,0.0); for(int k=begin;k<end;++k) { complex_t t(terms[k].w,0.0);')
    code.extend('t*=powers[%d][terms[k].b[%d]];'%(j,j) for j in range(m))
    code.append('c+=t; } double sign=(POPCOUNT(unsigned(R^S))&1)?-1.0:1.0; total+=sign*mono*f*c; } if(S==0) break; } }')
    code.append('return total; }\n}')
    (dest/('sector%d.hpp'%model['sector'])).write_text('\n'.join(code)+'\n')
    model['table_terms']=len(table)
    print('runtime code',model['name'],model['sector'],'polynomials',len(poly_names),
          'terms',len(table),'degrees',degrees,flush=True)
