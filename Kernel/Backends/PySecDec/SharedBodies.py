"""Share generated kernels and install the distributed sum evaluator."""
import asyncio
from collections import defaultdict
from functools import lru_cache
from pathlib import Path
import json

import numpy as np


def group_bodies(items, regulators, lowest_order):
    bodies = defaultdict(list)
    for index, item in enumerate(items):
        key = (tuple(item["variables"]), tuple(map(tuple, item["polynomials"])),
               item["contour"], item["numerator"])
        bodies[key].append((index, item))

    @lru_cache(maxsize=None)
    def leading_orders(prefactor):
        return tuple(lowest_order(prefactor, regulator) for regulator in regulators)

    groups = []
    for body in bodies.values():
        if len(body) == 1:
            groups.append(body)
            continue
        by_order = defaultdict(list)
        for pair in body:
            by_order[leading_orders(pair[1]["prefactor"])].append(pair)
        groups.extend(by_order.values())
    return sorted(groups, key=lambda group: group[0][0])


def write_prefactors(maker, description, prefactors):
    """Expand each prefactor with the same truncation as its separate package."""
    if not prefactors:
        return
    orders = description["prefactor_highest_orders"]
    regulators = description["regulators"]
    expanded = {}
    for prefactor in dict.fromkeys(prefactors):
        series = maker.expand_ginac(prefactor, regulators, orders).denest()
        expanded[prefactor] = [
            {"regulator_powers": list(map(int, powers)),
             "coefficient": str(value).replace(" ", "")}
            for powers, value in zip(series.expolist, series.coeffs)
        ]
    description["additional_prefactors"] = [expanded[p] for p in prefactors]
    name = description["name"]
    (Path(name) / "disteval" / f"{name}.json").write_text(json.dumps(description))


def add_weights(split, sympify, orders, shared_weights, ampid, kernel2idx,
                info, coefficient, parameters, regulators, requested_orders):
    additional = info.get("additional_prefactors")
    args = (coefficient, parameters, regulators, requested_orders)
    split(orders, ampid, kernel2idx, info, *args,
          scale_weights=shared_weights if additional else None)
    for prefactor in additional or ():
        values = {tuple(term["regulator_powers"]):
                  complex(sympify(term["coefficient"]).subs(parameters))
                  for term in prefactor}
        split(orders, ampid, kernel2idx, dict(info, expanded_prefactor_value=values),
              *args, scale_weights=shared_weights)


def scale_matrix(weights, orders, shared_weights):
    scale = np.abs(weights)
    for index, order in enumerate(orders):
        for column, value in shared_weights.get(order, {}).items():
            scale[index, column] = value
    return scale


def refine_lattice_sizes(current, proposed):
    # Avoid recomputing small increments while a larger refinement is pending.
    # When only small increments remain, let the lattice table round them up.
    large = proposed >= 2 * current
    improving = large if np.any(large) else proposed > current
    return np.where(improving, proposed, current)


def kernel_shift_generators(count, seed=0):
    # The weighted variance sums independent kernel variances.
    return [np.random.RandomState(np.random.SeedSequence([seed, index]).generate_state(4))
            for index in range(count)]


async def drain_with_progress(scheduler, log):
    running = asyncio.create_task(scheduler.drain())
    try:
        while not running.done():
            done, _ = await asyncio.wait({running}, timeout=30)
            if not done:
                log(f"{scheduler.npending} requests remain in this batch")
        await running
    finally:
        if not running.done():
            running.cancel()
            await asyncio.gather(running, return_exceptions=True)


def require_accuracy(orders, values, variance, scales, relative_errors):
    with np.errstate(invalid="ignore"):
        error = np.sqrt(np.real(variance) + np.imag(variance))
    # Use the same positive floor as the lattice allocator.
    tolerance = np.maximum(scales * relative_errors, np.sqrt(np.finfo(float).tiny))
    failed = ~(np.isfinite(values) & np.isfinite(scales) & (scales >= 0) &
               np.isfinite(error) & (error <= tolerance))
    if np.any(failed):
        indices = np.flatnonzero(failed)
        examples = ", ".join(
            f"{orders[index]}: error {error[index]:.6g}, target {tolerance[index]:.6g}"
            for index in indices[:5]
        )
        raise ArithmeticError(
            f"Distributed integration missed the accuracy target for {len(indices)} "
            f"of {len(orders)} Laurent coefficients. {examples}"
        )


def install_evaluation(disteval):
    source = Path(disteval.__file__).read_text()
    split = source[source.index("def split_integral_into_orders("):
                   source.index("def parse_array_shorthand(")]
    # Accumulate the weights coherently for the sum and its variance. The
    # accuracy scale still counts the magnitude of each original term.
    split = split.replace("requested_orders):", "requested_orders, *, scale_weights=None):", 1).replace(
        '                orders.setdefault(key, np.zeros(len(kernel2idx), dtype=np.complex128))',
        '                if key not in orders:\n'
        '                    orders[key] = np.zeros(len(kernel2idx), dtype=np.complex128)').replace(
        '                    orders[key][kernel2idx[info["name"], k]] += coef',
        '                    idx = kernel2idx[info["name"], k]\n'
        '                    orders[key][idx] += coef\n'
        '                    if scale_weights is not None:\n'
        '                        row = scale_weights.setdefault(key, {})\n'
        '                        row[idx] = row.get(idx, 0.0) + abs(coef)')
    evaluate = source[source.index("async def do_eval("):source.index("async def clear_eval(")]
    evaluate = evaluate.replace("    ap2coeffs = {}", "    shared_weights = {}\n    ap2coeffs = {}", 1).replace(
        '            split_integral_into_orders(ap2coeffs, a, kernel2idx, infos[t["integral"]], br_coef, valuemap_int, sp_regulators, requested_orders)',
        '            add_body_weights(split_integral_into_orders, sp.sympify, ap2coeffs, shared_weights, a, kernel2idx,\n'
        '                             infos[t["integral"]], br_coef, valuemap_int, sp_regulators, requested_orders)').replace(
        "    W = np.stack([w for w in ap2coeffs.values()])",
        "    W = np.stack(list(ap2coeffs.values()))\n"
        "    W_scale = body_scale_matrix(W, ap2coeffs, shared_weights)").replace(
        "    kern_rng = [np.random.RandomState(0) for fam, ker in kernel2idx.keys()]",
        "    kern_rng = kernel_shift_generators(len(kernel2idx))").replace(
        "amp_maxerr = np.maximum(epsabs, np.maximum(amp_absval, amp_abserr)*epsrel)",
        "amp_maxerr = np.maximum(np.maximum(W_scale @ np.abs(kern_val), amp_abserr)*epsrel, np.sqrt(np.finfo(float).tiny))").replace(
        "        toosmall = n < lattices*2\n        n[toosmall] = lattices[toosmall]\n        return n",
        "        return refine_lattice_sizes(lattices, n)").replace(
        "await asyncio.wait_for(par.drain(), timeout=tilldeadline)",
        "await asyncio.wait_for(drain_with_progress(par, log), timeout=tilldeadline)").replace(
        "    # Report the results\n    t4 = time.time()",
        "    require_accuracy(list(ap2coeffs), amp_val, amp_var, W_scale @ np.abs(kern_val), epsrel)\n"
        "    # Report the results\n    t4 = time.time()").replace(
        "for (a, p), val, var in sorted(zip(ap2coeffs.keys(), amp_val, amp_var))",
        "for (a, p), val, var, scale in sorted(zip(ap2coeffs.keys(), amp_val, amp_var, W_scale @ np.abs(kern_val)))").replace(
        "(np.sqrt(np.real(var)), np.sqrt(np.imag(var)))]\n                for (a, p), val, var, scale",
        "(np.sqrt(np.real(var)), np.sqrt(np.imag(var))), scale]\n                for (a, p), val, var, scale")
    disteval.add_body_weights = add_weights
    disteval.body_scale_matrix = scale_matrix
    disteval.refine_lattice_sizes = refine_lattice_sizes
    disteval.kernel_shift_generators = kernel_shift_generators
    disteval.drain_with_progress = drain_with_progress
    disteval.require_accuracy = require_accuracy
    exec(compile(split + evaluate, disteval.__file__, "exec"), disteval.__dict__)
