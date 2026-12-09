// Direct CSE + Horner C++17 compiler for pySecDec contourDeformation == 0 sectors.
//
// Reads a raw sector dump produced by write_integrand_fast.frm (after FORM
// performs only defineExpansion + insertCalI) and emits a single unity CPU
// translation unit distsrc/sector_<S>.cpp containing all orders of sector <S>.
//
// Usage: sector_compiler <input.raw> <output.cpp>

#include <algorithm>
#include <cassert>
#include <cctype>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <iostream>
#include <limits>
#include <map>
#include <sstream>
#include <string>
#include <string_view>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

namespace {

// ---------------------------------------------------------------------------
// Exact 128-bit rational with overflow detection (for exponents and @def folding)
// ---------------------------------------------------------------------------
struct Rat128 {
    bool valid = false;
    __int128 num = 0;
    __int128 den = 1;

    static __int128 abs128(__int128 x) { return x < 0 ? -x : x; }
    static __int128 gcd128(__int128 a, __int128 b) {
        a = abs128(a);
        b = abs128(b);
        while (b != 0) {
            __int128 t = a % b;
            a = b;
            b = t;
        }
        return a == 0 ? 1 : a;
    }
    static bool mul_overflow(__int128 a, __int128 b, __int128 &out) {
        return __builtin_mul_overflow(a, b, &out);
    }
    static bool add_overflow(__int128 a, __int128 b, __int128 &out) {
        return __builtin_add_overflow(a, b, &out);
    }

    static Rat128 from_int(int64_t v) { return {true, (__int128)v, 1}; }
    static Rat128 invalid() { return {false, 0, 1}; }

    void normalize() {
        if (!valid) return;
        if (den == 0) { valid = false; return; }
        if (den < 0) { num = -num; den = -den; }
        if (num == 0) { den = 1; return; }
        __int128 g = gcd128(num, den);
        num /= g;
        den /= g;
    }

    static Rat128 from_decimal(std::string_view s) {
        if (s.empty() || s.size() > 37) return invalid();
        __int128 v = 0;
        for (char c : s) {
            if (c < '0' || c > '9') return invalid();
            __int128 nv;
            if (mul_overflow(v, 10, nv) || add_overflow(nv, c - '0', v)) return invalid();
        }
        return {true, v, 1};
    }

    bool is_zero() const { return valid && num == 0; }
    bool is_one() const { return valid && num == 1 && den == 1; }
    bool is_int() const { return valid && den == 1; }
    bool fits_i64(int64_t &out) const {
        if (!is_int()) return false;
        if (num < std::numeric_limits<int64_t>::min() || num > std::numeric_limits<int64_t>::max())
            return false;
        out = (int64_t)num;
        return true;
    }
    double to_double() const { return (double)num / (double)den; }

    Rat128 neg() const {
        if (!valid) return invalid();
        return {true, -num, den};
    }
    static Rat128 add(Rat128 a, Rat128 b) {
        if (!a.valid || !b.valid) return invalid();
        __int128 g = gcd128(a.den, b.den);
        __int128 ad = a.den / g, bd = b.den / g;
        __int128 t1, t2, n, d;
        if (mul_overflow(a.num, bd, t1) || mul_overflow(b.num, ad, t2) ||
            add_overflow(t1, t2, n) || mul_overflow(ad, b.den, d))
            return invalid();
        Rat128 r{true, n, d};
        r.normalize();
        return r;
    }
    static Rat128 mul(Rat128 a, Rat128 b) {
        if (!a.valid || !b.valid) return invalid();
        if (a.num == 0 || b.num == 0) return from_int(0);
        __int128 g1 = gcd128(a.num, b.den);
        __int128 g2 = gcd128(b.num, a.den);
        __int128 n, d;
        if (mul_overflow(a.num / g1, b.num / g2, n) || mul_overflow(a.den / g2, b.den / g1, d))
            return invalid();
        Rat128 r{true, n, d};
        r.normalize();
        return r;
    }
    static Rat128 div(Rat128 a, Rat128 b) {
        if (!a.valid || !b.valid || b.num == 0) return invalid();
        Rat128 inv{true, b.den, b.num};
        inv.normalize();
        return mul(a, inv);
    }
};

// Safe decimal-string to double (handles >308-digit integers via scaling)
double parse_decimal_double(std::string_view s, int &exp10_shift) {
    exp10_shift = 0;
    if (s.size() <= 280) {
        std::string tmp(s);
        return std::strtod(tmp.c_str(), nullptr);
    }
    // Keep top 20 significant digits and track decimal shift
    size_t keep = 20;
    exp10_shift = (int)(s.size() - keep);
    std::string tmp(s.substr(0, keep));
    return std::strtod(tmp.c_str(), nullptr);
}

std::string fmt_double(double v) {
    if (v == 0.0) return "0.0";
    char buf[64];
    std::snprintf(buf, sizeof(buf), "%.17g", v);
    // Ensure it looks like a floating-point literal (not bare int)
    bool has_fp = false;
    for (char *p = buf; *p; ++p) {
        if (*p == '.' || *p == 'e' || *p == 'E') { has_fp = true; break; }
    }
    if (!has_fp) std::strcat(buf, ".0");
    return std::string(buf);
}

std::string fmt_hex_double(double v) {
    if (v == 0.0) return "0.0";
    char buf[64];
    std::snprintf(buf, sizeof(buf), "%a", v);
    return std::string(buf);
}

// ---------------------------------------------------------------------------
// AST for parsing FORM C-format rational expressions
// ---------------------------------------------------------------------------
enum class NodeKind : uint8_t {
    CONST, // val + rat (if exact)
    IMAG,  // i_
    VAR,   // symbol name id
    NEG,   // unary -
    ADD,   // n-ary +
    MUL,   // n-ary *
    DIV,   // a / b
    POW,   // a ^ b
    CALL   // fn(args...)
};

struct AstNode {
    NodeKind kind;
    double dval = 0.0;
    int exp10 = 0; // non-zero only for huge >280 digit decimal literals before div
    Rat128 rat = Rat128::invalid();
    int sym_id = -1;
    int a = -1, b = -1;
    std::vector<int> args;
};

struct SymbolTable {
    std::vector<std::string> names;
    std::unordered_map<std::string, int> by_name;
    int intern(std::string_view s) {
        std::string key(s);
        auto it = by_name.find(key);
        if (it != by_name.end()) return it->second;
        int id = (int)names.size();
        names.push_back(key);
        by_name.emplace(std::move(key), id);
        return id;
    }
};

struct Parser {
    const char *src;
    size_t len;
    size_t pos = 0;
    SymbolTable &syms;
    std::vector<AstNode> &nodes;

    Parser(std::string_view sv, SymbolTable &s, std::vector<AstNode> &n)
        : src(sv.data()), len(sv.size()), syms(s), nodes(n) {}

    void skip_ws() {
        while (pos < len) {
            char c = src[pos];
            if (c == ' ' || c == '\t' || c == '\r' || c == '\n' || c == '\\') {
                ++pos;
            } else {
                break;
            }
        }
    }

    char peek() {
        skip_ws();
        return pos < len ? src[pos] : '\0';
    }

    int add_node(AstNode nd) {
        int id = (int)nodes.size();
        nodes.push_back(std::move(nd));
        return id;
    }

    int parse_expr() {
        int left = parse_term();
        std::vector<int> terms;
        while (true) {
            char c = peek();
            if (c == '+') {
                ++pos;
                int rhs = parse_term();
                if (terms.empty()) terms.push_back(left);
                terms.push_back(rhs);
            } else if (c == '-') {
                ++pos;
                int rhs = parse_term();
                AstNode neg;
                neg.kind = NodeKind::NEG;
                neg.a = rhs;
                int nid = add_node(std::move(neg));
                if (terms.empty()) terms.push_back(left);
                terms.push_back(nid);
            } else {
                break;
            }
        }
        if (terms.empty()) return left;
        AstNode add;
        add.kind = NodeKind::ADD;
        add.args = std::move(terms);
        return add_node(std::move(add));
    }

    int parse_term() {
        int left = parse_unary();
        while (true) {
            char c = peek();
            if (c == '*') {
                ++pos;
                int rhs = parse_unary();
                if (nodes[left].kind == NodeKind::MUL) {
                    nodes[left].args.push_back(rhs);
                } else {
                    AstNode mul;
                    mul.kind = NodeKind::MUL;
                    mul.args = {left, rhs};
                    left = add_node(std::move(mul));
                }
            } else if (c == '/') {
                ++pos;
                int rhs = parse_unary();
                // Fast fold rational literal a/b directly (handles >308-digit scaled ratios too)
                if (nodes[left].kind == NodeKind::CONST && nodes[rhs].kind == NodeKind::CONST) {
                    AstNode nd;
                    nd.kind = NodeKind::CONST;
                    nd.rat = Rat128::div(nodes[left].rat, nodes[rhs].rat);
                    if (nd.rat.valid) {
                        nd.dval = nd.rat.to_double();
                    } else {
                        int dshift = nodes[left].exp10 - nodes[rhs].exp10;
                        nd.dval = (nodes[left].dval / nodes[rhs].dval) * std::pow(10.0, dshift);
                    }
                    left = add_node(std::move(nd));
                } else {
                    AstNode dv;
                    dv.kind = NodeKind::DIV;
                    dv.a = left;
                    dv.b = rhs;
                    left = add_node(std::move(dv));
                }
            } else {
                break;
            }
        }
        return left;
    }

    int parse_unary() {
        char c = peek();
        if (c == '+') {
            ++pos;
            return parse_unary();
        }
        if (c == '-') {
            ++pos;
            int inner = parse_unary();
            if (nodes[inner].kind == NodeKind::CONST) {
                AstNode nd = nodes[inner];
                nd.dval = -nd.dval;
                nd.rat = nd.rat.neg();
                return add_node(std::move(nd));
            }
            AstNode neg;
            neg.kind = NodeKind::NEG;
            neg.a = inner;
            return add_node(std::move(neg));
        }
        return parse_power();
    }

    int parse_power() {
        int base = parse_primary();
        if (peek() == '^') {
            ++pos;
            int exp = parse_unary();
            AstNode pw;
            pw.kind = NodeKind::POW;
            pw.a = base;
            pw.b = exp;
            return add_node(std::move(pw));
        }
        return base;
    }

    int parse_primary() {
        char c = peek();
        if (c == '(') {
            ++pos;
            int e = parse_expr();
            if (peek() != ')') {
                std::cerr << "sector_compiler: expected ')' at pos " << pos << "\n";
                std::exit(2);
            }
            ++pos;
            return e;
        }
        if (c >= '0' && c <= '9') {
            size_t start = pos;
            while (pos < len && (src[pos] >= '0' && src[pos] <= '9')) ++pos;
            std::string_view sv(src + start, pos - start);
            if (pos < len && src[pos] == '.') {
                ++pos;
                if (pos + 2 < len && (src[pos] == 'E' || src[pos] == 'e') && src[pos + 1] == '+' && src[pos + 2] == '0')
                    pos += 3;
            }
            AstNode nd;
            nd.kind = NodeKind::CONST;
            nd.rat = Rat128::from_decimal(sv);
            nd.dval = nd.rat.valid ? nd.rat.to_double() : parse_decimal_double(sv, nd.exp10);
            return add_node(std::move(nd));
        }
        if (std::isalpha((unsigned char)c) || c == '_') {
            size_t start = pos;
            while (pos < len && (std::isalnum((unsigned char)src[pos]) || src[pos] == '_')) ++pos;
            std::string_view id(src + start, pos - start);
            if (id == "i_") {
                AstNode nd;
                nd.kind = NodeKind::IMAG;
                return add_node(std::move(nd));
            }
            int sid = syms.intern(id);
            if (peek() == '(') {
                ++pos;
                AstNode call;
                call.kind = NodeKind::CALL;
                call.sym_id = sid;
                if (peek() != ')') {
                    while (true) {
                        call.args.push_back(parse_expr());
                        char sep = peek();
                        if (sep == ',') {
                            ++pos;
                        } else if (sep == ')') {
                            break;
                        } else {
                            std::cerr << "sector_compiler: expected ',' or ')' in call " << id << "\n";
                            std::exit(2);
                        }
                    }
                }
                ++pos;
                return add_node(std::move(call));
            }
            AstNode v;
            v.kind = NodeKind::VAR;
            v.sym_id = sid;
            return add_node(std::move(v));
        }
        std::cerr << "sector_compiler: unexpected char '" << c << "' at pos " << pos << "\n";
        std::exit(2);
    }
};

// ---------------------------------------------------------------------------
// Polynomial representation for @def functions (exact specialization at 0/1/x)
// ---------------------------------------------------------------------------
struct PolyTerm {
    std::vector<int> exps; // length = numIV
    Rat128 rat;
    double re = 0.0;
    double im = 0.0;
};

struct DefPoly {
    bool is_pure_poly = false;
    std::vector<PolyTerm> terms;
    int fallback_ast = -1; // used if @def involves parameters or functions
};

// ---------------------------------------------------------------------------
// Per-order CSE DAG + Sum-of-Products Factoring Compiler
// ---------------------------------------------------------------------------
struct CseAtom {
    std::string key;
    std::string expr_code;
    bool depends_on_iv = false;
    uint64_t iv_mask = 0; // bitmask for first 64 integration vars (fallback vector if >64)
    std::vector<int> iv_extra;
    int var_id = -1; // assigned C++ variable name v<var_id>, or -2 if inline (like x1)
    std::string inline_name;
    bool is_simple_var = false;
};

struct SOPTerm {
    double re = 0.0;
    double im = 0.0;
    std::vector<std::pair<int, int>> factors; // sorted (atom_id, exp >= 1)
};

struct LowerVal {
    bool is_const = false;
    bool is_zero = false;
    double re = 0.0;
    double im = 0.0;
    Rat128 rat = Rat128::invalid(); // valid iff is_const && im == 0 && exact rational
    int atom_id = -1;               // valid iff !is_const
};

struct SectorInfo {
    std::string ns;
    std::string sector;
    int enforce_complex = 1;
    std::string qmc_transform = "korobov3x3";
    std::vector<std::string> iv_names;
    std::vector<std::string> real_params;
    std::vector<std::string> complex_params;
    std::vector<std::string> regulators;
    std::unordered_map<int, int> sym_to_iv;
    std::unordered_map<int, bool> sym_is_param;
    std::unordered_map<int, DefPoly> defs;
};

std::vector<std::string> split_csv(std::string_view s) {
    std::vector<std::string> out;
    size_t i = 0;
    while (i < s.size()) {
        size_t j = s.find(',', i);
        if (j == std::string_view::npos) j = s.size();
        std::string item(s.substr(i, j - i));
        // trim whitespace
        size_t a = 0, b = item.size();
        while (a < b && std::isspace((unsigned char)item[a])) ++a;
        while (b > a && std::isspace((unsigned char)item[b - 1])) --b;
        if (b > a) out.push_back(item.substr(a, b - a));
        i = j + 1;
    }
    return out;
}

// Try to extract a pure polynomial in iv_names with rational/complex-rational coeffs
bool extract_poly_term(int nid, const std::vector<AstNode> &nodes, const SectorInfo &info,
                       PolyTerm &pt) {
    const AstNode &nd = nodes[nid];
    if (nd.kind == NodeKind::CONST) {
        if (pt.rat.valid && nd.rat.valid) {
            pt.rat = Rat128::mul(pt.rat, nd.rat);
            pt.re = pt.rat.valid ? pt.rat.to_double() : pt.re * nd.dval;
        } else {
            pt.rat = Rat128::invalid();
            pt.re *= nd.dval;
            pt.im *= nd.dval;
        }
        return true;
    }
    if (nd.kind == NodeKind::IMAG) {
        pt.rat = Rat128::invalid();
        double nr = -pt.im, ni = pt.re;
        pt.re = nr;
        pt.im = ni;
        return true;
    }
    if (nd.kind == NodeKind::VAR) {
        auto it = info.sym_to_iv.find(nd.sym_id);
        if (it == info.sym_to_iv.end()) return false;
        pt.exps[it->second] += 1;
        return true;
    }
    if (nd.kind == NodeKind::NEG) {
        if (!extract_poly_term(nd.a, nodes, info, pt)) return false;
        pt.rat = pt.rat.neg();
        pt.re = -pt.re;
        pt.im = -pt.im;
        return true;
    }
    if (nd.kind == NodeKind::POW) {
        const AstNode &eb = nodes[nd.b];
        int64_t k = 0;
        if (eb.kind != NodeKind::CONST || !eb.rat.fits_i64(k) || k < 0) return false;
        if (nodes[nd.a].kind == NodeKind::VAR) {
            auto it = info.sym_to_iv.find(nodes[nd.a].sym_id);
            if (it == info.sym_to_iv.end()) return false;
            pt.exps[it->second] += (int)k;
            return true;
        }
        return false;
    }
    if (nd.kind == NodeKind::CALL && nd.args.size() == 2) {
        // Also accept pow(x, k)
        const AstNode &eb = nodes[nd.args[1]];
        int64_t k = 0;
        if (eb.kind == NodeKind::CONST && eb.rat.fits_i64(k) && k >= 0 &&
            nodes[nd.args[0]].kind == NodeKind::VAR) {
            auto it = info.sym_to_iv.find(nodes[nd.args[0]].sym_id);
            if (it != info.sym_to_iv.end()) {
                pt.exps[it->second] += (int)k;
                return true;
            }
        }
        return false;
    }
    if (nd.kind == NodeKind::MUL) {
        for (int arg : nd.args) {
            if (!extract_poly_term(arg, nodes, info, pt)) return false;
        }
        return true;
    }
    if (nd.kind == NodeKind::DIV) {
        const AstNode &db = nodes[nd.b];
        if (db.kind != NodeKind::CONST) return false;
        if (!extract_poly_term(nd.a, nodes, info, pt)) return false;
        if (pt.rat.valid && db.rat.valid) {
            pt.rat = Rat128::div(pt.rat, db.rat);
            pt.re = pt.rat.valid ? pt.rat.to_double() : pt.re / db.dval;
        } else {
            pt.rat = Rat128::invalid();
            pt.re /= db.dval;
            pt.im /= db.dval;
        }
        return true;
    }
    return false;
}

DefPoly build_def_poly(int root, const std::vector<AstNode> &nodes, const SectorInfo &info) {
    DefPoly dp;
    dp.fallback_ast = root;
    int nvars = (int)info.iv_names.size();
    std::vector<int> flat;
    auto collect_add = [&](auto &self, int nid, bool neg) -> void {
        const AstNode &nd = nodes[nid];
        if (nd.kind == NodeKind::ADD) {
            for (int c : nd.args) self(self, c, neg);
        } else if (nd.kind == NodeKind::NEG) {
            self(self, nd.a, !neg);
        } else {
            flat.push_back(neg ? -nid - 1 : nid);
        }
    };
    collect_add(collect_add, root, false);

    std::map<std::vector<int>, PolyTerm> merged;
    for (int item : flat) {
        bool neg = item < 0;
        int nid = neg ? -item - 1 : item;
        PolyTerm pt;
        pt.exps.assign(nvars, 0);
        pt.rat = Rat128::from_int(neg ? -1 : 1);
        pt.re = neg ? -1.0 : 1.0;
        pt.im = 0.0;
        if (!extract_poly_term(nid, nodes, info, pt)) {
            return dp; // not pure polynomial -> fallback AST
        }
        auto it = merged.find(pt.exps);
        if (it == merged.end()) {
            merged.emplace(pt.exps, std::move(pt));
        } else {
            auto &dst = it->second;
            if (dst.rat.valid && pt.rat.valid) {
                dst.rat = Rat128::add(dst.rat, pt.rat);
                dst.re = dst.rat.valid ? dst.rat.to_double() : dst.re + pt.re;
            } else {
                dst.rat = Rat128::invalid();
                dst.re += pt.re;
                dst.im += pt.im;
            }
        }
    }
    dp.is_pure_poly = true;
    for (auto &kv : merged) {
        const auto &pt = kv.second;
        if (pt.rat.valid ? pt.rat.is_zero() : (pt.re == 0.0 && pt.im == 0.0)) continue;
        dp.terms.push_back(pt);
    }
    return dp;
}

// ---------------------------------------------------------------------------
// OrderCompiler: lowers one order AST into hoisted C++ statements + factored sum
// ---------------------------------------------------------------------------
struct OrderCompiler {
    const SectorInfo &info;
    const SymbolTable &syms;
    const std::vector<AstNode> &nodes;
    bool result_is_complex;

    int sym_log, sym_exp, sym_sqrt, sym_logsum, sym_pow, sym_cpow, sym_denom;

    std::vector<CseAtom> atoms;
    std::unordered_map<std::string, int> atom_by_key;
    std::vector<int> iv_atom_id; // atom_id for x1..xN
    int next_var_id = 0;
    int next_tmp_id = 0;

    std::vector<std::string> hoist_stmts; // constant (no iv) statements outside QMC loop
    std::vector<std::string> loop_stmts;  // iv-dependent statements inside QMC loop
    std::vector<bool> iv_used;

    OrderCompiler(const SectorInfo &inf, SymbolTable &st, const std::vector<AstNode> &nds, bool is_cplx)
        : info(inf), syms(st), nodes(nds), result_is_complex(is_cplx) {
        sym_log = st.intern("log");
        sym_exp = st.intern("exp");
        sym_sqrt = st.intern("sqrt");
        sym_logsum = st.intern("SecDecInternalLogSum");
        sym_pow = st.intern("SecDecInternalPow");
        sym_cpow = st.intern("pow");
        sym_denom = st.intern("SecDecInternalDenominator");
        iv_used.assign(info.iv_names.size(), false);
        iv_atom_id.assign(info.iv_names.size(), -1);
        for (size_t i = 0; i < info.iv_names.size(); ++i) {
            CseAtom a;
            a.key = "IV:" + info.iv_names[i];
            a.expr_code = info.iv_names[i];
            a.depends_on_iv = true;
            if (i < 64) a.iv_mask = (1ULL << i);
            else a.iv_extra.push_back((int)i);
            a.var_id = -2;
            a.inline_name = info.iv_names[i];
            a.is_simple_var = true;
            int id = (int)atoms.size();
            atoms.push_back(std::move(a));
            atom_by_key[atoms.back().key] = id;
            iv_atom_id[i] = id;
        }
    }

    void mark_iv(int iv_idx) {
        if (iv_idx >= 0 && iv_idx < (int)iv_used.size()) iv_used[iv_idx] = true;
    }

    void mark_atom_ivs(int aid) {
        const auto &a = atoms[aid];
        if (!a.depends_on_iv) return;
        uint64_t m = a.iv_mask;
        while (m) {
            int b = __builtin_ctzll(m);
            mark_iv(b);
            m &= m - 1;
        }
        for (int idx : a.iv_extra) mark_iv(idx);
    }

    std::string atom_ref(int aid) const {
        const auto &a = atoms[aid];
        if (a.is_simple_var) return a.inline_name;
        return "v" + std::to_string(a.var_id);
    }

    void merge_iv_deps(CseAtom &dst, int src_aid) const {
        const auto &s = atoms[src_aid];
        if (!s.depends_on_iv) return;
        dst.depends_on_iv = true;
        dst.iv_mask |= s.iv_mask;
        for (int idx : s.iv_extra) {
            if (std::find(dst.iv_extra.begin(), dst.iv_extra.end(), idx) == dst.iv_extra.end())
                dst.iv_extra.push_back(idx);
        }
    }

    int intern_atom(const std::string &key, const std::string &code,
                    bool dep_iv, uint64_t iv_mask, const std::vector<int> &iv_extra) {
        auto it = atom_by_key.find(key);
        if (it != atom_by_key.end()) return it->second;
        CseAtom a;
        a.key = key;
        a.expr_code = code;
        a.depends_on_iv = dep_iv;
        a.iv_mask = iv_mask;
        a.iv_extra = iv_extra;
        a.var_id = next_var_id++;
        int id = (int)atoms.size();
        atoms.push_back(std::move(a));
        atom_by_key[key] = id;
        std::string stmt = "const auto v" + std::to_string(atoms[id].var_id) + " = " + code + ";";
        if (dep_iv) {
            loop_stmts.push_back(std::move(stmt));
            mark_atom_ivs(id);
        } else {
            hoist_stmts.push_back(std::move(stmt));
        }
        return id;
    }

    int intern_param(int sym_id) {
        const std::string &nm = syms.names[sym_id];
        std::string key = "P:" + nm;
        auto it = atom_by_key.find(key);
        if (it != atom_by_key.end()) return it->second;
        CseAtom a;
        a.key = key;
        a.expr_code = nm;
        a.depends_on_iv = false;
        a.var_id = -2;
        a.inline_name = nm;
        a.is_simple_var = true;
        int id = (int)atoms.size();
        atoms.push_back(std::move(a));
        atom_by_key[key] = id;
        return id;
    }

    // Format a non-zero scalar coefficient (re, im)
    std::string fmt_coeff_expr(double re, double im) const {
        if (im == 0.0) return fmt_hex_double(re);
        return "complex_t{" + fmt_hex_double(re) + ", " + fmt_hex_double(im) + "}";
    }

    // Emit positive integer power of an expression ref (exp >= 1)
    std::string emit_int_pow_code(const std::string &ref, int exp) const {
        if (exp == 1) return ref;
        if (exp == 2) return "SecDecInternalSqr(" + ref + ")";
        if (exp == 3) return "(SecDecInternalSqr(" + ref + ")*" + ref + ")";
        if (exp == 4) return "SecDecInternalSqr(SecDecInternalSqr(" + ref + "))";
        return "SecDecInternalNPow(" + ref + ", " + std::to_string(exp) + ")";
    }

    // Intern a power of an atom (exp >= 1) when reused or just emit code
    std::string factor_code(int aid, int exp) {
        mark_atom_ivs(aid);
        if (exp == 1) return atom_ref(aid);
        // For powers >= 2 on non-trivial atoms, cache power in CSE table if >= 2
        std::string key = "IPOW:" + std::to_string(aid) + "^" + std::to_string(exp);
        auto it = atom_by_key.find(key);
        if (it != atom_by_key.end()) return atom_ref(it->second);
        std::string code = emit_int_pow_code(atom_ref(aid), exp);
        int pid = intern_atom(key, code, atoms[aid].depends_on_iv, atoms[aid].iv_mask, atoms[aid].iv_extra);
        return atom_ref(pid);
    }

    // Specialize a pure polynomial @def at concrete arguments (0, 1, or x_k)
    LowerVal eval_def_poly(int fn_sym, const DefPoly &dp, const std::vector<LowerVal> &arg_vals) {
        int nvars = (int)info.iv_names.size();
        // Check if every integration-variable argument is 0, 1, or a simple iv atom
        bool can_specialize = dp.is_pure_poly && (int)arg_vals.size() >= nvars;
        std::vector<int> arg_kind(nvars, 0); // 0=zero, 1=one, 2=iv_atom
        std::vector<int> arg_iv_idx(nvars, -1);
        if (can_specialize) {
            for (int j = 0; j < nvars; ++j) {
                const auto &av = arg_vals[j];
                if (av.is_zero) {
                    arg_kind[j] = 0;
                } else if (av.is_const && av.im == 0.0 && av.rat.is_one()) {
                    arg_kind[j] = 1;
                } else if (!av.is_const && atoms[av.atom_id].is_simple_var) {
                    // Check if it is an integration variable
                    auto it = info.sym_to_iv.find(syms.by_name.at(atoms[av.atom_id].inline_name));
                    if (it != info.sym_to_iv.end()) {
                        arg_kind[j] = 2;
                        arg_iv_idx[j] = it->second;
                    } else {
                        can_specialize = false;
                        break;
                    }
                } else {
                    can_specialize = false;
                    break;
                }
            }
        }

        if (!can_specialize) {
            // General substitution into fallback AST
            std::unordered_map<int, LowerVal> env;
            for (int j = 0; j < nvars && j < (int)arg_vals.size(); ++j) {
                env[syms.by_name.at(info.iv_names[j])] = arg_vals[j];
            }
            return lower_ast(dp.fallback_ast, &env);
        }

        // Specialize polynomial terms!
        std::map<std::vector<int>, PolyTerm> spec;
        for (const auto &t : dp.terms) {
            bool killed = false;
            std::vector<int> nexps(nvars, 0);
            for (int j = 0; j < nvars; ++j) {
                if (t.exps[j] == 0) continue;
                if (arg_kind[j] == 0) { killed = true; break; }
                if (arg_kind[j] == 2) nexps[arg_iv_idx[j]] += t.exps[j];
            }
            if (killed) continue;
            auto it = spec.find(nexps);
            if (it == spec.end()) {
                PolyTerm nt = t;
                nt.exps = nexps;
                spec.emplace(std::move(nexps), std::move(nt));
            } else {
                auto &dst = it->second;
                if (dst.rat.valid && t.rat.valid) {
                    dst.rat = Rat128::add(dst.rat, t.rat);
                    dst.re = dst.rat.valid ? dst.rat.to_double() : dst.re + t.re;
                } else {
                    dst.rat = Rat128::invalid();
                    dst.re += t.re;
                    dst.im += t.im;
                }
            }
        }

        std::vector<PolyTerm> kept;
        kept.reserve(spec.size());
        for (auto &kv : spec) {
            const auto &pt = kv.second;
            if (pt.rat.valid ? pt.rat.is_zero() : (pt.re == 0.0 && pt.im == 0.0)) continue;
            kept.push_back(pt);
        }

        if (kept.empty()) {
            LowerVal r;
            r.is_const = true; r.is_zero = true; r.re = 0.0; r.im = 0.0; r.rat = Rat128::from_int(0);
            return r;
        }
        if (kept.size() == 1) {
            bool all_zero = true;
            for (int e : kept[0].exps) if (e != 0) { all_zero = false; break; }
            if (all_zero) {
                LowerVal r;
                r.is_const = true; r.is_zero = false;
                r.re = kept[0].re; r.im = kept[0].im; r.rat = kept[0].rat;
                return r;
            }
        }

        // Build canonical key for this specialized polynomial call
        std::string key = "DEF:" + syms.names[fn_sym] + "(";
        for (int j = 0; j < nvars; ++j) {
            if (j) key += ',';
            if (arg_kind[j] == 0) key += '0';
            else if (arg_kind[j] == 1) key += '1';
            else key += info.iv_names[arg_iv_idx[j]];
        }
        key += ')';
        auto it = atom_by_key.find(key);
        if (it != atom_by_key.end()) {
            LowerVal r; r.atom_id = it->second; return r;
        }

        // Emit Horner form for `kept`
        uint64_t iv_mask = 0;
        std::vector<int> iv_extra;
        std::vector<int> active;
        for (int j = 0; j < nvars; ++j) {
            bool used = false;
            for (const auto &pt : kept) if (pt.exps[j] > 0) { used = true; break; }
            if (used) {
                active.push_back(j);
                if (j < 64) iv_mask |= (1ULL << j);
                else iv_extra.push_back(j);
            }
        }

        // Recursive Horner emitter over `active` variables
        auto horner = [&](auto &self, const std::vector<const PolyTerm *> &ts, size_t idx) -> std::string {
            if (idx == active.size()) {
                // Sum constants (there should be exactly 1)
                double re = 0.0, im = 0.0;
                for (const auto *pt : ts) { re += pt->re; im += pt->im; }
                return fmt_coeff_expr(re, im);
            }
            int v = active[idx];
            std::map<int, std::vector<const PolyTerm *>> groups;
            for (const auto *pt : ts) groups[pt->exps[v]].push_back(pt);
            if (groups.size() == 1 && groups.begin()->first == 0) {
                return self(self, ts, idx + 1);
            }
            std::vector<int> powers;
            for (auto &kv : groups) powers.push_back(kv.first);
            std::reverse(powers.begin(), powers.end());
            const std::string &vn = info.iv_names[v];
            std::string acc = self(self, groups[powers[0]], idx + 1);
            for (size_t i = 0; i + 1 < powers.size(); ++i) {
                int diff = powers[i] - powers[i + 1];
                std::string pfac = emit_int_pow_code(vn, diff);
                std::string low = self(self, groups[powers[i + 1]], idx + 1);
                acc = "((" + acc + ")*" + pfac + " + (" + low + "))";
            }
            if (powers.back() > 0) {
                acc = "((" + acc + ")*" + emit_int_pow_code(vn, powers.back()) + ")";
            }
            return acc;
        };

        std::vector<const PolyTerm *> ptrs;
        ptrs.reserve(kept.size());
        for (const auto &pt : kept) ptrs.push_back(&pt);
        std::string code = horner(horner, ptrs, 0);
        int aid = intern_atom(key, code, !active.empty(), iv_mask, iv_extra);
        LowerVal r;
        r.atom_id = aid;
        return r;
    }

    // Lower a subexpression into a single LowerVal (constant or CSE atom)
    LowerVal lower_ast(int nid, const std::unordered_map<int, LowerVal> *env = nullptr) {
        const AstNode &nd = nodes[nid];
        switch (nd.kind) {
            case NodeKind::CONST: {
                LowerVal r;
                r.is_const = true;
                r.rat = nd.rat;
                r.re = nd.dval;
                r.im = 0.0;
                r.is_zero = nd.rat.valid ? nd.rat.is_zero() : (nd.dval == 0.0);
                return r;
            }
            case NodeKind::IMAG: {
                LowerVal r;
                r.is_const = true;
                r.is_zero = false;
                r.re = 0.0;
                r.im = 1.0;
                r.rat = Rat128::invalid();
                return r;
            }
            case NodeKind::VAR: {
                if (env) {
                    auto it = env->find(nd.sym_id);
                    if (it != env->end()) return it->second;
                }
                auto it = info.sym_to_iv.find(nd.sym_id);
                if (it != info.sym_to_iv.end()) {
                    LowerVal r; r.atom_id = iv_atom_id[it->second]; return r;
                }
                LowerVal r; r.atom_id = intern_param(nd.sym_id); return r;
            }
            case NodeKind::NEG: {
                LowerVal v = lower_ast(nd.a, env);
                if (v.is_zero) return v;
                if (v.is_const) {
                    v.re = -v.re; v.im = -v.im; v.rat = v.rat.neg();
                    return v;
                }
                std::string key = "NEG:" + std::to_string(v.atom_id);
                int aid = intern_atom(key, "(-" + atom_ref(v.atom_id) + ")",
                                      atoms[v.atom_id].depends_on_iv, atoms[v.atom_id].iv_mask,
                                      atoms[v.atom_id].iv_extra);
                LowerVal r; r.atom_id = aid; return r;
            }
            case NodeKind::ADD: {
                std::vector<SOPTerm> sop;
                flatten_add_to_sop(nid, false, sop, env);
                return collapse_sop_to_val(sop);
            }
            case NodeKind::MUL:
            case NodeKind::DIV: {
                SOPTerm t;
                t.re = 1.0; t.im = 0.0;
                if (!flatten_mul_to_term(nid, false, t, env)) {
                    LowerVal z; z.is_const = true; z.is_zero = true; z.rat = Rat128::from_int(0);
                    return z;
                }
                std::vector<SOPTerm> sop{std::move(t)};
                return collapse_sop_to_val(sop);
            }
            case NodeKind::POW: {
                LowerVal base = lower_ast(nd.a, env);
                LowerVal exp = lower_ast(nd.b, env);
                return lower_pow(base, exp);
            }
            case NodeKind::CALL: {
                return lower_call(nd.sym_id, nd.args, env);
            }
        }
        std::abort();
    }

    LowerVal lower_pow(const LowerVal &base, const LowerVal &exp) {
        if (!exp.is_const || exp.im != 0.0) {
            std::cerr << "sector_compiler: non-real-constant exponent not supported\n";
            std::exit(3);
        }
        int64_t k = 0;
        if (exp.rat.fits_i64(k)) {
            if (k == 0) {
                LowerVal one; one.is_const = true; one.re = 1.0; one.rat = Rat128::from_int(1);
                return one;
            }
            if (k == 1) return base;
            if (base.is_zero) {
                if (k > 0) return base;
                std::cerr << "sector_compiler: 0^(" << k << ")\n";
                std::exit(3);
            }
            if (base.is_const) {
                // Exact rational power if possible
                if (base.rat.valid && std::llabs(k) <= 16) {
                    Rat128 b = k > 0 ? base.rat : Rat128::div(Rat128::from_int(1), base.rat);
                    int64_t ak = std::llabs(k);
                    Rat128 acc = Rat128::from_int(1);
                    while (ak > 0 && acc.valid) {
                        if (ak & 1) acc = Rat128::mul(acc, b);
                        ak >>= 1;
                        if (ak) b = Rat128::mul(b, b);
                    }
                    if (acc.valid) {
                        LowerVal r; r.is_const = true; r.rat = acc; r.re = acc.to_double();
                        return r;
                    }
                }
                if (base.im == 0.0) {
                    LowerVal r; r.is_const = true; r.re = std::pow(base.re, (double)k);
                    return r;
                }
                // Complex constant power
                double rr = 1.0, ri = 0.0, br = base.re, bi = base.im;
                int64_t ak = std::llabs(k);
                if (k < 0) {
                    double d = br * br + bi * bi;
                    br /= d; bi = -bi / d;
                }
                while (ak > 0) {
                    if (ak & 1) { double nr = rr * br - ri * bi, ni = rr * bi + ri * br; rr = nr; ri = ni; }
                    ak >>= 1;
                    if (ak) { double nr = br * br - bi * bi, ni = 2.0 * br * bi; br = nr; bi = ni; }
                }
                LowerVal r; r.is_const = true; r.re = rr; r.im = ri; return r;
            }
            int target_aid = base.atom_id;
            int64_t ak = k;
            if (k < 0) {
                target_aid = intern_denom(base.atom_id);
                ak = -k;
            }
            if (ak == 1) {
                LowerVal r; r.atom_id = target_aid; return r;
            }
            std::string key = "IPOW:" + std::to_string(target_aid) + "^" + std::to_string(ak);
            std::string code = emit_int_pow_code(atom_ref(target_aid), (int)ak);
            int aid = intern_atom(key, code, atoms[target_aid].depends_on_iv,
                                  atoms[target_aid].iv_mask, atoms[target_aid].iv_extra);
            LowerVal r; r.atom_id = aid; return r;
        }
        // Non-integer real exponent
        if (base.is_zero) {
            if (exp.re > 0.0) return base;
            std::cerr << "sector_compiler: 0^(neg real)\n";
            std::exit(3);
        }
        if (base.is_const && base.im == 0.0 && base.rat.is_one()) {
            LowerVal one; one.is_const = true; one.re = 1.0; one.rat = Rat128::from_int(1);
            return one;
        }
        if (base.is_const && base.im == 0.0 && base.re > 0.0) {
            LowerVal r; r.is_const = true; r.re = std::pow(base.re, exp.re); return r;
        }
        std::string bcode = base.is_const ? fmt_coeff_expr(base.re, base.im) : atom_ref(base.atom_id);
        std::string ecode = fmt_hex_double(exp.re);
        std::string key = "RPOW:" + (base.is_const ? "C" + bcode : "A" + std::to_string(base.atom_id)) + "^" + ecode;
        bool dep_iv = !base.is_const && atoms[base.atom_id].depends_on_iv;
        uint64_t mask = base.is_const ? 0 : atoms[base.atom_id].iv_mask;
        std::vector<int> extra = base.is_const ? std::vector<int>{} : atoms[base.atom_id].iv_extra;
        int aid = intern_atom(key, "SecDecInternalPow(" + bcode + ", " + ecode + ")", dep_iv, mask, extra);
        LowerVal r; r.atom_id = aid; return r;
    }

    int intern_denom(int aid) {
        std::string key = "INV:" + std::to_string(aid);
        return intern_atom(key, "SecDecInternalDenominator(" + atom_ref(aid) + ")",
                           atoms[aid].depends_on_iv, atoms[aid].iv_mask, atoms[aid].iv_extra);
    }

    LowerVal lower_call(int fn_sym, const std::vector<int> &raw_args,
                        const std::unordered_map<int, LowerVal> *env) {
        if (fn_sym == sym_logsum) {
            assert(raw_args.size() == 1);
            return lower_ast(raw_args[0], env);
        }
        if (fn_sym == sym_pow || fn_sym == sym_cpow) {
            assert(raw_args.size() == 2);
            return lower_pow(lower_ast(raw_args[0], env), lower_ast(raw_args[1], env));
        }
        if (fn_sym == sym_denom) {
            assert(raw_args.size() == 1);
            LowerVal a = lower_ast(raw_args[0], env);
            if (a.is_const) {
                if (a.rat.valid) {
                    LowerVal r; r.is_const = true;
                    r.rat = Rat128::div(Rat128::from_int(1), a.rat);
                    r.re = r.rat.valid ? r.rat.to_double() : 1.0 / a.re;
                    return r;
                }
                double d = a.re * a.re + a.im * a.im;
                LowerVal r; r.is_const = true; r.re = a.re / d; r.im = -a.im / d;
                return r;
            }
            LowerVal r; r.atom_id = intern_denom(a.atom_id); return r;
        }
        if (fn_sym == sym_log) {
            assert(raw_args.size() == 1);
            LowerVal a = lower_ast(raw_args[0], env);
            if (a.is_const && a.im == 0.0 && a.rat.is_one()) {
                LowerVal z; z.is_const = true; z.is_zero = true; z.rat = Rat128::from_int(0);
                return z;
            }
            if (a.is_const && a.im == 0.0 && a.re > 0.0) {
                // Keep exact std::log via C++ constant hoisting
                std::string arg_s = fmt_hex_double(a.re);
                int aid = intern_atom("LOGC:" + arg_s, "SecDecInternalLog((real_t)" + arg_s + ")", false, 0, {});
                LowerVal r; r.atom_id = aid; return r;
            }
            std::string acode = a.is_const ? fmt_coeff_expr(a.re, a.im) : atom_ref(a.atom_id);
            std::string key = "LOG:" + (a.is_const ? "C" + acode : "A" + std::to_string(a.atom_id));
            bool dep = !a.is_const && atoms[a.atom_id].depends_on_iv;
            uint64_t mask = a.is_const ? 0 : atoms[a.atom_id].iv_mask;
            std::vector<int> extra = a.is_const ? std::vector<int>{} : atoms[a.atom_id].iv_extra;
            int aid = intern_atom(key, "SecDecInternalLog(" + acode + ")", dep, mask, extra);
            LowerVal r; r.atom_id = aid; return r;
        }
        if (fn_sym == sym_exp) {
            assert(raw_args.size() == 1);
            LowerVal a = lower_ast(raw_args[0], env);
            if (a.is_zero) {
                LowerVal one; one.is_const = true; one.re = 1.0; one.rat = Rat128::from_int(1);
                return one;
            }
            std::string acode = a.is_const ? fmt_coeff_expr(a.re, a.im) : atom_ref(a.atom_id);
            std::string key = "EXP:" + (a.is_const ? "C" + acode : "A" + std::to_string(a.atom_id));
            bool dep = !a.is_const && atoms[a.atom_id].depends_on_iv;
            uint64_t mask = a.is_const ? 0 : atoms[a.atom_id].iv_mask;
            std::vector<int> extra = a.is_const ? std::vector<int>{} : atoms[a.atom_id].iv_extra;
            int aid = intern_atom(key, "exp(" + acode + ")", dep, mask, extra);
            LowerVal r; r.atom_id = aid; return r;
        }
        if (fn_sym == sym_sqrt) {
            assert(raw_args.size() == 1);
            LowerVal half; half.is_const = true; half.re = 0.5; half.rat = Rat128{true, 1, 2};
            return lower_pow(lower_ast(raw_args[0], env), half);
        }

        // Lower arguments
        std::vector<LowerVal> arg_vals;
        arg_vals.reserve(raw_args.size());
        for (int a : raw_args) arg_vals.push_back(lower_ast(a, env));

        // Check @def table (decomposed polynomials / other defined functions)
        auto dit = info.defs.find(fn_sym);
        if (dit != info.defs.end()) {
            return eval_def_poly(fn_sym, dit->second, arg_vals);
        }

        // External compiled function (e.g. SecDecInternalOtherPoly0)
        // CRITICAL: pass integer literals 0 / 1 for exact integer arguments so
        // OtherPoly0_is_zero(a) dispatches to restricted boundary variants!
        std::string key = "EXT:" + syms.names[fn_sym] + "(";
        std::string code = syms.names[fn_sym] + "(";
        bool dep_iv = false;
        uint64_t mask = 0;
        std::vector<int> extra;
        for (size_t i = 0; i < arg_vals.size(); ++i) {
            if (i) { key += ','; code += ", "; }
            const auto &av = arg_vals[i];
            if (av.is_const) {
                int64_t iv = 0;
                if (av.rat.fits_i64(iv) && iv >= -2147483647LL && iv <= 2147483647LL) {
                    std::string s = std::to_string(iv);
                    key += 'C';
                    key += s;
                    code += s;
                } else {
                    std::string s = fmt_coeff_expr(av.re, av.im);
                    key += 'F';
                    key += s;
                    code += s;
                }
            } else {
                key += 'A';
                key += std::to_string(av.atom_id);
                code += atom_ref(av.atom_id);
                if (atoms[av.atom_id].depends_on_iv) {
                    dep_iv = true;
                    mask |= atoms[av.atom_id].iv_mask;
                    for (int idx : atoms[av.atom_id].iv_extra) {
                        if (std::find(extra.begin(), extra.end(), idx) == extra.end())
                            extra.push_back(idx);
                    }
                }
            }
        }
        key += ')';
        code += ')';
        int aid = intern_atom(key, code, dep_iv, mask, extra);
        LowerVal r; r.atom_id = aid; return r;
    }

    // Flatten product/division/power into an SOPTerm; returns false if term is identically 0
    bool flatten_mul_to_term(int nid, bool invert, SOPTerm &t,
                             const std::unordered_map<int, LowerVal> *env) {
        const AstNode &nd = nodes[nid];
        if (nd.kind == NodeKind::MUL) {
            for (int a : nd.args) {
                if (!flatten_mul_to_term(a, invert, t, env)) return false;
            }
            return true;
        }
        if (nd.kind == NodeKind::DIV) {
            if (!flatten_mul_to_term(nd.a, invert, t, env)) return false;
            return flatten_mul_to_term(nd.b, !invert, t, env);
        }
        if (nd.kind == NodeKind::NEG) {
            t.re = -t.re;
            t.im = -t.im;
            return flatten_mul_to_term(nd.a, invert, t, env);
        }
        if (nd.kind == NodeKind::POW) {
            LowerVal exp = lower_ast(nd.b, env);
            if (!exp.is_const || exp.im != 0.0) {
                std::cerr << "sector_compiler: non-real-constant exponent in mul\n";
                std::exit(3);
            }
            int64_t k = 0;
            if (exp.rat.fits_i64(k)) {
                if (invert) k = -k;
                if (k == 0) return true;
                LowerVal base = lower_ast(nd.a, env);
                if (base.is_zero) {
                    if (k > 0) return false;
                    std::cerr << "sector_compiler: 0^(" << k << ") in term\n";
                    std::exit(3);
                }
                if (base.is_const) {
                    LowerVal p = lower_pow(base, LowerVal{true, false, (double)k, 0.0, Rat128::from_int(k), -1});
                    return mul_const_into_term(p.re, p.im, t);
                }
                int aid = base.atom_id;
                int64_t ak = k;
                if (k < 0) { aid = intern_denom(aid); ak = -k; }
                add_factor(t, aid, (int)ak);
                return true;
            }
            // Non-integer exponent
            if (invert) {
                exp.re = -exp.re;
                exp.rat = exp.rat.neg();
            }
            LowerVal base = lower_ast(nd.a, env);
            LowerVal p = lower_pow(base, exp);
            if (p.is_zero) return false;
            if (p.is_const) return mul_const_into_term(p.re, p.im, t);
            add_factor(t, p.atom_id, 1);
            return true;
        }
        if (nd.kind == NodeKind::CALL && (nd.sym_id == sym_pow || nd.sym_id == sym_cpow) && nd.args.size() == 2) {
            LowerVal exp = lower_ast(nd.args[1], env);
            if (!exp.is_const || exp.im != 0.0) {
                std::cerr << "sector_compiler: non-real-constant exponent in SecDecInternalPow\n";
                std::exit(3);
            }
            int64_t k = 0;
            if (exp.rat.fits_i64(k)) {
                if (invert) k = -k;
                if (k == 0) return true;
                LowerVal base = lower_ast(nd.args[0], env);
                if (base.is_zero) {
                    if (k > 0) return false;
                    std::cerr << "sector_compiler: 0^(" << k << ") in SecDecInternalPow\n";
                    std::exit(3);
                }
                if (base.is_const) {
                    LowerVal p = lower_pow(base, LowerVal{true, false, (double)k, 0.0, Rat128::from_int(k), -1});
                    return mul_const_into_term(p.re, p.im, t);
                }
                int aid = base.atom_id;
                int64_t ak = k;
                if (k < 0) { aid = intern_denom(aid); ak = -k; }
                add_factor(t, aid, (int)ak);
                return true;
            }
            if (invert) {
                exp.re = -exp.re;
                exp.rat = exp.rat.neg();
            }
            LowerVal base = lower_ast(nd.args[0], env);
            LowerVal p = lower_pow(base, exp);
            if (p.is_zero) return false;
            if (p.is_const) return mul_const_into_term(p.re, p.im, t);
            add_factor(t, p.atom_id, 1);
            return true;
        }
        if (nd.kind == NodeKind::CALL && nd.sym_id == sym_denom && nd.args.size() == 1) {
            return flatten_mul_to_term(nd.args[0], !invert, t, env);
        }
        // Any other node: lower to LowerVal
        LowerVal v = lower_ast(nid, env);
        if (v.is_zero) {
            if (!invert) return false;
            std::cerr << "sector_compiler: division by 0 in term\n";
            std::exit(3);
        }
        if (v.is_const) {
            if (invert) {
                double d = v.re * v.re + v.im * v.im;
                return mul_const_into_term(v.re / d, -v.im / d, t);
            }
            return mul_const_into_term(v.re, v.im, t);
        }
        int aid = invert ? intern_denom(v.atom_id) : v.atom_id;
        add_factor(t, aid, 1);
        return true;
    }

    static bool mul_const_into_term(double re, double im, SOPTerm &t) {
        double nr = t.re * re - t.im * im;
        double ni = t.re * im + t.im * re;
        t.re = nr;
        t.im = ni;
        return (t.re != 0.0 || t.im != 0.0);
    }

    static void add_factor(SOPTerm &t, int aid, int exp) {
        for (auto &kv : t.factors) {
            if (kv.first == aid) { kv.second += exp; return; }
        }
        t.factors.emplace_back(aid, exp);
    }

    void flatten_add_to_sop(int nid, bool neg, std::vector<SOPTerm> &out,
                            const std::unordered_map<int, LowerVal> *env) {
        const AstNode &nd = nodes[nid];
        if (nd.kind == NodeKind::ADD) {
            for (int c : nd.args) flatten_add_to_sop(c, neg, out, env);
            return;
        }
        if (nd.kind == NodeKind::NEG) {
            flatten_add_to_sop(nd.a, !neg, out, env);
            return;
        }
        SOPTerm t;
        t.re = neg ? -1.0 : 1.0;
        t.im = 0.0;
        if (flatten_mul_to_term(nid, false, t, env)) {
            std::sort(t.factors.begin(), t.factors.end());
            out.push_back(std::move(t));
        }
    }

    static void combine_like_terms(std::vector<SOPTerm> &sop) {
        if (sop.size() <= 1) return;
        std::sort(sop.begin(), sop.end(), [](const SOPTerm &a, const SOPTerm &b) {
            return a.factors < b.factors;
        });
        size_t w = 0;
        for (size_t i = 0; i < sop.size(); ++i) {
            if (w > 0 && sop[w - 1].factors == sop[i].factors) {
                sop[w - 1].re += sop[i].re;
                sop[w - 1].im += sop[i].im;
            } else {
                if (w != i) sop[w] = std::move(sop[i]);
                ++w;
            }
        }
        sop.resize(w);
        sop.erase(std::remove_if(sop.begin(), sop.end(),
                                 [](const SOPTerm &t) { return t.re == 0.0 && t.im == 0.0; }),
                  sop.end());
    }

    // Collapse an inner SOP (like inside SecDecInternalLogSum or log argument) into a LowerVal
    LowerVal collapse_sop_to_val(std::vector<SOPTerm> &sop) {
        combine_like_terms(sop);
        if (sop.empty()) {
            LowerVal z; z.is_const = true; z.is_zero = true; z.rat = Rat128::from_int(0);
            return z;
        }
        if (sop.size() == 1 && sop[0].factors.empty()) {
            LowerVal c; c.is_const = true; c.re = sop[0].re; c.im = sop[0].im;
            if (c.im == 0.0 && c.re == std::trunc(c.re) && std::fabs(c.re) < 1e15) {
                c.rat = Rat128::from_int((int64_t)c.re);
            }
            return c;
        }
        if (sop.size() == 1 && sop[0].re == 1.0 && sop[0].im == 0.0 &&
            sop[0].factors.size() == 1 && sop[0].factors[0].second == 1) {
            LowerVal v; v.atom_id = sop[0].factors[0].first; return v;
        }

        // Canonical key for hash-consing this inner expression (e.g. LogSum!)
        std::string key = "SOP:";
        bool dep_iv = false;
        uint64_t iv_mask = 0;
        std::vector<int> iv_extra;
        for (const auto &t : sop) {
            key += fmt_hex_double(t.re);
            if (t.im != 0.0) { key += 'i'; key += fmt_hex_double(t.im); }
            for (auto [aid, exp] : t.factors) {
                key += '*';
                key += std::to_string(aid);
                if (exp > 1) { key += '^'; key += std::to_string(exp); }
                if (atoms[aid].depends_on_iv) {
                    dep_iv = true;
                    iv_mask |= atoms[aid].iv_mask;
                    for (int idx : atoms[aid].iv_extra) {
                        if (std::find(iv_extra.begin(), iv_extra.end(), idx) == iv_extra.end())
                            iv_extra.push_back(idx);
                    }
                }
            }
            key += ';';
        }
        auto it = atom_by_key.find(key);
        if (it != atom_by_key.end()) {
            LowerVal r; r.atom_id = it->second; return r;
        }

        // Emit inner SOP into an expression string (and intern it)
        std::vector<std::string> &target_stmts = dep_iv ? loop_stmts : hoist_stmts;
        std::string expr = emit_sop_factored(sop, target_stmts, false);
        int aid = intern_atom(key, expr, dep_iv, iv_mask, iv_extra);
        LowerVal r; r.atom_id = aid; return r;
    }

    std::string emit_single_term(const SOPTerm &t) {
        std::string prod;
        bool has_coeff = !(t.re == 1.0 && t.im == 0.0 && !t.factors.empty());
        bool is_neg_one = (t.re == -1.0 && t.im == 0.0 && !t.factors.empty());
        if (is_neg_one) {
            prod = "-";
        } else if (has_coeff) {
            prod = fmt_coeff_expr(t.re, t.im);
        }
        for (size_t i = 0; i < t.factors.size(); ++i) {
            std::string fc = factor_code(t.factors[i].first, t.factors[i].second);
            if (prod.empty()) prod = fc;
            else if (prod == "-") prod = "(-" + fc + ")";
            else prod += "*" + fc;
        }
        return prod;
    }

    // Recursive greedy most-frequent-factor Horner emission!
    // Emits intermediate `const auto t<id> = ...;` into `stmts` to keep trees shallow.
    std::string emit_sop_factored(std::vector<SOPTerm> &sop, std::vector<std::string> &stmts,
                                  bool allow_temps) {
        if (sop.empty()) return "0.0";
        if (sop.size() == 1) return emit_single_term(sop[0]);

        // 1. Pull out factors common to ALL terms in `sop`
        std::vector<std::pair<int, int>> common;
        if (!sop[0].factors.empty()) {
            for (auto [aid, e0] : sop[0].factors) {
                int min_e = e0;
                for (size_t i = 1; i < sop.size() && min_e > 0; ++i) {
                    int found = 0;
                    for (auto [a2, e2] : sop[i].factors) {
                        if (a2 == aid) { found = e2; break; }
                        if (a2 > aid) break;
                    }
                    if (found < min_e) min_e = found;
                }
                if (min_e > 0) common.emplace_back(aid, min_e);
            }
        }

        std::string common_prefix;
        if (!common.empty()) {
            for (auto &t : sop) {
                size_t ci = 0, w = 0;
                for (size_t i = 0; i < t.factors.size(); ++i) {
                    while (ci < common.size() && common[ci].first < t.factors[i].first) ++ci;
                    if (ci < common.size() && common[ci].first == t.factors[i].first) {
                        int rem = t.factors[i].second - common[ci].second;
                        if (rem > 0) t.factors[w++] = {t.factors[i].first, rem};
                    } else {
                        t.factors[w++] = t.factors[i];
                    }
                }
                t.factors.resize(w);
            }
            for (size_t i = 0; i < common.size(); ++i) {
                std::string fc = factor_code(common[i].first, common[i].second);
                if (i == 0) common_prefix = fc;
                else common_prefix += "*" + fc;
            }
            if (allow_temps && common.size() >= 3) {
                std::string tmp = "t" + std::to_string(next_tmp_id++);
                stmts.push_back("const auto " + tmp + " = " + common_prefix + ";");
                common_prefix = tmp;
            }
        }

        // 2. Find most-frequent factor remaining in `sop`
        std::unordered_map<int, int> freq;
        freq.reserve(sop.size() * 2);
        int best_aid = -1, best_cnt = 0;
        for (const auto &t : sop) {
            for (auto [aid, exp] : t.factors) {
                int c = ++freq[aid];
                if (c > best_cnt || (c == best_cnt && aid < best_aid)) {
                    best_cnt = c;
                    best_aid = aid;
                }
            }
        }

        std::string body;
        if (best_cnt >= 2) {
            std::vector<SOPTerm> with_f, without_f;
            with_f.reserve(best_cnt);
            without_f.reserve(sop.size() - best_cnt);
            for (auto &t : sop) {
                bool has = false;
                for (auto [aid, exp] : t.factors) {
                    if (aid == best_aid) { has = true; break; }
                    if (aid > best_aid) break;
                }
                if (has) with_f.push_back(std::move(t));
                else without_f.push_back(std::move(t));
            }
            // Note: recursive call on `with_f` will immediately pull out `best_aid`
            // (and any other factors shared by all of `with_f`) at its maximum common power!
            std::string s_with = emit_sop_factored(with_f, stmts, allow_temps);
            if (without_f.empty()) {
                body = s_with;
            } else {
                std::string s_without = emit_sop_factored(without_f, stmts, allow_temps);
                body = "(" + s_with + " + " + s_without + ")";
                if (allow_temps && (with_f.size() + without_f.size() >= 6)) {
                    std::string tmp = "t" + std::to_string(next_tmp_id++);
                    stmts.push_back("const auto " + tmp + " = " + body + ";");
                    body = tmp;
                }
            }
        } else {
            // No factor appears in >= 2 terms: emit chunked linear sum
            std::string acc;
            size_t chunk = 0;
            for (size_t i = 0; i < sop.size(); ++i) {
                std::string ts = emit_single_term(sop[i]);
                if (acc.empty()) acc = ts;
                else acc += " + " + ts;
                ++chunk;
                if (allow_temps && chunk >= 16 && i + 1 < sop.size()) {
                    std::string tmp = "t" + std::to_string(next_tmp_id++);
                    stmts.push_back("const auto " + tmp + " = " + acc + ";");
                    acc = tmp;
                    chunk = 0;
                }
            }
            body = "(" + acc + ")";
        }

        if (!common_prefix.empty()) {
            std::string res = "(" + common_prefix + "*" + body + ")";
            if (allow_temps && sop.size() >= 4) {
                std::string tmp = "t" + std::to_string(next_tmp_id++);
                stmts.push_back("const auto " + tmp + " = " + res + ";");
                return tmp;
            }
            return res;
        }
        return body;
    }

    // Compile one order and write its extern "C" function to `out`
    void compile_order(const std::string &order_name, int root_ast, std::ostream &out) {
        std::vector<SOPTerm> sop;
        flatten_add_to_sop(root_ast, false, sop, nullptr);
        combine_like_terms(sop);

        out << "\nextern \"C\" int\n"
            << info.ns << "__sector_" << info.sector << "_order_" << order_name << "(\n"
            << "    result_t * restrict presult,\n"
            << "    const uint64_t lattice,\n"
            << "    const uint64_t index1,\n"
            << "    const uint64_t index2,\n"
            << "    const uint64_t * restrict genvec,\n"
            << "    const real_t * restrict shift,\n"
            << "    const real_t * restrict realp,\n"
            << "    const complex_t * restrict complexp,\n"
            << "    const real_t * restrict deformp\n"
            << ")\n{\n";
        out << "    (void)genvec; (void)shift; (void)realp; (void)complexp; (void)deformp;\n";

        if (sop.empty()) {
            out << "    (void)lattice; (void)index1; (void)index2;\n"
                << "    *presult = result_t{};\n"
                << "    return 0;\n"
                << "}\n";
            return;
        }

        // Factor the top-level SOP (populates hoist_stmts, loop_stmts, iv_used)
        std::string result_expr = emit_sop_factored(sop, loop_stmts, true);

        // Bind real / complex parameters
        for (size_t j = 0; j < info.real_params.size(); ++j) {
            out << "    const real_t " << info.real_params[j] << " = realp[" << j << "]; (void)"
                << info.real_params[j] << ";\n";
        }
        for (size_t j = 0; j < info.complex_params.size(); ++j) {
            out << "    const complex_t " << info.complex_params[j] << " = complexp[" << j << "]; (void)"
                << info.complex_params[j] << ";\n";
        }

        // Emit hoisted (iv-independent) CSE computations ONCE outside QMC loop
        for (const auto &st : hoist_stmts) {
            out << "    " << st << "\n";
        }

        // Collect used integration variables in original order
        std::vector<std::string> used_ivs;
        for (size_t j = 0; j < info.iv_names.size(); ++j) {
            if (iv_used[j]) used_ivs.push_back(info.iv_names[j]);
        }

        out << "    const real_t invlattice = SecDecInternalDenominator((real_t)(double)lattice);\n"
            << "    resultvec_t acc = RESULTVEC_ZERO;\n"
            << "    uint64_t index = index1;\n";
        for (size_t j = 0; j < used_ivs.size(); ++j) {
            out << "    int_t li_" << used_ivs[j] << " = mulmod(genvec[" << j << "], index, lattice);\n";
        }
        out << "    for (; index < index2; index += 4) {\n";
        for (size_t j = 0; j < used_ivs.size(); ++j) {
            const auto &v = used_ivs[j];
            for (int k = 0; k < 4; ++k) {
                out << "        int_t li_" << v << "_" << k << " = li_" << v << "; li_" << v
                    << " = warponce_i(li_" << v << " + genvec[" << j << "], lattice);\n";
            }
            out << "        realvec_t " << v << " = {{ li_" << v << "_0*invlattice, li_" << v
                << "_1*invlattice, li_" << v << "_2*invlattice, li_" << v << "_3*invlattice }};\n"
                << "        " << v << " = warponce(" << v << " + shift[" << j << "], 1);\n";
        }
        for (const auto &v : used_ivs) {
            out << "        auto w_" << v << " = " << info.qmc_transform << "_w(" << v << ");\n";
        }
        out << "        realvec_t w = ";
        if (used_ivs.empty()) {
            out << "REALVEC_CONST(1);\n";
        } else {
            for (size_t j = 0; j < used_ivs.size(); ++j) {
                if (j) out << "*";
                out << "w_" << used_ivs[j];
            }
            out << ";\n";
        }
        for (int k = 1; k < 4; ++k) {
            out << "        if (unlikely(index + " << k << " >= index2)) w.x[" << k << "] = 0;\n";
        }
        for (const auto &v : used_ivs) {
            out << "        " << v << " = vec_min(" << info.qmc_transform << "_f(" << v
                << "), 0x1.fffffffffffffp-1);\n";
        }

        // Emit iv-dependent CSE + factored sum
        for (const auto &st : loop_stmts) {
            out << "        " << st << "\n";
        }
        out << "        acc = acc + w*(" << result_expr << ");\n"
            << "    }\n"
            << "    *presult = componentsum(acc);\n"
            << "    return 0;\n"
            << "}\n";
    }
};

} // namespace

int main(int argc, char **argv) {
    if (argc != 3) {
        std::cerr << "Usage: " << argv[0] << " <input.raw> <output.cpp>\n";
        return 1;
    }
    std::ifstream in(argv[1], std::ios::binary);
    if (!in) {
        std::cerr << "sector_compiler: cannot open " << argv[1] << "\n";
        return 1;
    }
    std::string raw((std::istreambuf_iterator<char>(in)), std::istreambuf_iterator<char>());
    in.close();

    SectorInfo info;
    SymbolTable syms;
    std::vector<AstNode> def_nodes;
    std::vector<std::pair<std::string, std::string_view>> orders;

    size_t pos = 0, n = raw.size();
    while (pos < n) {
        while (pos < n && (raw[pos] == ' ' || raw[pos] == '\t' || raw[pos] == '\r' || raw[pos] == '\n'))
            ++pos;
        if (pos >= n) break;
        if (raw[pos] != '@') {
            std::cerr << "sector_compiler: expected '@' at offset " << pos << "\n";
            return 2;
        }
        ++pos;
        if (raw.compare(pos, 4, "def ") == 0) {
            pos += 4;
            size_t eq = raw.find('=', pos);
            size_t semi = raw.find(';', eq);
            if (eq == std::string::npos || semi == std::string::npos) {
                std::cerr << "sector_compiler: malformed @def\n";
                return 2;
            }
            std::string fn_name = raw.substr(pos, eq - pos);
            // trim whitespace from fn_name
            while (!fn_name.empty() && std::isspace((unsigned char)fn_name.back())) fn_name.pop_back();
            std::string_view expr_sv(raw.data() + eq + 1, semi - eq - 1);
            Parser p(expr_sv, syms, def_nodes);
            int root = p.parse_expr();
            if (p.peek() != '\0') {
                std::cerr << "sector_compiler: trailing token in @def " << fn_name << " at pos " << p.pos << "\n";
                return 2;
            }
            int sid = syms.intern(fn_name);
            info.defs[sid] = build_def_poly(root, def_nodes, info);
            pos = semi + 1;
        } else if (raw.compare(pos, 6, "order ") == 0) {
            pos += 6;
            size_t eq = raw.find('=', pos);
            size_t semi = raw.find(';', eq);
            if (eq == std::string::npos || semi == std::string::npos) {
                std::cerr << "sector_compiler: malformed @order\n";
                return 2;
            }
            std::string oname = raw.substr(pos, eq - pos);
            while (!oname.empty() && std::isspace((unsigned char)oname.back())) oname.pop_back();
            orders.emplace_back(std::move(oname), std::string_view(raw.data() + eq + 1, semi - eq - 1));
            pos = semi + 1;
        } else {
            size_t eol = raw.find('\n', pos);
            if (eol == std::string::npos) eol = n;
            size_t eq = raw.find('=', pos);
            if (eq == std::string::npos || eq > eol) {
                pos = eol + 1;
                continue;
            }
            std::string key = raw.substr(pos, eq - pos);
            std::string val = raw.substr(eq + 1, eol - eq - 1);
            while (!val.empty() && (val.back() == '\r' || val.back() == ' ')) val.pop_back();
            if (key == "namespace") info.ns = val;
            else if (key == "sector") info.sector = val;
            else if (key == "enforceComplex") info.enforce_complex = std::stoi(val);
            else if (key == "qmcTransform") info.qmc_transform = val;
            else if (key == "integrationVariables") {
                info.iv_names = split_csv(val);
                for (size_t i = 0; i < info.iv_names.size(); ++i) {
                    info.sym_to_iv[syms.intern(info.iv_names[i])] = (int)i;
                }
            } else if (key == "realParameters") {
                info.real_params = split_csv(val);
                for (const auto &v : info.real_params) info.sym_is_param[syms.intern(v)] = true;
            } else if (key == "complexParameters") {
                info.complex_params = split_csv(val);
                for (const auto &v : info.complex_params) info.sym_is_param[syms.intern(v)] = true;
            } else if (key == "regulators") {
                info.regulators = split_csv(val);
            }
            pos = eol + 1;
        }
    }

    bool is_complex = !info.complex_params.empty() || info.enforce_complex != 0;

    std::ofstream out(argv[2], std::ios::binary);
    if (!out) {
        std::cerr << "sector_compiler: cannot open output " << argv[2] << "\n";
        return 1;
    }
    // Emit unity C++ header once for all orders of this sector
    out << "#define SECDEC_RESULT_IS_COMPLEX " << (is_complex ? 1 : 0) << "\n"
        << "#include \"common_cpu.h\"\n"
        << "#define SecDecInternalLogSum(x) (x)\n"
        << "#include \"../codegen/sector" << info.sector << "_numerator.h\"\n"
        << "#define SecDecInternalSignCheckPositivePolynomial(cond, id) if (unlikely(cond)) {*presult = REAL_NAN; return 1; }\n"
        << "#define SecDecInternalSignCheckContourDeformation(cond, id) if (unlikely(cond)) {*presult = REAL_NAN; return 2; }\n";

    const size_t def_nodes_size = def_nodes.size();
    for (const auto &[oname, expr_sv] : orders) {
        def_nodes.resize(def_nodes_size);
        Parser p(expr_sv, syms, def_nodes);
        int root = p.parse_expr();
        if (p.peek() != '\0') {
            std::cerr << "sector_compiler: trailing token in @order " << oname << " at pos " << p.pos << "\n";
            return 2;
        }
        OrderCompiler oc(info, syms, def_nodes, is_complex);
        oc.compile_order(oname, root, out);
    }

    if (!out) {
        std::cerr << "sector_compiler: write error on " << argv[2] << "\n";
        return 1;
    }
    return 0;
}
