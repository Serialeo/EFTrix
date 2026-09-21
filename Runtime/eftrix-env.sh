#!/usr/bin/env bash
# Runtime/eftrix-kernel and Runtime/eftrix-exec source this file automatically.
# Paths follow this checkout; optional local configuration stays in Config/.
_eftrix_project_root="$(dirname -- "$(dirname -- "$(readlink -f -- "${BASH_SOURCE[0]}")")")"
_eftrix_load_local_configuration() {
    local eftrix_name
    local -A eftrix_explicit=()
    while IFS= read -r eftrix_name; do
        eftrix_explicit["$eftrix_name"]="${!eftrix_name}"
    done < <(compgen -v EFTRIX_)
    source "$_eftrix_project_root/Config/local.env"
    for eftrix_name in "${!eftrix_explicit[@]}"; do
        printf -v "$eftrix_name" '%s' "${eftrix_explicit[$eftrix_name]}"
        export "$eftrix_name"
    done
}
if [[ -f "$_eftrix_project_root/Config/local.env" ]]; then
    _eftrix_load_local_configuration
fi
unset -f _eftrix_load_local_configuration

export EFTRIX_SOURCE_ROOT="${EFTRIX_SOURCE_ROOT:-$_eftrix_project_root}"
export EFTRIX_SOFTWARE_ROOT="${EFTRIX_SOFTWARE_ROOT:-$EFTRIX_SOURCE_ROOT/Toolchain}"
export EFTRIX_WOLFRAM_KERNEL="${EFTRIX_WOLFRAM_KERNEL:-$(command -v WolframKernel || true)}"
unset _eftrix_project_root

# Resolve symlinks such as /usr/local/bin/WolframKernel, then locate the engine
# root for standalone programs linked against Wolfram's MathLink/WSTP libraries.
if [[ -z "${EFTRIX_WOLFRAM_ROOT:-}" ]]; then
    _eftrix_kernel_real="$(readlink -f -- "$EFTRIX_WOLFRAM_KERNEL" 2>/dev/null || true)"
    if [[ -n "$_eftrix_kernel_real" ]]; then
        _eftrix_engine_candidate="$(dirname -- "$_eftrix_kernel_real")"
        while [[ "$_eftrix_engine_candidate" != / ]]; do
            if [[ -d "$_eftrix_engine_candidate/SystemFiles/Links" ]]; then
                EFTRIX_WOLFRAM_ROOT="$_eftrix_engine_candidate"
                break
            fi
            _eftrix_engine_candidate="$(dirname -- "$_eftrix_engine_candidate")"
        done
    fi
    unset _eftrix_kernel_real _eftrix_engine_candidate
fi
export EFTRIX_WOLFRAM_ROOT="${EFTRIX_WOLFRAM_ROOT:-}"
export EFTRIX_WOLFRAM_SYSTEM_ID="${EFTRIX_WOLFRAM_SYSTEM_ID:-Linux-x86-64}"

export EFTRIX_FORM_ROOT="${EFTRIX_FORM_ROOT:-$EFTRIX_SOFTWARE_ROOT/prefix/form-5.0.1}"
export EFTRIX_KIRA_ROOT="${EFTRIX_KIRA_ROOT:-$EFTRIX_SOFTWARE_ROOT/prefix/kira-3.1}"
export EFTRIX_SINGULAR_ROOT="${EFTRIX_SINGULAR_ROOT:-$EFTRIX_SOFTWARE_ROOT/prefix/singular-4.4.1p5}"
export EFTRIX_FIREFLY_ROOT="${EFTRIX_FIREFLY_ROOT:-$EFTRIX_SOFTWARE_ROOT/prefix/firefly-kira2-0e155a9d8793}"
export EFTRIX_FINITEFLOW_ROOT="${EFTRIX_FINITEFLOW_ROOT:-$EFTRIX_SOFTWARE_ROOT/prefix/finiteflow-bd359ef5f844}"
export EFTRIX_FINITEFLOW_WOLFRAM_ROOT="${EFTRIX_FINITEFLOW_WOLFRAM_ROOT:-$EFTRIX_SOFTWARE_ROOT/wolfram/finiteflow-bd359ef5f844}"
export EFTRIX_BLADE_ROOT="${EFTRIX_BLADE_ROOT:-$EFTRIX_SOFTWARE_ROOT/wolfram/blade-acf7c6a537a3}"
export EFTRIX_NEATIBP_ROOT="${EFTRIX_NEATIBP_ROOT:-$EFTRIX_SOFTWARE_ROOT/wolfram/neatibp-ac1c6c74e64b}"
export EFTRIX_FEYNCALC_ROOT="${EFTRIX_FEYNCALC_ROOT:-$EFTRIX_SOFTWARE_ROOT/wolfram/Applications/FeynCalc}"

export EFTRIX_QGRAF="${EFTRIX_QGRAF:-$EFTRIX_SOFTWARE_ROOT/bin/qgraf}"
export EFTRIX_FORM="${EFTRIX_FORM:-$EFTRIX_FORM_ROOT/bin/form}"
export EFTRIX_TFORM="${EFTRIX_TFORM:-$EFTRIX_FORM_ROOT/bin/tform}"
export EFTRIX_KIRA="${EFTRIX_KIRA:-$EFTRIX_KIRA_ROOT/bin/kira}"
export EFTRIX_SINGULAR="${EFTRIX_SINGULAR:-$EFTRIX_SINGULAR_ROOT/bin/Singular}"
export EFTRIX_FERMAT="${EFTRIX_FERMAT:-$EFTRIX_SOFTWARE_ROOT/fermat/fer64}"

# Kira reads FERMATPATH directly. The EFTRIX setting is the single input here.
export FERMATPATH="$EFTRIX_FERMAT"
export EFTRIX_SINGULAR_LIBRARY_ROOT="${EFTRIX_SINGULAR_LIBRARY_ROOT:-$EFTRIX_SINGULAR_ROOT/share/singular/LIB}"
export SINGULARPATH="$EFTRIX_SINGULAR_LIBRARY_ROOT"

# Avoid duplicate entries and empty components (which would search cwd).
_eftrix_prepend_directory() {
    local eftrix_variable="$1" eftrix_directory="$2" eftrix_previous
    [[ -d "$eftrix_directory" ]] || return 0
    eftrix_previous="${!eftrix_variable-}"
    case ":$eftrix_previous:" in
        *":$eftrix_directory:"*) return 0 ;;
    esac
    printf -v "$eftrix_variable" '%s' "$eftrix_directory${eftrix_previous:+:$eftrix_previous}"
    export "$eftrix_variable"
}

# Prefer the GMP build with C++ bindings; it also supplies libgmp itself.
for _eftrix_prefix in \
    "$EFTRIX_SOFTWARE_ROOT/prefix/gmp-6.3.0" \
    "$EFTRIX_SOFTWARE_ROOT/prefix/gmp-6.3.0-cxx" \
    "$EFTRIX_SOFTWARE_ROOT/prefix/mpfr-4.2.1" \
    "$EFTRIX_SOFTWARE_ROOT/prefix/flint-3.1.2" \
    "$EFTRIX_SOFTWARE_ROOT/prefix/cln-1.3.7" \
    "$EFTRIX_SOFTWARE_ROOT/prefix/ginac-1.8.10" \
    "$EFTRIX_SOFTWARE_ROOT/prefix/yaml-cpp-0.7.0" \
    "$EFTRIX_SOFTWARE_ROOT/prefix/spasm-59135cc" \
    "$EFTRIX_FIREFLY_ROOT" "$EFTRIX_FINITEFLOW_ROOT" \
    "$EFTRIX_SINGULAR_ROOT" "$EFTRIX_KIRA_ROOT" "$EFTRIX_FORM_ROOT"; do
    _eftrix_prepend_directory PATH "$_eftrix_prefix/bin"
    _eftrix_prepend_directory LD_LIBRARY_PATH "$_eftrix_prefix/lib64"
    _eftrix_prepend_directory LD_LIBRARY_PATH "$_eftrix_prefix/lib"
    _eftrix_prepend_directory PKG_CONFIG_PATH "$_eftrix_prefix/lib64/pkgconfig"
    _eftrix_prepend_directory PKG_CONFIG_PATH "$_eftrix_prefix/lib/pkgconfig"
done
_eftrix_prepend_directory PATH "$EFTRIX_SOFTWARE_ROOT/bin"
_eftrix_prepend_directory PATH "$EFTRIX_SOURCE_ROOT/Runtime"
_eftrix_prepend_directory LD_LIBRARY_PATH "$EFTRIX_FINITEFLOW_WOLFRAM_ROOT"
if [[ -n "$EFTRIX_WOLFRAM_ROOT" ]]; then
    _eftrix_prepend_directory LD_LIBRARY_PATH "$EFTRIX_WOLFRAM_ROOT/SystemFiles/Links/MathLink/DeveloperKit/$EFTRIX_WOLFRAM_SYSTEM_ID/CompilerAdditions"
    _eftrix_prepend_directory LD_LIBRARY_PATH "$EFTRIX_WOLFRAM_ROOT/SystemFiles/Links/WSTP/DeveloperKit/$EFTRIX_WOLFRAM_SYSTEM_ID/CompilerAdditions"
fi
unset _eftrix_prefix
unset -f _eftrix_prepend_directory
