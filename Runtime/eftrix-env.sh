#!/usr/bin/env bash
# Runtime/eftrix-kernel and Runtime/eftrix-exec source this file automatically.
# Only source/kernel startup is resolved here; tool paths come from explicit configuration.
_eftrix_project_root="$(dirname -- "$(dirname -- "$(readlink -f -- "${BASH_SOURCE[0]}")")")"
_eftrix_load_local_configuration() {
    local eftrix_name
    local eftrix_index eftrix_count=0
    local eftrix_names=()
    local eftrix_values=()
    while IFS= read -r eftrix_name; do
        eftrix_names[eftrix_count]="$eftrix_name"
        eftrix_values[eftrix_count]="${!eftrix_name}"
        eftrix_count=$((eftrix_count + 1))
    done < <(compgen -v EFTRIX_)
    source "$_eftrix_project_root/Config/local.env"
    for ((eftrix_index=0; eftrix_index<eftrix_count; eftrix_index++)); do
        eftrix_name="${eftrix_names[eftrix_index]}"
        printf -v "$eftrix_name" '%s' "${eftrix_values[eftrix_index]}"
        export "$eftrix_name"
    done
}
if [[ -f "$_eftrix_project_root/Config/local.env" ]]; then
    _eftrix_load_local_configuration
fi
unset -f _eftrix_load_local_configuration

export EFTRIX_SOURCE_ROOT="${EFTRIX_SOURCE_ROOT:-$_eftrix_project_root}"
export EFTRIX_WOLFRAM_KERNEL="${EFTRIX_WOLFRAM_KERNEL:-$(command -v WolframKernel || true)}"
unset _eftrix_project_root

# Preserve explicit tool paths and native loader settings. Backend constructors
# resolve and check their own required dependencies when that backend is used.
# No repository-local toolchain or versioned installation layout is assumed.
if [[ -n "${EFTRIX_FERMAT:-}" ]]; then
    export FERMATPATH="$EFTRIX_FERMAT"
fi
case ":${PATH:-}:" in
    *":$EFTRIX_SOURCE_ROOT/Runtime:"*) ;;
    *) export PATH="$EFTRIX_SOURCE_ROOT/Runtime${PATH:+:$PATH}" ;;
esac
