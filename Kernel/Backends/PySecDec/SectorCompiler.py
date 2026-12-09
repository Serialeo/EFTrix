"""Fast CPU sector compilation: minimal FORM expansion + C++ CSE compiler + unity builds.

For contourDeformation == 0 sectors on CPU:
  1. write_integrand_fast.frm runs only defineExpansion + insertCalI in FORM
     and dumps @def polynomial definitions and raw per-order expressions.
  2. SectorCompiler.cpp (compiled once per job) performs exact @def
     specialization, bottom-up hash-consing CSE, greedy Horner factoring, and
     emits a single unity translation unit distsrc/sector_<S>.cpp.

For contourDeformation == 1 sectors on CPU:
  Uses FormTemplate.py + export_sector --subset=disteval_cpu_unity to emit a
  single unity distsrc/sector_<S>.cpp without unused src/*.cpp or distsrc/*.cu.

Across all CPU packages:
  write_unity_numerators merges codegen/sector_*_numerator.cpp into one
  distsrc/numerators.cpp translation unit per package.
"""
from pathlib import Path
import re
import shlex
import subprocess
import sys

FAST_FORM_TEMPLATE = r"""#-
#: ContinuationLines 0
Off statistics;
On compress;

#redefine knownZeroFunctions ""
#redefine hasKnownZeroFunctions "0"
#procedure nullify
  #If `hasKnownZeroFunctions'
    #Do depth = 0, `insertionDepth'
      #call beginArgumentDepth(`depth')
        #Do zeroFunction = {`knownZeroFunctions',}
          #If x`zeroFunction' != x
            Id `zeroFunction'(?args) = 0;
          #EndIf
        #EndDo
      #call endArgumentDepth(`depth')
    #EndDo
  #EndIf
#endProcedure

#include sector`sectorID'.h
.global

#If `contourDeformation'
  exit "write_integrand_fast.frm requires contourDeformation == 0";
#EndIf

* General metadata header
Format rational;
Format 255;
#write <sector`sectorID'.raw> "@namespace=`name'"
#write <sector`sectorID'.raw> "@sector=`sectorID'"
#write <sector`sectorID'.raw> "@contourDeformation=`contourDeformation'"
#write <sector`sectorID'.raw> "@enforceComplex=`enforceComplex'"
#write <sector`sectorID'.raw> "@integrationVariables=`integrationVariables'"
#write <sector`sectorID'.raw> "@realParameters=`realParameters'"
#write <sector`sectorID'.raw> "@complexParameters=`complexParameters'"
#write <sector`sectorID'.raw> "@regulators=`regulators'"
#write <sector`sectorID'.raw> "@numOrders=`numOrders'"
#write <sector`sectorID'.raw> "@qmcTransform=`defaultQmcTransform'"

* Classify and export every defined decomposed / other function once per sector
#Do calIFunc = {`calIDerivatives',}
  #If x`calIFunc' != x
    #define isCalIDeriv`calIFunc' "1"
  #EndIf
#EndDo
#redefine zeros ""
#Do regulator = {`regulators'}
  #redefine zeros "`zeros',0"
#EndDo

#Do functionsToConsider = {decomposedPolynomialDerivatives,functions}
  #If `functionsToConsider' == decomposedPolynomialDerivatives
    #redefine insertProcedure "insertDecomposed"
  #Else
    #redefine insertProcedure "insertOther"
  #EndIf
  #Do function = {``functionsToConsider'',}
    #If x`function' != x
      #redefine skipZeroCheck "0"
      #If `functionsToConsider' == functions
        #IfDef `isCalIDeriv`function''
          #redefine skipZeroCheck "1"
        #EndIf
      #EndIf
      #If `skipZeroCheck' == 0
        Local zeroCheck = `function'(`integrationVariables'`zeros');
        #call `insertProcedure'
        multiply replace_(I,i_);
        #redefine stillOccurs "0"
        if ( occurs(`function') ) redefine stillOccurs "1";
        .sort
        #If `stillOccurs' == 0
          #If termsin(zeroCheck) == 0
            #redefine knownZeroFunctions "`knownZeroFunctions',`function'"
            #redefine hasKnownZeroFunctions "1"
            #write <sector`sectorID'.raw> "@def `function'=0;"
          #Else
            Format normal;
            Format rational;
            Format 255;
            #write <sector`sectorID'.raw> "@def `function'=%E;" zeroCheck
          #EndIf
        #EndIf
        drop zeroCheck;
      #EndIf
    #EndIf
  #EndDo
#EndDo

#call defineExpansion

#$counter = 1;
#Do regulator = {`regulators'}
  #define regulator`$counter' "`regulator'"
  #$counter = $counter + 1;
#EndDo

#$counter = 1;
#Do highestPole = {`highestPoles',}
  #define highestPole`$counter' "`highestPole'"
  #$counter = $counter + 1;
#EndDo

#Do i = 1,`numReg'
  multiply `regulator`i''^`highestPole`i'';
#EndDo

Bracket `regulators';

#Do shiftedOrderIndex = 1, `numOrders'
  .store

  #Redefine cppOrder ""
  #Do regulatorIndex = 1, `numReg'
    #$absOfOrder = `shiftedRegulator`regulatorIndex'PowerOrder`shiftedOrderIndex''-`highestPole`regulatorIndex'';
    #if `$absOfOrder' < 0
      #$absOfOrder = - $absOfOrder;
      #Redefine cppOrder "`cppOrder'n`$absOfOrder'"
    #else
      #Redefine cppOrder "`cppOrder'`$absOfOrder'"
    #endif
    #if `regulatorIndex' != `numReg'
      #Redefine cppOrder "`cppOrder'_"
    #endif
  #EndDo

  #$currentOrder = 1;
  #Do regulatorIndex = 1, `numReg'
    #$currentOrder = $currentOrder * `regulator`regulatorIndex''^`shiftedRegulator`regulatorIndex'PowerOrder`shiftedOrderIndex'';
  #EndDo
  Local expression = expansion[$currentOrder];
  .sort

  #If termsin(expression) == 0
    #write <sector`sectorID'.raw> "@order `cppOrder'=0;"
  #Else
    #call insertCalI
    #call nullify
    multiply replace_(I,i_);
    .sort
    #If termsin(expression) == 0
      #write <sector`sectorID'.raw> "@order `cppOrder'=0;"
    #Else
      Format normal;
      Format rational;
      Format 255;
      #write <sector`sectorID'.raw> "@order `cppOrder'=%E;" expression
    #EndIf
  #EndIf
#EndDo
.end
"""


def fast_form_template() -> str:
    return FAST_FORM_TEMPLATE


def build_compiler(output_path: Path, cxx: str) -> Path:
    """Compile SectorCompiler.cpp once into output_path."""
    source = Path(__file__).resolve().with_name("SectorCompiler.cpp")
    output_path = Path(output_path).resolve()
    subprocess.run(
        [cxx, "-std=c++17", "-O2", str(source), "-o", str(output_path)],
        check=True,
    )
    return output_path


def patch_export_sector_unity(export_source: str) -> str:
    """Add --subset=disteval_cpu_unity to export_sector for contourDeformation == 1 CPU unity builds."""
    marker = '    if "disteval" in subset:\n        os.makedirs("distsrc", exist_ok=True)\n'
    if marker not in export_source:
        raise ValueError("export_sector marker not found for unity patch")
    unity_block = '''    if "disteval_cpu_unity" in subset:
        os.makedirs("distsrc", exist_ok=True)
        fname = os.path.join(dstdir, "distsrc/sector_" + info["sector"] + ".cpp")
        _complex = info["complexParameters"] or int(info["contourDeformation"]) or int(info["enforceComplex"])
        with open(fname, "w") as f:
            f.write(f"#define SECDEC_RESULT_IS_COMPLEX {1 if _complex else 0}\\n")
            f.write('#include "common_cpu.h"\\n')
            f.write('#define SecDecInternalLogSum(x) (x)\\n')
            f.write(f'#include "../codegen/sector{info["sector"]}_numerator.h"\\n')
            f.write('#define SecDecInternalSignCheckPositivePolynomial(cond, id) if (unlikely(cond)) {*presult = REAL_NAN; return 1; }\\n')
            f.write('#define SecDecInternalSignCheckContourDeformation(cond, id) if (unlikely(cond)) {*presult = REAL_NAN; return 2; }\\n')
            if int(info["contourDeformation"]):
                f.write('#define SecDecInternalOutputDeformationParameters(i, v) deformp[i] = vec_min(deformp[i], v);\\n')
            for oidx in range(1, int(info["numOrders"]) + 1):
                info_thisorder = DictionaryWrapper({
                    key.replace(f"order{oidx}_", "order_"): value
                    for key, value in info.items()
                })
                buf = io.StringIO()
                DIST_SECTOR_ORDER_CPP(buf, info_thisorder)
                body = buf.getvalue()
                # Strip per-order header preamble and repeated macro defines
                out_lines = []
                for ln in body.splitlines(True):
                    if ln.startswith((
                        "#define SECDEC_RESULT_IS_COMPLEX",
                        '#include "common_cpu.h"',
                        "#define SecDecInternalLogSum",
                        '#include "../codegen/sector',
                        "#define SecDecInternalSignCheckPositivePolynomial",
                        "#define SecDecInternalSignCheckContourDeformation",
                        "#define SecDecInternalOutputDeformationParameters",
                    )):
                        continue
                    out_lines.append(ln)
                f.write("".join(out_lines))
        exit(0)
'''
    return export_source.replace(marker, marker + unity_block, 1)


def write_unity_numerators(package: Path) -> bool:
    """Merge all codegen/sector_*_numerator.cpp in a package into distsrc/numerators.cpp."""
    codegen = package / "codegen"
    files = sorted(codegen.glob("sector_*_numerator.cpp"))
    if not files:
        return False
    header_prefixes = ("#define SECDEC_RESULT_IS_COMPLEX", '#include "common_cpu.h"')
    chunks = []
    for path in files:
        for line in path.open("r"):
            if line.startswith(header_prefixes):
                continue
            if line.strip():
                chunks.append(line)
    if not chunks:
        return False
    distsrc = package / "distsrc"
    distsrc.mkdir(exist_ok=True)
    with (distsrc / "numerators.cpp").open("w") as out:
        out.write('#define SECDEC_RESULT_IS_COMPLEX 1\n#include "common_cpu.h"\n')
        out.writelines(chunks)
    return True


def shared_fast_rules(aliases: dict, compiler_path: Path) -> str:
    """Makefile rules for identical contourDeformation == 0 sectors on the fast path."""
    module = shlex.quote(str(Path(__file__).resolve()))
    compiler = shlex.quote(str(compiler_path))
    rules = []
    for sector, other in sorted(aliases.items()):
        current = f"codegen/sector{sector}"
        original = f"codegen/sector{other}"
        rules.append(
            f"\ndistsrc/sector_{sector}.cpp: distsrc/sector_{other}.cpp {current}.h\n"
            f"\t$(PYTHON) {module} {original}.raw {current}.raw {sector}\n"
            f"\t{compiler} {current}.raw $@\n"
        )
    return "".join(rules)


def copy_sector_raw(original: Path, destination: Path, sector: int) -> None:
    contents = original.read_bytes()
    updated, count = re.subn(rb"(?m)^@sector=[0-9]+$", f"@sector={sector}".encode(), contents, count=1)
    if not count:
        raise ValueError(f"Missing @sector header in {original}")
    destination.write_bytes(updated)


if __name__ == "__main__":
    copy_sector_raw(Path(sys.argv[1]), Path(sys.argv[2]), int(sys.argv[3]))
