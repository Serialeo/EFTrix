"""Build distributed CUDA kernels from runtime tables and generic subtraction sectors."""
from concurrent.futures import ThreadPoolExecutor, as_completed, wait as wait_futures
import json
from pathlib import Path
import shutil
import subprocess
import time
from pySecDecContrib import dirname as contrib_dirname

from FormInputs import form_sectors, shared_form_rules

CUDA_PROLOGUE='''#define SECDEC_RESULT_IS_COMPLEX 1
#include "common_cuda.h"
#define FN __device__ __noinline__
#define INLINE __device__ inline
#define DATA __device__ const
#define POPCOUNT __popc
INLINE complex_t branchlog(double x) { return SecDecInternalLog(x); }
INLINE complex_t power(double x,double e) { return SecDecInternalPow(x,e); }
'''


def host_library(package, description, run):
    # CUDA workers resolve kernel names in the host library. Deformed
    # contours also call the generated CPU presampling and sign checks.
    parts=['#define SECDEC_RESULT_IS_COMPLEX 1\n#include "common_cpu.h"\n#include <cstdlib>\n']
    parts.extend('extern "C" void %s__%s() { abort(); }\n'%(description['name'],name)
        for name in description['kernels'])
    marker='#define SecDecInternalOutputDeformationParameters'
    for path in sorted((package/'distsrc').glob('sector_[0-9]*.cpp')):
        source=path.read_text()
        if marker in source:
            parts.append(source[source.index(marker):])
            parts.append('\n#undef SecDecInternalOutputDeformationParameters\n')
    source=package/'units/sector_names.cpp'
    source.write_text(''.join(parts))
    run('g++','-std=c++17','-O1','-march=native','-fPIC','-shared',
        '-I'+str(Path(contrib_dirname)/'disteval'),str(source),
        '-o',str(package/'disteval'/(package.name+'.so'))).result()

def cuda_kernel(name,sector,order,n,variables):
    return '''extern "C" __global__ void %s(
result_t* __restrict__ result, const uint64_t lattice,const uint64_t index1,const uint64_t index2,
const uint64_t* __restrict__ genvec,const real_t* __restrict__ shift,const real_t* __restrict__ realp,
const complex_t* __restrict__ complexp,const real_t* __restrict__ deformp) {
const uint64_t tid=threadIdx.x, bid=blockIdx.x;
uint64_t index=index1+(bid*128+tid)*8;
uint64_t li[%d]; for(int j=0;j<%d;++j) li[j]=mulmod(index,genvec[j],lattice);
double inv=1.0/double(lattice); complex_t val(0.0,0.0);
for(int i=0;i<8 && index<index2;++i,++index) {
double x[%d],w=1.0;
for(int j=0;j<%d;++j) x[j]=0.5;
const int variables[] = {%s};
for(int j=0;j<%d;++j) { double t=warponce(inv*double(li[j])+shift[j],1.0);
li[j]=warponce_i(li[j]+genvec[j],lattice); w*=korobov3x3_w(t);
x[variables[j]]=fmin(korobov3x3_f(t),0x1.fffffffffffffp-1); }
val+=w*runtime_sector_%d(%d,x);
}
typedef cub::BlockReduce<result_t,128,cub::BLOCK_REDUCE_RAKING_COMMUTATIVE_ONLY> Reduce;
__shared__ typename Reduce::TempStorage shared;
result_t sum=Reduce(shared).Sum(val); if(tid==0) result[bid]=sum;
}
'''%(name,max(1,len(variables)),len(variables),n,n,','.join(map(str,variables)) or '0',len(variables),sector,order)


def sources(package, description):
    # Each runtime sector is a unit of its own; the kernels of all orders call
    # them across units.
    units, kernels = [], [CUDA_PROLOGUE]
    for path in sorted((package/'runtime').glob('sector*.hpp')):
        model=json.loads(path.with_suffix('.json').read_text())
        sector,n=model['sector'],model['dimension']
        declaration='__device__ complex_t runtime_sector_%d(int order,const double*x)'%sector
        unit=path.with_suffix('.cu')
        unit.write_text('\n'.join([CUDA_PROLOGUE,path.read_text(),
            declaration+' { return s%d::evaluate(order,x); }'%sector]))
        units.append(unit)
        kernels.append(declaration+';')
        for order,alpha in enumerate(model['orders']):
            suffix='_'.join(map(str,alpha)).replace('-','n')
            name='%s__sector_%d_order_%s'%(package.name,sector,suffix)
            kernels.append(cuda_kernel(name,sector,order,n,model['integration_variables'][order]))
    (package/'runtime/kernels.cu').write_text('\n'.join(kernels))
    return [*units,package/'runtime/kernels.cu']


# Every external process of a package, FORM for one sector, nvcc for one unit
# or a link, is a job of the pool shared by the whole sum, whose size bounds
# the concurrent processes. Each source file is one CUDA unit, the largest
# first: ptxas time grows faster than the size of a unit (9.5 MB of FORM
# sectors as one unit took 675 s, as 34 units 215 s, 25 s on 16 workers),
# and the units of a package compile in parallel.
def build_package(package, nvcc, capabilities, makeflags, exporter, processes):
    start=time.monotonic()
    description=json.loads((package/'disteval'/(package.name+'.json')).read_text())
    objects=package/'units'
    objects.mkdir(exist_ok=True)
    with (package/'build.log').open('wb') as log:
        def run(*arguments):
            return processes.submit(subprocess.run,list(arguments),stdout=log,stderr=subprocess.STDOUT,check=True)
        def wait(futures):
            # A failed process does not end the other jobs already submitted
            # for this package. Keep their log open until all of them finish.
            wait_futures(futures)
            for future in futures:
                future.result()
        sectors, aliases = form_sectors(package)
        alias_rules = 'codegen/shared-form.mk'
        if aliases:
            (package/alias_rules).write_text(shared_form_rules(aliases, exporter))
        def build_sector(sector, *rules):
            return run('make', '-C', str(package), *rules, *makeflags, f'codegen/sector{sector}.done')
        # Each make process owns one target. Finish the representatives before
        # starting aliases, whose Makefile rules depend on those targets.
        wait([build_sector(sector) for sector in sectors if sector not in aliases])
        wait([build_sector(sector, '-f', 'Makefile', '-f', alias_rules) for sector in aliases])
        units=sources(package,description) if (package/'runtime').exists() else []
        units+=sorted((package/'codegen').glob('sector_*_numerator.cu'))+sorted((package/'distsrc').glob('sector_[0-9]*.cu'))
        options=[nvcc,'-std=c++17','-O2','-I'+str(Path(contrib_dirname)/'disteval'),
            *('-gencode=arch=compute_%s,code=sm_%s'%(c,c) for c in capabilities)]
        parts=[objects/(unit.stem+'.fatbin') for unit in units]
        wait([run(*options,'-dc','-fatbin',str(unit),'-o',str(part))
            for unit,part in sorted(zip(units,parts),key=lambda pair:-pair[0].stat().st_size)])
        wait([run(*options,'-dlink','-fatbin',*map(str,parts),'-o',str(package/'disteval'/(package.name+'.fatbin')))])
        host_library(package,description,run)
    return package,time.monotonic()-start,len(list((package/'runtime').glob('sector*.hpp')))


def build_sum(directory,nvcc,capabilities,workers,makeflags,log,*,exporter):
    directory=directory.resolve()
    target=directory/'disteval'
    description=json.loads((target/(directory.name+'.json')).read_text())
    packages=[directory/name for name in description['integrals']]
    failures=[]
    with ThreadPoolExecutor(workers) as processes, ThreadPoolExecutor(workers) as pool:
        running={pool.submit(build_package,p,nvcc,capabilities,makeflags,exporter,processes):p for p in packages}
        for future in as_completed(running):
            package=running[future]
            try:
                _,seconds,sectors=future.result()
                # Each item owns its build directory. Only this coordinator
                # publishes its completed files into the sum directory.
                for extension in ('.json','.so','.fatbin'):
                    shutil.copyfile(package/'disteval'/(package.name+extension),target/(package.name+extension))
                print('%s built in %.3f s, runtime sectors %d'%(package.name,seconds,sectors),file=log,flush=True)
            except Exception as error:
                failures.append((package.name,error))
                print('%s failed: %s'%(package.name,error),file=log,flush=True)
                path=package/'build.log'
                if path.is_file():
                    with path.open('rb') as output:
                        output.seek(max(0,path.stat().st_size-8000))
                        print(output.read().decode(errors='replace'),file=log,flush=True)
        if failures:
            raise RuntimeError('CUDA integral builds failed: '+', '.join(name for name,error in failures))
        include=str(Path(contrib_dirname)/'disteval')
        builtin=[processes.submit(subprocess.run,arguments,stdout=log,stderr=subprocess.STDOUT,check=True) for arguments in (
            ['g++','-O2','-fPIC','-shared','-I'+include,
                str(Path(contrib_dirname)/'disteval/builtin.cpp'),'-o',str(target/'builtin.so')],
            [nvcc,'-std=c++17','-O2',*('-gencode=arch=compute_%s,code=sm_%s'%(c,c) for c in capabilities),
                '-fatbin','-I'+include,str(Path(contrib_dirname)/'disteval/builtin.cu'),'-o',str(target/'builtin.fatbin')])]
        for future in builtin:
            future.result()
