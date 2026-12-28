"""Linux x86-64, FPC 3.2.2. Run from any directory in a clone with tags."""
import csv
import os
from pathlib import Path
import re
import subprocess
import tempfile

here = Path(__file__).resolve().parent
root = here.parents[1]
out = Path(tempfile.mkdtemp(prefix='scaling-', dir=root / 'benchmarks/scaling'))
print(out, flush=True)
variants = {
    'set10': ('v1.0.0', []), 'set11': ('v1.1.0', []), 'set12': ('current', []),
    'striped': ('current', ['Striped']), 'rw': ('current', ['ReadWrite']),
    'map10': ('v1.0.0', ['MapCase']), 'map12': ('current', ['MapCase']),
    'adaptive': ('current', ['MapCase', 'TSC_ADAPTIVE_DICTIONARY'])
}
keys = ['integer','string']
sources = {'current':root/'src'}
for tag in ('v1.0.0','v1.1.0'):
    sources[tag] = out/tag
    sources[tag].mkdir()
    for name in subprocess.check_output(['git','ls-tree','-r','--name-only',tag,'src'], cwd=root,text=True).splitlines():
        if name.endswith('.pas'):
            (sources[tag]/Path(name).name).write_bytes(subprocess.check_output(['git','show',tag+':'+name],cwd=root))

def build(key, variant, heap):
    tag, flags = variants[variant]
    unit = out/(key+'-'+variant+('-heap' if heap else ''))
    unit.mkdir()
    options = ['-d'+x for x in flags]
    if key=='string':
        options.append('-dStringKeys')
    if heap:
        options.append('-gh')
    subprocess.run(['fpc','-B','-O3','-XX',*options,'-Fu'+str(sources[tag]),'-FU'+str(unit),
                    '-FE'+str(unit),str(here/'Scaling.pas')], cwd=unit,check=True)
    return unit/'Scaling'

programs = {(k,v):build(k,v,False) for k in keys for v in variants}
with (out/'raw.csv').open('w',newline='') as f:
    writer=csv.writer(f)
    writer.writerow('key mode trial variant work workers ns spread_ns p50_ns p95_ns p99_ns'.split())
    for mode, trials in [('timing',9),('latency',3)]:
        for trial in range(trials):
            for key in (keys if trial%2 else keys[::-1]):
                order=list(variants)
                # Rotate each build through every position over eight measured trials.
                for variant in order[trial:]+order[:trial]:
                    data=subprocess.check_output([programs[key,variant],str(trial),variant,mode],
                                                 text=True,timeout=90)
                    for row in csv.reader(data.splitlines()):
                        writer.writerow([key,mode,*row])
                    f.flush()
            print(mode,trial,flush=True)

with (out/'memory.csv').open('w',newline='') as f:
    writer=csv.writer(f)
    writer.writerow('key variant workers blocks allocated_bytes peak_rss_kib'.split())
    for key in keys:
        for variant in variants:
            exe=build(key,variant,True)
            for workers in ('1','4','8'):
                log=exe.parent/('heap'+workers)
                args=['1',variant,'memory',workers]
                subprocess.check_output([exe,*args],text=True,timeout=120,
                    env=dict(os.environ,HEAPTRC='log='+str(log)))
                report=log.read_text()
                if not re.search(r'^0 unfreed memory blocks',report,re.M):
                    raise ValueError(report[:500])
                counts=re.search(r'(\d+) memory blocks allocated\s*:\s*(\d+)',report)
                # Peak RSS from a separate optimized process without HeapTrc.
                normal=subprocess.check_output([programs[key,variant],*args],text=True,timeout=90)
                rss=re.search(r'VmHWM:\s*(\d+) kB',normal)
                writer.writerow([key,variant,workers,*counts.groups(),rss[1]])
                f.flush()
