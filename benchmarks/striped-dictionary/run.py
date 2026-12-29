"""Run from a Linux checkout with the v1.3.2 tag."""
import argparse
import csv
from pathlib import Path
import subprocess
import tempfile

here = Path(__file__).resolve().parent
root = here.parents[1]
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('--baseline', action='store_true')
parser.add_argument('--repeat', action='store_true')
args = parser.parse_args()
(root/"build-temp").mkdir(exist_ok=True)
out = Path(tempfile.mkdtemp(prefix='striping-', dir=root/'build-temp'))
print(out, flush=True)
old = out/'v1.3.2'
old.mkdir()
for name in subprocess.check_output(['git','ls-tree','-r','--name-only','v1.3.2','src'],
                                    cwd=root, text=True).splitlines():
    if name.endswith('.pas'):
        (old/Path(name).name).write_bytes(subprocess.check_output(
            ['git','show','v1.3.2:'+name],cwd=root))
variants = ['default','adaptive']
if args.repeat:
    variants = ['default','current','16']
elif not args.baseline:
    variants += ['current','4','8','16','32','64']
keys = ['integer','string']
programs = {}
for key in keys:
    for name in dict.fromkeys('striped' if v.isdigit() else v for v in variants):
        dest = out/(key+'-'+name)
        dest.mkdir()
        flags = ['-dStringKeys'] if key=='string' else []
        if name=='adaptive':
            flags.append('-dTSC_ADAPTIVE_DICTIONARY')
        if name=='striped':
            flags.append('-dStriped')
        src = old if name in ('default','adaptive') else root/'src'
        subprocess.run(['fpc','-B','-O3','-XX',*flags,'-Fu'+str(src),'-FU'+str(dest),
                        '-FE'+str(dest),str(here/'Striping.pas')],cwd=dest,check=True)
        programs[key,name] = dest/'Striping'

with (out/'raw.csv').open('w',newline='') as f:
    writer = csv.writer(f,lineterminator='\n')
    writer.writerow('trial key variant job workers elapsed_ns spread_ns empty_bytes full_bytes'.split())
    for trial in (range(9, 28) if args.repeat else range(9)):
        i = trial % len(variants)
        for variant in variants[i:]+variants[:i]:
            for key in (keys if trial%2 else keys[::-1]):
                name = 'striped' if variant.isdigit() else variant
                rows = subprocess.check_output([programs[key,name],str(trial),
                    variant if variant.isdigit() else '0'], timeout=90, text=True)
                for row in csv.reader(rows.splitlines()):
                    writer.writerow([trial,key,variant,*row])
                f.flush()
        print(trial,flush=True)
