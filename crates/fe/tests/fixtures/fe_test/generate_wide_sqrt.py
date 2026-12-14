from pathlib import Path
from math import isqrt
from random import Random
import subprocess
M=1<<256
MAX=M-1
rng=Random(20261212)
def unique(xs): return list(dict.fromkeys(xs))
def hx(x): return f'0x{x:x}'
def cases(d):
 scale=10**d
 threshold=M//scale+1
 raw=[0,1,2,threshold-1,threshold,threshold+1,(1<<128)-1,1<<128,(1<<128)+1,(1<<192)-1,1<<192,(1<<192)+1,MAX-1,MAX]
 raw += [rng.getrandbits(256) for _ in range(8)]
 return [(x,isqrt(x*scale)) for x in unique(x for x in raw if 0<=x<=MAX)]
p=Path('wide_sqrt_reference.fe')
with p.open('w') as f:
 f.write('// Python arbitrary-precision isqrt expected values from generate_wide_sqrt.py.\nuse core::fixed::UFixed\nuse core::hint::black_box\n\n')
 for d in (1,38,77):
  rows=cases(d)
  f.write(f'const CASES_{d}: [(u256, u256); {len(rows)}] = [\n')
  for x,y in rows: f.write(f'    ({hx(x)}, {hx(y)}),\n')
  f.write(']\n\n')
 f.write('''#[test]\nfn wide_sqrt_reference_vectors() {\n    for (raw, expected) in CASES_1 {\n        assert!(UFixed<1>::from_raw(black_box(raw)).sqrt().raw() == expected)\n    }\n    for (raw, expected) in CASES_38 {\n        assert!(UFixed<38>::from_raw(black_box(raw)).sqrt().raw() == expected)\n    }\n    for (raw, expected) in CASES_77 {\n        assert!(UFixed<77>::from_raw(black_box(raw)).sqrt().raw() == expected)\n    }\n}\n''')
subprocess.run(["fe", "fmt", str(p)], check=True)
print('cases',sum(len(cases(d)) for d in (1,38,77)),'bytes',p.stat().st_size)
