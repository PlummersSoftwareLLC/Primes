"""Private validation, no performance runs."""
import os, struct, subprocess, sys, math
from pathlib import Path
exe=str(Path(sys.argv[1]).resolve())
def call(*args,**kw):
 return subprocess.run([exe,*args],capture_output=True,timeout=90,**kw)
for command,msg in [('test',b'PASS 218 bounds x 2 modes, 78285594 full independent flag comparisons'),('test-cli',b'PASS strict CLI/format controls')]:
 p=call(command)
 assert p.returncode==0 and p.stdout.startswith(msg) and not p.stderr,(command,p)
 with open('/dev/full','wb') as f:
  p=subprocess.run([exe,command],stdout=f,stderr=subprocess.PIPE,timeout=90)
  assert p.returncode==1 and b'write failed' in p.stderr,(command,p)
 print('PASS',command,'normal and /dev/full')
cpus=sorted(os.sched_getaffinity(0))
first=str(cpus[0])
bad=[('garbage',),('test','extra'),('--threads',),('--cpus',),('--threads','0'),('--threads','257'),('--threads','-1'),('--threads','1x'),('--threads','+1'),('--threads',' 1'),('--threads','１'),('--threads','18446744073709551616'),('--cpus',''),('--cpus',first+','+first),('--cpus','1048576'),('--cpus','-1'),('flags','wrong','5'),('flags','compiled','-1'),('flags','compiled','10000001'),('flags','compiled','1x'),('smoke','0','0','0'),('smoke','1000','5',first),('smoke','1000','0.009999999',first),('smoke','1000','NaN',first),('smoke','1000','0.02',first+','+first)]
if len(cpus)<256:bad.append(('--threads',str(len(cpus)+1)))
if len(cpus)>=3:bad.append(('smoke','0','0.02',','.join(map(str,cpus[:3]))))
for args in bad:
 p=call(*args);assert p.returncode==1 and not p.stdout and p.stderr.startswith(b'error:'),(args,p)
print('PASS',len(bad),'malformed requests, no official output')
flags=0
for n in (0,1,2,7,29,30,31,49,50,1000,10200,10201,10202,999999,1000000,1000001,1030300,1030301,1030302,2000000):
 expected=bytearray(b'\x01')*(n+1);expected[0]=0
 if n>=1:expected[1]=0
 for f in range(2,math.isqrt(n)+1):
  if expected[f]:expected[f*f::f]=b'\x00'*((n-f*f)//f+1)
 for mode in ('compiled','direct'):
  p=call('flags',mode,str(n));assert p.returncode==0 and not p.stderr and p.stdout==expected,(mode,n)
  flags+=len(expected)
print('PASS',flags,'external exact flags')
for n,count in [(0,0),(1000000,78498)]:
 for workers in range(1,min(len(cpus),2)+1):
  p=call('smoke',str(n),'0.1',','.join(map(str,cpus[:workers])))
  assert p.returncode==0 and not p.stdout and p.stderr.startswith(f'local correctness smoke: workers={workers} primes={count} '.encode()),p
  print(p.stderr.decode().strip())
with open('/dev/full','wb') as f:
 p=subprocess.run([exe,'flags','compiled','1000'],stdout=f,stderr=subprocess.PIPE,timeout=10)
 assert p.returncode==1 and b'flags write failed' in p.stderr
print('PASS flags /dev/full; no five-second timing')
