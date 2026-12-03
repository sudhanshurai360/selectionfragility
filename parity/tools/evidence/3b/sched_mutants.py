import sys, struct, math, numpy as np
D=sys.argv[1].rstrip("/")+"/"  # folder holding cases.bin and expected.bin from gen_cases.py
with open(D+"cases.bin","rb") as f:
    k=struct.unpack("<q",f.read(8))[0]; cases=[]
    for _ in range(k):
        n=struct.unpack("<q",f.read(8))[0]; cases.append(np.frombuffer(f.read(8*n),"<f8").copy())
exp=np.fromfile(D+"expected.bin","<f8")
print("cases",len(cases),"elements",sum(c.size for c in cases))
P2=lambda k: math.ldexp(1.0,k)
def _b(m):
    f,e=math.frexp(m); return e-1 if f==0.5 else e
def ee(x, cf, be, twoadd, cnt):
    p=np.asarray(x,float).copy(); n=p.size
    if n==0: return 0.0
    M=(n+1).bit_length(); taus=[]
    while True:
        mu=float(np.max(np.abs(p)))
        if mu==0.0: break
        nt=len(taus)
        if nt>=cf and (nt<=4 or nt&(nt-1)==0):
            beta=mu*P2(M+be)
            if nt==1 and twoadd: lo=taus[0]-beta; hi=taus[0]+beta
            else: lo=math.fsum(taus+[-beta]); hi=math.fsum(taus+[beta])
            if lo==hi: cnt[0]+=1; return lo+0.0
        sigma=P2(M+_b(mu)); q=(sigma+p)-sigma; p=p-q
        taus.append(float(np.add.reduce(q)))
    return math.fsum(taus)+0.0
for cf in (0,1,2,3):
  for twoadd in (False,True):
    for be in (0,-1,-8):
        c=[0]; bad=sum(ee(x,cf,be,twoadd,c).hex()!=e.hex() for x,e in zip(cases,exp))
        print(f"cf={cf} twoadd={twoadd} beta2^{be}: wrong {bad} fired {c[0]}",flush=True)
