import json,os,urllib.request
E=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh"
R=[i//4 for i in range(32)]
C=[2*(i%4)+(R[i]&1) for i in range(32)]
ST=[[] for _ in range(32)];JP=[[] for _ in range(32)];MI={}
for i in range(32):
 for dr in(-1,1):
  for df in(-1,1):
   r=R[i]+dr;f=C[i]+df
   if -1<r<8 and -1<f<8:
    j=r*4+(f-(r&1))//2;ST[i].append((j,dr))
    r2=r+dr;f2=f+df
    if -1<r2<8 and -1<f2<8:
     k=r2*4+(f2-(r2&1))//2;JP[i].append((j,k,dr));MI[i,k]=j
MR=[(7-R[i])*4+(C[i]-((7-R[i])&1))//2 for i in range(32)]
PM=[5*R[i]+6*(R[i]==0)+4*(2<=C[i]<=5 and 2<=R[i]<=5) for i in range(32)]
PK=[6*(2<=C[i]<=5 and 2<=R[i]<=5) for i in range(32)]
VT=[]
for i in range(32):VT.append((-(300+PK[MR[i]]),-(100+PM[MR[i]]),0,100+PM[i],300+PK[i]))
TT={};H={};K={};N=BUD=0
class AB(Exception):pass
def gen(b,s,st=1):
 cp=[]
 def jp(i,a,tk,pc):
  e=0
  for m,l,dr in JP[i]:
   if b[m]*s<0 and not b[l] and (pc==2*s or dr==s):
    v=b[m];b[m]=0;b[i]=0;b[l]=pc;e=1
    if abs(pc)==1 and R[l]==(7 if s>0 else 0):cp.append((a,l,tk+(m,)))
    else:jp(l,a,tk+(m,),pc)
    b[l]=0;b[i]=pc;b[m]=v
  if not e and tk:cp.append((a,i,tk))
 for i,p in enumerate(b):
  if p*s>0:jp(i,i,(),p)
 if cp:return cp
 if not st:return []
 st=[]
 for i,p in enumerate(b):
  if p*s>0:
   for j,dr in ST[i]:
    if not b[j] and (p==2*s or dr==s):st.append((i,j,()))
 return st
def anystep(b,s):
 return any(not b[j] and (p==2*s or dr==s) for i,p in enumerate(b) if p*s>0 for j,dr in ST[i])
def ap(b,m):
 a,z,cp=m;pc=b[a];sv=[b[c] for c in cp];b[a]=0
 for c in cp:b[c]=0
 cr=abs(pc)==1 and R[z]==(7 if pc>0 else 0)
 b[z]=-2 if cr and pc<0 else 2 if cr else pc
 return pc,sv
def un(b,m,pc,sv):
 a,z,cp=m;b[z]=0
 for c,v in zip(cp,sv):b[c]=v
 b[a]=pc
def ev(b,s):
 t=0;m=0;n=0
 for i,p in enumerate(b):
  if p:
   n+=1;t+=VT[i][p+2]
   for j,dr in ST[i]:
    if not b[j] and (abs(p)==2 or dr*p>0):m+=p//abs(p)
 t+=t*(24-n)//32+5*m
 return t*s+6
def srch(b,s,d,al,be,nc):
 global N
 N+=1
 if N>BUD:raise AB
 if nc>=40:return 0
 k=None
 if d>=1:
  k=(tuple(b),s,d);a0=al
  e=TT.get(k)
  if e:
   sc,fl=e
   if fl==0:return sc
   if fl==1:al=max(al,sc)
   else:be=min(be,sc)
   if al>=be:return sc
 mv=gen(b,s,d>0)
 if not mv:
  if d<=0 and anystep(b,s):return ev(b,s)
  return -10000-d
 if len(mv)>1:mv.sort(key=lambda m:H.get((m[0],m[1]),0)+(abs(b[m[2][0]])*10 if m[2] else 0)+(400 if K.get(d)==(m[0],m[1]) else 0),reverse=True)
 best=-99999
 for m in mv:
  pc,sv=ap(b,m)
  sc=-srch(b,-s,d-1,-be,-al,0 if m[2] else nc+1)
  un(b,m,pc,sv)
  if sc>best:best=sc
  if sc>al:al=sc
  if al>=be:
   q=(m[0],m[1]);H[q]=H.get(q,0)+d*d;K[d]=q
   break
 if k:TT[k]=(best,0 if best>a0 and best<be else 1 if best>=be else 2)
 return best
def choose(b,s,nc,lm):
 global N,BUD
 if len(lm)==1:return lm[0]
 BUD=20000 if sum(map(bool,b))<=12 else 10000
 im=[(m[0][0],m[0][-1],m[1]) for m in lm]
 best=0
 for d in range(1,10):
  N=0
  try:
   cur=0;cs=-99999;al=-99999
   for j,m in enumerate(im):
    pc,sv=ap(b,m)
    sc=-srch(b,-s,d-1,-99999,-al,0 if m[2] else nc+1)
    un(b,m,pc,sv)
    if sc>cs:cs=sc;cur=j
    if sc>al:al=sc
   best=cur
   if N>BUD//3:break
  except AB:
   break
 return lm[best]
def idx(nm):
 r=int(nm[1])-1
 return r*4+((ord(nm[0])-97)-(r&1))//2
def parse_mv(mv):
 pth=tuple(idx(mv[i:i+2]) for i in range(0,len(mv),2))
 cp=tuple(MI[a,b] for a,b in zip(pth,pth[1:]) if R[b]-R[a] in(2,-2))
 return pth,cp
def parse_pos(p):
 f=p.split();bd=[0]*32
 for i,ch in enumerate(f[0]):bd[i]={'b':1,'B':2,'w':-1,'W':-2}.get(ch,0)
 return bd,1 if f[1]=='b' else -1,int(f[2])
def post(p,bo):
 q=urllib.request.Request(E+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(q) as r:return json.load(r)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b,s,nc=parse_pos(g["position"])
  lm=[parse_mv(m) for m in g["legal_moves"]]
  mv=choose(b,s,nc,lm)
  ms=''.join(F[C[i]]+str(R[i]+1) for i in mv[0])
  try:g=post("/move",{"game":g["game"],"move":ms})
  except Exception:
   g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
