import json,os,urllib.request as U
E=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 q=U.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with U.urlopen(q) as r:return json.loads(r.read())
R=[i//4 for i in range(32)]
F=[(i%4)*2+(i//4&1) for i in range(32)]
NB=[]
for i in range(32):
 t=[]
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  rr,ff=R[i]+dr,F[i]+df;k=ff-(rr&1)
  t.append(rr*4+k//2 if 0<=rr<8 and 0<=k<8 and k%2==0 else -1)
 NB.append(t)
A=[0,3,6,10,15,21,28,0]
C=[3 if 1<F[i]<6 and 1<R[i]<6 else 0 for i in range(32)]
KG=170
V1=[100+A[R[i]]+(5 if R[i]==0 else 0)+C[i] for i in range(32)]
V2=[KG+2*C[i] for i in range(32)]
SQ={}
for i in range(32):SQ["abcdefgh"[F[i]]+str(R[i]+1)]=i
def dirs(p):
 return (0,1,2,3) if p%2==0 else (0,1) if p==1 else (2,3)
def mid(a,c):
 r=(R[a]+R[c])//2;f=(F[a]+F[c])//2
 return r*4+(f-(r&1))//2
def caps(b,s):
 p=b[s];side=1 if p>2 else 0;out=[]
 def rec(b,s,path):
  p=b[s];f=0
  for d in dirs(p):
   m=NB[s][d]
   if m<0:continue
   l=NB[m][d]
   if l<0 or b[l] or not b[m] or (b[m]>2)==(side==1):continue
   f=1;nb=b[:];nb[s]=0;nb[m]=0
   if (p==1 and l>27) or (p==3 and l<4):nb[l]=p+1;out.append((nb,path+[l]))
   else:nb[l]=p;rec(nb,l,path+[l])
  if not f and len(path)>1:out.append((b,path))
 rec(b,s,[s])
 return out
def gen(b,side):
 out=[]
 for s in range(32):
  p=b[s]
  if p and (p>2)==(side==1):out+=caps(b,s)
 if out:return out,1
 for s in range(32):
  p=b[s]
  if p and (p>2)==(side==1):
   for d in dirs(p):
    t=NB[s][d]
    if t>=0 and not b[t]:
     nb=b[:];nb[s]=0;nb[t]=p+1 if (p==1 and t>27) or (p==3 and t<4) else p
     out.append((nb,[s,t]))
 return out,0
def ev(b):
 s=0
 for i,p in enumerate(b):
  if p:s+=V1[i] if p==1 else V2[i] if p==2 else -V1[31-i] if p==3 else -V2[31-i]
 return s
TT={}
ND=[0]
GT=[0]
LIM=[5000]
M=300000
def S(b,side,dep,al,be,nc,ply):
 ND[0]+=1
 if ND[0]>LIM[0]:raise TimeoutError
 if nc>=40:return 0
 ent=None
 if dep>0:
  ent=TT.get((bytes(b),side))
  if ent and ent[0]>=dep:
   v,f=ent[1],ent[2]
   if f==0:return v
   if f==1:al=max(al,v)
   else:be=min(be,v)
   if al>=be:return v
 ms,isc=gen(b,side)
 if not ms:return -100000+ply
 if dep<=0 and not isc:return ev(b) if side==0 else -ev(b)
 def kf(m):
  path=m[1]
  if isc:
   v=0
   for a,c in zip(path,path[1:]):
    if abs(R[c]-R[a])==2:v+=3 if b[mid(a,c)]%2==0 else 1
   return -v
  return -40 if b[path[0]] in(1,3) and(path[-1]>27 or path[-1]<4) else 0
 ms.sort(key=kf)
 if ent and ent[3]:
  for i,m in enumerate(ms):
   if m[1]==ent[3]:ms.insert(0,ms.pop(i));break
 best=-M;bp=None;a0=al
 for nb,path in ms:
  v=-S(nb,1-side,dep-1 if dep else 0,-be,-al,0 if isc else nc+1,ply+1)
  if v>best:best=v;bp=path
  if v>al:al=v
  if al>=be:break
 if dep>0 and abs(best)<90000:
  TT[(bytes(b),side)]=(dep,best,0 if a0<best<be else 1 if best>=be else 2,bp)
 return best
def apply(b,path):
 nb=b[:];p=nb[path[0]];nb[path[0]]=0
 for a,c in zip(path,path[1:]):
  if abs(R[c]-R[a])==2:nb[mid(a,c)]=0
 nb[path[-1]]=p+1 if (p==1 and path[-1]>27) or (p==3 and path[-1]<4) else p
 return nb
def choose(g):
 pos=g["position"].split()
 b=[{".":0,"b":1,"B":2,"w":3,"W":4}[c] for c in pos[0]]
 side=0 if pos[1]=="b" else 1
 nc=int(pos[2])
 roots=[]
 for mv in g["legal_moves"]:
  path=[SQ[mv[i:i+2]] for i in range(0,len(mv),2)]
  roots.append([mv,apply(b,path),path,0])
 if len(roots)==1:return roots[0][0]
 ND[0]=0
 LIM[0]=8000 if GT[0]<9e6 else 4500 if GT[0]<14e6 else 2200
 best=roots[0][0]
 for dep in range(1,40):
  al=-M;sv=[]
  try:
   for r in roots:
    v=-S(r[1],1-side,dep-1,-M,-al,0 if abs(R[r[2][1]]-R[r[2][0]])==2 else nc+1,1)
    r[3]=v;sv.append((v,r[0]))
    if v>al:al=v
  except TimeoutError:
   if sv:best=max(sv)[1]
   break
  roots.sort(key=lambda r:-r[3])
  best=roots[0][0]
 GT[0]+=ND[0]
 return best
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  try:m=choose(g)
  except Exception:m=g["legal_moves"][0]
  try:g=post("/move",{"game":g["game"],"move":m})
  except Exception:g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
