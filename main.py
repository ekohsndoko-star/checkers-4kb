import json,os,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):
 r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(r) as x:return json.load(x)
def IX2(r,f):return r*4+(f-(r&1))//2 if 0<=r<8 and 0<=f<8 else -1
ST=[];JM=[];MID={}
for i in range(32):
 r,f=i//4,(i%4)*2+(i//4)%2;st=[];jm=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  st.append(IX2(r+dr,f+df));jm.append(IX2(r+2*dr,f+2*df))
 ST.append(st);JM.append(jm)
 for d in range(4):
  if jm[d]>=0:MID[(i,jm[d])]=st[d]
PM=(4,6,6,4,3,5,5,3,6,9,9,6,10,14,14,10,16,20,20,16,24,30,30,24,38,46,46,38,0,0,0,0)
PK=(0,3,3,0,3,8,8,3,3,10,10,3,3,12,12,3,3,12,12,3,3,10,10,3,3,8,8,3,0,3,3,0)
D={1:(0,1),-1:(2,3),2:(0,1,2,3),-2:(0,1,2,3)}
ZB=[_x:=987654321]
for i in range(159):ZB.append(_x:=(_x*6364136223846793005+1442695040888963407)&(2**64-1))
def CR(p,e):return p*2 if(p==1 and e>=28)or(p==-1 and e<4)else p
def ps(p,i):
 if p<0:return-ps(-p,31-i)
 return(100+PM[i])if p==1 else(180+PK[i])
def caps(bd,s,p,path,out):
 for d in D[p]:
  m=ST[s][d]
  if m<0:continue
  l=JM[s][d];v=bd[m]
  if l>=0 and v and (v>0)!=(p>0) and not bd[l]:
   bd[m]=0;bd[s]=0
   bd[l]=CR(p,l);cr=bd[l]==p*2
   n=len(out)
   if not cr:caps(bd,l,bd[l],path+(l,),out)
   if cr or len(out)==n:out.append(path+(l,))
   bd[s]=p;bd[m]=v;bd[l]=0
def gen(bd,side):
 out=[];q=[]
 for s in range(32):
  p=bd[s]
  if p and (p>0)==(side>0):
   caps(bd,s,p,(s,),out)
   for d in D[p]:
    t=ST[s][d]
    if t>=0 and not bd[t]:q.append((s,t))
 return (out,True) if out else (q,False)
TT={};ND=[0];BUD=24000;ZH=[0];SC=[0];NP=[0];MT=[0]
def pv(p):return(100 if p*p==1 else 180)*(1 if p>0 else -1)
def upd(i,p,s):ZH[0]^=ZB[i*5+p+2];SC[0]+=s*ps(p,i);MT[0]+=s*pv(p)
def srch(bd,side,dep,al,be,ply,nc):
 ND[0]+=1
 if ND[0]>=BUD:raise TimeoutError
 if nc>=40:return 0
 mv,isc=gen(bd,side)
 if not mv:return -100000+ply
 if dep<=0 and not isc:
  v=SC[0]
  if NP[0]<24:v+=MT[0]*(24-NP[0])//14
  return v*side
 key=(ZH[0],side,max(dep,0))
 ent=TT.get(key)or(0,0,0,None);tm=ent[3]if ent[0]>=dep else None
 if ent[0]>=dep and ent[2]:return ent[1]
 if dep<=0:dep=1
 def ordv(m):
  v=0
  if m==tm:v+=1<<28
  for a,b in zip(m,m[1:]):
   if abs(a//4-b//4)==2:
    w=MID[(a,b)];v+=(1<<20)+(300 if abs(bd[w])==2 else 100)
  return v
 mv.sort(key=ordv,reverse=True)
 best=-10**9;a0=al
 for path in mv:
  s0=path[0];p=bd[s0];e=path[-1];cp=[]
  for a,b in zip(path,path[1:]):
   if abs(a//4-b//4)==2:
    m=MID[(a,b)];cp.append((m,bd[m]))
  for sq,val in cp:bd[sq]=0;upd(sq,val,-1)
  bd[s0]=0;upd(s0,p,-1);np2=CR(p,e)
  bd[e]=np2;upd(e,np2,1);NP[0]-=len(cp)
  try:v=-srch(bd,-side,dep if cp else dep-1,-be,-al,ply+1,0 if cp else nc+1)
  finally:
   bd[s0]=p;bd[e]=0;upd(e,np2,-1);NP[0]+=len(cp);upd(s0,p,1)
   for sq,val in cp:bd[sq]=val;upd(sq,val,1)
  if v>best:best=v;bm=path
  if v>al:al=v
  if al>=be:break
 TT[key]=(dep,best,a0<best<be,bm)
 return best
def apply_env(bd,ms):
 path=tuple((int(ms[i+1])-1)*4+((ord(ms[i])-97)-(int(ms[i+1])-1)%2)//2 for i in range(0,len(ms),2));s0=path[0];p=bd[s0];cp=[]
 for a,b in zip(path,path[1:]):
  if abs(a//4-b//4)==2:
   m=MID[(a,b)]
   cp.append((m,bd[m]));bd[m]=0
 e=path[-1];bd[s0]=0;bd[e]=CR(p,e)
 return cp
def load(b):
 ZH[0]=0;SC[0]=0;NP[0]=0;MT[0]=0
 for i,p in enumerate(b):
  if p:upd(i,p,1);NP[0]+=1
def choose(g):
 pf=g["position"].split();bd=[{".":0,"b":1,"B":2,"w":-1,"W":-2}[c] for c in pf[0]]
 side=1 if g["colour"][0]=="b" else -1
 legal=g["legal_moves"]
 if len(legal)==1:return legal[0]
 cands=[]
 for ms in legal:
  b2=bd[:];cp=apply_env(b2,ms);cands.append([ms,b2,cp,0])
 TT.clear();ND[0]=0
 nc=int(pf[2])
 best=legal[0]
 try:
  for dep in range(1,40):
   al=-10**9
   for c in cands:
    load(c[1])
    v=-srch(c[1],-side,dep-1,-10**9,-al,1,0 if c[2] else nc+1)
    c[3]=v
    if v>al:al=v
   cands.sort(key=lambda c:-c[3])
   best=cands[0][0]
 except TimeoutError:pass
 return best
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g)})
