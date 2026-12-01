import json,os
from http.client import HTTPConnection
ST=[[] for _ in range(32)];JP=[[] for _ in range(32)]
for s in range(32):
 r,c=s//4,(s%4)*2+(s//4&1)
 for dr,dc in((1,1),(1,-1),(-1,1),(-1,-1)):
  r2,c2=r+dr,c+dc
  if 0<=r2<8 and 0<=c2<8:
   t=r2*4+c2//2;ST[s].append((dr,t));r3,c3=r+2*dr,c+2*dc
   if 0<=r3<8 and 0<=c3<8:JP[s].append((dr,t,r3*4+c3//2))
PV=[0,1,3,1,3];FW=[0,1,0,-1,0];MA=[10,8,6,6,8,10,12,0];INF=10**7;TT={};ND=[0,0];EV=[0,0]
def ct(pc,s):
 r,c=s//4,(s%4)*2+(s//4&1);sg=1 if pc<3 else-1
 if pc%2:return sg*(100+MA[r if sg>0 else 7-r]+(3 if 1<c<6 else 0))
 return sg*(160+3*min(c,7-c,r,7-r))
def caps(bd,s,pc,path,out):
 got=0;fwd=FW[pc]
 for dr,mid,land in JP[s]:
  if fwd and dr!=fwd:continue
  mp=bd[mid]
  if mp and(mp<3)!=(pc<3)and not bd[land]:
   got=1;bd[mid]=bd[s]=0
   if(pc==1 and land>27)or(pc==3 and land<4):bd[land]=pc+1;out.append(path+(land,));bd[land]=0
   else:bd[land]=pc;caps(bd,land,pc,path+(land,),out);bd[land]=0
   bd[mid],bd[s]=mp,pc
 if not got and len(path)>1:out.append(path)
def gen(bd,side):
 lo=1 if side==0 else 3;out=[];own=[]
 for s in range(32):
  pc=bd[s]
  if lo<=pc<lo+2:own.append((s,pc));caps(bd,s,pc,(s,),out)
 if out:return out,True
 mv=[]
 for s,pc in own:
  fwd=FW[pc]
  for dr,t in ST[s]:
   if not(fwd and dr!=fwd)and not bd[t]:mv.append((s,t))
 return mv,False
def apply(bd,p):
 pc=bd[p[0]];tk=[];bd[p[0]]=0;EV[0]-=ct(pc,p[0])
 if pc%2:EV[1]-=1
 for a,b in zip(p,p[1:]):
  if abs(a-b)>5:
   m=next(t[1]for t in JP[a]if t[2]==b);v=bd[m];tk.append((m,v));bd[m]=0;EV[0]-=ct(v,m)
   if v%2:EV[1]-=1
 e=p[-1];npc=pc
 if pc==1 and e>27:npc=2
 elif pc==3 and e<4:npc=4
 if npc%2:EV[1]+=1
 bd[e]=npc;EV[0]+=ct(npc,e);return tk
def undo(bd,p,tk,pc0):
 e=p[-1];npc=bd[e];EV[0]-=ct(npc,e)
 if npc%2:EV[1]-=1
 bd[e]=0;bd[p[0]]=pc0;EV[0]+=ct(pc0,p[0])
 if pc0%2:EV[1]+=1
 for m,v in tk:
  bd[m]=v;EV[0]+=ct(v,m)
  if v%2:EV[1]+=1
def ordr(mv,bd,tt):
 def key(m):
  if m==tt:return-10**9
  e=m[-1];return-sum(PV[bd[next(t[1]for t in JP[a]if t[2]==b)]]for a,b in zip(m,m[1:])if abs(a-b)>5)-(500 if(bd[m[0]]==1 and e>27)or(bd[m[0]]==3 and e<4)else 0)
 mv.sort(key=key)
def search(bd,side,d,al,be,nc):
 ND[0]+=1
 if ND[0]>ND[1]or nc>=40:return 0
 mv,cp=gen(bd,side)
 if not mv:return-INF
 if d<=0:
  if not cp:return (EV[0]*2//3 if EV[1]==0 else EV[0])*(1 if side==0 else-1)
  d=1
 key=(bytes(bd),side);ordr(mv,bd,TT.get(key))
 best=-INF;bm=None;first=1
 for m in mv:
  pc0=bd[m[0]];tk=apply(bd,m)
  if first:v=-search(bd,1-side,d-1,-be,-al,0 if tk else nc+1);first=0
  else:
   v=-search(bd,1-side,d-1,-al-1,-al,0 if tk else nc+1)
   if al<v<be:v=-search(bd,1-side,d-1,-be,-al,0 if tk else nc+1)
  undo(bd,m,tk,pc0)
  if ND[0]>ND[1]:return 0
  if v>best:best,bm=v,m
  if v>al:al=v
  if al>=be:break
 TT[key]=bm;return best
def choose(pos,legal):
 f=pos.split();bd=[{".":0,"b":1,"B":2,"w":3,"W":4}[ch]for ch in f[0]]
 side=0 if f[1]=="b"else 1;nc=int(f[2]);paths={}
 for ls in legal:paths[tuple((int(ls[i+1])-1)*4+(ord(ls[i])-97)//2 for i in range(0,len(ls),2))]=ls
 if len(paths)==1:return legal[0]
 EV[0]=sum(ct(pc,s)for s,pc in enumerate(bd)if pc);EV[1]=sum(pc%2 for pc in bd)
 ND[0]=0
 if len(TT)>250000:TT.clear()
 np=32-bd.count(0);ND[1]=15000+7000*(np<12);best=None;mv=gen(bd,side)[0];cand=[m for m in mv if m in paths];d=1
 while d<40:
  cur=None;cv=-INF-1;al=-INF;ordr(cand,bd,best)
  for m in cand:
   pc0=bd[m[0]];tk=apply(bd,m);v=-search(bd,1-side,d-1,-INF,-al,0 if tk else nc+1);undo(bd,m,tk,pc0)
   if ND[0]>ND[1]:cur=None;break
   if v>cv:cv,cur=v,m
   if v>al:al=v
  if cur is None:break
  best=cur;d+=1
  if cv>INF-1000:break
 return paths.get(best,legal[0])
def play():
 u=os.environ["MAKEFUN_ENV_URL"].split("//")[1].split(":");cn=HTTPConnection(u[0],int(u[1]))
 def post(p,b):
  cn.request("POST",p,json.dumps(b),{"content-type":"application/json"});r=cn.getresponse();return json.loads(r.read())
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
if os.getenv("MAKEFUN_ENV_URL"):play()
