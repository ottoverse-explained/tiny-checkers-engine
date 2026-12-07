import json,os,sys,urllib.request as U
X=[];Y=[];STP=[];JMP=[];MID={}
for s in range(32):
 y=s>>2;x=(s&3)*2+(y&1);X.append(x);Y.append(y);st=[-1]*4;jm=[None]*4
 for d,(dx,dy) in enumerate(((-1,1),(1,1),(-1,-1),(1,-1))):
  nx,ny=x+dx,y+dy
  if 0<=nx<8 and 0<=ny<8:
   t=ny*4+(nx>>1);st[d]=t;lx,ly=x+2*dx,y+2*dy
   if 0<=lx<8 and 0<=ly<8:
    l=ly*4+(lx>>1);jm[d]=(t,l);MID[(s,l)]=t
 STP.append(st);JMP.append(jm)
DR={1:(0,1),-1:(2,3),2:(0,1,2,3),-2:(0,1,2,3)}
def caps(b,s,v):
 sd=1 if v>0 else -1;r=[];mn=abs(v)==1;cr=7 if sd>0 else 0
 def dfs(bd,p,path):
  e=0
  for d in DR[v]:
   j=JMP[p][d]
   if j:
    m,l=j
    if bd[m]*sd<0 and bd[l]==0:
     e=1;b2=bd[:];b2[l]=v;b2[p]=0;b2[m]=0
     if mn and l>>2==cr:r.append(path+(l,))
     else:dfs(b2,l,path+(l,))
  if not e and len(path)>1:r.append(path)
 dfs(b,s,(s,));return r
def gen(b,sd):
 c=[]
 for s in range(32):
  v=b[s]
  if v*sd>0:
   for d in DR[v]:
    j=JMP[s][d]
    if j and b[j[0]]*sd<0 and b[j[1]]==0:c.append(s);break
 if c:
  r=[]
  for s in c:r+=caps(b,s,b[s])
  return r,1
 ms=[]
 for s in range(32):
  v=b[s]
  if v*sd<=0:continue
  for d in DR[v]:
   t=STP[s][d]
   if t>=0 and b[t]==0:ms.append((s,t))
 return ms,0
def apl(b,mv,sd):
 b2=b[:];v=b2[mv[0]];b2[mv[0]]=0
 for a,c in zip(mv,mv[1:]):
  if (a,c) in MID:b2[MID[(a,c)]]=0
 if abs(v)==1 and mv[-1]>>2==(7 if sd>0 else 0):v=2*sd
 b2[mv[-1]]=v;return b2
AD=[0,0,2,4,7,11,16,0];MT=[];KT=[];KV=200
for s in range(32):
 y=Y[s];x=X[s]
 MT.append(AD[y]+(3 if 2<=y<=5 and 2<=x<=5 else 0)-(1 if x in (0,7) else 0)+((8 if x in (2,6) else 4 if x==4 else 0) if y==0 else 0))
 KT.append(3*(min(x,7-x)+min(y,7-y))-6)
def ev(b):
 s=0;m=0;n=0
 for i,v in enumerate(b):
  if v:
   n+=1
   if abs(v)==1:t=100+MT[i if v>0 else 31-i];u=100
   else:t=KV+KT[i];u=KV
   if v>0:s+=t;m+=u
   else:s-=t;m-=u
 t=m*(24-n);s+=t//96 if t>=0 else -((-t)//96)
 return s
INF=999999;CAP=5500;TT={};nd=[0];KL=[[None,None] for _ in range(256)]
class T(Exception):pass
def vsum(b,mv):
 s=0
 for x,y in zip(mv,mv[1:]):
  if (x,y) in MID:s+=10*abs(b[MID[(x,y)]])
 return s
def sr(b,sd,dep,a,be,ply,q,pl):
 nd[0]+=1
 if nd[0]>CAP:raise T
 if q>=40:return 0,None
 ms,cp=gen(b,sd)
 if not ms:return -100000+ply,None
 if pl+ply>=400:return 0,None
 if dep<=0 and not cp:return sd*ev(b),None
 k=(bytes([v+2 for v in b]),sd,q);tt=TT.get(k);bm=None
 if tt:
  bm=tt[3]
  if tt[0]>=dep:
   if tt[2]==0:return tt[1],bm
   if tt[2]==1:be=min(be,tt[1])
   else:a=max(a,tt[1])
   if a>=be:return tt[1],bm
 if cp:ms.sort(key=lambda mv:-vsum(b,mv))
 elif bm and bm in ms:ms.remove(bm);ms.insert(0,bm)
 if not cp:
  for kk in KL[ply]:
   if kk in ms and ms[0]!=kk:ms.remove(kk);ms.insert(1 if bm else 0,kk)
 a0=a;best=-INF;bmv=ms[0]
 for mv in ms:
  cap=(mv[0],mv[1]) in MID
  v=-sr(apl(b,mv,sd),-sd,dep-1,-be,-a,ply+1,0 if cap else q+1,pl+1)[0]
  if v>best:best=v;bmv=mv
  if v>a:a=v
  if a>=be:
   if not cap and mv!=KL[ply][0]:KL[ply][1]=KL[ply][0];KL[ply][0]=mv
   break
 TT[k]=(dep,best,0 if a0<best<be else (1 if best<=a0 else 2),bmv)
 return best,bmv
def root(b,sd,q,pl):
 ms,cp=gen(b,sd)
 if len(ms)<=1:return ms[0] if ms else None
 if len(TT)>120000:TT.clear()
 nd[0]=0;best=ms[0];dep=1
 while dep<64:
  try:v,mv=sr(b,sd,dep,-INF,INF,0,q,pl)
  except T:break
  if mv:best=mv
  dep+=1
 return best
def nm(s):return chr(97+X[s])+str(Y[s]+1)
URL=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL is not set")
def P(p,o):
 q=U.Request(URL+p,data=json.dumps(o).encode(),headers={"content-type":"application/json"})
 return json.loads(U.urlopen(q).read() or b"{}")
MP={"b":1,"B":2,"w":-1,"W":-2,".":0}
def pb(t):
 f=t.split();return [MP[c] for c in f[0]],(1 if f[1]=="b" else -1),int(f[2])
def choose(g):
 b,sd,q=pb(g["position"])
 mv=root(b,sd,q,g.get("plies",0));s="".join(nm(x) for x in mv) if mv else ""
 if s in g["legal_moves"]:return s
 return max(g["legal_moves"],key=len)
def main():
 while True:
  g=P("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=P("/move",{"game":g["game"],"move":choose(g)})
if __name__=="__main__":main()
