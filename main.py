import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
RC=[(i//4,(i%4)*2+i//4%2) for i in range(32)]
NM=["abcdefgh"[c]+str(r+1) for r,c in RC]
N=[[] for _ in range(32)];J=[[] for _ in range(32)]
for i,(r,c) in enumerate(RC):
 for dr,dc in ((-1,-1),(-1,1),(1,-1),(1,1)):
  r2,c2=r+dr,c+dc
  if 0<=r2<8 and 0<=c2<8:N[i].append((r2*4+(c2-r2%2)//2,dr))
  r3,c3=r+2*dr,c+2*dc
  if 0<=r3<8 and 0<=c3<8:J[i].append((r2*4+(c2-r2%2)//2,r3*4+(c3-r3%2)//2))
CE=[max(0,(10-abs(2*r-7)-abs(2*c-7))//2) for r,c in RC]
def ev(b):
 s=0;n=0
 for i,p in enumerate(b):
  if p=='.':continue
  n+=1;v=CE[i]
  if p=='b':s+=100+v+6*RC[i][0]
  elif p=='B':s+=200+v
  elif p=='w':s-=100+v+6*(7-RC[i][0])
  else:s-=200+v
 for i in range(4):
  if b[i]=='b':s+=5
  if b[28+i]=='w':s-=5
 if n<=10:s+=s//6
 return s
def cap(b,i,p,pa,tk,fo,fr,fw,out):
 f=0
 for m,d in J[i]:
  if b[m] in fo and b[d]=='.' and (p in 'BW' or RC[d][0]-RC[i][0]==2*fw):
   f=1;q=b[m];cr=p in 'bw' and RC[d][0]==fr
   b[d]=p;b[i]='.';b[m]='.'
   if cr:out.append((tuple(pa+[d]),tuple(tk+[m])))
   else:cap(b,d,p,pa+[d],tk+[m],fo,fr,fw,out)
   b[i]=p;b[d]='.';b[m]=q
 if not f and tk:out.append((tuple(pa),tuple(tk)))
def gen(b,sd):
 ow='bB' if sd>0 else 'wW';fo='wW' if sd>0 else 'bB';fw=1 if sd>0 else -1;fr=7 if sd>0 else 0
 out=[]
 for i,p in enumerate(b):
  if p in ow:cap(b,i,p,[i],[],fo,fr,fw,out)
 if out:return out
 for i,p in enumerate(b):
  if p in ow:
   for d,dr in N[i]:
    if b[d]=='.' and (p in 'BW' or dr==fw):out.append(((i,d),()))
 return out
def do(b,m):
 s=m[0][0];e=m[0][-1];p=b[s];q=[b[c] for c in m[1]]
 b[e]='B' if p=='b' and RC[e][0]==7 else 'W' if p=='w' and RC[e][0]==0 else p
 b[s]='.'
 for c in m[1]:b[c]='.'
 return p,q
def un(b,m,u):
 p,q=u;s=m[0][0];e=m[0][-1];b[s]=p;b[e]='.'
 for c,v in zip(m[1],q):b[c]=v
TT={};KL=[[0,0] for _ in range(80)];ND=[0];LIM=20000
class A(Exception):pass
def qs(b,a,be,sd):
 ND[0]+=1
 if ND[0]>LIM:raise A
 s=ev(b)*sd
 if s>=be:return be
 if s>a:a=s
 for m in [m for m in gen(b,sd) if m[1]]:
  u=do(b,m);v=-qs(b,-be,-a,-sd);un(b,m,u)
  if v>a:a=v
  if a>=be:break
 return a
def sr(b,d,a,be,sd,pl):
 ND[0]+=1
 if ND[0]>LIM:raise A
 if d<=0:return qs(b,a,be,sd),None
 k=(tuple(b),sd,d);e=TT.get(k);tm=e[2] if e else None
 if e:
  s0,fl,_=e
  if fl==0:return s0,tm
  if fl==1 and s0>=be:return s0,tm
  if fl==2 and s0<=a:return s0,tm
 ms=gen(b,sd)
 if not ms:return -9999+pl,None
 def ok(m):
  v=len(m[1])*300
  if m==tm:v+=10000
  if m==KL[pl][0] or m==KL[pl][1]:v+=200
  p=b[m[0][0]];e2=m[0][-1]
  if (p=='b' and RC[e2][0]==7) or (p=='w' and RC[e2][0]==0):v+=150
  return -v
 ms.sort(key=ok)
 bs=-99999;bm=ms[0];a0=a
 for m in ms:
  u=do(b,m);v,_=sr(b,d-1,-be,-a,-sd,pl+1);un(b,m,u);v=-v
  if v>bs:bs=v;bm=m
  if v>a:a=v
  if a>=be:
   if not m[1]:KL[pl][1]=KL[pl][0];KL[pl][0]=m
   break
 TT[k]=(bs,0 if a0<bs<be else 1 if bs>=be else 2,bm)
 return bs,bm
def root(b,sd,ms):
 bs=ms[0];sc=0;ND[0]=0
 if len(TT)>150000:TT.clear()
 for d in range(1,13):
  try:
   a,be=-99999,99999
   if d>=4:a,be=sc-32,sc+32
   v,mv=sr(b,d,a,be,sd,0)
   if v<=a or v>=be:v,mv=sr(b,d,-99999,99999,sd,0)
   bs,sc=mv,v
  except A:break
 return bs
def post(p,bo):
 r=urllib.request.Request(U+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(r) as x:return json.load(x)
 except Exception as e:sys.exit(str(e))
def choose(po,lg):
 if len(lg)==1:return lg[0]
 f=po.split();b=list(f[0]);sd=1 if f[1]=='b' else -1
 ms=gen(b,sd);m=root(b,sd,ms)
 s=''.join(NM[i] for i in m[0])
 return s if s in lg else lg[0]
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
 print("game",g["game"],g["outcome"],g["reason"],file=sys.stderr)
print("done",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
