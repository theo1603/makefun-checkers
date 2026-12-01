import json,os,urllib.request as u,urllib.error as e
U=os.environ["MAKEFUN_ENV_URL"]
S=[];J=[]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;j=[];s=[]
 for dr in(-1,1):
  for df in(-1,1):
   a=r+dr;c=f+df
   if 0<=a<8 and 0<=c<8:
    s.append(a*4+(c-a%2)//2)
    b=r+2*dr;d=f+2*df
    if 0<=b<8 and 0<=d<8:j.append((a*4+(c-a%2)//2,b*4+(d-b%2)//2))
 J.append(tuple(j));S.append(tuple(s))
V=[[0]*32 for _ in range(5)]
for i in range(32):
 r=i//4;f=(i%4)*2+r%2;c=2 if 2<=f<=5 else 0
 V[1][i]=100+4*r+c+(4 if r==0 else 0)
 V[3][i]=-100-4*(7-r)-c-(4 if r==7 else 0)
 V[2][i]=175+(3 if c and 2<=r<=5 else 0);V[4][i]=-V[2][i]
E=0;N=0;LIM=9000;T={};C=0
class A(Exception):pass
def sq(n):a=ord(n[0])-97;c=ord(n[1])-49;return c*4+(a-c%2)//2
def nm(i):return chr(97+(i%4)*2+(i//4)%2)+str(i//4+1)
def cr(p,l):return 2 if p==1 and l//4==7 else 4 if p==3 and l//4==0 else p
def cap(b,q,p,en,cs,ph,out):
 f=0
 for m,l in J[q]:
  if p%2 and(l//4-q//4)*(2-p)<0:continue
  if b[m] in en and b[l]==0:
   f=1;v=b[m];b[m]=0;b[q]=0
   n=cr(p,l)
   b[l]=n
   if n!=p:out.append((ph+(l,),cs+(m,)))
   else:cap(b,l,n,en,cs+(m,),ph+(l,),out)
   b[l]=0;b[m]=v;b[q]=p
 if not f and cs:out.append((ph,cs))
def gen(b,s):
 o=(s*2+1,s*2+2);n=((1-s)*2+1,(1-s)*2+2);c=[];q=[]
 for i,p in enumerate(b):
  if p in o:
   cap(b,i,p,n,(),(i,),c)
   for d in S[i]:
    if b[d]==0 and(p%2==0 or(p==1 and d//4>i//4)or(p==3 and d//4<i//4)):q.append(((i,d),()))
 return c or q
def mk(b,m):
 global E
 ph,cs=m;a=ph[0];t=ph[-1];p=b[a];E-=V[p][a]
 cp=[]
 for c in cs:
  q=b[c];cp.append(q);E-=V[q][c];b[c]=0
 n=cr(p,t)
 b[a]=0;b[t]=n;E+=V[n][t]
 return(p,cp)
def un(b,m,w):
 global E
 ph,cs=m;a=ph[0];t=ph[-1];p,cp=w;n=cr(p,t)
 E-=V[n][t];b[t]=0;b[a]=p;E+=V[p][a]
 for c,q in zip(cs,cp):b[c]=q;E+=V[q][c]
def srch(b,s,d,a,be,qc,pl):
 global N
 N+=1
 if N>LIM:raise A
 if qc>=40:return 0
 k=(bytes(b),s);t=T.get(k)
 if t and t[0]>=d:
  if t[1]==0:return t[2]
  if t[1]==1 and t[2]<=a:return t[2]
  if t[1]==2 and t[2]>=be:return t[2]
 ms=gen(b,s)
 if not ms:return -99999+pl
 if d<=0:
  if not ms[0][1]:return (E if s==0 else -E)+(len(ms)-5)*10
  st=E if s==0 else -E
  if st>=be:return st
  if st>a:a=st
 if len(ms)>1:
  ms.sort(key=lambda m:-len(m[1]))
  if t and t[3] in ms:ms.remove(t[3]);ms.insert(0,t[3])
 bv=-10**9;fm=None;a0=a
 for m in ms:
  w=mk(b,m);sc=-srch(b,1-s,d-1,-be,-a,qc+(0 if m[1] else 1),pl+1);un(b,m,w)
  if sc>bv:bv=sc;fm=m
  if bv>a:a=bv
  if a>=be:break
 if d>0:
  fl=0 if bv>a0 and bv<be else 1 if bv<=a0 else 2
  if len(T)>400000:T.clear()
  T[k]=(d,fl,bv,fm)
 return bv
def choose(b,s,qc,lm):
 global N,LIM,C
 rt=[]
 for mv in lm:
  ph=tuple(sq(mv[i:i+2])for i in range(0,len(mv),2));cs=[]
  for x,y in zip(ph,ph[1:]):
   if abs(y//4-x//4)==2:cs.append((x+y)//2+(x//4&1))
  rt.append((ph,tuple(cs)))
 if len(rt)==1:return rt[0]
 pc=32-b.count(0)
 LIM=50000 if pc<=8 else 30000 if pc<=14 else 20000
 C+=1
 if C>900:LIM=LIM*7//10
 N=0;best=rt[0]
 for d in range(2,15,2):
  try:
   bv=-10**9;bm=None;a=-10**9
   for m in rt:
    w=mk(b,m);sc=-srch(b,1-s,d-1,-10**9,-a,qc+(0 if m[1] else 1),1);un(b,m,w)
    if sc>bv:bv=sc;bm=m
    if bv>a:a=bv
   best=bm;rt.remove(bm);rt.insert(0,bm)
  except A:break
 return best
def post(p,body):
 for _ in range(3):
  try:
   with u.urlopen(u.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"}),timeout=9)as r:return json.load(r)
  except e.HTTPError:return None
  except Exception:continue
 return None
def parse(pos):
 f=pos.split();b=[".bBwW".index(c)for c in f[0]];s=0 if f[1]=="b"else 1
 global E;E=0
 for i,p in enumerate(b):
  if p:E+=V[p][i]
 return b,s,int(f[2])
while True:
 g=post("/game",{})
 if not g or g.get("status")=="done":break
 bad=set()
 while g and g.get("status")=="your_move":
  b,s,qc=parse(g["position"])
  lm=[m for m in g["legal_moves"]if m not in bad]or g["legal_moves"]
  mv=choose(b,s,qc,lm)
  ms="".join(nm(i)for i in mv[0])
  h=post("/move",{"game":g["game"],"move":ms})
  if h is None:bad.add(ms);g=post("/game",{})
  else:g=h
print("done",g.get("wins"),g.get("draws"),g.get("losses"))
