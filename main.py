import json,os,sys,urllib.request as u,urllib.error as e
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL is not set")
A=[[]for _ in range(32)];J=[[]for _ in range(32)]
for i in range(32):
 r,c=i//4,(i%4)*2+(i//4&1)
 for d in(-1,1):
  for f in(-1,1):
   n,m=r+d,c+f
   if 0<=n<8 and 0<=m<8 and(n+m)%2==0:
    j=n*4+(m-(n&1))//2;A[i].append((j,d));l,k=r+2*d,c+2*f
    if 0<=l<8 and 0<=k<8:J[i].append((j,l*4+(k-(l&1))//2,d))
M={'.':0,'b':1,'B':2,'w':3,'W':4}
T={};K=[[]for _ in range(64)];D=8
def sq(s):return(int(s[1])-1)*4+((ord(s[0])-97)-(int(s[1])-1&1))//2
def md(a,z):
 r=(a//4+z//4)//2;c=((a%4)*2+(a//4&1)+(z%4)*2+(z//4&1))//2;return r*4+(c-(r&1))//2
def jp(b,i,p,s,pa,ou):
 x=0
 for m,l,d in J[i]:
  q=b[m]
  if q and(q<3)!=(s>0)and not b[l]and(p%2==0 or d==s):
   x=1;b[m]=0;b[i]=0;b[l]=p
   if p&1 and((s>0 and l//4==7)or(s<0 and l//4==0)):ou.append(tuple(pa+[l]))
   else:jp(b,l,p,s,pa+[l],ou)
   b[m]=q;b[i]=p;b[l]=0
 if not x and len(pa)>1:ou.append(tuple(pa))
def gen(b,s):
 c=[];w=bytearray(b)
 for i,p in enumerate(b):
  if p and(p<3)==(s>0):jp(w,i,p,s,[i],c)
 if c:return c
 v=[]
 for i,p in enumerate(b):
  if p and(p<3)==(s>0):
   for j,d in A[i]:
    if not b[j] and(p%2==0 or d==s):v.append((i,j))
 return v
def ap(b,pa):
 n=bytearray(b);p=n[pa[0]];n[pa[0]]=0
 for a,z in zip(pa,pa[1:]):
  if abs(a//4-z//4)==2:n[md(a,z)]=0
 if p&1 and((p<3 and pa[-1]//4==7)or(p>2 and pa[-1]//4==0)):p+=1
 n[pa[-1]]=p;return bytes(n)
def ev(b):
 t=0
 for i,p in enumerate(b):
  if p:
   r,c=i//4,(i%4)*2+(i//4&1);g=1 if p<3 else-1;v=100 if p&1 else 200
   if p&1:v+=6*(r if p<3 else 7-r)+(3 if 3<=c<=4 else 0)
   else:v+=7-abs(2*r-7)-abs(2*c-7)
   m=0
   for j,d in A[i]:
    if not b[j] and(p%2==0 or d==(1 if p<3 else-1)):m+=1
   t+=g*(v+2*m)
 return t
def qs(b,s,a,be,pl):
 v=s*ev(b)
 if v>=be:return v
 if v>a:a=v
 for mv in gen(b,s):
  if abs(mv[1]//4-mv[0]//4)!=2:continue
  v=-qs(ap(b,mv),-s,-be,-a,pl+1)
  if v>=be:return v
  if v>a:a=v
 return a
def sr(b,s,d,a,be,pl):
 if d<=0:return qs(b,s,a,be,pl)
 o=a;z=T.get((b,s))
 if z and z[0]>=d:
  _,f,v,m=z
  if f==0:return v
  if f==1 and v>=be:return v
  if f==2 and v<=a:return v
 tm=z[3] if z else None
 mv=gen(b,s)
 if not mv:return-10000+pl
 def ok(x):
  v=(len(x)-1)*100
  for q,y in zip(x,x[1:]):
   if abs(q//4-y//4)==2:
    p=b[md(q,y)];v+=100 if p&1 else 200
  if x==tm:v+=10000
  p=b[x[0]]
  if p&1 and((p<3 and x[-1]//4==7)or(p>2 and x[-1]//4==0)):v+=500
  if x in K[pl]:v+=300
  z=x[-1];lc=(z%4)*2+(z//4&1)
  if 3<=lc<=4:v+=40
  if p&1:v+=8*((x[-1]//4-x[0]//4) if p<3 else (x[0]//4-x[-1]//4))
  return-v
 mv.sort(key=ok)
 bs=-10**9;bm=None
 for k,x in enumerate(mv):
  ch=ap(b,x)
  if k:v=-sr(ch,-s,d-1,-a-1,-a,pl+1)
  else:v=-sr(ch,-s,d-1,-be,-a,pl+1)
  if a<v<be and k:v=-sr(ch,-s,d-1,-be,-a,pl+1)
  if v>bs:bs=v;bm=x
  if bs>a:a=bs
  if a>=be:
   if len(x)==2 and abs(x[1]//4-x[0]//4)==1 and x not in K[pl]:K[pl]=[x]+K[pl][:1]
   break
 T[(b,s)]=(d,0 if o<bs<be else 1 if bs>=be else 2,bs,bm)
 return bs
def rt(b,s,ps,d,a,be):
 bs=-10**9;bm=None
 for k,pa in enumerate(ps):
  ch=ap(b,pa)
  if k:v=-sr(ch,-s,d-1,-a-1,-a,1)
  else:v=-sr(ch,-s,d-1,-be,-a,1)
  if a<v<be and k:v=-sr(ch,-s,d-1,-be,-a,1)
  if v>bs:bs=v;bm=pa
  if bs>a:a=bs
 return bs,bm
def chs(pos,legal):
 if len(T)>2e5:T.clear()
 b=bytes(M[c]for c in pos.split()[0]);s=1 if pos.split()[1]=='b' else-1
 ps=[tuple(sq(m[i:i+2])for i in range(0,len(m),2))for m in legal]
 if len(ps)<2:return legal[0]
 best=None;pv=0
 for d in range(1,D+1):
  a,be=(-10**9,10**9)if d<3 else(pv-40,pv+40)
  v,bm=rt(b,s,ps,d,a,be)
  if v<=a or v>=be:v,bm=rt(b,s,ps,d,-10**9,10**9)
  pv=v;best=bm
 return legal[ps.index(best)]
def post(p,y):
 q=u.Request(U+p,data=json.dumps(y).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(q)as r:return json.load(r)
 except e.HTTPError as x:sys.exit(f"{p}: HTTP {x.code} {x.read().decode(errors='replace')}")
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   g=post("/move",{"game":g["game"],"move":chs(g["position"],g["legal_moves"])})
  print(g['game'],g['outcome'])
 print('done',g.get('wins'),g.get('draws'),g.get('losses'))
