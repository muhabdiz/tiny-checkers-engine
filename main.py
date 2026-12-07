import json as D,os,sys,urllib.request as R
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("x")
F="abcdefgh"
def P(p,b):
 q=R.Request(U+p,data=D.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with R.urlopen(q) as s:return D.load(s)
 except Exception as e:sys.exit(p+str(e))
N=[];S=[];J=[]
for r in range(8):
 for k in range(4):
  f=k*2+(r&1);N.append(F[f]+str(r+1));a=[];c=[]
  for df,dr in((-1,1),(1,1),(-1,-1),(1,-1)):
   n,m=f+df,r+dr
   a.append(m*4+n//2 if 0<=n<8 and 0<=m<8 else -1)
   l,o=f+2*df,r+2*dr
   c.append((m*4+n//2,o*4+l//2) if 0<=l<8 and 0<=o<8 and 0<=n<8 and 0<=m<8 else(-1,-1))
  S.append(tuple(a));J.append(tuple(c))
N=tuple(N);S=tuple(S);J=tuple(J)
A=(0,1,3,5,8,12,17,0);E=[0]*160
for r in range(8):
 for k in range(4):
  f=k*2+(r&1);i=r*4+k;v=100+A[r]
  if 2<=r<=5 and 2<=f<=5:v+=3
  if f==0 or f==7:v-=1
  if r==0 and f in(2,6):v+=8
  if r==0 and f==4:v+=4
  E[96+i]=v;E[128+i]=150+3*(min(f,7-f)+min(r,7-r))-6
for i in range(32):E[32+i]=-E[96+31-i];E[i]=-E[128+31-i]
def ev(B,s,ms):
 t=0;k=0;n=0
 for i,p in enumerate(B):
  if p:
   t+=E[(p+2)*32+i];n+=1
   if p==2:k+=1
   if p==-2:k-=1
 t+=t*(24-n)//96
 if n<13:t+=2*(len(ms)-len(gn(B,1-s)))+k*20
 return t+3 if s==0 else -t+3
def jp(B,s,i,p,pa,ca):
 r=[];k=abs(p)==2
 for d in range(4):
  if not k and((s==0 and d>1)or(s==1 and d<2)):continue
  m,l=J[i][d]
  if m<0:continue
  q=B[m]
  if q and(q>0)!=(s==0)and B[l]==0:
   B[m]=0;B[i]=0;B[l]=p
   cr=(not k)and((s==0 and l//4==7)or(s==1 and l//4==0))
   if cr:r.append((pa+(l,),ca+((m,q),)))
   else:
    x=jp(B,s,l,p,pa+(l,),ca+((m,q),))
    r+=x if x else[(pa+(l,),ca+((m,q),))]
   B[m]=q;B[i]=p;B[l]=0
 return r
def gn(B,s):
 c=[]
 for i,p in enumerate(B):
  if p and(p>0)==(s==0):c+=jp(B,s,i,p,(i,),())
 if c:return c
 m=[]
 for i,p in enumerate(B):
  if p and(p>0)==(s==0):
   k=abs(p)==2
   for d in range(4):
    if not k and((s==0 and d>1)or(s==1 and d<2)):continue
    t=S[i][d]
    if t>=0 and B[t]==0:m.append(((i,t),()))
 return m
def ap(B,mo,s):
 a,ca=mo;p=B[a[0]];C=B[:];C[a[0]]=0
 for q,v in ca:C[q]=0
 f=a[-1]
 if abs(p)==1 and((s==0 and f//4==7)or(s==1 and f//4==0)):p=2 if s==0 else -2
 C[f]=p;return C
def st(m):return"".join(N[i]for i in m[0])
T={};K=[0]*256;ND=[0];BD=[0]
class X(Exception):pass
def sr(B,s,d,a,b,pl,q):
 ND[0]+=1
 if ND[0]>BD[0]:raise X
 if q>=40 or pl>60:return 0
 y=(tuple(B),s,q);e=T.get(y)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=b:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 ms=gn(B,s)
 if not ms:return -100000+pl
 if d<=0:
  cp=[m for m in ms if m[1]]
  if not cp:return ev(B,s,ms)
  ms=cp
 a0=a;b0=b;bs=-10**9;bm=None;o=[]
 for m in ms:
  v=(100000 if e and m==e[3] else 0)+(1000+100*len(m[1]) if m[1] else 0)
  if m==K[pl*2] or m==K[pl*2+1]:v+=5000
  if abs(B[m[0][0]])==1 and((s==0 and m[0][-1]//4==7)or(s==1 and m[0][-1]//4==0)):v+=500
  o.append((-v,m))
 o.sort()
 for _,m in o:
  C=ap(B,m,s);nq=0 if m[1] else q+1
  sc=-sr(C,1-s,d-1,-b,-a,pl+1,nq)
  if sc>bs:bs=sc;bm=m
  if sc>a:a=sc
  if a>=b:
   if not m[1]:K[pl*2+1]=K[pl*2];K[pl*2]=m
   break
 T[y]=(d,bs,2 if bs<=a0 else 1 if bs>=b0 else 0,bm)
 return bs
def ch(B,s,q,lg,bud):
 ms=gn(B,s)
 if not ms:return lg[0]
 if len(ms)==1:return st(ms[0])
 if len(T)>200000:T.clear()
 ND[0]=0;BD[0]=bud;bt=ms[0]
 for d in range(1,64):
  try:
   a=-10**9;bb=None
   for m in ms:
    C=ap(B,m,s);nq=0 if m[1] else q+1
    sc=-sr(C,1-s,d-1,-10**9,-a,1,nq)
    if sc>a:a=sc;bb=m
   bt=bb
  except X:break
 return st(bt)
def pa(z):
 f=z.split();b=[0]*32
 for i,ch in enumerate(f[0]):b[i]={'b':1,'B':2,'w':-1,'W':-2}.get(ch,0)
 return b,0 if f[1]=='b' else 1,int(f[2])
BU=(1000,1000,1000,12000,12000,12000,22000,22000,27000,27000,27000,27000)
while True:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  B,s,q=pa(g["position"])
  mv=ch(B,s,q,g["legal_moves"],BU[min(g.get("level",5),11)])
  if mv not in g["legal_moves"]:mv=g["legal_moves"][0]
  g=P("/move",{"game":g["game"],"move":mv})
