import json as j,os
from urllib.request import*
E=os.environ["MAKEFUN_ENV_URL"]
DS=(((1,-1),(1,1)),((-1,-1),(-1,1)))
JM=[[],[],[]];SM=[[],[],[]]
M=[c-50 for c in b"1:6:2221377469958<<9=@@<ABBB2221"]
G=[c-50 for c in b",25/285/28;58>;55;>85;82/582/52,"]
V=[0]*128;W=[100,130,-100,-130]
for s in range(32):
 r=s>>2;f=(s%4)*2+(r&1)
 for d,D in enumerate(DS+(DS[0]+DS[1],)):
  a=[];b=[]
  for x,y in D:
   X=r+x;Y=f+y
   if 0<=X<8 and 0<=Y<8:
    p=X*4+Y//2;b.append(p);X+=x;Y+=y
    if 0<=X<8 and 0<=Y<8:a.append((X*4+Y//2,p))
  JM[d].append(tuple(a));SM[d].append(tuple(b))
 t=31-s;V[s]=100+M[s];V[s+32]=130+G[s];V[s+64]=-100-M[t];V[s+96]=-130-G[t]
TT={};H=[0]*1024;BUD=18000
def P(p,b):return j.load(urlopen(Request(E+p,j.dumps(b).encode())))
def T(p,pl,lm):
 a,sd,q=p.split();q=int(q);sd=sd=="w"
 b=w=k=ev=mat=n=0
 for i,c in enumerate(a):
  if c!=".":
   t=1<<i;v=0 if c in"bB" else 2
   if c.isupper():k|=t;v+=1
   if v<2:b|=t
   else:w|=t
   ev+=V[v*32+i];mat+=W[v];n+=1
 st=[];N=0;AB=0;O=[];CR=0;TH=0
 kil=[0]*400
 def jp(sq,cur,tak,ki,kd,oc,pa):
  an=False
  for ld,md in JM[kd][sq]:
   if oc>>ld&1:continue
   if not (TH&~tak)>>md&1:continue
   an=True;t=tak|1<<md;pb=pa|(ld<<(5*tak.bit_count()))
   if not ki and CR>>ld&1:O.append(cur|(ld<<5)|(1<<10)|(t<<46)|(pb<<11))
   else:jp(ld,cur,t,ki,kd,oc&~(1<<md),pb)
  if not an and tak:O.append(cur|(sq<<5)|(tak<<46)|(pa<<11))
 def gen():
  nonlocal CR,TH
  us=w if sd else b;TH=b if sd else w;oc=b|w
  CR=15 if sd else 0xF0000000
  O.clear();qu=[]
  x=us
  while x:
   sq=(x&-x).bit_length()-1;x&=x-1;ki=k>>sq&1;kd=2 if ki else sd
   jp(sq,sq,0,ki,kd,oc&~(1<<sq),0)
   for t in SM[kd][sq]:
    if not oc>>t&1:qu.append(sq|(t<<5)|((not ki and CR>>t&1)<<10))
  return O[:] if O else qu
 def make(m):
  nonlocal b,w,k,ev,mat,n,sd,q
  st.append((b,w,k,ev,mat,n,sd,q))
  fr=m&31;to=(m>>5)&31;tak=m>>46;crn=m>>10&1
  us=sd;th=not sd;ki=k>>fr&1;v=us*2+ki
  ev-=V[v*32+fr];mat-=W[v]
  t=tak
  while t:
   sq=(t&-t).bit_length()-1;t&=t-1;v=th*2+(k>>sq&1)
   ev-=V[v*32+sq];mat-=W[v]
  nk=ki or crn;v=us*2+nk
  ev+=V[v*32+to];mat+=W[v]
  if us==0:b^=1<<fr|1<<to;w&=~tak
  else:w^=1<<fr|1<<to;b&=~tak
  k&=~tak
  if ki:k^=1<<fr|1<<to
  elif nk:k|=1<<to
  n-=tak.bit_count();q=0 if tak else q+1;sd=th
 def unmake():
  nonlocal b,w,k,ev,mat,n,sd,q
  b,w,k,ev,mat,n,sd,q=st.pop()
 def neg(d,al,be,ply):
  nonlocal N,AB
  N+=1
  if N>=BUD:AB=1;return 0
  if q>=40 or ply>=400-pl:return 0
  ms=gen()
  if not ms:return -100000+ply
  if d<=0 and not ms[0]>>46:
   s=ev+mat*(24-n)//96
   return s if sd==0 else -s
  key=(b,w,k,sd,q);e=TT.get(key);tm=-1
  if e and e[1]>=d:
   s=e[0]
   if e[2]==1:return s
   if e[2]==2 and s>=be:return s
   if e[2]==3 and s<=al:return s
   tm=e[3]
  ms.sort(key=lambda m:1<<30 if m==tm else ((m>>46).bit_count()*2+(m>>10&1))*500+(400 if m==kil[ply] else 0)+H[m&1023],reverse=True)
  a0=al;best=-100001;bm=ms[0];fi=0
  for m in ms:
   make(m);s=-neg(d-1,-al-1,-al,ply+1) if fi else -neg(d-1,-be,-al,ply+1)
   if AB:return 0
   if fi and al<s<be:
    s=-neg(d-1,-be,-al,ply+1)
    if AB:return 0
   unmake();fi=1
   if s>best:best=s;bm=m
   if s>al:al=s
   if al>=be:
    if not m>>46:
     if not m>>10&1:kil[ply]=m
     H[m&1023]+=d*d
    break
  if len(TT)>1<<18:TT.clear()
  if -50000<best<50000:TT[key]=(best,d,1+(best>=be)+(best<=a0)*2,bm)
  return best
 ms=gen()
 if not ms:return lm[0]
 if len(ms)==1:m=ms[0]
 else:
  od=[[m,0]for m in sorted(ms,key=lambda m:-(m>>46).bit_count())];m=od[0][0];N=0;AB=0
  for d in range(1,15):
   al=-100001;dn=True
   for x in od:
    make(x[0]);s=-neg(d-1,-100001,-al,1);unmake()
    if AB:dn=False;break
    x[1]=s
    if s>al:al=s
   if not dn:break
   od.sort(key=lambda x:-x[1]);m=od[0][0]
   if od[0][1]>=50000:break
 c=(m>>46).bit_count()
 q=[m&31]+([(m>>(11+5*i))&31 for i in range(c)] or [(m>>5)&31])
 s="".join(chr(97+(x%4)*2+(x>>2&1))+str((x>>2)+1) for x in q)
 return s if s in lm else lm[0]
while 1:
 g=P("/game",{})
 if g["status"][0]=="d":break
 while g["status"][0]=="y":
  l=g["legal_moves"];g=P("/move",{"game":g["game"],"move":l[0] if len(l)==1 else T(g["position"],g["plies"],l)})
