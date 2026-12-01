import json,os,urllib.request as R
U=os.environ["MAKEFUN_ENV_URL"]
D=((1,-1),(1,1),(-1,-1),(-1,1))
def A(r,f):return r*4+(f-r%2)//2 if(r|f)&~7==0 else-1
E=b"@IEIAAA@BFFCEHHDGKKHLOOKPQQQAAA@"
F=b";AD>AGD>AGJDGMJDDJMGDJGA>DGA>DA;"
MV,CP=[[[0]*256 for _ in range(40)] for _ in".."]
SM=[0]*64
KL=[0]*80;HI=[0]*1024;UN=[None]*40
T={};M=1e5
def jmp(s,q,kg,a,z,oc,th,t,ms,cs,n,cr):
 r=q>>2;f=(q&3)*2+(r&1);y=0
 for u,v in D[a:z+1]:
  l=A(r+2*u,f+2*v)
  if l<0 or oc>>l&1:continue
  m=A(r+u,f+v)
  if not th>>m&1:continue
  y=1;t2=t|1<<m
  if not kg and cr>>l&1:ms[n]=s|l<<5|1024;cs[n]=t2;n+=1
  else:n=jmp(s,l,kg,a,z,oc^1<<m,th^1<<m,t2,ms,cs,n,cr)
 if not y and t:ms[n]=s|q<<5;cs[n]=t;n+=1
 return n
def gen(b,w,k,side,ply):
 us=(b,w)[side];oc=b|w
 ms=MV[ply];cs=CP[ply];n=sn=0;cr=15<<28*(not side)
 while us:
  l=us&-us;q=l.bit_length()-1;us^=l;kg=k>>q&1
  a=2*(not kg and side);z=1+2*(kg or side)
  n=jmp(q,q,kg,a,z,oc^l,(w,b)[side],0,ms,cs,n,cr)
  r=q>>2;f=(q&3)*2+(r&1)
  for u,v in D[a:z+1]:
   t=A(r+u,f+v)
   if t+1 and not oc>>t&1:SM[sn]=q|t<<5|1024*(not kg and cr>>t&1);sn+=1
 if n:return n
 ms[:sn]=SM[:sn];cs[:sn]=[0]*sn
 return sn
def ev(b,w,k,side):
 t=p=n=0
 for g,bb in((1,b),(-1,w)):
  while bb:
   l=bb&-bb;q=l.bit_length()-1;bb^=l;n+=1
   j=q^31*(g<0)
   c=k>>q&1;t+=g*(160 if c else 100);p+=g*((F[j] if c else E[j])-65)
 t+=t*(24-n)//96
 return(t+p)*(1,-1)[side]
def think(b,w,k,side,quiet,legal):
 KL[:]=[0]*80;HI[:]=[0]*1024
 def mk(m,c,ply):
  nonlocal b,w,k,side,quiet
  UN[ply]=(b,w,k,side,quiet)
  f=m&31;t=m>>5&31;x=1<<f|1<<t
  if side:w^=x;b^=c
  else:b^=x;w^=c
  nk=k&~c
  if k>>f&1:nk^=x
  elif m>1023:nk|=1<<t
  k=nk;quiet=(quiet+1)*(not c);side^=1
 def neg(al,be,ply):
  nonlocal b,w,k,side,quiet
  dp=d-ply
  if Z[0]:return 0
  N[0]+=1
  if N[0]>=L[0]>0:Z[0]=True;return 0
  if quiet>=40:return 0
  n=gen(b,w,k,side,ply)
  if n==0:return -M+ply
  ms=MV[ply];cs=CP[ply];k0=ply*2
  if dp<=0 and not cs[0]:return ev(b,w,k,side)
  key=b|w<<32|k<<64|side<<96
  e=T.get(key);u=-1;y=0
  if e:
   u,y=e[3],e[4]
   if e[0]>=dp:
    s=e[2]-ply*(e[2]+200>M)+ply*(e[2]-200<-M)
    if e[1]<2 or e[1]==2 and s>=be or e[1]==3 and s<=al:return s
  order=sorted(range(n),key=lambda i:-(1<<30 if ms[i]==u and cs[i]==y else(1<<29)+cs[i].bit_count()*16+(cs[i]&k).bit_count()*8+ms[i]//1024 if cs[i] else(1<<28) if ms[i]>>10&1 else(1<<27)+1 if ms[i]|cs[i]<<11==KL[k0] else(1<<27) if ms[i]|cs[i]<<11==KL[k0+1] else HI[ms[i]&1023]))
  best=-M-1;a0=al
  for i in order:
   m=ms[i];c=cs[i]
   mk(m,c,ply);s=-neg(-be,-al,ply+1);b,w,k,side,quiet=UN[ply]
   if Z[0]:return 0
   if s>best:best=s;bm=m;bc=c
   if s>al:al=s
   if al>=be:
    if c==0 and m<1024:
     if KL[k0]!=m|c<<11:KL[k0+1]=KL[k0];KL[k0]=m
     HI[m&1023]+=dp*dp+1
    break
  T[key]=(dp,1+(best>=be)+2*(best<=a0),best+ply*(best+200>M)-ply*(best-200<-M),bm,bc)
  return best
 for d in range(1,33):
  N=[0];L=[1e4*(d>1)];Z=[False]
  al=-M-1
  for t in legal:
   mk(*t[:2],0);s=-neg(-M-1,-al,1);b,w,k,side,quiet=UN[0]
   if Z[0]:break
   t[3]=s
   if s>al:al=s
  if Z[0]:break
  legal.sort(key=lambda t:-t[3])
  if legal[0][3]+200>=M:break
 if len(T)>3e5:T.clear()
 return *legal[0][2:],N[0],d
def post(p,b):
 with R.urlopen(R.Request(U+p,json.dumps(b).encode(),{"content-type":"application/json"}))as r:return json.load(r)
def sq(n):return ord(n[1])*4-196+(ord(n[0])-97)//2
def parsemv(mv,k,side):
 f=sq(mv);t=sq(mv[-2:]);c=0
 for i in range(0,len(mv)-2,2):
  x=sq(mv[i:]);y=sq(mv[i+2:])
  if abs(y-x)in(7,9):c|=1<<(x+y)//2+(x>>2&1)
 m=f|t<<5
 if not k>>f&1 and t>=28-24*side:m|=1024
 return[m,c,mv,0]
def parse(p):
 s,d,q=p.split();b=w=k=0
 for i,ch in enumerate(s):
  if ch=='.':continue
  t=1<<i
  if ch<'a':k|=t
  if ch in'bB':b|=t
  else:w|=t
 return b,w,k,d>'b',int(q)
while True:
 g=post("/game",{})
 if g["status"]<"x":break
 while g["status"]>"x":
  b,w,k,side,quiet=parse(g["position"])
  legal=[parsemv(m,k,side) for m in g["legal_moves"]]
  if len(legal)<2:mv=legal[0][2];sc=0
  else:mv,sc,_,_=think(b,w,k,side,quiet,legal)
  h={"game":g["game"]}
  g=post("/resign",h) if sc<200-M else post("/move",h|{"move":mv})
