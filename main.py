import os,json,urllib.request as u
N=[[-1]*4 for _ in range(32)]
SN=[];DR=[(0,1),(2,3),(0,1,2,3)];I=10**6
for i in range(32):
 r=i//4;f=(i%4)*2+(r&1);SN.append(chr(97+f)+str(r+1))
 for d,(dr,df) in enumerate(((1,1),(1,-1),(-1,1),(-1,-1))):
  a=r+dr;b=f+df
  if 0<=a<8 and 0<=b<8:N[i][d]=a*4+b//2
MP="?HDH@@@?AEEBDGGCFJJGKNNJOSSP@@@@"
KP=":@C=@FC=@FICFLICCILFCIF@=CF@=C@:"
MI=[ord(c)-64 for c in MP];KI=[ord(c)-64 for c in KP]
T={};KL=[[] for _ in range(200)]
ND=0;NB=8000;TOT=0
class X(Exception):pass
def wk(c,o,e,pa,cp,jl,s,k):
 f=0
 for d in DR[2 if k else s]:
  a=N[c][d];t=N[a][d] if a>=0 else -1
  if t>=0 and (e>>a)&1 and not ((o|e)>>t)&1:
   f=1;v=1<<a;e2=e^v;cp2=cp|v
   if not k and (t>=28 if s==0 else t<4):jl.append((pa+(t,),cp2))
   else:wk(t,o,e2,pa+(t,),cp2,jl,s,k)
 if not f and len(pa)>1:jl.append((pa,cp))
def G(B,W,K,s):
 o=B if s==0 else W;e=W if s==0 else B;z=B|W;jl=[];x=o
 while x:
  l=x&-x;a=l.bit_length()-1;x^=l;wk(a,o^(1<<a),e,(a,),0,jl,s,(K>>a)&1)
 if jl:return jl
 q=[];x=o
 while x:
  l=x&-x;a=l.bit_length()-1;x^=l;k=(K>>a)&1
  for dd in DR[2 if k else s]:
   t=N[a][dd]
   if t>=0 and not (z>>t)&1:q.append(((a,t),0))
 return q
def ap(B,W,K,s,m):
 p,c=m;a=p[0];e=p[-1];kb=(K>>a)&1;v=(1<<a)|(1<<e)
 if s==0:B^=v;W&=~c
 else:W^=v;B&=~c
 K&=~c
 if kb:K^=v
 elif e>=28 if s==0 else e<4:K|=1<<e
 return B,W,K
def E(B,W,K,s):
 m=0;t=0
 for X,g in ((B,1),(W,-1)):
  x=X
  while x:
   l=x&-x;i=l.bit_length()-1;x^=l;k=(K>>i)&1;j=i if g>0 else 31-i;m+=g*(130 if k else 100);t+=g*(KI[j] if k else MI[j])
 p=(B|W).bit_count();v=m+t+int(m*(24-p)/96)
 return v if s==0 else -v
def S(B,W,K,s,d,a,b,p,n,l):
 global ND
 ND+=1
 if ND>NB:raise X
 if n>=40:return 0
 y=(B,W,K,s,n,l);t=T.get(y)
 if t:
  c,dd,f,mm=t
  if dd>=d:
   if f==0:return c
   if f==1:a=max(a,c)
   else:b=min(b,c)
   if a>=b:return c
 ms=G(B,W,K,s)
 if not ms:return -100000-l
 if l<=0:return 0
 if d<=0:
  v=E(B,W,K,s)
  if v>=b:return v
  a=max(a,v);ms=[m for m in ms if m[1]]
  if not ms or d<=-32:return v
 tm=t[3] if t else None
 def ok(m):
  pa,cp=m;f=pa[0];g=pa[-1];v=0
  if m==tm:v+=I
  if cp:v+=1000*cp.bit_count()+300*(K&cp).bit_count()
  v+=100*(not (K>>f)&1 and (g>=28 if s==0 else g<4))
  if (f,g) in KL[p]:v+=500
  return v
 ms.sort(key=ok,reverse=True)
 ao=a;bs=-I;bm=ms[0]
 for m in ms:
  B2,W2,K2=ap(B,W,K,s,m);nn=0 if m[1] else n+1
  c=-S(B2,W2,K2,1-s,d-1,-b,-a,p+1,nn,l-1)
  if c>bs:bs=c;bm=m
  if bs>=b:
   if not m[1]:
    kk=KL[p];q=(m[0][0],m[0][-1])
    if q not in kk:kk.insert(0,q);del kk[2:]
   T[y]=(bs,d,1,bm);return bs
  if bs>a:a=bs
 T[y]=(bs,d,0 if bs>ao else 2,bm);return bs
def R(B,W,K,s,n,l,ms):
 global ND,NB,TOT
 ND=0;pc=(B|W).bit_count();NB=40000-min(pc,20)*1200
 NB>>=(TOT>5000000)+(TOT>9000000)
 if len(T)>200000:T.clear()
 best=ms[0];bs=-I;d=0
 while d<64:
  d+=1;ms.sort(key=lambda m:m==best,reverse=True)
  try:
   a=-I;bb=-I;bm=ms[0]
   for m in ms:
    B2,W2,K2=ap(B,W,K,s,m)
    c=-S(B2,W2,K2,1-s,d-1,-I,-a,1,0 if m[1] else n+1,l-1)
    if c>bb:bb=c;bm=m
    if bb>a:a=bb
   best=bm;bs=bb
   if bs>90000:break
  except X:break
 TOT+=ND
 return best
U=os.environ.get('MAKEFUN_ENV_URL','')
def post(q,b):
 for _ in range(6):
  try:r=u.urlopen(u.Request(U+q,json.dumps(b).encode(),{'Content-Type':'application/json'}),timeout=30)
  except Exception as e:r=e
  try:return json.loads(r.read())
  except Exception:continue
 return None
def main():
 while 1:
  g=post('/game',{})
  if not g:continue
  if g.get('status')=='done':break
  if g.get('status')!='your_move':continue
  po=g['position'];ps,sd,nc=po.split();lg=g.get('legal_moves') or []
  if not lg:continue
  B=W=K=0
  for i,ch in enumerate(ps):
   v=1<<i;q='bBwW'.find(ch)
   if q>=0:
    if q>1:W|=v
    else:B|=v
    if q%2:K|=v
  s=0 if sd=='b' else 1;n=int(nc);l=400-g['plies']
  ms=G(B,W,K,s);mv=None
  if ms:
   be=ms[0] if len(ms)==1 else R(B,W,K,s,n,l,ms)
   st=''.join(SN[x] for x in be[0])
   if st in lg:mv=st
   else:
    for m in ms:
     t=''.join(SN[x] for x in m[0])
     if t in lg:mv=t;break
  if not mv:mv=lg[0]
  post('/move',{'game':g['game'],'move':mv})
if __name__=='__main__':main()
