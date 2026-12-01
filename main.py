import json,os,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
D=((1,-1),(1,1),(-1,-1),(-1,1));ST=[-1]*128;JU=[-1]*128
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1)
 for d,(a,b) in enumerate(D):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:
   v=x*4+(y>>1);ST[q*4+d]=v
   x,y=r+2*a,f+2*b
   if 0<=x<8 and 0<=y<8:JU[q*4+d]=x*4+(y>>1)
MN=[int(c,36)-1 for c in"09591110266358847bb8cffbghhh1110"]
KG=[int(c,36)-6 for c in"06936c936cf9cif99fic9fc639c63960"]
MA=10**5
def J(q,g,s,o,t,d,p,c,x):
 a=0
 for z in d:
  l=JU[q*4+z]
  if l<0 or o>>l&1:continue
  m=ST[q*4+z]
  if not t>>m&1:continue
  a=1;v=c|1<<m
  if(not g)and l>>2==7-7*s:x.append((p[0],l,v,1,p+(l,)))
  else:J(l,g,s,o&~(1<<m),t&~(1<<m),d,p+(l,),v,x)
 if not a and c:x.append((p[0],q,c,0,p))
def G(b,w,k,s):
 u=b if s==0 else w;t=w if s==0 else b;o=b|w;x=[];y=[];m=u
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l;g=k>>q&1
  d=(0,1,2,3)if g else((0,1)if s==0 else(2,3));h=0
  for z in d:
   j=JU[q*4+z]
   if j>=0 and not o>>j&1 and t>>ST[q*4+z]&1:h=1;break
  if h:J(q,g,s,o&~(1<<q),t,d,(q,),0,x)
  else:
   for z in d:
    v=ST[q*4+z]
    if v>=0 and not o>>v&1:y.append((q,v,0,1 if(not g)and v>>2==7-7*s else 0,(q,v)))
 return x or y
def MM(b,w,k,s,v):
 f,t,c,r,_=v
 if s==0:a=b&~(1<<f)|1<<t;e=w&~c
 else:e=w&~(1<<f)|1<<t;a=b&~c
 n=k&~c
 if k>>f&1:n=n&~(1<<f)|1<<t
 elif r:n|=1<<t
 return a,e,n
def EV(b,w,k,s,om):
 v=0;n=0
 for m,sg in((b,1),(w,-1)):
  while m:
   l=m&-m;o=l.bit_length()-1;m^=l;n+=1;q=31-o if sg<0 else o
   v+=sg*(175+KG[q] if k>>o&1 else 100+MN[q])
 v+=v*(24-n)//96+om*3
 return v if s==0 else -v
class S:
 def __init__(s):s.n=0;s.a=0;s.T={};s.H=[0]*1024;s.K=[0]*256
 def N(s,b,w,k,sd,qu,pl,gp,dp,al,be):
  s.n+=1
  if s.n>=20000:s.a=1;return 0
  if qu>=40 or pl+gp>=400:return 0
  ky=(b,w,k,sd,qu);t=s.T.get(ky)
  if t and t[0]>=dp:
   c,f=t[1],t[2]
   if f==0 or(f==1 and c>=be)or(f==2 and c<=al):return c
  ms=G(b,w,k,sd)
  if not ms:return -MA+pl
  if dp<=0 and not ms[0][2]:return EV(b,w,k,sd,len(ms))
  tm=t[3]if t else 0;H=s.H;K=s.K;k0=K[pl*2];k1=K[pl*2+1]
  def ok(v):
   c=v[2];p=v[0]*32+v[1]
   if tm==v[:3]:return 1000000
   if c:return 500000+c.bit_count()*100+(c&k).bit_count()*50+v[3]*100
   if v[3]:return 400000
   if k0==p+1:return 300000
   if k1==p+1:return 290000
   return H[p]
  ms.sort(key=ok,reverse=True)
  bs=-MA-1;bm=ms[0];a=al
  for i,v in enumerate(ms):
   nb,nw,nk=MM(b,w,k,sd,v);q2=0 if v[2] else qu+1
   if i==0:sc=-s.N(nb,nw,nk,sd^1,q2,pl+1,gp,dp-1,-be,-a)
   else:
    sc=-s.N(nb,nw,nk,sd^1,q2,pl+1,gp,dp-1,-a-1,-a)
    if not s.a and a<sc<be:sc=-s.N(nb,nw,nk,sd^1,q2,pl+1,gp,dp-1,-be,-a)
   if s.a:return 0
   if sc>bs:bs=sc;bm=v
   if sc>a:a=sc
   if a>=be:
    if not v[2] and not v[3]:
     p=v[0]*32+v[1];H[p]+=dp*dp;p+=1
     if k0!=p:K[pl*2+1]=k0;K[pl*2]=p
    break
  s.T[ky]=(dp,bs,0 if bs>al and bs<be else(1 if bs>=be else 2),bm[:3])
  return bs
 def R(s,b,w,k,sd,qu,gp):
  ms=G(b,w,k,sd)
  if len(ms)==1:return ms[0]
  s.n=0;bm=ms[0];bs=-10**9
  for dp in range(1,65):
   s.a=0;o=[];al=-MA-1
   for i,v in enumerate(ms):
    nb,nw,nk=MM(b,w,k,sd,v);q2=0 if v[2] else qu+1
    Z=lambda a,b:-s.N(nb,nw,nk,sd^1,q2,1,gp,dp-1,a,b)
    sc=Z(-MA-1,MA)if i==0 else Z(-al-1,-al)
    if i and not s.a and sc>al:sc=Z(-MA-1,-al)
    if s.a:break
    o.append((sc,v))
    if sc>al:al=sc
   if s.a:break
   o.sort(key=lambda x:-x[0]);ms=[v for _,v in o];bs,bm=o[0]
   if bs>MA-200:break
  return bm
def post(p,bo):
 try:
  with urllib.request.urlopen(U+p,json.dumps(bo).encode())as r:return json.load(r)
 except Exception:return{"_e":1}
while True:
 g=post("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  t=g["position"].split();b=w=k=0
  for i,ch in enumerate(t[0]):
   if ch!='.':
    if ch in'bB':b|=1<<i
    else:w|=1<<i
    if ch.isupper():k|=1<<i
  sd=0 if t[1]=='b' else 1;qu=int(t[2]);lg=g["legal_moves"]
  mv=S().R(b,w,k,sd,qu,g.get("plies",0))
  tx="".join(chr(97+(x%4)*2+(x//4)%2)+str(x//4+1)for x in mv[4])
  h=post("/move",{"game":g["game"],"move":tx})
  if"_e"in h:h=post("/move",{"game":g["game"],"move":lg[0]})
  g=h
