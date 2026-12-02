import json,os,urllib.request as u,urllib.error as e
V=os.environ["MAKEFUN_ENV_URL"]
def P(p,b):
 q=u.Request(V+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(q) as r:return json.load(r)
 except e.HTTPError:raise
U=[[] for _ in range(32)];D=[[] for _ in range(32)];JU=[[] for _ in range(32)];JD=[[] for _ in range(32)];SN=[]
for i in range(32):
 r=i>>2;f=(i&3)*2+(r&1);SN.append(chr(97+f)+str(r+1))
 for df,dr in((1,1),(-1,1),(1,-1),(-1,-1)):
  x,y=f+df,r+dr
  if 0<=x<8 and 0<=y<8:
   j=(y<<2)+((x-(y&1))>>1)
   (U if dr>0 else D)[i].append(j)
   x2,y2=f+2*df,r+2*dr
   if 0<=x2<8 and 0<=y2<8:
    l=(y2<<2)+((x2-(y2&1))>>1)
    (JU if dr>0 else JD)[i].append((l,j))
PM=[0]*32;PK=[0]*32
for i in range(32):
 r=i>>2;f=(i&3)*2+(r&1);c=min(f,7-f);m=min(r,7-r)
 PM[i]=100+r+c+4*(r==0);PK[i]=200+2*(c+m)
T={};N=[0];LIM=[30000];BM=[None]
def jc(i,B,s,kg,path,caps,out):
 J=(JU[i],JD[i]) if kg else ((JU,JD)[s][i],)
 mm=2*s;kk=mm+1;em=2-mm;ek=em+1;en=B[em]|B[ek];oc=B[0]|B[1]|B[2]|B[3];f=0
 for A in J:
  for l,j in A:
   if en>>j&1 and not oc>>l&1:
    f=1;C=B[:];C[em if B[em]>>j&1 else ek]^=1<<j
    if not kg and l>>2==7-7*s:C[kk]|=1<<l;C[mm]^=1<<i;out.append((path[0],l,caps|1<<j,path+(l,),120))
    else:q=kk if kg else mm;C[q]^=1<<i|1<<l;jc(l,C,s,kg,path+(l,),caps|1<<j,out)
 if not f and len(path)>1:out.append((path[0],i,caps,path,60))
def gen(B,s):
 out=[];mm=2*s;kk=mm+1
 for q,kg in((mm,0),(kk,1)):
  m=B[q]
  while m:
   b=m&-m;i=b.bit_length()-1;m^=b;jc(i,B,s,kg,(i,),0,out)
 if out:return out
 oc=B[0]|B[1]|B[2]|B[3];X=31*s;m=B[mm]
 while m:
  b=m&-m;i=b.bit_length()-1;m^=b
  for t in (U,D)[s][i]:
   if not oc>>t&1:out.append((i,t,0,(i,t),PM[t^X]+20*(t>>2==7-7*s)))
 m=B[kk]
 while m:
  b=m&-m;i=b.bit_length()-1;m^=b
  for t in U[i]+D[i]:
   if not oc>>t&1:out.append((i,t,0,(i,t),PK[t]))
 return out
def ap(B,s,v,nc,m):
 f,t,c,p,o=m;X=31*s;Y=31-X;g=1-2*s;mm=2*s;kk=mm+1;em=2-mm;ek=em+1;C=B[:];n2=0 if c else nc+1
 if C[kk]>>f&1:C[kk]^=1<<f^1<<t;v+=g*(PK[t^X]-PK[f^X])
 else:
  C[mm]^=1<<f;v-=g*PM[f^X]
  if t>>2==7-7*s:C[kk]|=1<<t;v+=g*PK[t^X]
  else:C[mm]|=1<<t;v+=g*PM[t^X]
 while c:
  x=c&-c;j=x.bit_length()-1;c^=x
  q=em if C[em]>>j&1 else ek;C[q]^=x;v+=g*(PM[j^Y] if q==em else PK[j^Y])
 return C,v,n2
def Q(B,s,v,nc,a,b,pl):
 N[0]+=1
 if N[0]>LIM[0]:raise TimeoutError
 if nc>=40:return 0
 mv=gen(B,s)
 if not mv:return -99999+pl
 if not mv[0][2]:return v*(1-2*s)
 al=a
 for m in mv:
  C,v2,nc2=ap(B,s,v,nc,m)
  x=-Q(C,1-s,v2,nc2,-b,-al,pl+1)
  al=max(al,x)
  if al>=b:break
 return al
def S(B,s,v,nc,d,a,b,pl):
 N[0]+=1
 if N[0]>LIM[0]:raise TimeoutError
 if nc>=40:return 0
 k=(B[0],B[1],B[2],B[3],s,nc);e=T.get(k)
 if e and e[0]>=d and(e[1]==0 or e[2]>=b if e[1]==1 else e[2]<=a):return e[2]
 tt=e[3] if e else None
 if d<=0:return Q(B,s,v,nc,a,b,pl)
 mv=gen(B,s)
 if not mv:return -99999+pl
 L=sorted(((m[4]+(100000 if tt and m[0]==tt[0] and m[1]==tt[1] and m[2]==tt[2] else 0),m) for m in mv),reverse=True)
 bs=None;bv=-999999;al=a
 for ix,(o,m) in enumerate(L):
  C,v2,nc2=ap(B,s,v,nc,m)
  if ix==0:x=-S(C,1-s,v2,nc2,d-1,-b,-al,pl+1)
  else:
   rd=1+(ix>8 and d>=5) if not m[2] and d>=3 and ix>=3 else 0
   x=-S(C,1-s,v2,nc2,d-1-rd,-al-1,-al,pl+1)
   if x>al and(rd or x<b):x=-S(C,1-s,v2,nc2,d-1,-b,-al,pl+1)
  if x>bv:bv=x;bs=m
  if x>al:al=x
  if al>=b:break
 if abs(bv)<90000:T[k]=(d,(bv>=b)+2*(bv<=a),bv,bs)
 if pl==0:BM[0]=bs
 return bv
def think(pos,legal):
 b0,sd,nc=pos.split();s=sd=='w';nc=int(nc)
 B=[0,0,0,0];v=0
 for i,ch in enumerate(b0):
  if ch!='.':
   q='bBwW'.index(ch);B[q]|=1<<i;j=i if q<2 else i^31
   v+=(1-2*(q>1))*(PM[j] if q%2==0 else PK[j])
 if len(T)>200000:T.clear()
 mv=gen(B,s)
 best=mv[0];N[0]=0;BM[0]=best
 for d in range(2,17):
  try:S(B,s,v,nc,d,-999999,999999,0)
  except TimeoutError:break
  best=BM[0]
 st=''.join(SN[x] for x in best[3])
 return st if st in legal else legal[0]
while 1:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  L=g["legal_moves"]
  try:mv=think(g["position"],L)
  except:mv=L[0]
  g=P("/move",{"game":g["game"],"move":mv})
