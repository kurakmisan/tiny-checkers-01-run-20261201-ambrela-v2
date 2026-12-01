import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
M=10**5
S,J=[[[-1]*4 for _ in range(32)] for _ in range(2)]
C=(4026531840,15)
A=(0,0,2,4,7,11,16,0)
P=[];Q=[]
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1)
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:S[q][d]=x*4+(y>>1)
  x,y=r+2*a,f+2*b
  if 0<=x<8 and 0<=y<8:J[q][d]=x*4+(y>>1)
 P.append(A[r]+3*(2<=r<=5 and 2<=f<=5)-(f in(0,7))+((4+4*(f!=4)) if not r and f else 0))
 Q.append(3*(min(f,7-f)+min(r,7-r))-6)
def j(s,q,k,D,o,t,a,c,O):
 y=0
 for d in D:
  l=J[q][d]
  if l<0 or o>>l&1:continue
  m=S[q][d]
  if not t>>m&1:continue
  y=1;v=a|1<<m
  if not k and c>>l&1:O.append((s,l,v,1))
  else:j(s,l,k,D,o^1<<m,t^1<<m,v,c,O)
 if not y and a:O.append((s,q,a,0))
def g(B,W,K,w):
 u,t=(B,W) if w==0 else (W,B);o=B|W;c=C[w];O=[];Y=[]
 m=u
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l;k=K>>q&1
  D=(0,1,2,3) if k else (0,1) if w==0 else (2,3)
  j(q,q,k,D,o^l,t,0,c,O)
  for d in D:
   z=S[q][d]
   if z>=0 and not o>>z&1:Y.append((q,z,0,1 if not k and c>>z&1 else 0))
 return (O,1) if O else (Y,0)
def e(B,W,K,w):
 v=p=0
 for X,Y in((B,1),(W,-1)):
  m=X
  while m:
   l=m&-m;q=l.bit_length()-1;m^=l
   if K>>q&1:v+=Y*175;p+=Q[q] if Y>0 else -Q[31-q]
   else:v+=Y*100;p+=P[q] if Y>0 else -P[31-q]
 n=B.bit_count()+W.bit_count();t=v*(24-n)
 v+=p+(t//96 if t>=0 else -(-t//96))
 return v if w==0 else -v
T={}
H=[0]*2048
L=[0]*256
n=0;D=0;F=0
def o(v,p,K,t):
 return sorted(v,key=lambda z:-10**8 if t and z[:3]==t[:3] else -(5*10**7+z[2].bit_count()*8+z[3]) if z[2] else -4*10**7 if z[3] else -30000001 if (y:=z[0]|z[1]<<5)==L[p*2] else -30000000 if y==L[p*2+1] else -H[z[0]<<5|z[1]])
def s(B,W,K,w,q,y,d,a,b,p):
 global n,F
 n+=1
 if D and n>=D:F=1;return 0
 if q>=40:return 0
 v,c=g(B,W,K,w)
 if not v:return -M+p
 if y>=400:return 0
 if p>=128 or d<=0 and not c:return e(B,W,K,w)
 k=(B,W,K,w,q,y-272 if y>271 else -1);t=T.get(k);m=None
 if t:
  x=t[1]-p if t[1]>M-128 else t[1]+p if t[1]<-M+128 else t[1]
  if t[0]>=d and(t[2]==1 or t[2]==2 and x>=b or t[2]==3 and x<=a):return x
  m=t[3]
 v=o(v,p,K,m);a0=a;x=-M-1;z=v[0]
 for mv in v:
  f,t2,c2,r=mv
  B2,W2,K2=dv(B,W,K,w,f,t2,c2,r)
  sc=-s(B2,W2,K2,w^1,0 if c2 else q+1,y+1,d-1,-b,-a,p+1)
  if F:return 0
  if sc>x:x=sc;z=mv
  if sc>a:a=sc
  if a>=b:
   if not c2 and not r:
    y2=f|t2<<5
    if L[p*2]!=y2:L[p*2+1],L[p*2]=L[p*2],y2
    H[f<<5|t2]+=d*d+1
   break
 if len(T)<300000:T[k]=(d,x+p if x>M-128 else x-p if x<-M+128 else x,3 if x<=a0 else 2 if x>=b else 1,z)
 return x
def dv(B,W,K,w,f,t,c,r):
 if w==0:B=B^1<<f|1<<t;W=W&~c
 else:W=W^1<<f|1<<t;B=B&~c
 K=K&~c
 if K>>f&1:K=K^1<<f|1<<t
 elif r:K|=1<<t
 return B,W,K
def ch(g):
 global n,D,F
 B=W=K=0
 z=g["position"].split()
 for i,a in enumerate(z[0]):
  if a=="b":B|=1<<i
  elif a=="B":B|=1<<i;K|=1<<i
  elif a=="w":W|=1<<i
  elif a=="W":W|=1<<i;K|=1<<i
 w=0 if z[1]=="b" else 1;q=int(z[2])
 E=g["legal_moves"]
 if len(E)==1:return E[0]
 Y=[]
 for mv in E:
  h=[(ord(mv[i+1])-49)*4+(ord(mv[i])-97>>1) for i in range(0,len(mv),2)]
  f,t=h[0],h[-1];c=0
  for a,b in zip(h,h[1:]):
   for d in range(4):
    if J[a][d]==b:c|=1<<S[a][d]
  Y.append((mv,f,t,c,1 if not K>>f&1 and C[w]>>t&1 else 0))
 y=g.get("plies",0)
 if y<5:T.clear()
 Bd=16000>>((y>100)+(y>200))
 O=list(Y);b=O[0];n=0
 for d in range(1,65):
  D=0 if d==1 else Bd;F=0;a=-M-1;X=[]
  for it in O:
   mv,f,t,c,r=it
   B2,W2,K2=dv(B,W,K,w,f,t,c,r)
   sc=-s(B2,W2,K2,w^1,0 if c else q+1,y+1,d-1,-M-1,-a,1)
   if F:break
   X.append((sc,it))
   if sc>a:a=sc
  if F:break
  X.sort(key=lambda z:-z[0]);O=[i for _,i in X];b=O[0]
  if X[0][0]>=M-128:break
 return b[0]
def po(p,b):
 r=u.Request(U+p,data=json.dumps(b).encode())
 try:
  with u.urlopen(r,timeout=9) as x:return json.load(x)
 except Exception:return None
while True:
 a=po("/game",{})
 if not a:continue
 if a["status"]=="done":break
 while a and a["status"]=="your_move":
  R=a["legal_moves"][0]
  try:m=ch(a)
  except Exception:m=R
  b=po("/move",{"game":a["game"],"move":m})
  if not b:b=po("/move",{"game":a["game"],"move":R})
  a=b or po("/game",{})
