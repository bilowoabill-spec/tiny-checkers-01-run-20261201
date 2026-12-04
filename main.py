import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("MAKEFUN_ENV_URL is not set")
F="abcdefgh";R=(1,1,-1,-1);D=(-1,1,-1,1)
S=[];J=[]
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1)
 for d in range(4):
  x=r+R[d];y=f+D[d]
  S+=[x*4+(y>>1) if 0<=x<8 and 0<=y<8 else -1]
  x+=R[d];y+=D[d]
  J+=[x*4+(y>>1) if 0<=x<8 and 0<=y<8 else -1]
A=(0,0,2,4,7,11,16,0);M=[];P=[]
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1);m=A[r]
 if 2<=r<=5 and 2<=f<=5:m+=3
 if f in(0,7):m-=1
 if r==0:m+=8 if f in(2,6) else 4 if f==4 else 0
 M+=[m];P+=[3*(min(f,7-f)+min(r,7-r))-6]
def nm(q):
 r=q>>2;f=(q&3)*2+(r&1);return F[f]+str(r+1)
def pr(s):
 a=s.split();B=W=K=0
 for i,c in enumerate(a[0]):
  v=".bB..wW".find(c)
  if v>0:
   if v<4:B|=1<<i
   else:W|=1<<i
   if v in(2,6):K|=1<<i
 return B,W,K,0 if a[1]=='b' else 1
def jm(a,b,k,f,l,o,t,u,w,m,p,s):
 y=0
 for d in range(f,l+1):
  e=J[b*4+d]
  if e<0 or o>>e&1:continue
  h=S[b*4+d]
  if not t>>h&1:continue
  y=1;v=u|1<<h
  if not k and w>>e&1:
   z=(a,e,1,v)
   if z not in s:s.add(z);m+=[(a,e,v,1,p+(e,))]
  else:jm(a,e,k,f,l,o&~(1<<h),t&~(1<<h),v,w,m,p+(e,),s)
 if not y and u:
  z=(a,b,0,u)
  if z not in s:s.add(z);m+=[(a,b,u,0,p)]
def mv(B,W,K,d):
 u=B if d==0 else W;e=W if d==0 else B;o=B|W;w=0xF0000000 if d==0 else 15;f=0 if d==0 else 2;m=[];s=set();x=u
 while x:
  b=x&-x;q=b.bit_length()-1;x^=b;k=K>>q&1
  jm(q,q,k,0 if k else f,3 if k else f+1,o^b,e,0,w,m,(q,),s)
 if m:return m
 x=u
 while x:
  b=x&-x;q=b.bit_length()-1;x^=b;k=K>>q&1
  for h in range(0 if k else f,4 if k else f+2):
   y=S[q*4+h]
   if y>=0 and not o>>y&1:m+=[(q,y,0,0 if k or not w>>y&1 else 1,(q,y))]
 return m
def ap(B,W,K,d,v):
 f,t,c,r,_=v
 if d==0:B^=(1<<f)|(1<<t);W&=~c
 else:W^=(1<<f)|(1<<t);B&=~c
 if r:K|=1<<t
 elif K>>f&1:K^=(1<<f)|(1<<t)
 K&=~c
 return B,W,K
def ev(B,W,K,d):
 a=b=0;x=B
 while x:
  c=x&-x;q=c.bit_length()-1;x^=c
  if K>>q&1:a+=130;b+=P[q]
  else:a+=100;b+=M[q]
 x=W
 while x:
  c=x&-x;q=c.bit_length()-1;x^=c
  if K>>q&1:a-=130;b-=P[31-q]
  else:a-=100;b-=M[31-q]
 y=(B|W).bit_count();v=a+b+int(a*(24-y)/96)
 return v if d==0 else -v
class E(Exception):pass
C=[0];L=[32000];T={}
V=100000;I=10**9
def qs(B,W,K,d,a,b,r):
 C[0]+=1
 if C[0]>L[0]:raise E
 v=ev(B,W,K,d)
 if v>=b:return b
 if v>a:a=v
 if r<=0:return a
 m=mv(B,W,K,d)
 if not m:return -V+100-r
 if not m[0][2]:return a
 m.sort(key=lambda x:-x[2].bit_count())
 for x in m:
  B2,W2,K2=ap(B,W,K,d,x)
  v=-qs(B2,W2,K2,1-d,-b,-a,r-1)
  if v>=b:return b
  if v>a:a=v
 return a
def sr(B,W,K,d,p,a,b):
 C[0]+=1
 if C[0]>L[0]:raise E
 k=(B,W,K,d);y=T.get(k);z=None
 if y and y[0]>=p and y[2]==0:return y[1]
 if y:z=y[3]
 m=mv(B,W,K,d)
 if not m:return -V+100-p
 if p==0:
  if m[0][2]:return qs(B,W,K,d,a,b,8)
  return ev(B,W,K,d)
 if z:
  for i,x in enumerate(m):
   if x[0]==z[0] and x[1]==z[1] and x[2]==z[2]:m.insert(0,m.pop(i));break
 else:m.sort(key=lambda x:-x[2].bit_count())
 h=-I;w=m[0];o=a
 for x in m:
  B2,W2,K2=ap(B,W,K,d,x)
  v=-sr(B2,W2,K2,1-d,p-1,-b,-o)
  if v>h:h=v;w=x
  if v>o:o=v
  if o>=b:break
 T[k]=(p,h,2 if h<=a else 1 if h>=b else 0,w)
 return h
def ch(B,W,K,d):
 m=mv(B,W,K,d)
 if not m:return None
 if len(m)==1:return m[0]
 C[0]=0;T.clear();h=m[0]
 for p in range(1,13):
  try:
   sr(B,W,K,d,p,-I,I);y=T.get((B,W,K,d))
   if y:h=y[3]
  except E:break
 return h
def po(x,y):
 q=urllib.request.Request(U+x,data=json.dumps(y).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(q) as r:return json.load(r)
 except Exception as z:sys.exit(x+": "+str(z))
while 1:
 g=po("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  B,W,K,d=pr(g["position"])
  v=ch(B,W,K,d)
  t="".join(nm(s) for s in v[4]) if v else g["legal_moves"][0]
  if t not in g["legal_moves"]:t=g["legal_moves"][0]
  g=po("/move",{"game":g["game"],"move":t})
 print(f"game {g['game']}: {g['outcome']} by {g['reason']}",file=sys.stderr)
print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
