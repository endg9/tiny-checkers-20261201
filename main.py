from os import environ as e
import urllib.request as r,json as j
M=100000
R=range(32)
A=tuple(5*(i//4)+3*(0<i%4<3)+8*(i<4)for i in R)
B=tuple(2+2*(0<i%4<3)+(2<=i//4<=5)for i in R)
P=[[]for _ in range(32)];Y=[[]for _ in range(32)]
for i in R:
 x,y=i//4,i%4;f=2*y+(x&1)
 for a in(1,-1):
  for b in(1,-1):
   c,g=x+a,f+b
   if 0<=c<8 and 0<=g<8:P[i].append((c*4+(g-(c&1))//2,a))
   h,l=x+2*a,f+2*b
   if 0<=h<8 and 0<=l<8:Y[i].append((h*4+(l-(h&1))//2,c*4+(g-(c&1))//2,a))
C=[0,int(e.get("TC_NODES","40000"))]
class Z(Exception):pass
T={};K={};H={}
def D(bm,bk,wm,wk,s,p,c,q):
 a,b=p[0],p[-1];u=1<<a;v=1<<b
 bm&=~c;bk&=~c;wm&=~c;wk&=~c
 if s==0:
  if(bk>>a)&1:bk^=u|v
  elif q:bm^=u;bk|=v
  else:bm^=u|v
 else:
  if(wk>>a)&1:wk^=u|v
  elif q:wm^=u;wk|=v
  else:wm^=u|v
 return bm,bk,wm,wk
def X(z,p,c,t,s,o,v):
 q=p[-1]
 if not t and q//4==7-7*s:z.append((p,c,1));return
 w=1 if s==0 else-1;y=0
 d=o^(1<<p[0])^(1<<q);d&=~c;d|=1<<q;u=v&~c
 for l,g,a in Y[q]:
  if(not t and a*w<0)or not(u>>g&1)or(d>>l&1):continue
  y=1;X(z,p+(l,),c|(1<<g),t,s,o,v)
 if not y:z.append((p,c,0))
def G(bm,bk,wm,wk,s):
 if s==0:m,k,v=bm,bk,wm|wk
 else:m,k,v=wm,wk,bm|bk
 w=1 if s==0 else-1;o=bm|bk|wm|wk;c=[];z=[]
 for t,q in enumerate((m,k)):
  x=q
  while x:
   b=x&-x;x^=b;i=b.bit_length()-1
   for l,g,d in Y[i]:
    if v>>g&1 and not o>>l&1 and(t or d*w>0):c.append((i,l,g,t))
   for u,d in P[i]:
    if t==0 and d*w<0:continue
    if not o>>u&1:z.append(((i,u),0,u//4==7-7*s if t==0 else 0))
 if c:
  y=[]
  for i,l,g,t in c:X(y,(i,l),1<<g,t,s,o,v)
  return y
 return z
def V(bm,bk,wm,wk):
 s=t=n=0
 for b,v,g in((bm,100,A),(bk,175,B),(wm,-100,A),(wk,-175,B)):
  x=b
  while x:
   l=x&-x;x^=l;i=l.bit_length()-1
   s+=v+(g[i] if v>0 else -g[31-i]);t+=v;n+=1
 if n<24:s+=t*(24-n)//48
 return s
def O(m,t,p,s):
 return sorted(m,key=lambda v:-(1000000*(v[0]==t)+((200*v[1].bit_count()+(150 if v[2] else 0))if v[1] else(100 if v[2] else K.get((p,v[0][0],v[0][-1]),0)+H.get((s,v[0][0],v[0][-1]),0)))))
def q(bm,bk,wm,wk,s,a,b,p,y,z):
 if y>=40:return 0
 C[0]+=1
 if C[0]>C[1]:raise Z
 v=V(bm,bk,wm,wk)
 if s:v=-v
 if v>=b:return b
 if v>a:a=v
 if p>24:return a
 m=G(bm,bk,wm,wk,s)
 if not m:return-M+p
 if not m[0][1]:return a
 for h,c,o in O(m,None,p,s):
  d=D(bm,bk,wm,wk,s,h,c,o)
  t=-q(*d,1-s,-b,-a,p+1,0,z+1)
  if t>=b:return b
  if t>a:a=t
 return a
def S(bm,bk,wm,wk,s,d,a,b,p,y,z):
 if y>=40:return 0
 C[0]+=1
 if C[0]>C[1]:raise Z
 if d<=0:return q(bm,bk,wm,wk,s,a,b,p,y,z)
 k=bm|bk<<32|wm<<64|wk<<96|s<<128|y<<129|min(z,400)//10<<135
 e=T.get(k);t=None
 if e is not None and e[0]>=d:
  t=e[3]
  if e[1]==0:return e[2]
  if e[1]==1 and e[2]>=b:return e[2]
  if e[1]==2 and e[2]<=a:return e[2]
 m=G(bm,bk,wm,wk,s)
 if not m:return-M+p
 if z>=400:return 0
 u=-M;v=None;g=a;f=1
 for h,c,o in O(m,t,p,s):
  n=D(bm,bk,wm,wk,s,h,c,o);w=0 if c else y+1
  if f:q2=-S(*n,1-s,d-1,-b,-g,p+1,w,z+1);f=0
  else:
   q2=-S(*n,1-s,d-1,-g-1,-g,p+1,w,z+1)
   if g<q2<b:q2=-S(*n,1-s,d-1,-b,-g,p+1,w,z+1)
  if q2>u:u=q2;v=h
  if u>g:g=u
  if g>=b:
   if not c:I=(p,h[0],h[-1]);J=(s,h[0],h[-1]);K[I]=K.get(I,0)+1;H[J]=H.get(J,0)+d*d
   break
 T[k]=(d,1 if u>=b else 2*(u<=a),u,v)
 return u
def F(bm,bk,wm,wk,s,y,z):
 m=G(bm,bk,wm,wk,s)
 if len(m)==1:return m[0][0]
 u=None;C[0]=0;T.clear()
 for d in range(1,13):
  try:
   v=-M;w=None;a=-M
   for h,c,o in O(m,None,0,s):
    n=D(bm,bk,wm,wk,s,h,c,o);r=0 if c else y+1
    q2=-S(*n,1-s,d-1,-M,-a,1,r,z+1)
    if q2>v:v=q2;w=h
    if v>a:a=v
   u=w
  except Z:break
 return u
def E(v,p,b):
 q=r.Request(v+p,j.dumps(b).encode(),{"content-type":"application/json"})
 try:
  with r.urlopen(q)as w:return j.load(w)
 except Exception:raise SystemExit
v=e["MAKEFUN_ENV_URL"]
while 1:
 g=E(v,"/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  x=g["position"].split();W=[0]*4
  for i,c in enumerate(x[0]):
   if c!='.':W['bBwW'.index(c)]|=1<<i
  bm,bk,wm,wk=W;s=0 if x[1]=='b' else 1
  h=F(bm,bk,wm,wk,s,g.get("no_capture_plies",0),g.get("plies",0))
  g=E(v,"/move",{"game":g["game"],"move":"".join("abcdefgh"[2*(i%4)+((i//4)&1)]+str(i//4+1)for i in h)})
