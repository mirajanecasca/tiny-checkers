import json,os,sys,urllib.request
N=25000;M=100000;n=0;T={}
U=os.environ["MAKEFUN_ENV_URL"]
class X(Exception):pass
def b(x):
 while x:
  y=x&-x;yield y.bit_length()-1;x^=y
def P(p):
 f=p.split();B=[0,0,0,0]
 for i,ch in enumerate(f[0]):
  j="bBwW".find(ch)
  if j>=0:B[j]|=1<<(i//4)*8+(i%4)*2+(i//4&1)
 return(*B,f[1]=='b',int(f[2]))
def J(B,t,s,k,p,o,u):
 r=s>>3;f=s&7;w=B[0]|B[1]|B[2]|B[3];e=2 if t else 0;v=0 if t else 2
 G=(7,9,-7,-9) if k else((7,9) if t else(-7,-9))
 z=0
 for g in G:
  l=s+2*g
  if(l>>6)or abs((l&7)-f)!=2 or(l>>3)-r!=(2 if g>0 else-2):continue
  m=s+g
  if not((B[e]|B[e+1])>>m)&1 or(w>>l)&1:continue
  z=1;c=(not k)and(l>>3)==(7 if t else 0)
  W=A(B,t,((s,l),(m,),c))
  if c:u.append((p+(l,),o+(m,),1))
  else:J(W,t,l,k,p+(l,),o+(m,),u)
 if not z and o:u.append((p,o,0))
def H(B,t,q=0):
 o=0 if t else 2;u=[]
 for s in b(B[o]|B[o+1]):J(B,t,s,(B[o+1]>>s)&1,(s,),(),u)
 if u or q:return u
 for s in b(B[o]|B[o+1]):
  k=(B[o+1]>>s)&1;r=s>>3;f=s&7
  d=(7,9,-7,-9) if k else((7,9) if t else(-7,-9))
  for g in d:
   v=s+g
   if(v>>6)or abs((v&7)-f)!=1 or(v>>3)-r!=(1 if g>0 else-1):continue
   if((B[0]|B[1]|B[2]|B[3])>>v)&1:continue
   u.append(((s,v),(),(not k)and(v>>3)==(7 if t else 0)))
 return u
def h(r,f):return 4 if 2<=f<=5 and 3<=r<=4 else 0
def E(B):
 s=0
 for x in b(B[0]):
  r=x>>3;s+=100+r*7+h(r,x&7)
 for x in b(B[1]):s+=300
 for x in b(B[2]):
  r=7-(x>>3);s-=100+r*7+h(r,x&7)
 for x in b(B[3]):s-=300
 return s
def L(B,t,m):
 e=3 if t else 1
 return sum(300 if(B[e]>>c)&1 else 100 for c in m[1])
def Q(B,t,a,c,y,v,w):
 global n
 n+=1
 if n>N:raise X
 if w>=40:return 0
 s=E(B)
 if not t:s=-s
 if s>=c:return c
 if s>a:a=s
 p=H(B,t,1)
 if not p:
  o=0 if t else 2
  if(B[o]|B[o+1])==0:return -M+y
  return a
 p.sort(key=lambda m:-L(B,t,m))
 for m in p:
  u=-Q(A(B,t,m),not t,-c,-a,y+1,v+1,0)
  if u>=c:return c
  if u>a:a=u
 return a
def R(B,t,d,a,c,y,v):
 global n
 n+=1
 if n>N:raise X
 if v>=40:return 0
 z=(B[0],B[1],B[2],B[3],t)
 e=T.get(z);w=None
 if e is not None and e[0]>=d:
  w=e[3]
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>a:a=e[1]
  elif e[2]==2 and e[1]<c:c=e[1]
  if a>=c:return e[1]
 if d<=0:return Q(B,t,a,c,y,v,0)
 mv=H(B,t)
 if not mv:return -M+y
 mv.sort(key=lambda m:-L(B,t,m)*10-(100000 if m==w else 0))
 h=-M-1;g=None;f=2
 for m in mv:
  u=-R(A(B,t,m),not t,d-1,-c,-a,y+1,0 if m[1] else v+1)
  if u>h:h=u;g=m
  if u>a:
   a=u;f=0
   if a>=c:f=1;break
 if abs(h)<M-1000 and len(T)<400000:T[z]=(d,h,f,g)
 return h
def A(B,t,m):
 p,o,r=m;B=list(B);i=0 if t else 2;s0,s1=p[0],p[-1]
 if(B[i+1]>>s0)&1:B[i+1]&=~(1<<s0);B[i+1]|=1<<s1
 else:
  B[i]&=~(1<<s0)
  if r:B[i+1]|=1<<s1
  else:B[i]|=1<<s1
 for x in o:
  if(B[3-i]>>x)&1:B[3-i]&=~(1<<x)
  else:B[2-i]&=~(1<<x)
 return tuple(B)
def D(m):
 return tuple((int(m[i+1])-1)*8+ord(m[i])-97 for i in range(0,len(m),2))
def W(B,t,p):
 o=tuple((a+b)//2 for a,b in zip(p,p[1:]) if abs(a-b)>10)
 i=0 if t else 2;k=(B[i+1]>>p[0])&1
 return A(B,t,(p,o,(not k)and(p[-1]>>3)==(7 if t else 0))),len(o)>0
def Y(pos,legal):
 global n
 B=P(pos);t=B[4]
 if len(legal)==1:return legal[0]
 n=0;z=(B[0],B[1],B[2],B[3]);ch=[]
 for ms in legal:
  p=D(ms);nb,cp=W(z,t,p)
  ch.append((ms,nb,0 if cp else B[5]+1))
 bs=legal[0]
 try:
  for d in range(1,15):
   cb=None;cv=-M-1;a=-M-1
   for ms,nb,nc in ch:
    v=-R(nb,not t,d-1,-M,-a,1,nc)
    if v>cv:cv=v;cb=ms
    if v>a:a=v
   if cb is not None:
    bs=cb;ch.sort(key=lambda c:0 if c[0]==bs else 1)
   if cv>M-1000 or cv<-M+1000:break
 except X:pass
 except Exception as e:print("choose error: %r"%e,file=sys.stderr)
 return bs if bs in legal else legal[0]
def post(p,bd):
 for _ in range(3):
  try:
   r=urllib.request.Request(U+p,data=json.dumps(bd).encode(),headers={"content-type":"application/json"})
   return json.loads(urllib.request.urlopen(r,timeout=30).read())
  except Exception as e:
   if _==2 or getattr(e,'code',0):raise
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":Y(g["position"],g["legal_moves"])})
