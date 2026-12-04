import json as F,os,re,urllib.request as U
R=range;C=int.bit_count;M=99000;I=200000
S,J,P,Q=[],[],[],[]
for s in R(32):
 r=s>>2;f=s%4*2+r%2
 P+=[(0,0,2,4,7,11,16,0)[r]+3*(1<r<6>f>1)-(f%7<1)+(0,8,4,8)[s&3]*(r<1)]
 Q+=[3*(min(f,7-f)+min(r,7-r))-6]
 for d in 1,-1:
  for e in-1,1:
   for t,k in(S,1),(J,2):a,b=r+k*d,f+k*e;t+=[32 if(a|b)>>3 else a*4+b//2]
V=P+Q+[-x for x in P[::-1]+Q]
x=987654321
Z=[(x:=x*1103515245+12345&2**31-1)<<32|(x:=x*1103515245+12345&2**31-1)for _ in R(170)]
def G(B,W,K,s):
 o=B|W|1<<32;u=(B,W)[s];v,q=[],[]
 def f(c,o,e,m):
  a=m
  for d in D:
   x=c*4+d;j=J[x]
   if~o>>j&1 and e>>(t:=S[x])&1:
    a=0;b=1<<t
    if(j>>2==7-7*s)>k:v.append((i|j<<5|1024,m|b))
    else:f(j,o^b,e^b,m|b)
  if a:v.append((i|c<<5,a))
 p=u
 while p:
  b=p&-p;i=b.bit_length()-1;p^=b;k=K>>i&1;D=R(4)if k else(2*s,2*s+1);f(i,o^b,o^u,0)
  if not v:
   for d in D:
    t=S[i*4+d]
    if~o>>t&1:q.append((i|t<<5|((t>>2==7-7*s)>k)<<10,0))
 return(v,1)if v else(q,0)
def X(B,W,K,s,q,h,m,c):
 f=m&31;t=m>>5&31;r=m>>10;u=1<<f^1<<t;k=K>>f&1;a=s*2+k;n=(c<1)*-~q
 h^=Z[a*32+f]^Z[(a|r)*32+t]^Z[128]^Z[129+min(q,40)]^Z[129+min(n,40)]
 p=c
 while p:b=p&-p;i=b.bit_length()-1;p^=b;h^=Z[(2-2*s+(K>>i&1))*32+i]
 return B^(u,c)[s],W^(c,u)[s],(K&~c)^u*k|r<<t,s^1,n,h
def choose(pos,plies,legal):
 b,s,q=pos.split();B=W=K=0;s=s=="w";q=int(q);h=s*Z[128]^Z[129+min(q,40)]
 for i,c in enumerate(b):
  if(k:="bBwW".find(c))>=0:t=1<<i;B|=t*(k<2);W|=t*(k>1);K|=t*(k&1);h^=Z[k*32+i]
 mv,ic=G(B,W,K,s)
 if not mv:return legal[0]
 if len(mv)>1:
  T={};L=[(-1,-1)]*128;N=iter(R(12000))
  def A(B,W,K,s,q,h,d,a,b,y):
   next(N)
   if q>=40:return 0
   o=a;t=-1
   if e:=T.get(h):
    w,f,x,t=e
    if w>=d:
     x-=y*((x>M)-(x<-M))
     if(1,x>=b,x<=a)[f]:return x
   v,c=G(B,W,K,s)
   if not v:return y-100000
   if d<=0==c:
    w=100*(C(B)-C(W))+70*(C(B&K)-C(W&K));g=w+int(w*(24-C(B|W))/96)
    for i,p in((0,B&~K),(32,B&K),(64,W&~K),(96,W&K)):
     while p:u=p&-p;g+=V[i+u.bit_length()-1];p^=u
    return(1-2*s)*g
   if len(v)>1:
    if c:v.sort(key=lambda x:-999 if x[0]==t else-C(x[1])-2*C(x[1]&K))
    else:
     u,w=L[y]
     if t>=0 or u>=0:v.sort(key=lambda x:-(x[0]==t)*4-(x[0]==u)*2-(x[0]==w))
   g=-I;r=-1
   for m,p in v:
    x=-A(*X(B,W,K,s,q,h,m,p),max(0,d-1),-b,-a,y+1)
    if x>g:
     g=x;r=m
     if x>a:
      a=x
      if a>=b:
       if not c and m!=L[y][0]:L[y]=m,L[y][0]
       break
   if not e or d>=e[0]:T[h]=d,2 if g<=o else g>=b,g+y*((g>M)-(g<-M)),r
   return g
  if ic:mv.sort(key=lambda x:-C(x[1])-2*C(x[1]&K))
  for d in R(1,65):
   try:
    a=-I;z=[]
    for x in mv:
     w=-A(*X(B,W,K,s,q,h,*x),d-1,-I,-a,1);z+=[(w,x)]
     if w>a:a=w
    z.sort(key=lambda x:-x[0]);mv=[x[1]for x in z]
    if abs(a)>M:break
   except StopIteration:break
 m,c=mv[0]
 for t in legal:
  p=[(ord(b)-49,ord(a)-97)for a,b in re.findall("[a-h][1-8]",t)];x=0
  for(a,b),(e,f)in zip(p,p[1:]):x|=(abs(e-a)==2)<<(a+e)*2+(b+f>>2)
  if[a*4+b//2 for a,b in(p[0],p[-1])]==[m&31,m>>5&31]and x==c:return t
 return legal[0]
if __name__=="__main__":
 u=os.environ["MAKEFUN_ENV_URL"].rstrip("/")
 def H(p,o):
  with U.urlopen(U.Request(u+p,F.dumps(o).encode(),{"Content-Type":"application/json"}))as f:return F.load(f)
 while(g:=H("/game",{}))["status"]!="done":
  while g["status"]=="your_move":g=H("/move",{"game":g["game"],"move":choose(g["position"],g["plies"],g["legal_moves"])})
