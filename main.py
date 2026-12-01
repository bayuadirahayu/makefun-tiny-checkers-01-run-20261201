import os,json
from http.client import HTTPConnection as C
M=100000;BUD=18000
ST=[-1]*128;JU=[-1]*128;NM=['']*32;SQ={};P1=[0]*32;P2=[0]*32;DR=[(0,2),(0,4),(2,4),(0,4)]
for i in range(32):
 r=i>>2;f=(i&3)*2+((i>>2)&1);NM[i]='abcdefgh'[f]+str(r+1);SQ[NM[i]]=i
 for d in range(4):
  a,b=((1,-1),(1,1),(-1,-1),(-1,1))[d];r1=r+a;f1=f+b
  if 0<=r1<8 and 0<=f1<8:ST[i*4+d]=r1*4+(f1>>1)
  r2=r1+a;f2=f1+b
  if 0<=r2<8 and 0<=f2<8:JU[i*4+d]=r2*4+(f2>>1)
 a=(0,0,2,4,7,11,16,0)[r]
 a+=3*(2<=r<=5 and 2<=f<=5)
 a-=f in(0,7)
 a+=(0,0,8,0,4,0,8,0)[f] if r==0 else 0
 P1[i]=a;P2[i]=3*(min(f,7-f)+min(r,7-r))-6
B=[0]*32;S=0;Q=0;G=0;N=[0];L=[BUD];TT={};KI=[[None,None] for _ in range(129)];RB=[None];HI=[0]*2048
class Ab(Exception):pass
def cn(pc,t):return (pc==1 and t>=28) or (pc==3 and t<4)
def jm(i,pc,p,c,o):
 lo,hi=DR[pc-1];a=0
 for d in range(lo,hi):
  l=JU[i*4+d]
  if l<0 or B[l]:continue
  m=ST[i*4+d];q=B[m]
  if not q or (q<3)==(pc<3):continue
  a=1;B[m]=0
  if cn(pc,l):o.append((p+(l,),c+(m,)))
  else:jm(l,pc,p+(l,),c+(m,),o)
  B[m]=q
 if not a and c:o.append((p,c))
def gn(s):
 j=[];o=[]
 for i,pc in enumerate(B):
  if pc and (pc<3)==(s==0):
   B[i]=0;jm(i,pc,(i,),(),j);B[i]=pc
   lo,hi=DR[pc-1]
   for d in range(lo,hi):
    t=ST[i*4+d]
    if t>=0 and not B[t]:o.append(((i,t),()))
 return j or o
def ev():
 v=0
 for i,pc in enumerate(B):
  if pc:
   s=1-2*(pc>2);w=300-200*(pc&1);j=i^(31*(pc>2));t=(P1 if pc&1 else P2)[j];v+=s*(w+t)
 return v*(1-2*S)
def mk(m):
 global S,Q,G
 p,c=m;f=p[0];t=p[-1];pc=B[f];B[f]=0;tk=[]
 for s in c:tk.append(B[s]);B[s]=0
 cr=cn(pc,t)
 B[t]=pc+cr;q0=Q;Q=0 if c else Q+1;S^=1;G+=1
 return (pc,tk,cr,q0)
def un(m,u):
 global S,Q,G
 p,c=m;f=p[0];t=p[-1];pc,tk,cr,q0=u
 B[t]=0;B[f]=pc
 for s,v in zip(c,tk):B[s]=v
 Q=q0;S^=1;G-=1
def ky(m,pl,tt):
 p,c=m;pc=B[p[0]];t=p[-1];cr=cn(pc,t)
 if m==tt:return 1<<28
 if c:
  s=1000000+100*len(c)+sum(200*(B[q]%2==0) for q in c)
  if cr:s+=500
  return s
 if cr:return 500000
 k=KI[pl];return 400000 if m==k[0] else 300000 if m==k[1] else HI[S*1024+p[0]*32+p[-1]]
def ng(d,a,be,pl):
 N[0]+=1
 if N[0]>=L[0]:raise Ab
 if Q>=40:return 0
 ms=gn(S)
 if not ms:return -M+pl
 if d<=0 and not ms[0][1]:return ev()
 k=(bytes(B),S,Q);e=TT.get(k);tt=None
 if e:
  tt=e[3]
  if e[1]>=d:
   s=e[0];s+=pl*((s<-99000)-(s>99000))
   if e[2]==1 or (e[2]==2 and s>=be) or (e[2]==3 and s<=a):return s
 ms.sort(key=lambda m:ky(m,pl,tt),reverse=True)
 a0=a;bs=-M-1;bm=ms[0]
 for m in ms:
  u=mk(m)
  try:s=-ng(d-1,-be,-a,pl+1)
  finally:un(m,u)
  if s>bs:bs=s;bm=m
  if s>a:a=s
  if a>=be:
   if not m[1] and not cn(B[m[0][0]],m[0][-1]):
    if KI[pl][0]!=m:KI[pl][1]=KI[pl][0];KI[pl][0]=m
    HI[S*1024+m[0][0]*32+m[0][-1]]+=d*d+1
   break
 TT[k]=(bs+pl*((bs>99000)-(bs<-99000)),d,3 if bs<=a0 else 2 if bs>=be else 1,bm)
 if pl==0:RB[0]=bm
 return bs
def cp(p):return tuple((x+y)//2 for x,y in zip(p,p[1:]) if abs((x>>2)-(y>>2))==2)
c=None;ho=None;pt=None
def po(p,o):
 global c
 try:c.request('POST',p,json.dumps(o),{'Content-Type':'application/json'})
 except Exception:
  c=C(ho,int(pt),timeout=10);c.request('POST',p,json.dumps(o),{'Content-Type':'application/json'})
 r=c.getresponse();return r.status,json.loads(r.read())
def mn():
 global S,Q,G,c,ho,pt
 u=os.environ['MAKEFUN_ENV_URL']
 h=u.split('/')[2]
 ho,pt=(h.split(':')+['80'])[:2]
 c=C(ho,int(pt),timeout=10)
 while True:
  st,g=po('/game',{})
  if g.get('status')=='done':break
  if g.get('status')!='your_move':continue
  sq,sd,q=g['position'].split()
  for i,ch in enumerate(sq):B[i]='.bBwW'.index(ch)
  S=0 if sd=='b' else 1;Q=int(q);G=g['plies']
  lm=g['legal_moves']
  mv=[(p:=tuple(SQ[t[i:i+2]] for i in range(0,len(t),2)),cp(p)) for t in lm]
  if len(mv)==1:m=mv[0]
  else:
   if len(TT)>200000:TT.clear()
   N[0]=0;m=mv[0]
   for d in range(1,65):
    L[0]=10**9 if d==1 else BUD
    try:s=ng(d,-M-1,M+1,0)
    except Ab:break
    m=RB[0]
    if s>99000:break
  mt=''.join(NM[s] for s in m[0])
  st2,r=po('/move',{'game':g['game'],'move':mt})
  if st2==400:po('/move',{'game':g['game'],'move':lm[0]})
if __name__=='__main__':mn()
