import os,json,urllib.request as U
from base64 import b85decode as Z
W=[x+100 for x in Z(b'5*#BRB{VW8BO)gt9UmViDkLNyASfjzDl{@BAR!+UPEK85Gh1S5D_LY;NpWjZR%miaS7BHrR$f#qUs*|8')]
V=0;A=[0]*72;B=[0]*72;C=[0]*72;D=[0]*72
for j in range(32):
 r,k=j//4,j%4;i=r*9+2*k+r%2;V|=1<<i;A[i]=W[j];B[i]=W[32+j];C[i]=-W[31-j];D[i]=-W[63-j]
L=lambda b:b.bit_length()-1
def H(b,d):return b<<d if d>0 else b>>-d
def G(bm,bk,wm,wk,s):
 men,kg,opp,fwd,pr=(bm,bk,wm|wk,(8,10),7)if s>0 else(wm,wk,bm|bk,(-8,-10),0)
 own=men|kg;e=V&~(own|opp);srcs=0
 for bb,ds in((men,fwd),(kg,(8,10,-8,-10))):
  for d in ds:srcs|=H(H(H(H(bb,d)&opp,d)&e,-d)&opp,-d)&bb
 if srcs:
  caps=[];ap=caps.append
  def F(pos,king,cap,path,ol,on):
   found=0
   for d in((8,10,-8,-10)if king else fwd):
    mid=H(pos,d)&ol
    if mid:
     land=H(mid,d)&(V&~(on|ol))
     if land:
      found=1;li=L(land)
      if not king and li//9==pr:ap((1<<path[0],land,cap|mid,1,path[0],li,path+(li,)))
      else:F(land,king,cap|mid,path+(li,),ol&~mid,(on&~pos)|land)
   if not found and cap:ap((1<<path[0],pos,cap,0,path[0],path[-1],path))
  while srcs:b=srcs&-srcs;srcs^=b;F(b,b&kg,0,(L(b),),opp,own)
  return caps
 ms=[]
 for bb,king in((men,0),(kg,1)):
  for d in((8,10,-8,-10)if king else fwd):
   t=H(bb,d)&e
   while t:
    b=t&-t;t^=b;src=H(b,-d);ti=L(b);si=L(src)
    ms.append((src,b,0,1 if(not king and ti//9==pr)else 0,si,ti,(si,ti)))
 return ms
def T(bm,bk,wm,wk,s,m,sc):
 src,dst,cap,pr,si,ti=m[:6]
 if s>0:
  k=src&bk;d=-(B if k else A)[si]+(B if k or pr else A)[ti]
  while cap:b=cap&-cap;cap^=b;d-=(D if b&wk else C)[L(b)]
  if k:bk=(bk&~src)|dst
  else:
   bm&=~src
   if pr:bk|=dst
   else:bm|=dst
  wm&=~m[2];wk&=~m[2]
 else:
  k=src&wk;d=-(D if k else C)[si]+(D if k or pr else C)[ti]
  while cap:b=cap&-cap;cap^=b;d-=(B if b&bk else A)[L(b)]
  if k:wk=(wk&~src)|dst
  else:
   wm&=~src
   if pr:wk|=dst
   else:wm|=dst
  bm&=~m[2];bk&=~m[2]
 return bm,bk,wm,wk,sc+d
K=lambda x:x.bit_count()
def E(bm,bk,wm,wk,sc):
 e=V&~(bm|bk|wm|wk);b=bm|bk;w=wm|wk
 return sc+11*(K((b<<8)&e)+K((b<<10)&e)+K((bk>>8)&e)+K((bk>>10)&e)-K((w>>8)&e)-K((w>>10)&e)-K((wk<<8)&e)-K((wk<<10)&e))
N=0;TT={};RM=None
class X(Exception):pass
def S(bm,bk,wm,wk,s,dep,al,be,sc,ply,nc):
 global N,RM;N+=1
 if N>30000:raise X
 if nc>=40:return 0
 ms=G(bm,bk,wm,wk,s)
 if not ms:return-10000+ply
 if dep<=3 and not ms[0][2]:
  ev=s*E(bm,bk,wm,wk,sc)+15
  if dep<=0 or ev-90*dep>=be:return ev
 key=(bm,bk,wm,wk,s);ent=TT.get(key)
 if ent:
  if ent[0]>=dep:
   v,fl=ent[1],ent[2]
   if fl==0 or(fl>0 and v>=be)or(fl<0 and v<=al):return v
  for i,m in enumerate(ms):
   if m[:3]==ent[3]:ms[0],ms[i]=ms[i],ms[0];break
 best=-9e9;bmv=ms[0];a=al;nd=dep-1 if dep>0 else 0
 for i,m in enumerate(ms):
  nb=T(bm,bk,wm,wk,s,m,sc);nn=0 if m[2] else nc+1
  if i==0:v=-S(*nb[:4],-s,nd,-be,-a,nb[4],ply+1,nn)
  else:
   rd=nd-1 if(dep>=3 and i>=3 and not m[2] and not m[3])else nd
   v=-S(*nb[:4],-s,rd,-a-1,-a,nb[4],ply+1,nn)
   if a<v<be:v=-S(*nb[:4],-s,nd,-be,-a,nb[4],ply+1,nn)
  if v>best:
   best,bmv=v,m
   if not ply:RM=m
  if v>a:a=v
  if a>=be:break
 TT[key]=(dep,best,1 if best>=be else(-1 if best<=al else 0),bmv[:3])
 return best
def CH(bm,bk,wm,wk,s,nc):
 global N;N=0;TT.clear();sc=0
 for bb,t in((bm,A),(bk,B),(wm,C),(wk,D)):
  while bb:b=bb&-bb;sc+=t[L(b)];bb^=b
 ms=G(bm,bk,wm,wk,s)
 if not ms[1:]:return ms[0],0
 mm=ms[0];bv=0
 for dep in range(1,40):
  try:bv=S(bm,bk,wm,wk,s,dep,-9e9,9e9,sc,0,nc)
  except X:break
  mm=RM
 return mm,bv
def P(pos):
 z=[0,0,0,0]
 for idx,ch in enumerate(pos[:32]):
  if ch in'bBwW':z['bBwW'.index(ch)]|=1<<((idx//4)*9+2*(idx%4)+(idx//4)%2)
 return*z,1 if pos[33]=='b' else-1,int(pos[35:])if len(pos)>35 else 0
def Q(p,o):return json.load(U.urlopen(U.Request(os.environ['MAKEFUN_ENV_URL']+p,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'})))
def main():
 while 1:
  g=Q('/game',{})
  if g['status']=='done':return
  while g['status']=='your_move':
   m,v=CH(*P(g['position']))
   g=Q('/move',{'game':g['game'],'move':''.join(chr(97+i%9)+str(i//9+1)for i in m[6])})
if __name__=='__main__':main()
