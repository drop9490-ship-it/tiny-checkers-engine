import os,json
D=[(1,-1),(1,1),(-1,-1),(-1,1)]
S=[-1]*128;J=[-1]*128;M=[-1]*128
NM=[];P=[0]*32;G=[0]*32
for s in range(32):
 r=s//4;f=2*(s%4)+(r&1)
 NM.append(chr(97+f)+str(r+1))
 v=[0,0,2,4,7,11,16,0][r]
 if 2<=r<=5 and 2<=f<=5:v+=3
 if f in(0,7):v-=1
 if r==0:
  if f in(2,6):v+=8
  elif f==4:v+=4
 P[s]=v;G[s]=3*min(f,7-f,r,7-r)-6
 for d in range(4):
  dr,df=D[d];a=r+dr;b=f+df
  if 0<=a<8 and 0<=b<8:
   t=a*4+b//2;S[s*4+d]=t
   a+=dr;b+=df
   if 0<=a<8 and 0<=b<8:J[s*4+d]=a*4+b//2;M[s*4+d]=t
def ev(B,W,K,sd):
 s=0;n=0;m=B
 while m:
  b=m&-m;m^=b;i=b.bit_length()-1
  if K>>i&1:s+=200+G[i]
  else:s+=100+P[i];n+=1
 m=W
 while m:
  b=m&-m;m^=b;i=b.bit_length()-1
  if K>>i&1:s-=200+G[31-i]
  else:s-=100+P[31-i];n+=1
 s=s*(120-n)//96
 return s if sd==0 else -s
def jc(B,W,K,sd,s,a,o):
 q=0
 for d in (range(4) if K>>s&1 else ((0,1) if sd==0 else (2,3))):
  m=M[s*4+d];t=J[s*4+d]
  if m<0:continue
  F=W if sd==0 else B
  if not(F>>m&1)or(B|W)>>t&1:continue
  q=1;X=B;Y=W;Z=K&~(1<<s)
  if sd==0:Y&=~(1<<m);X&=~(1<<s);X|=1<<t
  else:X&=~(1<<m);Y&=~(1<<s);Y|=1<<t
  c=t//4==7-7*sd
  if c or K>>s&1:Z|=1<<t
  if c:o.append((tuple(a+[t]),X,Y,Z,len(a)))
  else:jc(X,Y,Z,sd,t,a+[t],o)
 if not q and len(a)>1:o.append((tuple(a),B,W,K,len(a)-1))
def qm(B,W,K,sd):
 o=[];C=B|W;m=B if sd==0 else W
 while m:
  b=m&-m;m^=b;s=b.bit_length()-1
  for d in (range(4) if K>>s&1 else ((0,1) if sd==0 else (2,3))):
   t=S[s*4+d]
   if t<0 or C>>t&1:continue
   X=B;Y=W;Z=K&~(1<<s)
   if sd==0:X&=~(1<<s);X|=1<<t
   else:Y&=~(1<<s);Y|=1<<t
   if K>>s&1 or t//4==7-7*sd:Z|=1<<t
   o.append(((s,t),X,Y,Z,0))
 return o
def gn(B,W,K,sd):
 o=[];m=B if sd==0 else W
 while m:
  b=m&-m;m^=b;s=b.bit_length()-1;jc(B,W,K,sd,s,[s],o)
 if o:return o
 return qm(B,W,K,sd)
TT={};KL={};HS={};ND=[0];LM=20000
class A(Exception):pass
def qs(B,W,K,sd,al,be,pl):
 ND[0]+=1
 if ND[0]>LM:raise A
 st=ev(B,W,K,sd)
 if st>=be:return st
 if st>al:al=st
 mv=gn(B,W,K,sd)
 if not mv:return -10000+pl
 if mv[0][4]==0:return al
 for m in mv:
  sc=-qs(m[1],m[2],m[3],1-sd,-be,-al,pl+1)
  if sc>al:al=sc
  if al>=be:return al
 return al
def sr(B,W,K,sd,dp,al,be,pl):
 ND[0]+=1
 if ND[0]>LM:raise A
 h=(B,W,K,sd);e=TT.get(h);bm=None
 if e and e[0]>=dp:
  bm=e[3]
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=al:return e[1]
 if dp<=0:return qs(B,W,K,sd,al,be,pl)
 mv=gn(B,W,K,sd)
 if not mv:return -10000+pl
 mv.sort(key=lambda m:(m[0]==bm,m[4],m[0][-1]//4==7-7*sd,m[0] in KL.get(pl,()),HS.get(m[0],0)),reverse=True)
 bs=-10**9;bb=None;fl=2
 for m in mv:
  sc=-sr(m[1],m[2],m[3],1-sd,dp-1,-be,-al,pl+1)
  if sc>bs:bs=sc;bb=m[0]
  if sc>al:al=sc;fl=0
  if al>=be:
   fl=1
   if m[4]==0:
    KL.setdefault(pl,set()).add(m[0]);HS[m[0]]=HS.get(m[0],0)+dp*dp
   break
 TT[h]=(dp,bs,fl,bb)
 return bs
def rt(B,W,K,sd,mv):
 ND[0]=0;TT.clear();KL.clear();HS.clear()
 bs=mv[0][0]
 for dp in range(1,17):
  try:
   al=-10**9;bb=bs
   for m in mv:
    sc=-sr(m[1],m[2],m[3],1-sd,dp-1,-10**9,-al,1)
    if sc>al:al=sc;bb=m[0]
   bs=bb
   mv.sort(key=lambda m:m[0]==bs,reverse=True)
  except A:break
 return bs
import urllib.request as R
def po(p,d):
 q=R.Request(os.environ['MAKEFUN_ENV_URL']+p,json.dumps(d).encode(),{'Content-Type':'application/json'})
 try:return json.load(R.urlopen(q,timeout=9))
 except Exception as e:
  if e.code==400:raise ValueError
  raise IOError
def ch(g):
 p=g['position'];sd=0 if g['colour']=='black' else 1;B=W=K=0
 for i,a in enumerate(p[:32]):
  if a=='b':B|=1<<i
  elif a=='B':B|=1<<i;K|=1<<i
  elif a=='w':W|=1<<i
  elif a=='W':W|=1<<i;K|=1<<i
 lg=g.get('legal_moves')or[]
 if len(lg)<2:return lg[0] if lg else ''
 mv=gn(B,W,K,sd)
 if not mv:return lg[0]
 nm=''.join(NM[i] for i in rt(B,W,K,sd,mv))
 return nm if nm in lg else lg[0]
g=None
while True:
 try:g=po('/game',{}) if g is None or g.get('status')!='your_move' else po('/move',{'game':g['game'],'move':ch(g)})
 except ValueError:
  try:g=po('/move',{'game':g['game'],'move':(g.get('legal_moves')or[''])[0]})
  except Exception:g=None
 except Exception:g=None
 if g and g.get('status')=='done':break
