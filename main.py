import json as J,os,urllib.request as U
V=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh";M=10000;N=15000;K=175;T={};k=[0]*258;u=[0]*129;n=a=L=0;fi=lambda q:((q&3)<<1)|((q>>2)&1);qy=lambda x:x[0]
S_=[];A=[0,2,5,9,14,20,28,0];MP=[];KP=[]
for q in range(32):
 r,f=q>>2,fi(q);m=A[r]
 for a,b in((1,-1),(1,1),(-1,-1),(-1,1)):
  x,y=r+a,f+b;S_+=[x*4+(y>>1)if 0<=x<8 and 0<=y<8 else -1]
 if 2<=r<=5 and 2<=f<=5:m+=4
 if f%7==0:m-=2
 if r==0:m+=10 if f%4==2 else 6 if f==4 else 0
 MP+=[m];c=min(f,7-f)+min(r,7-r);KP+=[3*c-6]
CR=(0xF0000000,0xF)
def jp(pa,sq,ds,oc,th,tk,cw,ou):
 n0=len(ou)
 for d in ds:
  mi=S_[sq*4+d]
  if mi<0 or not(th>>mi)&1:continue
  la=S_[mi*4+d]
  if la<0 or(oc>>la)&1:continue
  t=tk|(1<<mi);pa.append(la)
  if(cw>>la)&1:ou.append((tuple(pa),t))
  else:jp(pa,la,ds,oc&~(1<<mi),th&~(1<<mi),t,cw,ou)
  pa.pop()
 if tk and len(ou)==n0:ou.append((tuple(pa),tk))
def gm(B,W,Kg,sd):
 us,th=(B,W) if sd==0 else(W,B);oc=B|W;cw=CR[sd];ou=[];st=[];pc=us
 while pc:
  sq=(pc&-pc).bit_length()-1;pc&=pc-1;kg=(Kg>>sq)&1;ds=range(4) if kg else range(sd*2,sd*2+2)
  jp([sq],sq,ds,oc&~(1<<sq),th,0,0 if kg else cw,ou)
  for d in ds:
   to=S_[sq*4+d]
   if to>=0 and not(oc>>to)&1:st.append(((sq,to),0))
 return ou if ou else st
def cn(m,Kg,sd):
 return not(Kg>>m[0][0])&1 and(CR[sd]>>m[0][-1])&1
def ev(B,W,Kg,sd):
 ma=po=0
 for X,sg in((B,1),(W,-1)):
  m=X
  while m:
   sq=(m&-m).bit_length()-1;m&=m-1;q=sq if sg>0 else sq^31
   if(Kg>>sq)&1:ma+=sg*K;po+=sg*KP[q]
   else:ma+=sg*100;po+=sg*MP[q]
 s=ma+po+int(ma*(24-(B|W).bit_count())/96)
 return s if not sd else -s
def mm(B,W,Kg,sd,mv,pl):
 pa,cp=mv;fr,to=pa[0],pa[-1];u[pl]=(B,W,Kg,sd);wk=(Kg>>fr)&1
 if not sd:B=(B^(1<<fr))|(1<<to);W&=~cp
 else:W=(W^(1<<fr))|(1<<to);B&=~cp
 Kg&=~cp
 if wk:Kg=(Kg^(1<<fr))|(1<<to)
 elif(CR[sd]>>to)&1:Kg|=1<<to
 return B,W,Kg,sd^1
def om(mv,Kg,sd,pl,tm):
 sc=[]
 for m in mv:
  pa,cp=m
  if tm is not None and m==tm:s=1000
  elif cp:
   s=800+cp.bit_count()*16+(cp&Kg).bit_count()*8
   if cn(m,Kg,sd):s+=4
  elif cn(m,Kg,sd):s=700
  elif m==k[pl*2]:s=600
  elif m==k[pl*2+1]:s=599
  else:s=0
  sc.append((-s,m))
 sc.sort(key=qy);return[m for _,m in sc]
def nx(B,W,Kg,sd,qu,gp,de,al,be,pl):
 global n,a
 n+=1
 if L and n>=L:a=True;return 0
 if qu>=40:return 0
 ke=(B,W,Kg,sd,qu,gp);e=T.get(ke);tm=None
 if e and e[0]>=de:
  s,fl,tm=e[1:]
  if fl==1 or fl==2 and s>=be or fl==3 and s<=al:return s
 mv=gm(B,W,Kg,sd)
 if not mv:return -M+pl
 if gp>=400:return 0
 ca=mv[0][1]
 if pl>=128 or(de<=0 and not ca):return ev(B,W,Kg,sd)
 mv=om(mv,Kg,sd,pl,tm);a0=al;be2=-M-1;bm=mv[0]
 for m in mv:
  B2,W2,K2,s2=mm(B,W,Kg,sd,m,pl);q2=0 if m[1] else qu+1
  sc=-nx(B2,W2,K2,s2,q2,gp+1,de-1,-be,-al,pl+1);B,W,Kg,sd=u[pl]
  if a:return 0
  if sc>be2:be2=sc;bm=m
  if sc>al:al=sc
  if al>=be:
   if not m[1] and not cn(m,Kg,sd):
    if k[pl*2]!=m:k[pl*2+1]=k[pl*2];k[pl*2]=m
   break
 fl=3 if be2<=a0 else 2 if be2>=be else 1;T[ke]=(de,be2,fl,bm)
 len(T)>400000 and T.clear()
 return be2
def rs(B,W,Kg,sd,qu,gp,mv):
 global n,a,L
 if len(mv)==1:return mv[0]
 n=0;a=False;L=0
 od=mv;bm=od[0]
 for de in range(1,41):
  L=N if de>1 else 0;a=False;al=-M-1;sc2=[]
  for m in od:
   B2,W2,K2,s2=mm(B,W,Kg,sd,m,0);q2=0 if m[1] else qu+1
   s=-nx(B2,W2,K2,s2,q2,gp+1,de-1,-M-1,-al,1);B,W,Kg,sd=u[0]
   if a:break
   sc2.append((-s,m))
   if s>al:al=s
  if a or not sc2:break
  sc2.sort(key=qy);od=[m for _,m in sc2];bm=od[0]
  if -sc2[0][0]>=M-128:break
 return bm
def po(p,b):
 q=U.Request(V+p,J.dumps(b).encode())
 with U.urlopen(q) as z:return J.load(z)
def pp(p):
 a=p.split();B=W=Kg=0
 for i,c in enumerate(a[0]):
  if c!='.':
   v=1<<i
   if c in'bB':B|=v
   else:W|=v
   if c.isupper():Kg|=v
 return B,W,Kg,a[1]=='w',int(a[2])
def mt(mv):return"".join(F[fi(sq)]+str((sq>>2)+1)for sq in mv[0])
def ch(p,legal,gp):
 B,W,Kg,sd,qu=pp(p);ou=gm(B,W,Kg,sd)
 if sorted(map(mt,ou))!=sorted(legal):raise SystemExit
 return mt(rs(B,W,Kg,sd,qu,gp,ou))
while 1:
 g=po("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":g=po("/move",{"game":g["game"],"move":ch(g["position"],g["legal_moves"],g["plies"])})
