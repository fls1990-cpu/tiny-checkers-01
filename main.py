import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
def post(p,b):return json.load(u.urlopen(u.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})))
JA=[-1]*128;JL=[-1]*128
for s in range(32):
 r=s//4;f=(s%4)*2+r%2
 for d in range(4):
  dr=1-2*(d>1);df=1-2*(d%2);nr,nf=r+dr,f+df
  if -1<nr<8 and -1<nf<8:
   lr,lf=r+2*dr,f+2*df;JA[s*4+d]=nr*4+nf//2
   if -1<lr<8 and -1<lf<8:JL[s*4+d]=lr*4+lf//2
AD=(0,0,2,4,7,11,16,0);PM=[0]*32;PK=[0]*32
for s in range(32):
 r=s//4;f=(s%4)*2+r%2;PM[s]=AD[r]+3*(2<=r<=5 and 2<=f<=5)+(8 if r==0 and f in(2,6) else 4*(r==0 and f==4))
 c=min(f,7-f)+min(r,7-r);PK[s]=3*c-6
DEPTH=9;BUDGET=15000;TT={};H=[[0]*1024,[0]*1024];KI=[[0,0]for _ in[0]*128];CN=[0];AB=[0];LM=[0]
def gen(B,W,K,sd,fl=1):
 us=B if sd==0 else W;oc=B|W;th=oc^us;out=[];fd=(2*sd,2*sd+1);cr=7-7*sd
 def jp(sq,kg,pa,tk,tt,oo):
  an=0
  for di in range(4) if kg else fd:
   j=sq*4+di;l=JL[j];e=JA[j]
   if l+1 and (tt>>e)&1 and not (oo>>l)&1:
    an=1
    if not kg and l//4==cr:out.append((pa+(l,),tk|(1<<e)))
    else:jp(l,kg,pa+(l,),tk|(1<<e),tt&~(1<<e),(oo&~(1<<sq)&~(1<<e))|(1<<l))
  if not an and tk:out.append((pa,tk))
 m=us
 while m:
  b=m&-m;sq=b.bit_length()-1;m^=b;jp(sq,(K>>sq)&1,(sq,),0,th,oc)
 if out:return out,1
 q=[];m=us
 while m:
  b=m&-m;sq=b.bit_length()-1;m^=b;kg=(K>>sq)&1
  for di in range(4) if kg else fd:
   e=JA[sq*4+di]
   if e+1 and not (oc>>e)&1:
    if not fl:return [1],0
    q.append(((sq,e),0))
 return q,0
def ap(B,W,K,sd,pa,cp):
 fr=pa[0];to=pa[-1]
 if sd==0:B=(B&~(1<<fr))|(1<<to);W&=~cp
 else:W=(W&~(1<<fr))|(1<<to);B&=~cp
 wk=(K>>fr)&1;K&=~cp&~(1<<fr)
 if wk or to//4==7-7*sd:K|=1<<to
 return B,W,K
def ev(B,W,K,sd):
 s=0;mt=0;n=0;m=B
 while m:
  b=m&-m;sq=b.bit_length()-1;m^=b;n+=1
  if (K>>sq)&1:mt+=130;s+=130+PK[sq]
  else:mt+=100;s+=100+PM[sq]
 m=W
 while m:
  b=m&-m;sq=b.bit_length()-1;m^=b;n+=1
  if (K>>sq)&1:mt-=130;s-=130+PK[31-sq]
  else:mt-=100;s-=100+PM[31-sq]
 s+=mt*(24-n)//96
 return s if sd==0 else -s
def sr(B,W,K,sd,d,a,be,ply,q):
 CN[0]+=1
 if CN[0]>=LM[0]:AB[0]=1;return 0
 if q>=40:return 0
 ms,cp=gen(B,W,K,sd,d>0)
 if not ms:return -100000+ply
 if d<=0 and not cp:return ev(B,W,K,sd)
 k=(B,W,K,sd,q);e=TT.get(k);tt=0
 if e and e[0]>=d:
  if e[2]==1:return e[1]
  if e[2]==2 and e[1]>=be:return e[1]
  if e[2]==3 and e[1]<=a:return e[1]
  tt=e[3]
 sc=[]
 for mv in ms:
  p,c=mv;pk=p[0]*32+p[-1]
  if pk==tt:v=1<<30
  elif c:v=(c.bit_count()*100+(c&K).bit_count()*30)*16+30*(p[-1]//4==7-7*sd)
  elif pk in KI[ply]:v=1<<20
  else:v=H[sd][pk]
  sc.append((v,mv))
 sc.sort(reverse=True)
 best=-100001;bm=sc[0][1];a0=a
 for i,(_,mv) in enumerate(sc):
  B2,W2,K2=ap(B,W,K,sd,mv[0],mv[1]);S=lambda a,be:-sr(B2,W2,K2,1-sd,d-1,a,be,ply+1,0 if mv[1] else q+1)
  s=S(-a-1,-a) if i else S(-be,-a)
  if AB[0]:return 0
  if i and a<s<be:s=S(-be,-a)
  if AB[0]:return 0
  if s>best:best=s;bm=mv
  if s>a:a=s
  if a>=be:
   if not mv[1]:
    pk=mv[0][0]*32+mv[0][-1]
    if KI[ply][0]!=pk:KI[ply][1]=KI[ply][0];KI[ply][0]=pk
    H[sd][pk]+=d*d+1
   break
 TT[k]=(d,best,3 if best<=a0 else 2 if best>=be else 1,bm[0][0]*32+bm[0][-1])
 return best
def ch(pos,lg):
 if len(lg)==1:return lg[0]
 fl,sd,q=pos.split();B=W=K=0
 for i,c in enumerate(fl):
  if c!='.':
   if c in'bB':B|=1<<i
   else:W|=1<<i
   if c.isupper():K|=1<<i
 sd=0 if sd=='b' else 1;q=int(q);rt=[]
 for s in lg:
  pa=tuple((int(s[i+1])-1)*4+(ord(s[i])-97)//2 for i in range(0,len(s),2));cp=0
  for a,b in zip(pa,pa[1:]):
   if abs(a//4-b//4)==2:cp|=1<<(a+b)//2
  rt.append([pa,cp,0,s])
 CN[0]=0;AB[0]=0;LM[0]=BUDGET;best=rt[0]
 for d in range(1,DEPTH+1):
  al=-100001
  for r in rt:
   B2,W2,K2=ap(B,W,K,sd,r[0],r[1])
   r[2]=-sr(B2,W2,K2,1-sd,d-1,-100001,-al,1,0 if r[1] else q+1)
   if AB[0]:break
   if r[2]>al:al=r[2]
  if AB[0]:break
  rt.sort(key=lambda r:-r[2]);best=rt[0]
  if best[2]>99799:break
 return best[3]
if __name__=="__main__":
 while 1:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=post("/move",{"game":g["game"],"move":ch(g["position"],g["legal_moves"])})
