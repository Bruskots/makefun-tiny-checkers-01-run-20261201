import os,json
import http.client as C
S=[-1]*128;J=[-1]*128;M=[0]*32;P=[0]*32;NM=[]
for q in range(32):
 r=q>>2;f=(q&3)*2+(r&1);a=r*(r+1)//2
 if r==0:a+=6
 M[q]=a;P[q]=3*(min(f,7-f)+min(r,7-r))-6;NM.append('abcdefgh'[f]+str(r+1))
 for d in range(4):
  a=1-2*(d//2);b=2*(d%2)-1;x=r+a;y=f+b
  if x>>3==y>>3==0:S[q*4+d]=x*4+(y>>1)
  x+=a;y+=b
  if x>>3==y>>3==0:J[q*4+d]=x*4+(y>>1)
def R(z=[123456789]):
 z[0]=(z[0]*1099511628211+1)%(1<<64);return z[0]
Z=[[R() for _ in range(32)] for _ in range(4)]
Y=R()
T={};N=[0];A=[0];L=[0];U=13000
KL=[(0,0)]*128
def V(B,W,K,sd,q):
 m=p=n=0
 for X,v in((B,1),(W,-1)):
  x=X
  while x:
   b=x&-x;u=b.bit_length()-1;x^=b;n+=1
   if K&b:m+=v*175;p+=v*P[u if v>0 else 31-u]
   else:m+=v*100;p+=v*M[u if v>0 else 31-u]
 s=m+p+m*(24-n)//96;s=s if sd==0 else-s;return s-2*q if s>0 else s+2*q if s<0 else s
def jp(sq,oc,th,tk,ph,k,f0,kg,dr,cr,ot):
 an=False
 for d in dr:
  ln=J[sq*4+d]
  if ln<0 or oc>>ln&1:continue
  md=S[sq*4+d]
  if not th>>md&1:continue
  an=True;t2=tk|1<<md;p2=ph|ln<<(5*k+5)
  if not kg and cr>>ln&1:ot.append((f0|ln<<5|1024|p2<<11,t2))
  else:jp(ln,oc&~(1<<md),th&~(1<<md),t2,p2,k+1,f0,kg,dr,cr,ot)
 if not an and tk:ot.append((f0|sq<<5|ph<<11,tk))
 return an
def g(B,W,K,sd):
 us=B if sd==0 else W;th=W if sd==0 else B;oc=B|W
 cr=15<<28 if sd==0 else 15;cp=[];st=[]
 x=us
 while x:
  b=x&-x;q=b.bit_length()-1;x^=b;kg=1 if K&b else 0
  dr=(0,1,2,3) if kg else(0,1) if sd==0 else(2,3)
  if not jp(q,oc&~b,th,0,q,0,q,kg,dr,cr,cp):
   st+=[(q|t<<5|(1024 if not kg and cr>>t&1 else 0)|(q|t<<5)<<11,0)for d in dr if(t:=S[q*4+d])>=0 and not oc>>t&1]
 return cp if cp else st
def D(B,W,K,sd,h,mv,cp,q):
 f=mv&31;t=mv>>5&31;cr=mv>>10&1;kg=K>>f&1
 B2,W2=(B&~(1<<f)|(1<<t),W&~cp) if sd==0 else(B&~cp,W&~(1<<f)|(1<<t))
 K2=(K&~cp&~(1<<f)|(1<<t))if kg else(K&~cp|1<<t)if cr else K&~cp
 h2=h^Y;c=cp
 while c:b=c&-c;s=b.bit_length()-1;c^=b;h2^=Z[(1-sd)*2+(K>>s&1)][s]
 h2^=Z[sd*2+kg][f];h2^=Z[sd*2+(kg or cr)][t]
 return B2,W2,K2,h2,0 if cp else q+1
def n(B,W,K,sd,h,q,d,a,be,py):
 N[0]+=1
 if L[0] and N[0]>=L[0]:A[0]=1;return 0
 if q>=40:return 0
 k=h+q;e=T.get(k);tm=tc=0
 if e:
  tm,tc=e[3],e[4];s=e[1]
  if e[0]>=d and(e[2]==1 or e[2]==2 and s>=be or e[2]==3 and s<=a):return s
 ms=g(B,W,K,sd)
 if not ms:return -100000+py
 if d<=0 and not ms[0][1]:return V(B,W,K,sd,q)
 ms.sort(key=lambda mc:1<<30 if mc[0]==tm and mc[1]==tc else(1<<28)+mc[1].bit_count()*8+(mc[1]&K).bit_count()*8+mc[0]//1024%2 if mc[1] else(1<<26) if mc[0]//1024%2 else(1<<24) if mc==KL[py] else 0,reverse=True)
 a0=a;best=-100001;bm=ms[0]
 for mv,cp in ms:
  B2,W2,K2,h2,q2=D(B,W,K,sd,h,mv,cp,q);s=-n(B2,W2,K2,1-sd,h2,q2,d-1,-be,-best,py+1)
  if A[0]:return 0
  if s>best:best=s;bm=(mv,cp)
  if best>=be:
   if not cp and not mv>>10&1:KL[py]=(mv,cp)
   break
 T[k]=(d,best,1+(best>=be)+2*(best<=a0),bm[0],bm[1])
 return best
def H(B,W,K,sd,q):
 ms=g(B,W,K,sd)
 if len(ms)<2:return(ms or[(0,0)])[0]
 if len(T)>1e6:T.clear()
 N[0]=0;best=ms[0];h0=Y if sd else 0
 for X,o in((B,0),(W,2)):
  x=X
  while x:
   b=x&-x;s=b.bit_length()-1;x^=b;h0^=Z[o+(K>>s&1)][s]
 for d in range(1,64):
  L[0]=0 if d==1 else U;A[0]=0;a=-100001;sc=[]
  for mv,cp in ms:
   B2,W2,K2,h2,q2=D(B,W,K,sd,h0,mv,cp,q);s=-n(B2,W2,K2,1-sd,h2,q2,d-1,-100001,-a,1)
   if A[0]:break
   sc.append((s,mv,cp))
   if s>a:a=s
  if A[0] or not sc:break
  sc.sort(reverse=True);best=sc[0][1:];ms=[x[1:]for x in sc]
 return best
def main():
 _,h,p=os.environ['MAKEFUN_ENV_URL'].split(':');c=C.HTTPConnection(h[2:],int(p))
 def post(p,b):
  c.request('POST',p,json.dumps(b));return json.loads(c.getresponse().read())
 while(g:=post('/game',{}))['status']!='done':
  while g['status']=='your_move':
   s,sd,q=g['position'].split()
   B=sum(1<<i for i,c in enumerate(s) if c in'bB')
   W=sum(1<<i for i,c in enumerate(s) if c in'wW')
   K=sum(1<<i for i,c in enumerate(s) if c in'BW')
   mv,cp=H(B,W,K,sd=='w',int(q))
   t=''.join(NM[mv>>11>>5*i&31]for i in range(max(2,cp.bit_count()+1)))
   if t not in g['legal_moves']:t=g['legal_moves'][0]
   g=post('/move',{'game':g['game'],'move':t})
if __name__=='__main__':main()
