import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
NM=[""]*32
VB=[0]*32;VW=[0]*32;KB=[0]*32
for i in range(32):
 r,k=i//4,i%4;f=2*k+(r&1);NM[i]=F[f]+str(r+1);c=2 if 3<=f<=4 else 0
 VB[i]=100+4*r+c+(4 if r==0 else 0);VW[i]=100+4*(7-r)+c+(4 if r==7 else 0);KB[i]=160+(4 if 2<=r<=5 and 2<=f<=5 else 0)
def Q(r,f):
 return r*4+((f-(r&1))//2) if 0<=r<8 and 0<=f<8 and (r+f)%2==0 else -1
ST=[[] for _ in range(32)];JM=[[] for _ in range(32)]
for i in range(32):
 r,k=i//4,i%4;f=2*k+(r&1)
 for dr,df in ((1,1),(1,-1),(-1,1),(-1,-1)):
  ST[i].append(Q(r+dr,f+df));m=Q(r+dr,f+df);JM[i].append((m,Q(r+2*dr,f+2*df)))
E=[[-v for v in KB],[-v for v in VW],[0]*32,VB,KB]
Z=[[(p*32+i+1)*11400714819323198485&((1<<64)-1) for i in range(32)] for p in range(5)]
HH=[[0]*32 for _ in range(32)]
B=[0]*32;H=0;TT={};N=0;BUD=24000;EVS=0;MC=0
class Ab(Exception):pass
def DS(p):return (0,1,2,3) if abs(p)==2 else ((0,1) if p>0 else (2,3))
def caps(s):
 R=[]
 def dfs(i,p,path,cp):
  ds=DS(p);mv=False
  for d in ds:
   m,l=JM[i][d]
   if m>=0 and l>=0 and B[m]*s<0 and B[l]==0:
    q=B[m];B[m]=0;B[i]=0;B[l]=p;np=path+(l,)
    if abs(p)==1 and l//4==(7 if p>0 else 0):R.append((np,cp+((m,q),)))
    else:dfs(l,p,np,cp+((m,q),))
    B[l]=0;B[m]=q;B[i]=p;mv=True
  if not mv and len(path)>1:R.append((path,cp))
 for i,p in enumerate(B):
  if p*s>0:dfs(i,p,(i,),())
 return R
def quiets(s):
 R=[]
 for i,p in enumerate(B):
  if p*s>0:
   for d in DS(p):
    j=ST[i][d]
    if j>=0 and B[j]==0:R.append(((i,j),()))
 return R
def make(mv):
 global H,EVS
 path,cp=mv;p=B[path[0]];H^=Z[p+2][path[0]];B[path[0]]=0;EVS-=E[p+2][path[0]]
 for c,q in cp:H^=Z[q+2][c];B[c]=0;EVS-=E[q+2][c]
 np=p
 if abs(p)==1 and path[-1]//4==(7 if p>0 else 0):np=p*2
 B[path[-1]]=np;H^=Z[np+2][path[-1]];EVS+=E[np+2][path[-1]];return p
def unmake(mv,p):
 global H,EVS
 path,cp=mv;np=B[path[-1]];H^=Z[np+2][path[-1]];B[path[-1]]=0;EVS-=E[np+2][path[-1]]
 for c,q in cp:B[c]=q;H^=Z[q+2][c];EVS+=E[q+2][c]
 B[path[0]]=p;H^=Z[p+2][path[0]];EVS+=E[p+2][path[0]]
def qs(a,b,s):
 global N
 N+=1
 if N>BUD:raise Ab
 st=s*EVS
 if st>=b:return b
 if st>a:a=st
 ms=caps(s)
 if not ms:
  if not quiets(s):return -100000
  return a
 ms.sort(key=lambda m:-len(m[1]))
 for m in ms:
  p=make(m);v=-qs(-b,-a,-s);unmake(m,p)
  if v>a:a=v
  if a>=b:return a
 return a
def ab(d,a,b,s):
 global N
 N+=1
 if N>BUD:raise Ab
 if d<=0:return qs(a,b,s)
 e=TT.get((H,s))
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=b:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 ms=caps(s) or quiets(s)
 if not ms:return -100000-d
 if e and e[3] in ms:ms.remove(e[3]);ms.insert(0,e[3])
 ms.sort(key=lambda m:(-len(m[1]),-HH[m[0][0]][m[0][-1]]))
 ao=a;bm=None;v=-10**9
 for m in ms:
  p=make(m);v2=-ab(d-1,-b,-a,-s);unmake(m,p)
  if v2>v:v=v2;bm=m
  if v>a:a=v
  if a>=b:
   HH[m[0][0]][m[0][-1]]+=d*d;break
 if a>=b:TT[(H,s)]=(d,v,1,bm)
 elif v>ao:TT[(H,s)]=(d,v,0,bm)
 else:TT[(H,s)]=(d,v,2,bm)
 return v
def choose(s):
 global N,H,EVS,BUD,MC
 MC+=1;BUD=24000 if MC<900 else 10000
 ms=caps(s) or quiets(s)
 if len(ms)==1:return ms[0]
 if not ms:return None
 ms.sort(key=lambda m:-len(m[1]));N=0;best=ms[0]
 if len(TT)>3e5:TT.clear()
 sb=B[:];sh=H;se=EVS
 for d in range(1,17):
  try:
   v=ab(d,-10**9,10**9,s);e=TT.get((H,s))
   if e and e[3]:best=e[3]
   if abs(v)>90000:break
  except Ab:
   B[:]=sb;H=sh;EVS=se;break
 return best
def post(p,body):
 r=urllib.request.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(r) as x:return json.load(x)
M={'.':0,'b':1,'B':2,'w':-1,'W':-2}
def parse(pos):
 global H,EVS
 f=pos.split()
 for i,c in enumerate(f[0]):B[i]=M[c]
 H=0;EVS=0
 for i,p in enumerate(B):
  if p:H^=Z[p+2][i];EVS+=E[p+2][i]
 return 1 if f[1]=='b' else -1
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  s=parse(g["position"]);mv=choose(s)
  if mv is None:g=post("/resign",{"game":g["game"]})
  else:g=post("/move",{"game":g["game"],"move":"".join(NM[i] for i in mv[0])})
